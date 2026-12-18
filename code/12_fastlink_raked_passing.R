#########################################################################
# Fastlink passing rate with missed-match raking weights
#
# Companion to 10_fastlink_passing_thresholds.R. Reproduces the fastlink passing-rate
# estimate used in 13_passing_rates.Rmd (links with match probability in the
# top 20 percent; Equation 6 adjustment, "apass1") with and without
# raking weights for missed matches.
#
# Population the links are raked to: Black men in the 1940 complete count
# aged 20-30, born 1910-1920, born in one of the states that entered the
# fastlink linkage (the blocking variable), from
# data/derived/population_1940_men_1899_1921.csv
# (built by 01_build_population_files.R). Raking variables follow the homeownership-longevity
# paper (citation withheld for review) minus race, which is constant here.
#
# Output: data/derived/fastlink_passing_raked.csv
#########################################################################

library(here)
source(here("code", "helpers.R"))

n_boot <- 1000
h_th <- 0.8
set.seed(20260507)

## ---- fastlink links (reduced file distributed with the fastlink code) ------
flink_path <- data_path("fastlink", "flink", "merged_r.csv")
stopifnot(file.exists(flink_path))
flink <- fread(flink_path, na.strings = c(""))

## same preparation as 10_fastlink_passing_thresholds.R
flink[, n := .N, by = "B_ssn"]
flink <- flink[n == 1]
flink[, n := NULL]
flink <- flink[A_race == 200 & !is.na(B_race_first)]

r_h <- quantile(flink$prob, h_th)
high <- flink[prob >= r_h]
cat("fastlink links in top", 100 * (1 - h_th), "percent of match probability:", nrow(high), "\n")

## ---- population and raking weights ------------------------------------
pop <- fread(derived_path("population_1940_men_1899_1921.csv"))
pop <- pop[race == 200 & age %in% 20:30 & birthyr %in% seq(min(flink$A_birthyr), max(flink$A_birthyr)) &
           bpl %in% unique(flink$A_bpl)]
pop[, byear_f := factor(birthyr)]
cat("population (Black men, age 20-30, fastlink birth states):", nrow(pop), "\n")

covs <- setdiff(rake_vars_1940, "race_recode")
rake_fit <- fit_linkage_weights(pop, high$A_histid, covs, id = "histid")
rake_summary <- weight_summary_row(rake_fit)
print(rake_summary)
rake_balance <- weight_balance_table(pop, rake_fit, covs)
print(as.data.frame(rake_balance))
rm(pop); gc()

high <- merge(high, as.data.table(weights_table(rake_fit))[, .(A_histid = histid, w)],
              by = "A_histid", all.x = TRUE)
cat("links without a weight (not in the population extract):", sum(is.na(high$w)), "\n")
high <- high[!is.na(w)]

## ---- estimates ------------------------------------------------------------
passing_estimates <- function(d, weighted) {
  w <- if (weighted) d$w else rep(1, nrow(d))
  pass  <- weighted.mean(d$white, w)
  val   <- !is.na(d$tmatch)
  spass <- weighted.mean(d$white[val], w[val])
  tpass <- weighted.mean(d$white[d$tmatch %in% 1], w[d$tmatch %in% 1])
  c(obs = pass, adj = pass * tpass / spass, fmr = weighted.mean(1 - d$tmatch[val], w[val]))
}

point <- rbind(
  data.table(weighting = "Unweighted",   t(passing_estimates(high, FALSE))),
  data.table(weighting = "Raked", t(passing_estimates(high, TRUE))))
print(point)

boot <- rbindlist(lapply(seq_len(n_boot), function(b) {
  d <- high[sample.int(nrow(high), replace = TRUE)]
  rbind(data.table(weighting = "Unweighted",   t(passing_estimates(d, FALSE))),
        data.table(weighting = "Raked", t(passing_estimates(d, TRUE))))
}))

out <- boot[, .(
  adj_mean = mean(adj), adj_lower_ci = quantile(adj, 0.025), adj_upper_ci = quantile(adj, 0.975),
  obs_mean = mean(obs), obs_lower_ci = quantile(obs, 0.025), obs_upper_ci = quantile(obs, 0.975)
), by = weighting]
out[, link_method := "Fastlink"]
print(out)

out_dir <- derived_path()
fwrite(out, file.path(out_dir, "fastlink_passing_raked.csv"))
fwrite(cbind(link_method = "Fastlink", rake_summary), here("out", "rake_weight_summary_fastlink.csv"))
fwrite(rake_balance, here("out", "rake_balance_fastlink.csv"))
cat("wrote", file.path(out_dir, "fastlink_passing_raked.csv"), "\n")
