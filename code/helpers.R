## LIBRARY packages 
pacman::p_load(
  here,
  tidyverse,
  data.table,
  cowplot,
  broom,
  vroom
)

## linkinfer implements the raking and false-match adjustment (version >= 1.0.0).
## The package source is withheld during peer review; install it from the
## tarball supplied with the submission, e.g.
##   install.packages("linkinfer_1.0.0.tar.gz", repos = NULL, type = "source")
if (!requireNamespace("linkinfer", quietly = TRUE) ||
    packageVersion("linkinfer") < "1.0.0") {
  stop("Install the linkinfer package (>= 1.0.0) before running these scripts; see README.")
}
library(linkinfer)

## PATHS --------------------------------------------------------------------
## Every path in this repo is built with here() relative to the project root.
## data/ is gitignored; see README.md for the expected layout. Large restricted
## inputs (IPUMS complete count, crosswalks) can be symlinked into data/.
data_path    <- function(...) here("data", ...)
figures_path <- function(...) here("figures", ...)
results_path <- function(...) {
  p <- here("out", ...)
  dir.create(dirname(p), showWarnings = FALSE, recursive = TRUE)
  p
}
## derived/ holds intermediate files built by 01_build_population_files.R and
## 12_fastlink_raked_passing.R (population extracts, raked fastlink estimates).
derived_path <- function(...) {
  d <- here("data", "derived")
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  file.path(d, ...)
}

## run an .Rmd as a script (used by 00_run_all.Rmd)
source_rmd <- function(file, ...) {
  tmp <- tempfile(fileext = ".R")
  knitr::purl(file, output = tmp, quiet = TRUE)
  source(tmp, ...)
}



## custom color schemes
cudb <- c("#49b7fc", "#ff7b00", "#17d898", "#ff0083", "#0015ff", "#e5d200", "#999999")
cud <- c("#D55E00", "#56B4E9", "#009E73", "#CC79A7", "#0072B2", "#E69F00", "#F0E442", "#999999")



## function for recoding education
recode_education <- function(df, educ_var) {
  
  df <- df  %>%
    mutate(educ_variable = !!sym(educ_var)) %>%
    mutate(educ_yrs = case_when(
      educ_variable == 2 ~ 0,
      educ_variable == 12 ~ 0,
      educ_variable == 14 ~ 1,
      educ_variable == 15 ~ 2,
      educ_variable == 16 ~ 3,
      educ_variable == 17 ~ 4,
      educ_variable == 22 ~ 5,
      educ_variable == 23 ~ 6,
      educ_variable == 25 ~ 7,
      educ_variable == 26 ~ 8,
      educ_variable == 30 ~ 9,
      educ_variable == 40 ~ 10,
      educ_variable == 50 ~ 11,
      educ_variable == 60 ~ 12,
      educ_variable == 70 ~ 13,
      educ_variable == 80 ~ 14,
      educ_variable == 90 ~ 15,
      educ_variable == 100 ~ 16,
      educ_variable == 110 ~ 17,
      educ_variable == 111 ~ 17,
      educ_variable == 112 ~ 17,
      educ_variable == 113 ~ 17
    )) %>%
    select(-educ_variable)
  
  return(df)
  
}

## custom color schemes
cudb <- c("#49b7fc", "#ff7b00", "#17d898", "#ff0083", "#0015ff", "#e5d200", "#999999")
cud <- c("#D55E00", "#56B4E9", "#009E73", "#CC79A7", "#0072B2", "#E69F00", "#F0E442", "#999999")


get_first_letter_lower <- function(x) {
  sapply(x, function(word) {
    if (!is.na(word) && nchar(word) > 0) {
      tolower(substr(word, 1, 1))
    } else {
      NA
    }
  })
}

## ---------------------------------------------------------------------------
## Weighting variables for missed-match raking weights
##
## Mirrors the weighting variables of a prior homeownership-longevity paper
## (citation withheld for review): education level, urban/rural, race, SEI, marital status, region,
## homeownership. 1920 has no EDUC, so literacy stands in. For 1920 sons,
## SEI and literacy are the co-resident father's.
## ---------------------------------------------------------------------------
recode_linkage_covariates <- function(df, year = 1940, son = FALSE) {
  df <- as.data.frame(df)

  sei_var <- if (son) "sei_father" else "sei"
  df$sei_recode <- dplyr::case_when(
    df[[sei_var]] %in% 1:9   ~ "sei_1_9",
    df[[sei_var]] %in% 10:14 ~ "sei_10_14",
    df[[sei_var]] %in% 15:25 ~ "sei_15_25",
    df[[sei_var]] >= 26      ~ "sei_26+",
    TRUE                     ~ "Other"
  )

  df$race_recode <- dplyr::case_when(
    df$race == 100 ~ "White",
    df$race == 200 ~ "Black",
    TRUE           ~ "Other"
  )

  df$rural <- ifelse(!is.na(df$urban) & df$urban == 1, "Rural", "Urban")
  df$homeown <- ifelse(!is.na(df$ownershp) & df$ownershp == 10, "Home Owner", "Not Home Owner")

  df$region_recode <- dplyr::case_when(
    df$region %in% c(11, 12)     ~ "Northeast",
    df$region %in% c(21, 22)     ~ "Midwest",
    df$region %in% c(31, 32, 33) ~ "South",
    df$region %in% c(41, 42)     ~ "West",
    TRUE                         ~ "Other"
  )

  if (year == 1940) {
    df$educ_level <- dplyr::case_when(
      df$educ <= 50           ~ "< High School",
      df$educ %in% 60:90      ~ "High School or some college",
      df$educ %in% 100        ~ "Bachelors Degree",
      df$educ %in% 110:116    ~ "Advanced Degree",
      TRUE                    ~ "Other"
    )
    df$marital_status <- ifelse(df$marst %in% 1:2, "married", "not married")
    df$hh_head <- as.integer(df$relate == 101)
  } else {
    lit_var <- if (son) "lit_father" else "lit"
    df$literate <- ifelse(!is.na(df[[lit_var]]) & df[[lit_var]] == 4, "Literate", "Not literate")
    df$foreign_born <- as.integer(df$bpl >= 15000)
    if (!son) {
      df$marital_status <- ifelse(df$marst %in% 1:2, "married", "not married")
    }
  }

  df
}

## Variable sets passed to linkinfer::weight_rake()
## 1940 uses exactly the homeownership paper's set. Birth year is deliberately
## left out: early cohorts are under-represented in CenSoc because of Numident
## coverage (deaths from 1988), not linkage, and raking on it inflated the
## design effect from 1.3 to 3.6 while the regressions already carry
## birth-year fixed effects.
rake_vars_1940 <- c("educ_level", "rural", "race_recode", "sei_recode",
                    "marital_status", "region_recode", "homeown")
rake_vars_1920_men <- c("literate", "rural", "race_recode", "sei_recode",
                             "marital_status", "region_recode", "homeown", "foreign_born")
## Sons: age is left out for the same reason as birth year above. Sons aged 0-3
## in 1920 are almost never linked (infants are often recorded without a usable
## first name), so raking on age gave them weights in the hundreds.
rake_vars_1920_sons <- c("literate", "rural", "race_recode", "sei_recode",
                         "region_recode", "homeown", "foreign_born")

## Weighted proportion with a design-based (Taylor) standard error
weighted_prop <- function(y, w) {
  y <- y[!is.na(y)]; w <- w[seq_along(y)]
  p <- sum(w * y) / sum(w)
  se <- sqrt(sum(w^2 * (y - p)^2)) / sum(w)
  c(p = p, se = se)
}


## ---------------------------------------------------------------------------
## Missed-match raking weights
##
## Thin wrapper around linkinfer::weight_rake(). The linked records are raked
## (iterative proportional fitting) to the population marginal distributions
## of the weighting variables, as in that paper. The wrapper only selects
## the linked rows from the population file by id and keeps those ids beside
## the weights so they can be joined back onto the analysis file.
##
##   population : data.frame with an id column and the weighting variables
##   linked     : vector of ids that appear in the linked sample
##   covariates : character vector of (categorical) weighting variables
## ---------------------------------------------------------------------------
fit_linkage_weights <- function(population, linked, covariates, id = "histid",
                                max_iter = 50, tol = 1e-8) {
  population <- as.data.frame(population)
  population[covariates] <- lapply(population[covariates], as.character)
  is_linked <- population[[id]] %in% linked
  linked_data <- population[is_linked, c(id, covariates), drop = FALSE]

  fit <- linkinfer::weight_rake(
    linked_data = linked_data,
    population = population,
    vars = covariates,
    max_iter = max_iter,
    tol = tol
  )
  fit$weights <- as.numeric(fit$weights)
  fit$ids <- linked_data[[id]]
  fit$method <- "raking"
  fit$covariates <- covariates
  fit$n_population <- nrow(population)
  fit$n_linked <- nrow(linked_data)
  stopifnot(length(fit$ids) == length(fit$weights))
  fit
}

## tibble of (id, w) to join onto a linked analysis file
weights_table <- function(fit, id = "histid") {
  out <- tibble::tibble(!!id := fit$ids, w = fit$weights)
  out
}

## one-row summary of a weight fit
weight_summary_row <- function(fit) {
  w <- fit$weights
  tibble::tibble(
    n_population = fit$n_population,
    n_linked = fit$n_linked,
    link_rate = fit$n_linked / fit$n_population,
    w_min = min(w), w_median = stats::median(w), w_max = max(w),
    effective_n = sum(w)^2 / sum(w^2),
    design_effect = length(w) * sum(w^2) / sum(w)^2
  )
}

## balance table: population vs linked (unweighted, Raked) proportions
weight_balance_table <- function(population, fit, covariates, id = "histid") {
  pop <- data.table::as.data.table(population)[, c(id, covariates), with = FALSE]
  lnk <- data.table::data.table(id = fit$ids, w = fit$weights)
  data.table::setnames(lnk, "id", id)
  lnk <- merge(lnk, pop, by = id)
  purrr::map_dfr(covariates, function(v) {
    p_pop <- pop[, .(population = .N / nrow(pop)), by = v]
    p_lnk <- lnk[, .(linked_unweighted = .N / nrow(lnk), linked_weighted = sum(w) / sum(lnk$w)), by = v]
    out <- merge(p_pop, p_lnk, by = v, all = TRUE)
    data.table::setnames(out, v, "level")
    out[, variable := v]
    out[, level := as.character(level)]
    out
  }) %>% dplyr::select(variable, level, population, linked_unweighted, linked_weighted) %>%
    dplyr::arrange(variable, level)
}

## build a linkinfer_rake object whose weights line up with the rows of `data`
weights_for_rows <- function(data, fit) {
  obj <- list(weights = data$w, method = fit$method, covariates = fit$covariates,
              n_population = fit$n_population, n_linked = fit$n_linked)
  class(obj) <- "linkinfer_rake"
  obj
}


## ---------------------------------------------------------------------------
## Shared pieces for the raking comparisons in the mobility case studies
## ---------------------------------------------------------------------------
label_algorithms <- function(df) {
  df %>%
    dplyr::mutate(
      algorithm_cat = dplyr::case_when(
        algorithm %in% c("exact_conservative", "exact_standard")   ~ "ABE Exact",
        algorithm %in% c("nysiis_conservative", "nysiis_standard") ~ "ABE NYSIIS",
        algorithm == "mlp"                                         ~ "IPUMS MLP"),
      type = dplyr::case_when(
        algorithm %in% c("exact_conservative", "nysiis_conservative") ~ "Conservative",
        TRUE ~ "Standard"))
}

## weighted rank-rank slope with HC1 (robust) standard error
get_slope_w <- function(df) {
  m <- lm(prank_1940 ~ prank_1920, data = df, weights = w)
  tibble::tibble(
    slope = coef(m)[["prank_1920"]],
    se    = sqrt(sandwich::vcovHC(m, type = "HC1")["prank_1920", "prank_1920"]),
    n     = nobs(m),
    effective_n = sum(m$weights)^2 / sum(m$weights^2))
}

## weighted bottom-20% -> top-20% transition rate
get_q1q10_w <- function(df, LOW = 20, HIGH = 80) {
  df <- df %>% dplyr::filter(!is.na(prank_1920), !is.na(prank_1940))
  bottom <- df %>% dplyr::filter(prank_1920 < LOW)
  est <- weighted_prop(as.numeric(bottom$prank_1940 > HIGH), bottom$w)
  tibble::tibble(
    n_total  = nrow(df),
    n_bottom = nrow(bottom),
    rate     = est[["p"]],
    se       = est[["se"]],
    rate_lo  = rate - 1.96 * se,
    rate_hi  = rate + 1.96 * se)
}


## ---------------------------------------------------------------------------
## Figure 5 legend: one color/shape per linkage type. IPUMS MLP gets its own
## entry so it is not drawn with the ABE "Standard" symbol.
## ---------------------------------------------------------------------------
linkage_type_colors <- c("IPUMS MLP" = "black", "Conservative variant" = "#D55E00", "Standard variant" = "#56B4E9")
linkage_type_shapes <- c("IPUMS MLP" = 24, "Conservative variant" = 21, "Standard variant" = 23)
