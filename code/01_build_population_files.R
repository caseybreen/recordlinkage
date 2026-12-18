#########################################################################
# Build slim population files for missed-match propensity weights
#
# Reads the 1920 and 1940 complete-count census files once and writes
# the "population" extracts that each case study needs to model the
# probability that a record is linked (Breen and Joo 2026, Eq. 2).
#
# Covariates follow the weighting variables used in Breen (2024,
# Demography; homeownership_longevity/code/09_construct_weights.Rmd):
# education, urban/rural, race, SEI, marital status, region, homeownership.
# 1920 has no EDUC, so literacy stands in for education there.
#
# Outputs (in data/derived/, via derived_path()):
#   population_1940_men_1899_1921.csv  men born 1899-1921, with CenSoc link flags
#   population_1920_men_age25.csv      men aged 25 in 1920 (intragenerational)
#   population_1920_sons_le15.csv      sons <= 15 with a co-resident father 30-55
#
# Run once:  Rscript code/01_build_population_files.R
#########################################################################

library(here)
source(here("code", "helpers.R"))

out_dir <- derived_path()

t0 <- Sys.time()
msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")

## ---------------------------------------------------------------- 1940
msg("reading 1940 P.tsv")
p40 <- fread(data_path("ipums", "1940", "P.tsv"),
             select = c("HISTID", "SERIALP", "AGE", "SEX", "BIRTHYR", "EDUC",
                        "RACE", "RELATE", "MARST", "SEI", "BPL")) %>%
  janitor::clean_names()
setDT(p40)
p40 <- p40[sex == 1 & birthyr %in% 1899:1921]
msg("1940 men born 1899-1921:", nrow(p40))

msg("reading 1940 H.tsv")
h40 <- fread(data_path("ipums", "1940", "H.tsv"),
             select = c("SERIAL", "OWNERSHP", "URBAN", "REGION", "STATEFIP")) %>%
  janitor::clean_names()
setDT(h40)
p40 <- merge(p40, h40, by.x = "serialp", by.y = "serial", all.x = TRUE)
rm(h40); gc()

## CenSoc-Numident link flags (all records in the file are ABE standard links;
## link_abe_exact_conservative == 1 marks the conservative subset)
msg("reading CenSoc-Numident link flags")
num <- fread(here("data", "censoc_numident_w_initials.csv"),
             select = c("HISTID", "SEX", "link_abe_exact_conservative")) %>%
  janitor::clean_names()
setDT(num)
num <- num[sex == 1]
p40[, linked_standard := as.integer(histid %in% num$histid)]
p40[, linked_conservative := as.integer(histid %in% num[link_abe_exact_conservative == 1, histid])]
rm(num); gc()
msg("linked standard:", sum(p40$linked_standard), " conservative:", sum(p40$linked_conservative))

p40 <- recode_linkage_covariates(p40, year = 1940)
fwrite(p40, file.path(out_dir, "population_1940_men_1899_1921.csv"))
msg("wrote population_1940_men_1899_1921.csv")
rm(p40); gc()

## ---------------------------------------------------------------- 1920
msg("reading 1920 P.tsv")
p20 <- fread(data_path("ipums", "1920", "P.tsv"),
             select = c("HISTID", "SERIALP", "PERNUM", "RELATE", "AGE", "SEX",
                        "RACE", "MARST", "BPL", "NATIVITY", "LIT", "OCC1950", "SEI")) %>%
  janitor::clean_names()
setDT(p20)
p20 <- p20[sex == 1 & (age == 25 | age <= 15 | (relate == 101 & age %in% 30:55))]
msg("1920 rows kept:", nrow(p20))

msg("reading 1920 H.tsv")
h20 <- fread(data_path("ipums", "1920", "H.tsv"),
             select = c("SERIAL", "OWNERSHP", "URBAN", "REGION", "STATEFIP")) %>%
  janitor::clean_names()
setDT(h20)
p20 <- merge(p20, h20, by.x = "serialp", by.y = "serial", all.x = TRUE)
rm(h20); gc()

## intragenerational population: men aged 25 in 1920
pop_intra <- p20[age == 25]
pop_intra <- recode_linkage_covariates(pop_intra, year = 1920)
fwrite(pop_intra, file.path(out_dir, "population_1920_men_age25.csv"))
msg("wrote population_1920_men_age25.csv:", nrow(pop_intra))

## intergenerational population: sons <= 15 with a co-resident father aged 30-55
fathers <- p20[relate == 101 & age %in% 30:55,
               .(serialp, age_father_1920 = age, occ1950_father_1920 = occ1950,
                 sei_father = sei, lit_father = lit, marst_father = marst)]
sons <- p20[relate == 301 & age <= 15]
pop_inter <- merge(sons, fathers, by = "serialp")
pop_inter <- recode_linkage_covariates(pop_inter, year = 1920, son = TRUE)
fwrite(pop_inter, file.path(out_dir, "population_1920_sons_le15.csv"))
msg("wrote population_1920_sons_le15.csv:", nrow(pop_inter))

msg("done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "minutes")
