## Record Linkage Error and Inference in Population Research

[![Generic badge](https://img.shields.io/badge/R-4.5.1-orange.svg)](https://cran.r-project.org/bin/macosx/)
[![Generic badge](https://img.shields.io/badge/linkinfer-1.0.0-blue.svg)](https://github.com/caseybreen/linkinfer)
[![Generic badge](https://img.shields.io/badge/License-GNU-<green>.svg)](https://www.gnu.org/licenses/gpl-3.0.en.html)
[![Generic badge](https://img.shields.io/badge/Maintained-Yes-red.svg)]()


This repository contains code and materials to replicate the paper "Record Linkage Error and Inference in Population Research" by Casey F. Breen and Won-tak Joo.


**Abstract**: The explosion in digitization of large-scale administrative data and advances in record linkage have opened up new possibilities for studying core topics in population research, including social mobility, early-life determinants of longevity, and shifts in ethnoracial identity. Much attention has been paid to improving record linkage algorithms, but methodological guidance for researchers analyzing linked data is limited. We propose a general framework to explain how different types of linkage errors, false matches and missed matches, impact inference with linked data and introduce a bias-correction method. We then conduct three empirical case studies on canonical topics in population research: social mobility, the education-longevity gradient, and shifts in ethnoracial identification. These case studies demonstrate the settings in which linkage errors do and do not meaningfully impact substantive research findings. We conclude with practical recommendations for researchers performing inference with linked data and provide an accompanying R package implementing the methods introduced in this paper.


### R package

------------


The methods introduced in the paper (raking weights for missed matches and the validation-variable adjustment for false matches) are implemented in the R package [linkinfer](https://github.com/caseybreen/linkinfer):

```
remotes::install_github("caseybreen/linkinfer")
```


### Replication Package

------------


This repository includes code to replicate all figures in the paper. To replicate, follow the steps outlined below:

1. Clone this repository
2. Assemble the `data/` folder at the root level of this repository, as described under Data below
3. Run the `00_run_all.Rmd` script, which runs the case studies and figure scripts (or run scripts `01` to `17` individually)


### Data

------------


Most inputs are restricted-access microdata and cannot be redistributed. The scripts expect the following files under `data/` at the root level of this repository (alongside the `code/` folder):

| Path | Contents | Source |
|---|---|---|
| `data/ipums/1920/P.tsv`, `H.tsv` | 1920 complete-count census, person and household files | [IPUMS USA](https://usa.ipums.org/) full count (restricted) |
| `data/ipums/1940/P.tsv`, `H.tsv` | 1940 complete-count census | [IPUMS USA](https://usa.ipums.org/) full count (restricted) |
| `data/crosswalks/mlp_census_crosswalk_v2_0.csv` | IPUMS Multigenerational Longitudinal Panel, 1920 to 1940 links | [IPUMS MLP](https://usa.ipums.org/usa/mlp/mlp.shtml) |
| `data/crosswalks/clp_1920_1940_xwalk/crosswalk_1920_1940.csv` | ABE 1920 to 1940 links (NYSIIS and Exact; Standard and Conservative) | [Census Linking Project](https://censuslinkingproject.org/) |
| `data/censoc_numident_w_initials.csv` | CenSoc-Numident v3 with 1940 census covariates, middle initials from both sources, and ABE link flags | [CenSoc](https://censoc.berkeley.edu/); middle initials added by the authors |
| `data/occ1950_mc_xwalk_70.csv` | OCC1950 to microclass crosswalk | provided by the authors |
| `data/ipums_data_occ_rank.csv` | Percentile rank of occupation classes by census year | constructed by the authors from IPUMS complete-count data |
| `data/fastlink/raw/census_1940.csv`, `bunmd_v2.csv`, `bunmd_clean_names_v1.csv` | Inputs to the FastLink linkage | IPUMS; [CenSoc BUNMD](https://censoc.berkeley.edu/) |
| `data/fastlink/source/` | Name-cleaning helpers (`clean-names.R`, nickname and title lists) | Census Linking Project |
| `data/wos/full_1.xls`, `full_2.xls`, `full_3.xls` | Web of Science exports for Figure 1 | Web of Science, search described in the appendix |
| `data/derived/` | Intermediate files written by scripts `01` and `12` | built by the scripts |

The `out/` folder holds every estimate shown in the figures, with and without raking weights (`rake_estimates_*.csv`), together with weight diagnostics (`rake_weight_summary_*.csv`, `rake_balance_*.csv`), so the figures can be regenerated without rerunning the notebooks.


### Code

------------


After assembling the data, researchers can run the following script to replicate the figures in the paper:

- `00_run_all.Rmd` - this file runs all scripts except the long-running ones noted below.

Alternatively, researchers can run the following files individually in order:

- `00_run_all.Rmd` – Master script to run the analysis pipeline in sequence.
- `01_build_population_files.R` – Builds the complete-count population extracts used as raking margins for the missed-match weights (about 30 minutes; requires the IPUMS full-count files).
- `02_intragenerational_mobility.Rmd` – Case Study I. Estimates bottom-to-top mobility and rank-rank slopes between 1920 and 1940 across five linkage algorithms, with raking weights; produces panels A and C of Figure 5.
- `03_intergenerational_mobility.Rmd` – Case Study I. Father-to-son mobility across the same algorithms; produces panels B and D of Figure 5.
- `04_combine_mobility_figure.R` – Builds the 2 x 2 grid of Figure 5 from the raked estimates in `out/`. The row labels and bias arrows in the published figure are added in Lucid.
- `05_education_longevity.Rmd` – Case Study II. Estimates the education-longevity gradient in CenSoc-Numident under three ABE samples, with raking weights and the validation-variable false-match adjustment; produces Figure 6.
- `06_fastlink_split_census.R` – Splits the 1940 Census into blocks for probabilistic linkage.
- `07_fastlink_clean_names.R` – Standardizes names in the census blocks.
- `08_fastlink_prepare_numident.R` – Prepares the Numident (BUNMD) file for linkage.
- `09_fastlink_linkage.R` – Links the 1940 Census to the Numident with FastLink (long-running).
- `10_fastlink_passing_thresholds.R` – Estimates passing rates at every match-probability threshold, with bootstrap intervals.
- `11_fastlink_threshold_figure.R` – Plots passing rates against the match-probability threshold; produces Appendix Figure A2.
- `12_fastlink_raked_passing.R` – Re-estimates the FastLink passing rate at the 80th-percentile threshold with and without raking weights.
- `13_passing_rates.Rmd` – Case Study III. Estimates unadjusted and bias-adjusted rates of Black-to-White reclassification between the 1940 Census and the Numident for the ABE and FastLink samples; produces Figure 8. Set the environment variable `N_BOOT_PASSING` to change the number of bootstrap replicates (default 500).
- `14_simulation_regression.R` – Simulates linkage error for the regression scenarios (several hours; parallelized).
- `15_simulation_transition_rate.R` – Simulates linkage error for the transition-rate scenario (several hours; parallelized).
- `16_simulation_figures.R` – Plots the simulation results; produces Figure 4, Appendix Figure A1, and the plot panels of Figure 3.
- `17_web_of_science_figure.R` – Counts linked-data studies in Web of Science by year; produces Figure 1.

Figures 2, 3, and 8 of the paper (`fig2_linkage_diagram.png`, `fig3_dag_fig.png`, `fig8_checklist.png`) are drawings. Figure 3 combines the DAGs with the simulation panels from script `16`; its source is `figures/source/draft_250810_dags.docx`. `code/archive/` keeps earlier versions of the analyses that the paper no longer depends on.


### Authors

- [Casey F. Breen](https://caseybreen.com)
- Won-tak Joo


## Replication

All analyses and computations were carried out on a 2024 MacBook Pro with an Apple M4 Pro chip, 48GB memory, and macOS 27.2.1. The mobility notebooks read the 1920 and 1940 complete-count census files and need roughly 30GB of memory; the education and passing notebooks need about 10GB.

All analyses were originally conducted using R version 4.5.1 and the package versions recorded in the attached session info at the bottom of the README. The `linkinfer` package is installed from GitHub by `code/helpers.R` if it is missing. The FastLink scripts (`06` to `10`) additionally require the `fastLink` package from CRAN.


## Acknowledgements

Both authors contributed equally to this work. For helpful conversations and discussions, we thank Dennis Feehan, Joshua R. Goldstein, the members of the CenSoc working group, Sam Hwang, Chalem Bolton, and attendees at the Population Association of America 2024 Session "Linked Data" and 2024 Social Science History Association Session "New Developments in Linked Data Infrastructure."


## Session info:

```
sessionInfo()

R version 4.5.1 (2025-06-13)
Platform: aarch64-apple-darwin20
Running under: macOS 27.2.1

Matrix products: default
BLAS:   /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/lib/libRblas.0.dylib 
LAPACK: /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1

locale:
[1] en_US/en_US/en_US/C/en_US/en_US

time zone: America/Chicago
tzcode source: internal

attached base packages:
[1] parallel  stats     graphics  grDevices utils     datasets  methods  
[8] base     

other attached packages:
 [1] ggsci_3.2.0       matrixStats_1.5.0 doParallel_1.0.17 iterators_1.0.14 
 [5] foreach_1.5.2     readxl_1.4.5      png_0.1-9         janitor_2.2.1    
 [9] knitr_1.50        progress_1.2.3    sandwich_3.1-1    linkinfer_1.0.0  
[13] vroom_1.7.1       broom_1.0.9       cowplot_1.2.0     data.table_1.18.4
[17] lubridate_1.9.5   forcats_1.0.0     stringr_1.6.0     dplyr_1.2.1      
[21] purrr_1.2.2       readr_2.2.0       tidyr_1.3.2       tibble_3.3.1     
[25] ggplot2_4.0.3     tidyverse_2.0.0   here_1.0.1       

loaded via a namespace (and not attached):
 [1] generics_0.1.4     stringi_1.8.7      lattice_0.22-7     hms_1.1.4         
 [5] magrittr_2.0.5     evaluate_1.0.5     grid_4.5.1         timechange_0.4.0  
 [9] RColorBrewer_1.1-3 cellranger_1.1.0   rprojroot_2.1.1    backports_1.5.1   
[13] scales_1.4.0       codetools_0.2-20   cli_3.6.6          rlang_1.2.0       
[17] crayon_1.5.3       bit64_4.8.2        withr_3.0.2        tools_4.5.1       
[21] tzdb_0.5.0         pacman_0.5.1       vctrs_0.7.3        R6_2.6.1          
[25] zoo_1.8-14         lifecycle_1.0.5    snakecase_0.11.1   bit_4.6.0         
[29] pkgconfig_2.0.3    pillar_1.11.1      gtable_0.3.6       glue_1.8.1        
[33] xfun_0.53          tidyselect_1.2.1   farver_2.1.2       compiler_4.5.1    
[37] prettyunits_1.2.0  S7_0.2.2
```
