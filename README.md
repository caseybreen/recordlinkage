# Record Linkage Error and Inference in Population Research

Replication code for "Record Linkage Error and Inference in Population Research" by Casey F. Breen and Won-tak Joo.

The methods in the paper (raking weights for missed matches and a validation-variable correction for false matches) are implemented in the R package [linkinfer](https://github.com/caseybreen/linkinfer):

```r
remotes::install_github("caseybreen/linkinfer")
```

## How to replicate

1. Clone this repository.
2. Place the input data under `data/` (see below).
3. Knit `code/00_run_all.Rmd`, or run the scripts in `code/` in numerical order.

The estimates behind every figure are saved in `out/`, so the figure scripts can be rerun without the restricted data.

## Data

Most inputs are restricted-access microdata and are not included. The scripts expect:

| Path | Contents |
|---|---|
| `data/ipums/1920/`, `data/ipums/1940/` | IPUMS complete-count census files (`P.tsv`, `H.tsv`) |
| `data/crosswalks/` | IPUMS MLP and Census Linking Project (ABE) 1920 to 1940 crosswalks |
| `data/censoc_numident_w_initials.csv` | CenSoc-Numident with 1940 covariates, middle initials, and ABE link flags |
| `data/occ1950_mc_xwalk_70.csv`, `data/ipums_data_occ_rank.csv` | Occupation crosswalk and occupation rank files |
| `data/fastlink/` | 1940 census and BUNMD inputs for the FastLink linkage |
| `data/wos/` | Web of Science exports for Figure 1 |

## Code

| Script | What it does |
|---|---|
| `01_build_population_files.R` | Builds population extracts used as raking margins |
| `02`, `03` | Case Study I: intra- and intergenerational mobility across linkage algorithms |
| `04_combine_mobility_figure.R` | Assembles Figure 5 (row labels and arrows added in Lucid) |
| `05_education_longevity.Rmd` | Case Study II: education-longevity gradient, Figure 6 |
| `06` to `12` | FastLink linkage of the 1940 census to the Numident and passing-rate diagnostics |
| `13_passing_rates.Rmd` | Case Study III: Black-to-White reclassification, Figure 8 |
| `14` to `16` | Simulations and Figure 4 |
| `17_web_of_science_figure.R` | Figure 1 |
| `helpers.R` | Shared functions |

Scripts `01`, `09`, `14`, and `15` take from 30 minutes to several hours. Figures 2, 3, and 8 are drawings; their sources are in `figures/source/`.

## Requirements

R 4.5.1 with the packages listed in `code/session_info.txt`. `helpers.R` installs `linkinfer` from GitHub if it is missing; the FastLink scripts also need `fastLink` from CRAN. The mobility notebooks need about 30 GB of memory.

## Authors

[Casey F. Breen](https://caseybreen.com) and Won-tak Joo. Both authors contributed equally.
