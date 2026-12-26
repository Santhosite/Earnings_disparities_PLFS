# Earnings Disparities among Urban Salaried Workers: PLFS 2022-23

**Type:** Term paper (M.A. Economics, Delhi School of Economics, Semester 3)
**Authors:** Santhosh and Mohit
**Language:** R

## Overview

This project estimates a Mincer-type earnings regression for **urban regular wage/salaried workers** in India, using the Periodic Labour Force Survey 2022-23. The dependent variable is log monthly earnings. The regressors are gender, age, marital status, education, household type, household size, religion, social group and log household consumption expenditure.

Interaction terms (gender × education, gender × marital status, gender × social group and gender × age) test whether these characteristics are rewarded differently for women and men. The model is estimated by OLS, with standard errors both unadjusted and clustered by household.

## Data availability

The raw microdata **is not included**. Download PLFS 2022-23 from MoSPI at <https://microdata.gov.in> and place four files in `01_data_raw/`. **See [`01_data_raw/README.md`](01_data_raw/README.md).**

| Data | Source | In repo |
|---|---|---|
| PLFS 2022-23: `hhv1.txt`, `perv1.txt`, `hhrv.txt`, `perrv.txt` | NSO, MoSPI | No (download) |
| `02_data_clean/analysis_data.rds` | Created by `01_clean_merge.R` | No (generated) |

### Sample construction (`01_clean_merge.R`)

1. Person records from the first visit and from the revisits are kept if the Current Weekly Status is **31, 71 or 72**, meaning regular wage/salaried work, including those temporarily not working.
2. Each person record is merged with its household record (sector, household type, religion, social group, consumption, size), and the first visit and revisits are appended.
3. Only urban households (sector = 2) are kept, and observations with missing values are dropped.

### Variables

| Variable | Definition |
|---|---|
| `log_wage` | **Outcome.** log of earnings from regular salaried work in the last calendar month (0 if earnings = 0) |
| `gender` | male / Female |
| `age` | years |
| `marital` | Never, currently_married, Widowed, Divorced (incl. separated) |
| `edu` | without_formal_sch, below_primary, primary, middle, secondary, high_sec, diploma, graduate, Postgrad_abv |
| `HH_type` | self_employed, salary_earning, casual_labour, others |
| `HH_size` | number of household members |
| `religion` | Hindu, Islam, Christian, Buddhism, others |
| `social_grp` | ST, SC, OBC, others |
| `log_mce` | log of household monthly consumer expenditure |
| `hh_id` | household ID (quarter + visit + FSU + sub-block + SSS + household number), used for clustering |

## Computational requirements

- **R** 4.x
- **Packages:** here, dplyr, broom, estimatr. Run `00_install_packages.R` to install them.
- **Runtime:** a few minutes, mostly spent reading the text files

## Folder structure

```
.
├── 00_master.R                 # runs everything in order
├── 00_install_packages.R
├── Earnings_disparities_PLFS.Rproj
├── 01_data_raw/                # put PLFS files here (not in git)
│   └── README.md
├── 02_data_clean/              # analysis_data.rds is created here
├── 03_scripts/
│   ├── 01_clean_merge.R        # build the worker-level dataset
│   ├── 02_descriptives.R       # bar charts and box plots
│   └── 03_regressions.R        # OLS and clustered-SE earnings regressions
└── 04_output/
    ├── figures/descriptives.pdf
    └── tables/                 # earnings_ols.csv, earnings_clustered_se.csv
```

## Instructions to replicators

1. Put the four PLFS files in `01_data_raw/`.
2. Open `Earnings_disparities_PLFS.Rproj` in RStudio.
3. Run `source("00_master.R")`.

## Notes and points to verify

These come from the original code. They are **kept unchanged** so results match, and are marked `⚠ TO VERIFY` in `01_clean_merge.R`:

1. **Urban filter:** the filter `sector == 2 | gender == 3` also keeps transgender workers from rural households, and the gender recode then labels them "Female". This was probably meant to be `sector == 2` only.
2. **Religion codes:** in the PLFS code list, religion code 5 is Jainism and code 6 is Buddhism. The code labels code 5 as "Buddhism".
3. **Household IDs** include the visit number, so the same household has different IDs in the first visit and in each revisit. Clustering is therefore by household-visit.
4. Zero earnings or expenditure are set to 0 on the log scale rather than dropped.
5. This code was originally a single script, `final_code_mohit.R`, written with co-author Mohit. It has been split into the steps above without changing the estimation, and the original is in the git history.
