# =============================================================================
# 03_regressions.R
# Purpose : Mincer-type earnings regression for urban regular wage/salaried workers.
#           Interactions with gender test whether returns to education, marriage,
#           social group and age differ for men and women.
# Input   : 02_data_clean/analysis_data.rds
# Outputs : 04_output/tables/earnings_ols.csv            (default SEs)
#           04_output/tables/earnings_clustered_se.csv   (SEs clustered by household)
#
# Dependent variable: log monthly earnings from regular salaried work.
# Reference categories: R uses the first factor level in alphabetical order,
#   e.g. gender = Female, HH_type = casual_labour, religion = Buddhism,
#   social_grp = OBC. Sorting can depend on the computer's locale, so check
#   with levels(hi$edu) etc. if a coefficient looks unexpected.
# =============================================================================

library(here)
library(dplyr)
library(broom)      # tidy() model output
library(estimatr)   # lm_robust(): OLS with clustered standard errors

hi <- readRDS(here("02_data_clean", "analysis_data.rds"))

earnings_formula <- log_wage ~ gender + age + marital + edu + HH_type +
  HH_size + religion + social_grp + log_mce +
  edu * gender + gender * marital + social_grp * gender + age * gender

# ---- OLS with default standard errors ------------------------------------------
model <- lm(earnings_formula, data = hi)
summary(model)

# ---- Same model, standard errors clustered by household ------------------------------
# lm_robust uses CR2 cluster-robust SEs by default.
model_clustered <- lm_robust(earnings_formula, data = hi, clusters = hh_id)
summary(model_clustered)

# ---- Save tables ------------------------------------------------------------
write.csv(tidy(model), here("04_output", "tables", "earnings_ols.csv"), row.names = FALSE)
write.csv(tidy(model_clustered), here("04_output", "tables", "earnings_clustered_se.csv"),
          row.names = FALSE)
