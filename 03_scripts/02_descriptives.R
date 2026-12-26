# =============================================================================
# 02_descriptives.R
# Purpose : Distribution of each categorical variable, and log earnings by group.
# Input   : 02_data_clean/analysis_data.rds
# Output  : 04_output/figures/descriptives.pdf  (one page per plot)
# =============================================================================

library(here)

hi <- readRDS(here("02_data_clean", "analysis_data.rds"))

pdf(here("04_output", "figures", "descriptives.pdf"), width = 8, height = 5)

# Counts of workers in each category
plot(hi$edu,        main = "Education")
plot(hi$gender,     main = "Gender")
plot(hi$marital,    main = "Marital status")
plot(hi$HH_type,    main = "Household type")
plot(hi$religion,   main = "Religion")
plot(hi$social_grp, main = "Social group")

# Log monthly earnings by group (box plots) and against log household consumption
plot(hi$gender,     hi$log_wage, main = "Log earnings by gender")
plot(hi$marital,    hi$log_wage, main = "Log earnings by marital status")
plot(hi$log_mce,    hi$log_wage, main = "Log earnings vs log household consumption",
     xlab = "log_mce", ylab = "log_wage")
plot(hi$edu,        hi$log_wage, main = "Log earnings by education")
plot(hi$religion,   hi$log_wage, main = "Log earnings by religion")
plot(hi$social_grp, hi$log_wage, main = "Log earnings by social group")

dev.off()
