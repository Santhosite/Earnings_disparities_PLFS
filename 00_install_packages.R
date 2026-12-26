# Installs every R package used in this project (skips those already installed).
packages <- c("here", "dplyr", "broom", "estimatr")
missing <- packages[!packages %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")
