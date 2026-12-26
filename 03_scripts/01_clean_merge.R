# =============================================================================
# 01_clean_merge.R
# Purpose : Build a person-level dataset of URBAN regular wage/salaried workers
#           from the Periodic Labour Force Survey (PLFS) 2022-23.
# Inputs  : 01_data_raw/  four tab-delimited text files (see 01_data_raw/README.md)
#             hhv1.txt  - household records, first visit
#             perv1.txt - person records, first visit
#             hhrv.txt  - household records, revisits (urban only)
#             perrv.txt - person records, revisits
# Output  : 02_data_clean/analysis_data.rds
#
# Steps   : (1) clean household and person files for the first visit and merge;
#           (2) do the same for the revisit files; (3) append both visits;
#           (4) keep urban households; (5) recode categorical variables to labels;
#           (6) create log earnings and log household consumption expenditure.
# =============================================================================

library(here)
library(dplyr)

raw <- function(file) here("01_data_raw", file)

# The files have no header row, so R names the columns V1, V2, ...
# Positions follow the PLFS 2022-23 data layout (see the layout file supplied with the data).

# Helper: build a household ID from the sample identifiers.
# sample_hhno is zero-padded to 2 digits so that IDs are unique and of equal length.
# NOTE: `visit` is part of the ID, so the same household gets different IDs in
# the first visit and in each revisit.
make_hh_id <- function(df) {
  df %>%
    mutate(sample_hhno = sprintf("%02d", sample_hhno),
           hh_id = paste0(quater, visit, fsu, sub_block, sss, sample_hhno))
}

# Household-level variables kept from both household files
hh_cols  <- c("V3", "V4", "V13", "V14", "V15", "V16", "V5", "V22", "V23", "V24", "V25", "V21")
hh_names <- c("quater", "visit", "fsu", "sub_block", "sss", "sample_hhno",
              "sector",     # 1 rural, 2 urban
              "HH_type",    # household type (self-employed, regular wage, casual, others)
              "religion", "social_grp",
              "HH_mce",     # household monthly consumer expenditure (Rs.)
              "HH_size")

clean_household <- function(file) {
  hh <- read.delim(raw(file), header = FALSE, sep = "\t")
  hh <- hh[hh_cols]
  names(hh) <- hh_names
  hh <- make_hh_id(hh)
  na.omit(hh[c("hh_id", "HH_type", "sector", "religion", "social_grp", "HH_mce", "HH_size")])
}

# Person files: keep only REGULAR WAGE/SALARIED workers by Current Weekly Status:
#   31 = worked as regular salaried/wage employee
#   71, 72 = had regular salaried/wage work but did not work in the week (sickness / other)
clean_person <- function(file, cols, col_names) {
  p <- read.delim(raw(file), header = FALSE, sep = "\t")
  p <- p[cols]
  names(p) <- col_names
  p <- p[p$week_status %in% c(31, 71, 72), ]
  p <- make_hh_id(p) %>%
    mutate(person_id = paste0(hh_id, serial_no))
  keep <- c("person_id", "hh_id", "gender", "age", "marital", "edu", "wage",
            "status", "week_status")
  na.omit(p[intersect(keep, names(p))])   # 'status' exists only in the first-visit file
}

# ---- 1. First visit ----------------------------------------------------------
hhv1  <- clean_household("hhv1.txt")
perv1 <- clean_person(
  "perv1.txt",
  cols      = c("V3", "V4", "V13", "V14", "V15", "V16", "V17", "V19", "V20",
                "V21", "V22", "V134", "V32", "V131"),
  col_names = c("quater", "visit", "fsu", "sub_block", "sss", "sample_hhno", "serial_no",
                "gender", "age", "marital",
                "edu",          # general education level
                "wage",         # earnings from regular salaried work, last calendar month (Rs.)
                "status",       # usual principal activity status (dropped below)
                "week_status")  # current weekly status
)
visit1 <- merge(perv1, hhv1, by = "hh_id", all.x = TRUE) %>%
  select(-status)   # not available in the revisit file

# ---- 2. Revisits --------------------------------------------------------------
hhrv  <- clean_household("hhrv.txt")
perrv <- clean_person(
  "perrv.txt",
  cols      = c("V3", "V4", "V13", "V14", "V15", "V16", "V17", "V19", "V20",
                "V21", "V22", "V99", "V96"),
  col_names = c("quater", "visit", "fsu", "sub_block", "sss", "sample_hhno", "serial_no",
                "gender", "age", "marital", "edu", "wage", "week_status")
)
revisit <- merge(perrv, hhrv, by = "hh_id", all.x = TRUE)

# ---- 3. Append both visits ------------------------------------------------------
data_comb <- na.omit(bind_rows(visit1, revisit))

# ---- 4. Keep urban households --------------------------------------------------
# ⚠ TO VERIFY: the condition also keeps gender == 3 (transgender) from any sector,
# and the gender recode below then labels them "Female". This is the original
# logic, kept unchanged so that results match.
hello <- data_comb[data_comb$sector == 2 | data_comb$gender == 3, ]

# ---- 5. Recode categorical variables (PLFS codes -> labels) -----------------------
hello <- hello %>%
  mutate(
    gender = case_when(gender == 1 ~ "male", TRUE ~ "Female"),
    sector = "ubran",   # constant after the filter (label kept as in original)
    marital = case_when(marital == 1 ~ "Never",
                        marital == 2 ~ "currently_married",
                        marital == 3 ~ "Widowed",
                        TRUE ~ "Divorced"),            # 4 = divorced/separated
    edu = case_when(edu == 5  ~ "below_primary",
                    edu == 6  ~ "primary",
                    edu == 7  ~ "middle",
                    edu == 8  ~ "secondary",
                    edu == 10 ~ "high_sec",
                    edu == 11 ~ "diploma",
                    edu == 12 ~ "graduate",
                    edu == 13 ~ "Postgrad_abv",
                    TRUE ~ "without_formal_sch"),      # codes 1-4: not literate / no formal schooling
    # ⚠ TO VERIFY: in the PLFS code list, religion code 5 is Jainism and 6 is Buddhism.
    religion = case_when(religion == 1 ~ "Hindu",
                         religion == 2 ~ "Islam",
                         religion == 3 ~ "Christian",
                         religion == 5 ~ "Buddhism",
                         TRUE ~ "others"),
    social_grp = case_when(social_grp == 1 ~ "ST",
                           social_grp == 2 ~ "SC",
                           social_grp == 3 ~ "OBC",
                           TRUE ~ "others"),         # 9 = others (general)
    HH_type = case_when(HH_type == 1 ~ "self_employed",
                        HH_type == 2 ~ "salary_earning",
                        HH_type == 3 ~ "casual_labour",
                        TRUE ~ "others")
  )

# ---- 6. Factors and log variables ---------------------------------------------
# log(0) is undefined, so zero earnings / expenditure are set to 0 on the log scale.
analysis <- hello %>%
  mutate(
    edu         = as.factor(edu),
    gender      = as.factor(gender),     # reference level: "Female"
    marital     = as.factor(marital),
    week_status = as.factor(week_status),
    religion    = as.factor(religion),
    social_grp  = as.factor(social_grp),
    HH_type     = as.factor(HH_type),
    log_wage    = case_when(wage == 0 ~ 0, TRUE ~ log(wage)),
    log_mce     = case_when(HH_mce == 0 ~ 0, TRUE ~ log(HH_mce))
  ) %>%
  na.omit()

print(colSums(is.na(analysis)))   # should all be 0
summary(analysis)

saveRDS(analysis, here("02_data_clean", "analysis_data.rds"))
message("Saved 02_data_clean/analysis_data.rds with ", nrow(analysis), " workers.")
