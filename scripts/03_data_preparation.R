
# ============================================================
# STEP 3: DATA PREPARATION
# Project: Simulacrum Synthetic Data Project
#
# Purpose:
#   1. Load the original patient dataset.
#   2. Select suitable variables for an initial experiment.
#   3. Exclude direct and linkage identifiers.
#   4. Convert coded variables into categorical factors.
#   5. Preserve missing values.
#   6. Validate and save the prepared dataset.
#
# IMPORTANT:
#   The original dataset is never overwritten.
# ============================================================


# ------------------------------------------------------------
# 1. Load required packages
# ------------------------------------------------------------

library(dplyr)
library(readr)
library(tidyr)


# ------------------------------------------------------------
# 2. Load the original imported patient dataset
# ------------------------------------------------------------

patient <- readRDS("data/processed/patient_imported.rds")

cat("Original dataset dimensions:\n")
print(dim(patient))


# ------------------------------------------------------------
# 3. Define variables for the initial synthesis experiment
# ------------------------------------------------------------

# These are the variables we have selected for the first
# patient-level synthetic data experiment.

selected_variables <- c(
  "GENDER",
  "ETHNICITY",
  "VITALSTATUS"
)

# Check that all selected variables exist.

missing_variables <- setdiff(
  selected_variables,
  names(patient)
)

if (length(missing_variables) > 0) {
  stop(
    "The following selected variables are missing: ",
    paste(missing_variables, collapse = ", ")
  )
}


# ------------------------------------------------------------
# 4. Select the required variables
# ------------------------------------------------------------

patient_prepared <- patient %>%
  select(all_of(selected_variables))

cat("\nPrepared dataset dimensions before recoding:\n")
print(dim(patient_prepared))


# ------------------------------------------------------------
# 5. Convert coded variables into categorical factors
# ------------------------------------------------------------

# GENDER is numerically stored but represents categories.
# ETHNICITY and VITALSTATUS are also categorical codes.
#
# We convert these variables to factors so that subsequent
# synthesis methods treat them as categories rather than
# continuous numerical measurements.

patient_prepared <- patient_prepared %>%
  mutate(
    GENDER = factor(GENDER),
    ETHNICITY = factor(ETHNICITY),
    VITALSTATUS = factor(VITALSTATUS)
  )


# ------------------------------------------------------------
# 6. Check variable classes
# ------------------------------------------------------------

cat("\nPrepared variable classes:\n")

variable_classes <- data.frame(
  variable_name = names(patient_prepared),
  data_type = sapply(
    patient_prepared,
    function(x) class(x)[1]
  )
)

print(variable_classes)

write_csv(
  variable_classes,
  "outputs/tables/prepared_variable_classes.csv"
)


# ------------------------------------------------------------
# 7. Check category frequencies after preparation
# ------------------------------------------------------------

# This confirms that converting variables into factors
# has not changed the observed category counts.

gender_prepared_summary <- patient_prepared %>%
  count(GENDER, name = "record_count")

ethnicity_prepared_summary <- patient_prepared %>%
  count(ETHNICITY, name = "record_count")

vital_status_prepared_summary <- patient_prepared %>%
  count(VITALSTATUS, name = "record_count")

cat("\nGender categories after preparation:\n")
print(gender_prepared_summary, n = Inf)

cat("\nEthnicity categories after preparation:\n")
print(ethnicity_prepared_summary, n = Inf)

cat("\nVital status categories after preparation:\n")
print(vital_status_prepared_summary, n = Inf)


# ------------------------------------------------------------
# 8. Check missing values
# ------------------------------------------------------------

# Missing values are deliberately preserved.
# We are not imputing or replacing them at this stage.

missingness_prepared <- patient_prepared %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable_name",
    values_to = "missing_count"
  ) %>%
  mutate(
    missing_percentage = round(
      missing_count / nrow(patient_prepared) * 100,
      2
    )
  )

cat("\nMissingness after preparation:\n")
print(missingness_prepared)

write_csv(
  missingness_prepared,
  "outputs/tables/prepared_missingness.csv"
)


# ------------------------------------------------------------
# 9. Check that identifiers have been excluded
# ------------------------------------------------------------

excluded_identifiers <- c(
  "PATIENTID",
  "LINKNUMBER"
)

remaining_identifiers <- intersect(
  excluded_identifiers,
  names(patient_prepared)
)

if (length(remaining_identifiers) == 0) {
  cat("\nIdentifier check passed: no selected identifiers remain.\n")
} else {
  stop(
    "Identifier columns unexpectedly remain: ",
    paste(remaining_identifiers, collapse = ", ")
  )
}


# ------------------------------------------------------------
# 10. Check prepared dataset dimensions and structure
# ------------------------------------------------------------

cat("\nFinal prepared dataset dimensions:\n")
print(dim(patient_prepared))

cat("\nFinal prepared dataset structure:\n")
str(patient_prepared)

cat("\nFirst six prepared records:\n")
print(head(patient_prepared))


# ------------------------------------------------------------
# 11. Save the prepared dataset
# ------------------------------------------------------------

# Save as RDS to preserve factor classes and missing values.

saveRDS(
  patient_prepared,
  "data/processed/patient_prepared.rds"
)

# Also save a CSV copy for inspection and sharing.
# Note: CSV does not preserve R factor classes.

write_csv(
  patient_prepared,
  "data/processed/patient_prepared.csv"
)


# ------------------------------------------------------------
# 12. Save preparation metadata
# ------------------------------------------------------------

preparation_summary <- data.frame(
  metric = c(
    "Original records",
    "Prepared records",
    "Original variables",
    "Prepared variables",
    "Excluded identifier variables",
    "Missing values imputed"
  ),
  value = c(
    nrow(patient),
    nrow(patient_prepared),
    ncol(patient),
    ncol(patient_prepared),
    length(excluded_identifiers),
    0
  )
)

print(preparation_summary)

write_csv(
  preparation_summary,
  "outputs/tables/preparation_summary.csv"
)


# ------------------------------------------------------------
# 13. Save session information
# ------------------------------------------------------------

dir.create(
  "outputs/logs",
  recursive = TRUE,
  showWarnings = FALSE
)

writeLines(
  capture.output(sessionInfo()),
  "outputs/logs/step3_session_info.txt"
)


# ------------------------------------------------------------
# 14. Completion message
# ------------------------------------------------------------

cat("\n========================================\n")
cat("STEP 3 DATA PREPARATION COMPLETED\n")
cat("========================================\n")
cat("Prepared dataset saved successfully.\n")
cat("Original patient dataset remains unchanged.\n")

