
# STEP 4: SYNTHETIC DATA GENERATION
# Initial package and data checks

# Check whether synthpop is installed
if (!requireNamespace("synthpop", quietly = TRUE)) {
  install.packages("synthpop")
}

library(synthpop)
library(dplyr)

# Load the prepared dataset
patient_prepared <- readRDS(
  "data/processed/patient_prepared.rds"
)

# Confirm dataset dimensions
cat("Prepared dataset:\n")
print(dim(patient_prepared))

# Confirm variable classes
str(patient_prepared)

# Check missingness
colSums(is.na(patient_prepared))

# Check package version
packageVersion("synthpop")
