# ==========================================
# NHS Synthetic Data Project
# Simulacrum Dataset Exploration
# ==========================================

# Step 1: Check working directory
getwd()

# Step 2: List dataset files
files <- list.files(
  "data/original",
  full.names = TRUE
)

# Step 3: Display filenames
basename(files)

# Step 4: Count available files
length(files)


install.packages(c("tidyverse", "janitor", "skimr"))
# Load required libraries

library(tidyverse)
library(janitor)
library(skimr)
# Import patient dataset

patient <- read_csv(
  "data/original/sim_av_patient.csv",
  show_col_types = FALSE
)
# View dataset dimensions

dim(patient)
# View column names

colnames(patient)
# Inspect dataset structure

glimpse(patient)
# View first six records

head(patient)
nrow(patient)
ncol(patient)
summary(patient)
skim(patient)
## Part 6: Data quality assessment — Patient table.

# Total number of records
nrow(patient)

# Number of unique patient IDs
n_distinct(patient$PATIENTID)

# Number of duplicate patient IDs
sum(duplicated(patient$PATIENTID))

#checking missing identifier

sum(is.na(patient$PATIENTID))

#Identify duplicate patient IDs
patient %>%
  count(PATIENTID) %>%
  filter(n > 1) %>%
  arrange(desc(n))
#missing value analysis
sum(is.na(patient$PATIENTID))
nrow(patient)
n_distinct(patient$PATIENTID)
#missing %
missing_percentage <- patient %>%
  summarise(
    across(
      everything(),
      ~mean(is.na(.)) * 100
    )
  )

missing_percentage
#missing summary
missing_summary <- patient %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  )

missing_summary

#variable with most missing data
missing_summary_long <- patient %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_count"
  ) %>%
  mutate(
    missing_percentage =
      missing_count / nrow(patient) * 100
  ) %>%
  arrange(desc(missing_percentage))

missing_summary_long

#understanding variable distribution
glimpse(patient)
# Count variable types
sapply(patient, class)

#Check the values in categorical columns
# Gender
patient %>%
  count(GENDER, sort = TRUE)

# Ethnicity
patient %>%
  count(ETHNICITY, sort = TRUE)

# Vital status
patient %>%
  count(VITALSTATUS, sort = TRUE)

# Death location
patient %>%
  count(DEATHLOCATIONCODE, sort = TRUE)
#chesk data range
range(patient$VITALSTATUSDATE, na.rm = TRUE)
