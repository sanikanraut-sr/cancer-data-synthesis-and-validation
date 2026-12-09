
# ============================================================
# STEP 5: SYNTHETIC DATA VALIDATION
# Project: Simulacrum Synthetic Data Project
#
# Objectives:
#   1. Compare original and synthetic distributions.
#   2. Compare missingness.
#   3. Examine pairwise relationships.
#   4. Identify categories not represented in the sample.
#   5. Save validation tables and charts.
#
# IMPORTANT:
#   Similar distributions do not prove privacy or anonymity.
# ============================================================


# ------------------------------------------------------------
# 1. Load packages
# ------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)


# ------------------------------------------------------------
# 2. Load original and synthetic datasets
# ------------------------------------------------------------

original_data <- readRDS(
  "data/processed/patient_prepared.rds"
)

synthetic_data <- readRDS(
  "data/synthetic/patient_synthetic_pilot.rds"
)

cat("Original dimensions:\n")
print(dim(original_data))

cat("\nSynthetic dimensions:\n")
print(dim(synthetic_data))


# ------------------------------------------------------------
# 3. Check that datasets have matching variables
# ------------------------------------------------------------

stopifnot(
  identical(names(original_data), names(synthetic_data))
)

validation_variables <- names(original_data)

cat("\nVariables being validated:\n")
print(validation_variables)


# ------------------------------------------------------------
# 4. Create output folders
# ------------------------------------------------------------

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 5. Function to compare individual variables
# ------------------------------------------------------------

compare_variable <- function(
    original,
    synthetic,
    variable
) {

  # Convert values to character for comparison.
  # Represent missing values explicitly so they can
  # be compared as a separate category.

  original_values <- original %>%
    transmute(
      dataset = "Original",
      category = as.character(.data[[variable]])
    )

  synthetic_values <- synthetic %>%
    transmute(
      dataset = "Synthetic",
      category = as.character(.data[[variable]])
    )

  combined <- bind_rows(
    original_values,
    synthetic_values
  ) %>%
    mutate(
      category = replace_na(category, "[MISSING]")
    )

  # Calculate category frequencies.

  category_counts <- combined %>%
    count(dataset, category, name = "count")

  # Include categories even if they are absent
  # from one of the two datasets.

  all_categories <- sort(unique(combined$category))

  comparison <- tidyr::crossing(
    dataset = c("Original", "Synthetic"),
    category = all_categories
  ) %>%
    left_join(
      category_counts,
      by = c("dataset", "category")
    ) %>%
    mutate(
      count = replace_na(count, 0L)
    ) %>%
    group_by(dataset) %>%
    mutate(
      percentage = count / sum(count) * 100
    ) %>%
    ungroup() %>%
    select(dataset, category, count, percentage) %>%
    pivot_wider(
      names_from = dataset,
      values_from = c(count, percentage),
      names_sep = "_"
    ) %>%
    mutate(
      difference_percentage_points =
        percentage_Synthetic - percentage_Original
    ) %>%
    arrange(desc(count_Original))

  return(comparison)
}


# ------------------------------------------------------------
# 6. Compare each variable individually
# ------------------------------------------------------------

variable_comparisons <- list()
variable_metrics <- list()

for (variable in validation_variables) {

  cat("\n========================================\n")
  cat("Comparing variable:", variable, "\n")
  cat("========================================\n")

  comparison <- compare_variable(
    original_data,
    synthetic_data,
    variable
  )

  variable_comparisons[[variable]] <- comparison

  print(comparison, n = Inf)

  # Save individual comparison table.

  write_csv(
    comparison,
    paste0(
      "outputs/tables/comparison_",
      variable,
      ".csv"
    )
  )

  # Calculate summary metrics.
  #
  # Total variation distance (TVD):
  # Half the sum of absolute differences between
  # the two category proportions.
  #
  # A value of zero means identical marginal
  # distributions. Higher values indicate greater
  # differences.

  variable_metrics[[variable]] <- data.frame(
    variable = variable,
    max_absolute_difference_pp = max(
      abs(comparison$difference_percentage_points)
    ),
    total_variation_distance = sum(
      abs(comparison$difference_percentage_points)
    ) / 200
  )

  # Plot original and synthetic percentages.

  plot_data <- comparison %>%
    select(
      category,
      percentage_Original,
      percentage_Synthetic
    ) %>%
    pivot_longer(
      cols = c(
        percentage_Original,
        percentage_Synthetic
      ),
      names_to = "dataset",
      values_to = "percentage"
    ) %>%
    mutate(
      dataset = recode(
        dataset,
        percentage_Original = "Original",
        percentage_Synthetic = "Synthetic"
      )
    )

  variable_plot <- ggplot(
    plot_data,
    aes(x = category, y = percentage, fill = dataset)
  ) +
    geom_col(
      position = "dodge"
    ) +
    labs(
      title = paste(
        "Original vs Synthetic:",
        variable
      ),
      x = variable,
      y = "Percentage of records",
      fill = "Dataset"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      )
    )

  ggsave(
    paste0(
      "outputs/figures/comparison_",
      variable,
      ".png"
    ),
    plot = variable_plot,
    width = 10,
    height = 6
  )
}


# ------------------------------------------------------------
# 7. Combine marginal comparison metrics
# ------------------------------------------------------------

marginal_metrics <- bind_rows(variable_metrics)

cat("\nMARGINAL DISTRIBUTION METRICS:\n")
print(marginal_metrics)

write_csv(
  marginal_metrics,
  "outputs/tables/marginal_validation_metrics.csv"
)


# ------------------------------------------------------------
# 8. Identify rare or missing categories
# ------------------------------------------------------------

rare_category_results <- list()

for (variable in validation_variables) {

  comparison <- variable_comparisons[[variable]]

  rare_categories <- comparison %>%
    filter(
      count_Original < 100 |
        count_Synthetic == 0
    ) %>%
    mutate(
      variable = variable
    ) %>%
    select(
      variable,
      category,
      count_Original,
      count_Synthetic,
      percentage_Original,
      percentage_Synthetic
    )

  rare_category_results[[variable]] <- rare_categories
}

rare_category_summary <- bind_rows(
  rare_category_results
)

cat("\nRARE OR UNREPRESENTED CATEGORIES:\n")
print(rare_category_summary, n = Inf)

write_csv(
  rare_category_summary,
  "outputs/tables/rare_category_summary.csv"
)


# ------------------------------------------------------------
# 9. Function to compare relationships between variables
# ------------------------------------------------------------

compare_pair <- function(
    original,
    synthetic,
    variable_1,
    variable_2
) {

  original_pairs <- original %>%
    transmute(
      dataset = "Original",
      category_1 = as.character(.data[[variable_1]]),
      category_2 = as.character(.data[[variable_2]])
    )

  synthetic_pairs <- synthetic %>%
    transmute(
      dataset = "Synthetic",
      category_1 = as.character(.data[[variable_1]]),
      category_2 = as.character(.data[[variable_2]])
    )

  combined_pairs <- bind_rows(
    original_pairs,
    synthetic_pairs
  ) %>%
    mutate(
      category_1 = replace_na(
        category_1,
        "[MISSING]"
      ),
      category_2 = replace_na(
        category_2,
        "[MISSING]"
      )
    )

  pair_counts <- combined_pairs %>%
    count(
      dataset,
      category_1,
      category_2,
      name = "count"
    )

  # Include all observed combinations in both datasets.

  all_combinations <- tidyr::crossing(
    dataset = c("Original", "Synthetic"),
    category_1 = sort(unique(combined_pairs$category_1)),
    category_2 = sort(unique(combined_pairs$category_2))
  )

  comparison <- all_combinations %>%
    left_join(
      pair_counts,
      by = c(
        "dataset",
        "category_1",
        "category_2"
      )
    ) %>%
    mutate(
      count = replace_na(count, 0L)
    ) %>%
    group_by(dataset) %>%
    mutate(
      proportion = count / sum(count)
    ) %>%
    ungroup() %>%
    select(
      dataset,
      category_1,
      category_2,
      count,
      proportion
    ) %>%
    pivot_wider(
      names_from = dataset,
      values_from = c(count, proportion),
      names_sep = "_"
    ) %>%
    mutate(
      difference = proportion_Synthetic -
        proportion_Original
    )

  return(comparison)
}


# ------------------------------------------------------------
# 10. Compare all three pairs of variables
# ------------------------------------------------------------

variable_pairs <- list(
  c("GENDER", "ETHNICITY"),
  c("GENDER", "VITALSTATUS"),
  c("ETHNICITY", "VITALSTATUS")
)

pair_metrics <- list()

for (pair in variable_pairs) {

  variable_1 <- pair[1]
  variable_2 <- pair[2]

  pair_name <- paste(
    variable_1,
    variable_2,
    sep = "_"
  )

  cat("\n========================================\n")
  cat("Pairwise comparison:", pair_name, "\n")
  cat("========================================\n")

  pair_comparison <- compare_pair(
    original_data,
    synthetic_data,
    variable_1,
    variable_2
  )

  print(head(pair_comparison, 20))

  write_csv(
    pair_comparison,
    paste0(
      "outputs/tables/pairwise_",
      pair_name,
      ".csv"
    )
  )

  pair_metrics[[pair_name]] <- data.frame(
    variable_pair = pair_name,
    total_variation_distance = sum(
      abs(pair_comparison$difference)
    ) / 2
  )
}

pairwise_metrics <- bind_rows(pair_metrics)

cat("\nPAIRWISE DISTRIBUTION METRICS:\n")
print(pairwise_metrics)

write_csv(
  pairwise_metrics,
  "outputs/tables/pairwise_validation_metrics.csv"
)


# ------------------------------------------------------------
# 11. Compare overall missingness
# ------------------------------------------------------------

missingness_comparison <- data.frame(
  variable = validation_variables,
  original_missing = sapply(
    original_data,
    function(x) sum(is.na(x))
  ),
  synthetic_missing = sapply(
    synthetic_data,
    function(x) sum(is.na(x))
  ),
  original_missing_percentage = sapply(
    original_data,
    function(x) mean(is.na(x)) * 100
  ),
  synthetic_missing_percentage = sapply(
    synthetic_data,
    function(x) mean(is.na(x)) * 100
  )
) %>%
  mutate(
    difference_percentage_points =
      synthetic_missing_percentage -
      original_missing_percentage
  )

cat("\nMISSINGNESS COMPARISON:\n")
print(missingness_comparison)

write_csv(
  missingness_comparison,
  "outputs/tables/missingness_comparison.csv"
)


# ------------------------------------------------------------
# 12. Save validation session information
# ------------------------------------------------------------

writeLines(
  capture.output(sessionInfo()),
  "outputs/logs/step5_session_info.txt"
)


# ------------------------------------------------------------
# 13. Completion message
# ------------------------------------------------------------

cat("\n========================================\n")
cat("STEP 5 VALIDATION COMPLETED\n")
cat("========================================\n")

cat(
  "Variables compared:",
  length(validation_variables),
  "\n"
)

cat(
  "Pairwise comparisons:",
  length(variable_pairs),
  "\n"
)

cat("Validation tables and figures saved.\n")
