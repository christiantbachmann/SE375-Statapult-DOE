# ============================================================
# SE375: Statistics for Engineers
# Design of Experiments Project
# Script: 01_data_preparation.R
# ============================================================

# 1. Load Required Libraries ----

library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)
library(broom)
library(knitr)

# 2. Experimental Information ----

# Statistical parameters
alpha <- 0.05
confidence_level <- 0.95

# Fixed experimental factors
tension_pin <- "#1"
projectile_type <- "Dimpled"

# Experimental design
number_of_factors <- 3
number_of_levels <- 2
number_of_replicates <- 4

# Calculate expected observations
expected_observations <- 2^3 * 4

# Display expected observations
print(expected_observations)

# 3. Import Experimental Data ----

# Import only the full-factorial worksheet.
# Skip the first row because it contains the title.

raw_data <- read_excel(
  path = "data/experimental_data.xlsx",
  sheet = "Full",
  skip = 1
)

# Display imported data
print(raw_data)

# Display column names
names(raw_data)

# Display data structure
str(raw_data)

# Display number of rows and columns
dim(raw_data)

# Open data viewer
View(raw_data)


# 4. Clean Experimental Data ----

# Rename columns to simplify statistical analysis.

df <- raw_data %>%
  rename(
    Hook = `Hook Position`,
    Stop = `Stop Angle`,
    Arm = `Arm Angle`,
    Distance = `Distance Traveled`
  )

# Verify that the previously identified data entry
# error in Trial 1 has been corrected in Excel.

stopifnot(
  sum(df$Trial == 1) == 1,
  df$Distance[df$Trial == 1] == 83
)

# Document the correction made to the Excel file.

correction_log <- data.frame(
  Trial = 1,
  Original_Value = 34,
  Corrected_Value = 83,
  Reason = "Confirmed transcription error corrected in Excel"
)

write.csv(
  correction_log,
  "results/data_correction_log.csv",
  row.names = FALSE
)

# Display the cleaned data.

print(df)
View(df)

cat("\nData cleaning complete.\n")


# 5. Define Experimental Factors ----

# Convert experimental settings into categorical factors.

df <- df %>%
  mutate(
    Hook = factor(Hook, levels = c("#1", "#5")),
    Stop = factor(Stop, levels = c("#3", "#5")),
    Arm = factor(Arm, levels = c(25, 45)),
    Replicate = factor(Replicate, levels = 1:4)
  )

# Create coded variables for the factorial design.
# Low level = -1
# High level = +1

df <- df %>%
  mutate(
    A = if_else(Hook == "#1", -1, 1),
    B = if_else(Stop == "#3", -1, 1),
    C = if_else(Arm == "25", -1, 1)
  )

# Calculate interaction columns.

df <- df %>%
  mutate(
    AB = A * B,
    AC = A * C,
    BC = B * C,
    ABC = A * B * C
  )

# Display the factorial contrast table.

print(
  df %>%
    select(Trial, A, B, C, AB, AC, BC, ABC, Distance),
  n = 8
)

# Display the complete dataset.

View(df)

# Verify dimensions.

dim(df)

# 6. Validate Experimental Data ----

# Verify total number of observations.

stopifnot(nrow(df) == expected_observations)

# Verify that no values are missing.

stopifnot(sum(is.na(df)) == 0)

# Verify that trial numbers are unique.

stopifnot(anyDuplicated(df$Trial) == 0)

# Verify that all distances are positive.

stopifnot(all(df$Distance > 0))

# Count observations per treatment combination.

treatment_counts <- df %>%
  count(Hook, Stop, Arm, name = "Observations")

print(treatment_counts)

# Verify eight treatment combinations.

stopifnot(nrow(treatment_counts) == 8)

# Verify four observations per treatment.

stopifnot(all(treatment_counts$Observations == 4))

# Verify one observation per treatment per replicate.

replicate_counts <- df %>%
  count(Hook, Stop, Arm, Replicate)

stopifnot(
  nrow(replicate_counts) == 32,
  all(replicate_counts$n == 1)
)

# Display validation summary.

cat("\n================================\n")
cat("DATA VALIDATION COMPLETE\n")
cat("================================\n")
cat("Total observations:", nrow(df), "\n")
cat("Treatment combinations:", nrow(treatment_counts), "\n")
cat("Replicates per treatment: 4\n")
cat("Missing values:", sum(is.na(df)), "\n")
cat("Duplicate trials:", anyDuplicated(df$Trial), "\n")
cat("================================\n")


# 7. Export Cleaned Data ----

# Save the cleaned and coded experimental data.

write.csv(
  df,
  "data/cleaned_data.csv",
  row.names = FALSE
)

# Save treatment counts.

write.csv(
  treatment_counts,
  "results/treatment_counts.csv",
  row.names = FALSE
)

# Confirm that the files were created.

stopifnot(
  file.exists("data/cleaned_data.csv"),
  file.exists("results/treatment_counts.csv"),
  file.exists("results/data_correction_log.csv")
)

cat("\nData preparation successfully completed.\n")