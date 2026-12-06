# ============================================================
# SE375: Statistics for Engineers
# Design of Experiments Project
# Script: 02_exploratory_analysis.R
# Purpose: Explore experimental data and visualize relationships
# ============================================================


# 1. Load Required Libraries ----

library(dplyr)
library(ggplot2)
library(tidyr)


# 2. Import Cleaned Data ----

df <- read.csv("data/cleaned_data.csv")

# Restore categorical factor levels after CSV import.

df <- df %>%
  mutate(
    Hook = factor(Hook, levels = c("#1", "#5")),
    Stop = factor(Stop, levels = c("#3", "#5")),
    Arm = factor(Arm, levels = c(25, 45)),
    Replicate = factor(Replicate, levels = 1:4)
  )

# Verify imported data.

stopifnot(nrow(df) == 32)
stopifnot(sum(is.na(df)) == 0)

str(df)

cat("\nCleaned data successfully imported.\n")

# 3. Overall Descriptive Statistics ----

overall_summary <- df %>%
  summarise(
    Observations = n(),
    Mean = mean(Distance),
    Median = median(Distance),
    Standard_Deviation = sd(Distance),
    Variance = var(Distance),
    Minimum = min(Distance),
    Maximum = max(Distance),
    Range = max(Distance) - min(Distance),
    Q1 = quantile(Distance, 0.25),
    Q3 = quantile(Distance, 0.75),
    IQR = IQR(Distance)
  )

# Display summary statistics.

print(as.data.frame(overall_summary))

# Export summary statistics.

write.csv(
  overall_summary,
  "results/overall_summary.csv",
  row.names = FALSE
)

# 4. Treatment Combination Statistics ----

treatment_summary <- df %>%
  group_by(Hook, Stop, Arm) %>%
  summarise(
    Observations = n(),
    Mean = mean(Distance),
    Median = median(Distance),
    SD = sd(Distance),
    Variance = var(Distance),
    Minimum = min(Distance),
    Maximum = max(Distance),
    Range = max(Distance) - min(Distance),
    .groups = "drop"
  )

# Display all eight treatment combinations.

print(as.data.frame(treatment_summary))

# Export treatment statistics.

write.csv(
  treatment_summary,
  "results/treatment_summary.csv",
  row.names = FALSE
)

# 5. Distribution of Launch Distances ----

distance_histogram <- ggplot(
  df,
  aes(x = Distance)
) +
  geom_histogram(
    binwidth = 10,
    fill = "steelblue",
    color = "black"
  ) +
  geom_vline(
    xintercept = mean(df$Distance),
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Distribution of Projectile Distances",
    subtitle = "Full Factorial Experiment (n = 32)",
    x = "Distance Traveled (inches)",
    y = "Frequency",
    caption = "Red dashed line represents the overall mean."
  ) +
  theme_minimal(base_size = 13)

# Display plot.

print(distance_histogram)

# Save figure for README.

ggsave(
  "figures/distance_histogram.png",
  plot = distance_histogram,
  width = 9,
  height = 5,
  dpi = 300
)

# 6. Individual Factor Boxplots ----

# Convert factor columns into long format for plotting.

factor_data <- df %>%
  mutate(
    Hook = as.character(Hook),
    Stop = as.character(Stop),
    Arm = as.character(Arm)
  ) %>%
  pivot_longer(
    cols = c(Hook, Stop, Arm),
    names_to = "Factor",
    values_to = "Level"
  ) %>%
  mutate(
    Factor = factor(
      Factor,
      levels = c("Hook", "Stop", "Arm"),
      labels = c(
        "A: Hook Position",
        "B: Stop Angle",
        "C: Arm Angle"
      )
    )
  )

# Generate boxplots.

factor_boxplots <- ggplot(
  factor_data,
  aes(x = Level, y = Distance, fill = Level)
) +
  geom_boxplot(
    alpha = 0.75,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.08,
    height = 0,
    alpha = 0.65
  ) +
  facet_wrap(
    ~ Factor,
    scales = "free_x"
  ) +
  labs(
    title = "Projectile Distance by Experimental Factor",
    subtitle = "Comparison of Low and High Factor Levels",
    x = "Factor Level",
    y = "Distance Traveled (inches)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold")
  )

# Display plot.

print(factor_boxplots)

# Save figure.

ggsave(
  "figures/factor_boxplots.png",
  plot = factor_boxplots,
  width = 11,
  height = 5,
  dpi = 300
)

# 7. Main Effects Analysis ----

# Calculate the mean response at each factor level.

main_effects_summary <- factor_data %>%
  group_by(Factor, Level) %>%
  summarise(
    Mean_Distance = mean(Distance),
    SD = sd(Distance),
    Observations = n(),
    .groups = "drop"
  )

print(as.data.frame(main_effects_summary))

# Save main effects summary.

write.csv(
  main_effects_summary,
  "results/main_effects_summary.csv",
  row.names = FALSE
)

# Generate main effects plots.

main_effects_plot <- ggplot(
  main_effects_summary,
  aes(
    x = Level,
    y = Mean_Distance,
    group = 1
  )
) +
  geom_line(
    color = "steelblue",
    linewidth = 1.2
  ) +
  geom_point(
    color = "steelblue",
    size = 4
  ) +
  geom_text(
    aes(label = round(Mean_Distance, 2)),
    vjust = -1
  ) +
  geom_hline(
    yintercept = mean(df$Distance),
    linetype = "dashed",
    color = "gray40"
  ) +
  facet_wrap(
    ~ Factor,
    scales = "free_x"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.1, 0.15))
  ) +
  labs(
    title = "Main Effects Plot",
    subtitle = "Mean Projectile Distance at Each Factor Level",
    x = "Factor Level",
    y = "Mean Distance (inches)",
    caption = "Dashed line represents the grand mean."
  ) +
  theme_minimal(base_size = 13) +
  theme(
    strip.text = element_text(face = "bold")
  )

# Display plot.

print(main_effects_plot)

# Save figure.

ggsave(
  "figures/main_effects_plot.png",
  plot = main_effects_plot,
  width = 11,
  height = 5,
  dpi = 300
)

# 8. Two-Factor Interaction Plots ----

# Create a reusable function for interaction plots.

create_interaction_plot <- function(
    data,
    factor1,
    factor2,
    plot_title,
    x_label,
    legend_label
) {
  
  plot_data <- data %>%
    group_by(
      across(all_of(c(factor1, factor2)))
    ) %>%
    summarise(
      Mean_Distance = mean(Distance),
      .groups = "drop"
    )
  
  ggplot(
    plot_data,
    aes(
      x = .data[[factor1]],
      y = Mean_Distance,
      color = .data[[factor2]],
      group = .data[[factor2]]
    )
  ) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 4) +
    labs(
      title = plot_title,
      x = x_label,
      y = "Mean Distance (inches)",
      color = legend_label
    ) +
    theme_minimal(base_size = 13)
}


# AB: Hook Position and Stop Angle

interaction_AB <- create_interaction_plot(
  df,
  "Hook",
  "Stop",
  "AB Interaction: Hook Position and Stop Angle",
  "Hook Position",
  "Stop Angle"
)


# AC: Hook Position and Arm Angle

interaction_AC <- create_interaction_plot(
  df,
  "Hook",
  "Arm",
  "AC Interaction: Hook Position and Arm Angle",
  "Hook Position",
  "Arm Angle"
)


# BC: Stop Angle and Arm Angle

interaction_BC <- create_interaction_plot(
  df,
  "Stop",
  "Arm",
  "BC Interaction: Stop Angle and Arm Angle",
  "Stop Angle",
  "Arm Angle"
)


# Display all interaction plots.

print(interaction_AB)
print(interaction_AC)
print(interaction_BC)


# Save interaction plots.

ggsave(
  "figures/interaction_AB.png",
  interaction_AB,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "figures/interaction_AC.png",
  interaction_AC,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "figures/interaction_BC.png",
  interaction_BC,
  width = 8,
  height = 5,
  dpi = 300
)

# 9. Verify Exploratory Analysis Outputs ----

expected_figures <- c(
  "figures/distance_histogram.png",
  "figures/factor_boxplots.png",
  "figures/main_effects_plot.png",
  "figures/interaction_AB.png",
  "figures/interaction_AC.png",
  "figures/interaction_BC.png"
)

expected_results <- c(
  "results/overall_summary.csv",
  "results/treatment_summary.csv",
  "results/main_effects_summary.csv"
)

# Verify that all files exist.

stopifnot(all(file.exists(expected_figures)))
stopifnot(all(file.exists(expected_results)))

cat("\n================================\n")
cat("EXPLORATORY ANALYSIS COMPLETE\n")
cat("================================\n")
cat("Observations analyzed:", nrow(df), "\n")
cat("Figures generated:", length(expected_figures), "\n")
cat("Results tables:", length(expected_results), "\n")
cat("================================\n")