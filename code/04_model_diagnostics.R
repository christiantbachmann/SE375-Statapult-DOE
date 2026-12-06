# ============================================================
# SE375: Statistics for Engineers
# Design of Experiments Project
# Script: 04_model_diagnostics.R
# Purpose: Evaluate LINE regression assumptions
# ============================================================


# 1. Load Required Libraries ----

library(dplyr)
library(ggplot2)
library(broom)


# 2. Import Data and Fit Model ----

df <- read.csv("data/cleaned_data.csv")

df <- df %>%
  mutate(
    Hook = factor(Hook, levels = c("#1", "#5")),
    Stop = factor(Stop, levels = c("#3", "#5")),
    Arm = factor(Arm, levels = c(25, 45)),
    Replicate = factor(Replicate, levels = 1:4),
    Treatment = interaction(Hook, Stop, Arm)
  )

alpha <- 0.05

# Reconstruct full factorial model.

model_full <- lm(
  Distance ~ A * B * C,
  data = df
)

# Calculate diagnostic variables.

df <- df %>%
  mutate(
    Fitted = fitted(model_full),
    Residual = residuals(model_full),
    Standardized_Residual = rstandard(model_full),
    Studentized_Residual = rstudent(model_full),
    Cooks_Distance = cooks.distance(model_full),
    Leverage = hatvalues(model_full)
  )

# Verify model consistency.

print(summary(model_full))

# Export diagnostic data.

write.csv(
  df,
  "results/residual_diagnostics.csv",
  row.names = FALSE
)

# 3. Linearity Assessment ----

linearity_plot <- ggplot(
  df,
  aes(x = Fitted, y = Residual)
) +
  geom_point(
    color = "steelblue",
    size = 3,
    alpha = 0.8
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Residuals vs. Fitted Values",
    subtitle = "Linearity and Constant Variance Assessment",
    x = "Fitted Distance (inches)",
    y = "Residual (inches)"
  ) +
  theme_minimal(base_size = 13)

print(linearity_plot)

ggsave(
  "figures/residuals_vs_fitted.png",
  plot = linearity_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# 4. Independence Assessment ----

# Examine residuals across replicate groups.

replicate_plot <- ggplot(
  df,
  aes(x = Replicate, y = Residual)
) +
  geom_boxplot(
    fill = "lightblue",
    alpha = 0.7,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.08,
    height = 0,
    alpha = 0.8
  ) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Residuals by Replicate",
    subtitle = "Assessment of Potential Replicate Effects",
    x = "Replicate",
    y = "Residual (inches)"
  ) +
  theme_minimal(base_size = 13)

print(replicate_plot)

ggsave(
  "figures/residuals_by_replicate.png",
  plot = replicate_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# Calculate residual statistics by replicate.

replicate_summary <- df %>%
  group_by(Replicate) %>%
  summarise(
    Observations = n(),
    Mean_Residual = mean(Residual),
    SD_Residual = sd(Residual),
    .groups = "drop"
  )

print(replicate_summary)

write.csv(
  replicate_summary,
  "results/replicate_summary.csv",
  row.names = FALSE
)

# 5. Normality Assessment ----

qq_plot <- ggplot(
  df,
  aes(sample = Standardized_Residual)
) +
  stat_qq(
    color = "steelblue",
    size = 3
  ) +
  stat_qq_line(
    color = "red",
    linewidth = 1
  ) +
  labs(
    title = "Normal Q-Q Plot",
    subtitle = "Normality of Regression Errors",
    x = "Theoretical Quantiles",
    y = "Standardized Residuals"
  ) +
  theme_minimal(base_size = 13)

print(qq_plot)

ggsave(
  "figures/normal_qq_plot.png",
  plot = qq_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# Histogram of model residuals.

residual_histogram <- ggplot(
  df,
  aes(x = Residual)
) +
  geom_histogram(
    bins = 10,
    fill = "steelblue",
    color = "black"
  ) +
  geom_vline(
    xintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Distribution of Model Residuals",
    x = "Residual (inches)",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 13)

print(residual_histogram)

ggsave(
  "figures/residual_histogram.png",
  plot = residual_histogram,
  width = 8,
  height = 5,
  dpi = 300
)
# Shapiro-Wilk normality test.

shapiro_result <- shapiro.test(df$Residual)

print(shapiro_result)

cat("\nNormality Decision:\n")

if (shapiro_result$p.value < alpha) {
  cat("Reject H0: Evidence of non-normality.\n")
} else {
  cat("Fail to reject H0: Insufficient evidence of non-normality.\n")
}

# 6. Equal Variance Assessment ----

scale_location_plot <- ggplot(
  df,
  aes(
    x = Fitted,
    y = sqrt(abs(Standardized_Residual))
  )
) +
  geom_point(
    color = "steelblue",
    size = 3
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    color = "red"
  ) +
  labs(
    title = "Scale-Location Plot",
    subtitle = "Assessment of Constant Error Variance",
    x = "Fitted Distance (inches)",
    y = "Square Root of Absolute Standardized Residual"
  ) +
  theme_minimal(base_size = 13)

print(scale_location_plot)

ggsave(
  "figures/scale_location_plot.png",
  plot = scale_location_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# Compare residual distributions across treatments.

treatment_residual_plot <- ggplot(
  df,
  aes(x = Treatment, y = Residual)
) +
  geom_boxplot(
    fill = "lightblue",
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.08,
    height = 0,
    alpha = 0.8
  ) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Residual Spread by Treatment",
    subtitle = "Comparison of Experimental Error",
    x = "Treatment Combination",
    y = "Residual (inches)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

print(treatment_residual_plot)

ggsave(
  "figures/residuals_by_treatment.png",
  plot = treatment_residual_plot,
  width = 10,
  height = 6,
  dpi = 300
)
# Brown-Forsythe equal variance test.

variance_data <- df %>%
  group_by(Treatment) %>%
  mutate(
    Absolute_Deviation =
      abs(Distance - median(Distance))
  ) %>%
  ungroup()

brown_forsythe_model <- aov(
  Absolute_Deviation ~ Treatment,
  data = variance_data
)

brown_forsythe_result <- summary(
  brown_forsythe_model
)

print(brown_forsythe_result)

bf_statistic <- brown_forsythe_result[[1]][1, "F value"]

bf_pvalue <- brown_forsythe_result[[1]][1, "Pr(>F)"]

cat("\nEqual Variance Decision:\n")

if (bf_pvalue < alpha) {
  cat("Reject H0: Evidence of unequal variance.\n")
} else {
  cat("Fail to reject H0: Insufficient evidence of unequal variance.\n")
}

# 7. Outlier and Influence Assessment ----

# Common screening thresholds.

residual_threshold <- 3

cooks_threshold <- 4 / nrow(df)

# Identify potentially unusual observations.

influence_table <- df %>%
  select(
    Trial,
    Hook,
    Stop,
    Arm,
    Distance,
    Fitted,
    Residual,
    Studentized_Residual,
    Cooks_Distance,
    Leverage
  ) %>%
  mutate(
    Potential_Outlier =
      abs(Studentized_Residual) > residual_threshold,
    Potential_Influence =
      Cooks_Distance > cooks_threshold
  ) %>%
  arrange(desc(Cooks_Distance))

print(as.data.frame(influence_table))

# Display flagged observations.

flagged_observations <- influence_table %>%
  filter(
    Potential_Outlier | Potential_Influence
  )

print(as.data.frame(flagged_observations))

write.csv(
  influence_table,
  "results/influence_diagnostics.csv",
  row.names = FALSE
)

write.csv(
  flagged_observations,
  "results/flagged_observations.csv",
  row.names = FALSE
)

cooks_plot <- ggplot(
  df,
  aes(x = Trial, y = Cooks_Distance)
) +
  geom_col(fill = "steelblue") +
  geom_hline(
    yintercept = cooks_threshold,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Cook's Distance by Observation",
    subtitle = "Screening for Influential Observations",
    x = "Trial Identifier",
    y = "Cook's Distance",
    caption = "Dashed line represents the 4/n screening threshold."
  ) +
  theme_minimal(base_size = 13)

print(cooks_plot)

ggsave(
  "figures/cooks_distance.png",
  plot = cooks_plot,
  width = 9,
  height = 5,
  dpi = 300
)
# 8. Combined Diagnostic Plots ----

png(
  filename = "figures/combined_diagnostics.png",
  width = 3000,
  height = 2400,
  res = 300
)

par(mfrow = c(2, 2))

plot(
  model_full,
  which = c(1, 2, 3, 4)
)

dev.off()

# 9. Diagnostic Summary ----

diagnostic_tests <- data.frame(
  Assumption = c(
    "Normality",
    "Equal Variance"
  ),
  Test = c(
    "Shapiro-Wilk",
    "Brown-Forsythe"
  ),
  Statistic = c(
    as.numeric(shapiro_result$statistic),
    bf_statistic
  ),
  P_Value = c(
    shapiro_result$p.value,
    bf_pvalue
  )
)

diagnostic_tests <- diagnostic_tests %>%
  mutate(
    Decision = if_else(
      P_Value < alpha,
      "Reject H0",
      "Fail to Reject H0"
    )
  )

print(diagnostic_tests)

write.csv(
  diagnostic_tests,
  "results/diagnostic_tests.csv",
  row.names = FALSE
)

# Verify diagnostic figures.

expected_figures <- c(
  "figures/residuals_vs_fitted.png",
  "figures/residuals_by_replicate.png",
  "figures/normal_qq_plot.png",
  "figures/residual_histogram.png",
  "figures/scale_location_plot.png",
  "figures/residuals_by_treatment.png",
  "figures/cooks_distance.png",
  "figures/combined_diagnostics.png"
)

stopifnot(all(file.exists(expected_figures)))

cat("\n================================\n")
cat("MODEL DIAGNOSTICS COMPLETE\n")
cat("================================\n")

cat("Observations analyzed:", nrow(df), "\n")

cat("Shapiro-Wilk p-value:",
    shapiro_result$p.value, "\n")

cat("Brown-Forsythe p-value:",
    bf_pvalue, "\n")

cat("Potential outliers:",
    sum(influence_table$Potential_Outlier), "\n")

cat("Potential influential observations:",
    sum(influence_table$Potential_Influence), "\n")

cat("Figures generated:",
    length(expected_figures), "\n")

cat("================================\n")