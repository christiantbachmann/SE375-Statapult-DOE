# ============================================================
# SE375: Statistics for Engineers
# Design of Experiments Project
# Script: 03_factorial_anova.R
# Purpose: Calculate factorial effects and conduct ANOVA
# ============================================================


# 1. Load Required Libraries ----

library(dplyr)
library(ggplot2)
library(broom)


# 2. Import Experimental Data ----

df <- read.csv("data/cleaned_data.csv")

# Restore categorical factors.

df <- df %>%
  mutate(
    Hook = factor(Hook, levels = c("#1", "#5")),
    Stop = factor(Stop, levels = c("#3", "#5")),
    Arm = factor(Arm, levels = c(25, 45)),
    Replicate = factor(Replicate, levels = 1:4)
  )

# Experimental parameters.

alpha <- 0.05
k <- 3
r <- 4
N <- nrow(df)

# Validate data.

stopifnot(N == 32)
stopifnot(sum(is.na(df)) == 0)

cat("\nExperimental data imported successfully.\n")

# 3. Calculate Factorial Contrasts and Effects ----

# Define all main effects and interactions.

effect_names <- c(
  "A", "B", "C",
  "AB", "AC", "BC", "ABC"
)

effect_descriptions <- c(
  "Hook Position",
  "Stop Angle",
  "Arm Angle",
  "Hook x Stop",
  "Hook x Arm",
  "Stop x Arm",
  "Hook x Stop x Arm"
)

# Calculate contrasts.

contrasts <- sapply(
  effect_names,
  function(effect) {
    sum(df[[effect]] * df$Distance)
  }
)

# Calculate factorial effects.

effects <- contrasts / (r * 2^(k - 1))

# Calculate sums of squares for each effect.

effect_SS <- contrasts^2 / (r * 2^k)

# Create factorial effects table.

effects_table <- data.frame(
  Effect = effect_names,
  Description = effect_descriptions,
  Contrast = as.numeric(contrasts),
  Estimated_Effect = as.numeric(effects),
  Sum_of_Squares = as.numeric(effect_SS)
)

# Display results.

print(effects_table)

# Export results.

write.csv(
  effects_table,
  "results/factorial_effects.csv",
  row.names = FALSE
)

# 4. Factorial Effects Plot ----

effects_plot <- ggplot(
  effects_table,
  aes(
    x = reorder(Effect, Estimated_Effect),
    y = Estimated_Effect,
    fill = Estimated_Effect > 0
  )
) +
  geom_col(width = 0.7) +
  geom_hline(
    yintercept = 0,
    color = "black"
  ) +
  geom_text(
    aes(
      label = round(Estimated_Effect, 2),
      hjust = ifelse(
        Estimated_Effect > 0,
        -0.15,
        1.15
      )
    ),
    size = 4
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "TRUE" = "steelblue",
      "FALSE" = "firebrick"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.15, 0.15))
  ) +
  labs(
    title = "Estimated Factorial Effects",
    subtitle = "2^3 Full Factorial Experiment",
    x = "Factor or Interaction",
    y = "Estimated Effect (inches)",
    caption = "Effects calculated using coded factorial contrasts."
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(effects_plot)

ggsave(
  "figures/factorial_effects.png",
  plot = effects_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# 5. Fit Full Factorial Model ----

# Fit model using coded factor levels.

model_full <- lm(
  Distance ~ A * B * C,
  data = df
)

# Display regression results.

summary(model_full)

# Extract regression coefficients.

coefficient_table <- broom::tidy(
  model_full,
  conf.int = TRUE,
  conf.level = 0.95
)

print(coefficient_table)

# Export regression coefficients.

write.csv(
  coefficient_table,
  "results/full_model_coefficients.csv",
  row.names = FALSE
)

# 6. Full Factorial ANOVA ----

# Generate ANOVA table.

anova_full <- anova(model_full)

print(anova_full)

# Convert ANOVA results into a data frame.

anova_table <- broom::tidy(anova_full)

# Determine statistical significance.

anova_table <- anova_table %>%
  mutate(
    Decision = case_when(
      is.na(p.value) ~ "Not Applicable",
      p.value < alpha ~ "Reject H0",
      TRUE ~ "Fail to Reject H0"
    )
  )

print(as.data.frame(anova_table))

# Export ANOVA results.

write.csv(
  anova_table,
  "results/full_factorial_anova.csv",
  row.names = FALSE
)

# 7. Manual ANOVA Calculations ----

# Calculate grand mean.

grand_mean <- mean(df$Distance)

# Total sum of squares.

SST <- sum(
  (df$Distance - grand_mean)^2
)

# Model sum of squares.

SS_Model <- sum(effects_table$Sum_of_Squares)

# Error sum of squares.

SSE <- SST - SS_Model

# Degrees of freedom.

df_total <- N - 1
df_model <- 2^k - 1
df_error <- N - 2^k

# Mean square error.

MSE <- SSE / df_error

# Residual standard deviation.

residual_SD <- sqrt(MSE)

# Calculate critical F-value.

F_critical <- qf(
  1 - alpha,
  df1 = 1,
  df2 = df_error
)

# Calculate F-statistics and p-values.

manual_anova <- effects_table %>%
  mutate(
    DF = 1,
    Mean_Square = Sum_of_Squares / DF,
    F_Statistic = Mean_Square / MSE,
    P_Value = pf(
      F_Statistic,
      df1 = DF,
      df2 = df_error,
      lower.tail = FALSE
    ),
    Significant = P_Value < alpha
  )

# Display results.

print(manual_anova)

cat("\nGrand Mean:", grand_mean, "\n")
cat("Total Sum of Squares:", SST, "\n")
cat("Model Sum of Squares:", SS_Model, "\n")
cat("Error Sum of Squares:", SSE, "\n")
cat("Mean Square Error:", MSE, "\n")
cat("Residual Standard Deviation:", residual_SD, "\n")
cat("Critical F-value:", F_critical, "\n")

# Export manual calculations.

write.csv(
  manual_anova,
  "results/manual_anova.csv",
  row.names = FALSE
)

# Verify manual calculations against R.

stopifnot(
  isTRUE(all.equal(
    SSE,
    sum(residuals(model_full)^2)
  ))
)

stopifnot(
  isTRUE(all.equal(
    MSE,
    sigma(model_full)^2
  ))
)

cat("\nManual ANOVA calculations verified.\n")

# 8. Percentage Contribution Analysis ----

contribution_table <- effects_table %>%
  select(Effect, Description, Sum_of_Squares)

# Include experimental error.

contribution_table <- bind_rows(
  contribution_table,
  data.frame(
    Effect = "Error",
    Description = "Residual Error",
    Sum_of_Squares = SSE
  )
)

# Calculate percentage of total variation.

contribution_table <- contribution_table %>%
  mutate(
    Percent_Contribution =
      100 * Sum_of_Squares / SST
  ) %>%
  arrange(desc(Percent_Contribution))

print(contribution_table)

# Verify percentages sum to 100%.

stopifnot(
  abs(
    sum(contribution_table$Percent_Contribution) - 100
  ) < 0.000001
)

# Export contribution table.

write.csv(
  contribution_table,
  "results/percentage_contribution.csv",
  row.names = FALSE
)

# Create percentage contribution plot.

contribution_plot <- ggplot(
  contribution_table,
  aes(
    x = reorder(Effect, Percent_Contribution),
    y = Percent_Contribution
  )
) +
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  geom_text(
    aes(
      label = paste0(
        round(Percent_Contribution, 1),
        "%"
      )
    ),
    hjust = -0.15
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Contribution to Total Experimental Variation",
    subtitle = "Percentage of Total Sum of Squares",
    x = "Factor or Interaction",
    y = "Percentage Contribution"
  ) +
  theme_minimal(base_size = 13)

print(contribution_plot)

ggsave(
  "figures/percentage_contribution.png",
  contribution_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# 9. Evaluate Full Model Fit ----

model_summary <- summary(model_full)

model_fit <- data.frame(
  Observations = N,
  R_Squared = model_summary$r.squared,
  Adjusted_R_Squared = model_summary$adj.r.squared,
  Residual_SD = sigma(model_full),
  MSE = MSE,
  SSE = SSE,
  SST = SST,
  Model_DF = df_model,
  Error_DF = df_error
)

print(model_fit)

write.csv(
  model_fit,
  "results/full_model_fit.csv",
  row.names = FALSE
)

# 10. Summarize Statistical Findings ----

significant_effects <- manual_anova %>%
  filter(Significant == TRUE) %>%
  arrange(P_Value)

non_significant_effects <- manual_anova %>%
  filter(Significant == FALSE)

cat("\n================================\n")
cat("SIGNIFICANT EFFECTS\n")
cat("================================\n")

print(significant_effects)

cat("\n================================\n")
cat("NON-SIGNIFICANT EFFECTS\n")
cat("================================\n")

print(non_significant_effects)

cat("\n================================\n")
cat("FACTORIAL ANALYSIS COMPLETE\n")
cat("================================\n")

cat("Observations analyzed:", N, "\n")
cat("Effects evaluated:", nrow(effects_table), "\n")
cat("Significant effects:", nrow(significant_effects), "\n")
cat("R-squared:", model_summary$r.squared, "\n")
cat("Adjusted R-squared:",
    model_summary$adj.r.squared, "\n")
cat("Residual SD:", residual_SD, "inches\n")

cat("================================\n")