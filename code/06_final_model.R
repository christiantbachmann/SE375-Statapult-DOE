
# ============================================================
# SE375: Statistics for Engineers
# Design of Experiments Project
# Script: 06_final_model.R
#
# Purpose:
#   Construct and validate the selected final regression model,
#   evaluate statistical significance, assess assumptions,
#   and generate predictions and uncertainty intervals.
#
# Selected Model:
#   M6: Square Root Transformation + Replicate
# ============================================================


# 1. Load Required Libraries ----

library(dplyr)
library(ggplot2)
library(broom)

required_packages <- c("dplyr", "ggplot2", "broom", "car")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

alpha <- 0.05
confidence_level <- 0.95

theme_set(theme_minimal(base_size = 13))


# 2. Import and Validate Cleaned Data ----

df <- read.csv("data/cleaned_data.csv")

df <- df %>%
  mutate(
    Hook = factor(Hook, levels = c("#1", "#5")),
    Stop = factor(Stop, levels = c("#3", "#5")),
    Arm = factor(Arm, levels = c(25, 45)),
    Replicate = factor(Replicate),
    
    A = ifelse(Hook == "#1", -1, 1),
    B = ifelse(Stop == "#3", -1, 1),
    C = ifelse(Arm == "25", -1, 1),
    
    Treatment = interaction(Hook, Stop, Arm),
    
    Sqrt_Distance = sqrt(Distance)
  )

stopifnot(nrow(df) == 32)
stopifnot(all(df$Distance > 0))
stopifnot(!anyNA(df[, c(
  "A", "B", "C", "Distance", "Replicate"
)]))

stopifnot(nlevels(df$Replicate) == 4)
stopifnot(all(table(df$Treatment) == 4))
stopifnot(all(table(df$Treatment, df$Replicate) == 1))

cat("\n========================================\n")
cat("FINAL MODEL DATA VALIDATED\n")
cat("========================================\n")

cat("Observations:", nrow(df), "\n")
cat("Treatment combinations:", nlevels(df$Treatment), "\n")
cat("Replicates:", nlevels(df$Replicate), "\n")


# 3. Construct Final Regression Model ----

final_model <- lm(
  sqrt(Distance) ~ A * B * C + Replicate,
  data = df
)

original_model <- lm(
  Distance ~ A * B * C,
  data = df
)

final_summary <- summary(final_model)

cat("\n========================================\n")
cat("FINAL REGRESSION MODEL\n")
cat("========================================\n")

print(final_summary)

saveRDS(
  final_model,
  "results/final_model.rds"
)

capture.output(
  summary(final_model),
  file = "results/final_model_summary.txt"
)


# 4. Final Regression Coefficients ----

final_coefficients <- tidy(
  final_model,
  conf.int = TRUE,
  conf.level = confidence_level
) %>%
  mutate(
    Significant = p.value < alpha
  )

cat("\n========================================\n")
cat("FINAL REGRESSION COEFFICIENTS\n")
cat("========================================\n")

print(as.data.frame(final_coefficients))

write.csv(
  final_coefficients,
  "results/final_model_coefficients.csv",
  row.names = FALSE
)


# 5. Generate Final Regression Equation ----

coefs <- coef(final_model)

equation <- paste0(
  "sqrt(Distance) = ",
  round(coefs[1], 6)
)

for (i in 2:length(coefs)) {
  
  coefficient <- coefs[i]
  
  sign_text <- ifelse(
    coefficient >= 0,
    " + ",
    " - "
  )
  
  equation <- paste0(
    equation,
    sign_text,
    round(abs(coefficient), 6),
    "*",
    names(coefs)[i]
  )
}

cat("\n========================================\n")
cat("FINAL REGRESSION EQUATION\n")
cat("========================================\n")

cat(equation, "\n")

writeLines(
  equation,
  "results/final_regression_equation.txt"
)


# 6. Final Analysis of Variance ----

final_anova <- anova(final_model)

final_anova_table <- as.data.frame(final_anova)

final_anova_table$Effect <- rownames(final_anova_table)

final_anova_table <- final_anova_table %>%
  select(Effect, everything())

rownames(final_anova_table) <- NULL

names(final_anova_table) <- c(
  "Effect",
  "DF",
  "Sum_of_Squares",
  "Mean_Square",
  "F_Statistic",
  "P_Value"
)

final_anova_table <- final_anova_table %>%
  mutate(
    Significant = case_when(
      is.na(P_Value) ~ NA,
      P_Value < alpha ~ TRUE,
      TRUE ~ FALSE
    )
  )

cat("\n========================================\n")
cat("FINAL ANOVA TABLE\n")
cat("========================================\n")

print(final_anova_table)

write.csv(
  final_anova_table,
  "results/final_model_anova.csv",
  row.names = FALSE
)


# 7. Statistical Significance and Model Hierarchy ----

significant_terms <- final_anova_table %>%
  filter(Significant == TRUE)

non_significant_terms <- final_anova_table %>%
  filter(Significant == FALSE)

cat("\n========================================\n")
cat("SIGNIFICANT MODEL TERMS\n")
cat("========================================\n")

print(significant_terms)

cat("\n========================================\n")
cat("NON-SIGNIFICANT MODEL TERMS\n")
cat("========================================\n")

print(non_significant_terms)

three_way_p <- final_anova_table %>%
  filter(Effect == "A:B:C") %>%
  pull(P_Value)

if (three_way_p < alpha) {
  
  hierarchy_statement <- paste(
    "The three-factor interaction is significant.",
    "All lower-order factorial terms are retained",
    "to preserve model hierarchy."
  )
  
} else {
  
  hierarchy_statement <- paste(
    "The three-factor interaction is not significant.",
    "The selected full factorial model is retained",
    "pending comparison with hierarchical reduced models."
  )
}

cat("\n", hierarchy_statement, "\n")

writeLines(
  hierarchy_statement,
  "results/final_model_hierarchy.txt"
)

write.csv(
  significant_terms,
  "results/final_significant_terms.csv",
  row.names = FALSE
)

write.csv(
  non_significant_terms,
  "results/final_non_significant_terms.csv",
  row.names = FALSE
)


# 8. Calculate Final Model Fit Statistics ----

residual_variance <- sigma(final_model)^2

final_model_fit <- data.frame(
  Model = "M6: Square Root + Replicate",
  Observations = nobs(final_model),
  Parameters = length(coef(final_model)),
  Model_DF = final_summary$fstatistic[2],
  Error_DF = df.residual(final_model),
  R_Squared = final_summary$r.squared,
  Adjusted_R_Squared = final_summary$adj.r.squared,
  Residual_SD = sigma(final_model),
  MSE = residual_variance,
  SSE = sum(residuals(final_model)^2),
  SST = sum(
    (sqrt(df$Distance) -
       mean(sqrt(df$Distance)))^2
  ),
  Overall_F = final_summary$fstatistic[1],
  Overall_P = pf(
    final_summary$fstatistic[1],
    final_summary$fstatistic[2],
    final_summary$fstatistic[3],
    lower.tail = FALSE
  )
)

cat("\n========================================\n")
cat("FINAL MODEL FIT STATISTICS\n")
cat("========================================\n")

print(final_model_fit)

write.csv(
  final_model_fit,
  "results/final_model_fit.csv",
  row.names = FALSE
)


# 9. Calculate Residual Diagnostics ----

diagnostic_data <- df %>%
  mutate(
    Fitted_Sqrt = fitted(final_model),
    
    # Estimated mean distance under the
    # constant-variance transformed model
    Predicted_Distance =
      Fitted_Sqrt^2 + residual_variance,
    
    Residual = residuals(final_model),
    
    Standardized_Residual =
      rstandard(final_model),
    
    Studentized_Residual =
      rstudent(final_model),
    
    Cooks_Distance =
      cooks.distance(final_model),
    
    Leverage =
      hatvalues(final_model),
    
    Scale_Location =
      sqrt(abs(Standardized_Residual)),
    
    Original_Scale_Error =
      Distance - Predicted_Distance
  )

if (!"Trial" %in% names(diagnostic_data)) {
  
  diagnostic_data$Trial <- seq_len(
    nrow(diagnostic_data)
  )
}

write.csv(
  diagnostic_data,
  "results/final_model_diagnostics.csv",
  row.names = FALSE
)


# 10. Formal LINE Assumption Tests ----

# Normality:
# H0: Residuals follow a normal distribution.
# Ha: Residuals do not follow a normal distribution.

shapiro_result <- shapiro.test(
  residuals(final_model)
)

# Equal variance:
# H0: Residual variance is equal across treatments.
# Ha: At least one treatment has different variance.

brown_forsythe_result <- car::leveneTest(
  Residual ~ Treatment,
  data = diagnostic_data,
  center = median
)

normality_p <- shapiro_result$p.value

variance_p <- brown_forsythe_result[1, "Pr(>F)"]

final_assumption_tests <- data.frame(
  Assumption = c(
    "Normality",
    "Equal Variance"
  ),
  
  Test = c(
    "Shapiro-Wilk",
    "Brown-Forsythe"
  ),
  
  Statistic = c(
    unname(shapiro_result$statistic),
    brown_forsythe_result[1, "F value"]
  ),
  
  P_Value = c(
    normality_p,
    variance_p
  )
) %>%
  mutate(
    Decision = ifelse(
      P_Value < alpha,
      "Reject H0",
      "Fail to Reject H0"
    )
  )

cat("\n========================================\n")
cat("FINAL ASSUMPTION TESTS\n")
cat("========================================\n")

print(final_assumption_tests)

write.csv(
  final_assumption_tests,
  "results/final_assumption_tests.csv",
  row.names = FALSE
)


# 11. Standard Regression Diagnostic Plots ----

png(
  "figures/06_final_model_diagnostics.png",
  width = 1800,
  height = 1500,
  res = 180
)

par(mfrow = c(2, 2))

plot(
  final_model,
  which = c(1, 2, 3, 4)
)

par(mfrow = c(1, 1))

dev.off()


# 12. Residuals Versus Fitted Values ----

p_residuals <- ggplot(
  diagnostic_data,
  aes(x = Fitted_Sqrt, y = Residual)
) +
  geom_point(
    color = "steelblue",
    size = 3,
    alpha = 0.8
  ) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    color = "red"
  ) +
  labs(
    title = "Final Model: Residuals vs Fitted Values",
    subtitle = "Assessment of Mean Model Adequacy",
    x = "Fitted Square Root Distance",
    y = "Residual (Square Root Scale)",
    caption = paste(
      "Random scatter around zero supports",
      "the adequacy of the mean model."
    )
  )

ggsave(
  "figures/06_final_residuals_vs_fitted.png",
  p_residuals,
  width = 9,
  height = 6,
  dpi = 300
)


# 13. Normal Q-Q Plot ----

p_qq <- ggplot(
  diagnostic_data,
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
    title = "Final Model: Normal Q-Q Plot",
    subtitle = paste(
      "Shapiro-Wilk p-value =",
      round(normality_p, 4)
    ),
    x = "Theoretical Quantiles",
    y = "Standardized Residuals",
    caption = paste(
      "Points following the reference line",
      "support approximate normality."
    )
  )

ggsave(
  "figures/06_final_qq_plot.png",
  p_qq,
  width = 9,
  height = 6,
  dpi = 300
)


# 14. Scale-Location Plot ----

p_scale <- ggplot(
  diagnostic_data,
  aes(
    x = Fitted_Sqrt,
    y = Scale_Location
  )
) +
  geom_point(
    color = "steelblue",
    size = 3,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    color = "red",
    linewidth = 1
  ) +
  labs(
    title = "Final Model: Scale-Location Plot",
    subtitle = paste(
      "Brown-Forsythe p-value =",
      round(variance_p, 4)
    ),
    x = "Fitted Square Root Distance",
    y = "Square Root of Absolute Standardized Residual",
    caption = paste(
      "A relatively horizontal trend supports",
      "constant error variance."
    )
  )

ggsave(
  "figures/06_final_scale_location.png",
  p_scale,
  width = 10,
  height = 6,
  dpi = 300
)


# 15. Residuals by Trial ----

# Trial must represent actual experimental run order
# for this plot to assess temporal independence.

p_order <- ggplot(
  diagnostic_data,
  aes(x = Trial, y = Residual)
) +
  geom_line(
    color = "gray60",
    linewidth = 0.7
  ) +
  geom_point(
    color = "steelblue",
    size = 3
  ) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Final Model: Residuals by Trial",
    subtitle = "Assessment of Potential Run-Order Patterns",
    x = "Trial Number",
    y = "Residual (Square Root Scale)",
    caption = paste(
      "Interpret as a temporal diagnostic only",
      "if Trial represents actual run order."
    )
  )

ggsave(
  "figures/06_final_residuals_by_trial.png",
  p_order,
  width = 10,
  height = 6,
  dpi = 300
)


# 16. Residuals by Replicate ----

final_replicate_summary <- diagnostic_data %>%
  group_by(Replicate) %>%
  summarise(
    Observations = n(),
    Mean_Residual = mean(Residual),
    SD_Residual = sd(Residual),
    .groups = "drop"
  )

cat("\n========================================\n")
cat("FINAL RESIDUALS BY REPLICATE\n")
cat("========================================\n")

print(final_replicate_summary)

write.csv(
  final_replicate_summary,
  "results/final_residuals_by_replicate.csv",
  row.names = FALSE
)

p_replicate <- ggplot(
  diagnostic_data,
  aes(x = Replicate, y = Residual)
) +
  geom_boxplot(
    fill = "lightblue",
    alpha = 0.7,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    size = 2.5,
    alpha = 0.8
  ) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Final Model: Residuals by Replicate",
    subtitle = "Residual Variation After Replicate Adjustment",
    x = "Replicate",
    y = "Residual (Square Root Scale)"
  )

ggsave(
  "figures/06_final_residuals_by_replicate.png",
  p_replicate,
  width = 9,
  height = 6,
  dpi = 300
)


# 17. Residuals by Treatment ----

p_treatment <- ggplot(
  diagnostic_data,
  aes(x = Treatment, y = Residual)
) +
  geom_boxplot(
    fill = "lightblue",
    alpha = 0.7,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.08,
    size = 2.5
  ) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Final Model: Residual Spread by Treatment",
    subtitle = "Assessment of Experimental Error",
    x = "Treatment Combination",
    y = "Residual (Square Root Scale)"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

ggsave(
  "figures/06_final_residuals_by_treatment.png",
  p_treatment,
  width = 11,
  height = 6,
  dpi = 300
)


# 18. Identify Potential Outliers and Influence ----

N <- nrow(df)

P <- length(coef(final_model))

cooks_threshold <- 4 / N

leverage_threshold <- 2 * P / N

diagnostic_data <- diagnostic_data %>%
  mutate(
    Potential_Outlier =
      abs(Studentized_Residual) > 3,
    
    Potential_Influence =
      Cooks_Distance > cooks_threshold,
    
    High_Leverage =
      Leverage > leverage_threshold
  )

flagged_observations <- diagnostic_data %>%
  filter(
    Potential_Outlier |
      Potential_Influence |
      High_Leverage
  ) %>%
  select(
    Trial,
    Hook,
    Stop,
    Arm,
    Replicate,
    Distance,
    Predicted_Distance,
    Residual,
    Studentized_Residual,
    Cooks_Distance,
    Leverage,
    Potential_Outlier,
    Potential_Influence,
    High_Leverage
  ) %>%
  arrange(desc(Cooks_Distance))

cat("\n========================================\n")
cat("POTENTIALLY INFLUENTIAL OBSERVATIONS\n")
cat("========================================\n")

print(as.data.frame(flagged_observations))

write.csv(
  flagged_observations,
  "results/final_flagged_observations.csv",
  row.names = FALSE
)

write.csv(
  diagnostic_data,
  "results/final_model_diagnostics.csv",
  row.names = FALSE
)

p_cooks <- ggplot(
  diagnostic_data,
  aes(x = Trial, y = Cooks_Distance)
) +
  geom_segment(
    aes(
      xend = Trial,
      y = 0,
      yend = Cooks_Distance
    ),
    color = "steelblue",
    linewidth = 1
  ) +
  geom_hline(
    yintercept = cooks_threshold,
    color = "red",
    linetype = "dashed"
  ) +
  geom_text(
    data = subset(
      diagnostic_data,
      Potential_Influence
    ),
    aes(label = Trial),
    vjust = -0.5,
    size = 3.5
  ) +
  labs(
    title = "Final Model: Cook's Distance",
    subtitle = paste(
      "Screening threshold =",
      round(cooks_threshold, 4)
    ),
    x = "Trial",
    y = "Cook's Distance",
    caption = paste(
      "Flagged observations require investigation,",
      "not automatic removal."
    )
  )

ggsave(
  "figures/06_final_cooks_distance.png",
  p_cooks,
  width = 10,
  height = 6,
  dpi = 300
)


# 19. Influence Sensitivity Analysis ----

# Refit without each flagged observation individually.
# The original final model remains unchanged.

sensitivity_results <- data.frame(
  Trial = numeric(),
  Cooks_Distance = numeric(),
  Maximum_Coefficient_Change = numeric(),
  Maximum_Fitted_Sqrt_Change = numeric()
)

flagged_indices <- which(
  diagnostic_data$Potential_Influence |
    diagnostic_data$Potential_Outlier |
    diagnostic_data$High_Leverage
)

for (i in flagged_indices) {
  
  sensitivity_model <- lm(
    sqrt(Distance) ~ A * B * C + Replicate,
    data = df[-i, ]
  )
  
  coefficient_change <- max(
    abs(
      coef(sensitivity_model) -
        coef(final_model)
    )
  )
  
  prediction_change <- max(
    abs(
      predict(sensitivity_model, newdata = df) -
        predict(final_model, newdata = df)
    )
  )
  
  sensitivity_results <- rbind(
    sensitivity_results,
    data.frame(
      Trial = diagnostic_data$Trial[i],
      
      Cooks_Distance =
        diagnostic_data$Cooks_Distance[i],
      
      Maximum_Coefficient_Change =
        coefficient_change,
      
      Maximum_Fitted_Sqrt_Change =
        prediction_change
    )
  )
}

cat("\n========================================\n")
cat("INFLUENCE SENSITIVITY ANALYSIS\n")
cat("========================================\n")

print(sensitivity_results)

write.csv(
  sensitivity_results,
  "results/final_influence_sensitivity.csv",
  row.names = FALSE
)


# 20. Generate All Treatment-Replicate Combinations ----

prediction_grid <- expand.grid(
  A = c(-1, 1),
  B = c(-1, 1),
  C = c(-1, 1),
  Replicate = levels(df$Replicate)
)

prediction_grid$Replicate <- factor(
  prediction_grid$Replicate,
  levels = levels(df$Replicate)
)

prediction_grid <- prediction_grid %>%
  mutate(
    Hook = ifelse(A == -1, "#1", "#5"),
    Stop = ifelse(B == -1, "#3", "#5"),
    Arm = ifelse(C == -1, 25, 45)
  )


# 21. Conditional Confidence and Prediction Intervals ----

# Confidence intervals estimate the mean response
# on the transformed scale.
#
# Prediction intervals estimate the response
# of an individual future observation conditional
# on one of the observed replicate groups.

confidence_predictions <- predict(
  final_model,
  newdata = prediction_grid,
  interval = "confidence",
  level = confidence_level
)

individual_predictions <- predict(
  final_model,
  newdata = prediction_grid,
  interval = "prediction",
  level = confidence_level
)

prediction_grid <- prediction_grid %>%
  mutate(
    Predicted_Sqrt =
      confidence_predictions[, "fit"],
    
    Predicted_Distance =
      Predicted_Sqrt^2 + residual_variance,
    
    Backtransformed_Fitted =
      Predicted_Sqrt^2,
    
    CI_Sqrt_Lower =
      confidence_predictions[, "lwr"],
    
    CI_Sqrt_Upper =
      confidence_predictions[, "upr"],
    
    PI_Sqrt_Lower =
      individual_predictions[, "lwr"],
    
    PI_Sqrt_Upper =
      individual_predictions[, "upr"],
    
    # Approximate mean-distance confidence intervals.
    # Residual variance is treated as a plug-in estimate.
    
    CI_Lower_Approx =
      pmax(0, CI_Sqrt_Lower)^2 +
      residual_variance,
    
    CI_Upper_Approx =
      pmax(0, CI_Sqrt_Upper)^2 +
      residual_variance,
    
    # Back-transformed individual prediction intervals.
    
    PI_Lower =
      pmax(0, PI_Sqrt_Lower)^2,
    
    PI_Upper =
      pmax(0, PI_Sqrt_Upper)^2
  )

cat("\n========================================\n")
cat("CONDITIONAL TREATMENT PREDICTIONS\n")
cat("========================================\n")

print(
  as.data.frame(
    prediction_grid %>%
      select(
        Hook,
        Stop,
        Arm,
        Replicate,
        Predicted_Distance,
        CI_Lower_Approx,
        CI_Upper_Approx,
        PI_Lower,
        PI_Upper
      )
  )
)

write.csv(
  prediction_grid,
  "results/final_conditional_predictions.csv",
  row.names = FALSE
)


# 22. Replicate-Averaged Treatment Predictions ----

# Average predicted distances across the four
# observed replicate groups.
#
# These estimates describe the observed replicate
# distribution, not an independently estimated
# population of future replicate effects.

treatment_predictions <- prediction_grid %>%
  group_by(Hook, Stop, Arm) %>%
  summarise(
    Predicted_Distance =
      mean(Predicted_Distance),
    
    Minimum_Replicate_Prediction =
      min(Predicted_Distance),
    
    Maximum_Replicate_Prediction =
      max(Predicted_Distance),
    
    .groups = "drop"
  )

observed_treatment_summary <- df %>%
  mutate(
    Hook = as.character(Hook),
    Stop = as.character(Stop),
    Arm = as.numeric(as.character(Arm))
  ) %>%
  group_by(Hook, Stop, Arm) %>%
  summarise(
    Observed_Mean = mean(Distance),
    Observed_SD = sd(Distance),
    Observed_Minimum = min(Distance),
    Observed_Maximum = max(Distance),
    Observations = n(),
    .groups = "drop"
  )

treatment_predictions <- treatment_predictions %>%
  left_join(
    observed_treatment_summary,
    by = c("Hook", "Stop", "Arm")
  ) %>%
  mutate(
    Mean_Prediction_Error =
      Observed_Mean - Predicted_Distance
  ) %>%
  arrange(desc(Predicted_Distance))

cat("\n========================================\n")
cat("REPLICATE-AVERAGED TREATMENT PREDICTIONS\n")
cat("========================================\n")

print(as.data.frame(treatment_predictions))

write.csv(
  treatment_predictions,
  "results/final_treatment_predictions.csv",
  row.names = FALSE
)


# 23. Bootstrap Confidence Intervals for Mean Distance ----

# Parametric bootstrap accounts for uncertainty
# in regression coefficients and residual variance.
#
# These intervals apply to an equal-weight average
# across the four observed replicate groups.

set.seed(375)

bootstrap_iterations <- 2000

X <- model.matrix(final_model)

X_new <- model.matrix(
  delete.response(terms(final_model)),
  data = prediction_grid,
  contrasts.arg = final_model$contrasts
)

X_new <- X_new[, names(coef(final_model)), drop = FALSE]

treatment_key <- paste(
  prediction_grid$Hook,
  prediction_grid$Stop,
  prediction_grid$Arm,
  sep = " | "
)

treatment_names <- unique(treatment_key)

bootstrap_means <- matrix(
  NA_real_,
  nrow = bootstrap_iterations,
  ncol = length(treatment_names)
)

colnames(bootstrap_means) <- treatment_names

for (b in seq_len(bootstrap_iterations)) {
  
  simulated_response <-
    fitted(final_model) +
    rnorm(
      N,
      mean = 0,
      sd = sigma(final_model)
    )
  
  bootstrap_model <- lm.fit(
    x = X,
    y = simulated_response
  )
  
  bootstrap_variance <-
    sum(bootstrap_model$residuals^2) /
    bootstrap_model$df.residual
  
  bootstrap_fitted <- as.vector(
    X_new %*% bootstrap_model$coefficients
  )
  
  bootstrap_distance <-
    bootstrap_fitted^2 + bootstrap_variance
  
  for (j in seq_along(treatment_names)) {
    
    bootstrap_means[b, j] <- mean(
      bootstrap_distance[
        treatment_key == treatment_names[j]
      ]
    )
  }
}

bootstrap_intervals <- data.frame(
  Treatment_Key = treatment_names,
  
  Mean_CI_Lower = apply(
    bootstrap_means,
    2,
    quantile,
    probs = alpha / 2
  ),
  
  Mean_CI_Upper = apply(
    bootstrap_means,
    2,
    quantile,
    probs = 1 - alpha / 2
  ),
  
  row.names = NULL
)

treatment_predictions <- treatment_predictions %>%
  mutate(
    Treatment_Key = paste(
      Hook,
      Stop,
      Arm,
      sep = " | "
    )
  ) %>%
  left_join(
    bootstrap_intervals,
    by = "Treatment_Key"
  )

cat("\n========================================\n")
cat("FINAL TREATMENT CONFIDENCE INTERVALS\n")
cat("========================================\n")

print(as.data.frame(treatment_predictions))

write.csv(
  treatment_predictions,
  "results/final_treatment_predictions.csv",
  row.names = FALSE
)


# 24. Plot Predicted Treatment Means ----

p_predictions <- ggplot(
  treatment_predictions,
  aes(
    x = reorder(
      Treatment_Key,
      Predicted_Distance
    ),
    y = Predicted_Distance
  )
) +
  geom_col(
    fill = "steelblue",
    width = 0.65
  ) +
  geom_errorbar(
    aes(
      ymin = Mean_CI_Lower,
      ymax = Mean_CI_Upper
    ),
    width = 0.2,
    linewidth = 0.8
  ) +
  geom_point(
    aes(y = Observed_Mean),
    color = "darkorange",
    size = 3
  ) +
  geom_text(
    aes(
      y = Mean_CI_Upper,
      label = round(Predicted_Distance, 1)
    ),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Final Model: Predicted Treatment Means",
    subtitle = "Replicate-Averaged Predictions with 95% Confidence Intervals",
    x = "Hook | Stop | Arm",
    y = "Projectile Distance (inches)",
    caption = paste(
      "Blue bars: predicted means.",
      "Orange points: observed means.",
      "Intervals: parametric bootstrap."
    )
  )

ggsave(
  "figures/06_final_treatment_predictions.png",
  p_predictions,
  width = 11,
  height = 7,
  dpi = 300
)


# 25. Plot Conditional Prediction Intervals ----

p_intervals <- ggplot(
  prediction_grid,
  aes(
    x = interaction(Hook, Stop, Arm),
    y = Predicted_Distance
  )
) +
  geom_errorbar(
    aes(
      ymin = PI_Lower,
      ymax = PI_Upper
    ),
    color = "steelblue",
    width = 0.2
  ) +
  geom_errorbar(
    aes(
      ymin = CI_Lower_Approx,
      ymax = CI_Upper_Approx
    ),
    color = "darkorange",
    width = 0.12,
    linewidth = 1
  ) +
  geom_point(
    size = 2.5
  ) +
  facet_wrap(
    ~ Replicate,
    ncol = 2
  ) +
  labs(
    title = "Final Model: Conditional Prediction Intervals",
    subtitle = "95% Intervals for Each Observed Replicate Group",
    x = "Treatment Combination",
    y = "Projectile Distance (inches)",
    caption = paste(
      "Blue: individual prediction intervals.",
      "Orange: approximate mean confidence intervals."
    )
  ) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

ggsave(
  "figures/06_final_prediction_intervals.png",
  p_intervals,
  width = 12,
  height = 9,
  dpi = 300
)


# 26. Leave-One-Out Cross-Validation ----

# Each observation is withheld once.
# Models are fitted using the remaining 31 observations.
#
# Replicate levels remain represented in training.
# This validates prediction within observed replicates,
# not prediction for entirely new replicate groups.

cv_predictions <- numeric(N)

cv_bias_adjusted <- numeric(N)

cv_original <- numeric(N)

for (i in seq_len(N)) {
  
  training_data <- df[-i, ]
  
  testing_data <- df[i, , drop = FALSE]
  
  cv_model <- lm(
    sqrt(Distance) ~ A * B * C + Replicate,
    data = training_data
  )
  
  cv_original_model <- lm(
    Distance ~ A * B * C,
    data = training_data
  )
  
  predicted_sqrt <- as.numeric(
    predict(
      cv_model,
      newdata = testing_data
    )
  )
  
  cv_predictions[i] <- predicted_sqrt^2
  
  cv_bias_adjusted[i] <-
    predicted_sqrt^2 + sigma(cv_model)^2
  
  cv_original[i] <- as.numeric(
    predict(
      cv_original_model,
      newdata = testing_data
    )
  )
}

cv_data <- data.frame(
  Trial = diagnostic_data$Trial,
  Actual = df$Distance,
  Original_Prediction = cv_original,
  Final_Prediction = cv_predictions,
  Bias_Adjusted_Prediction = cv_bias_adjusted
) %>%
  mutate(
    Final_Error =
      Actual - Final_Prediction,
    
    Bias_Adjusted_Error =
      Actual - Bias_Adjusted_Prediction
  )

calculate_metrics <- function(actual, predicted) {
  
  data.frame(
    RMSE = sqrt(mean((actual - predicted)^2)),
    MAE = mean(abs(actual - predicted)),
    Mean_Error = mean(actual - predicted)
  )
}

cv_comparison <- bind_rows(
  
  calculate_metrics(
    df$Distance,
    cv_original
  ) %>%
    mutate(Model = "M1: Original"),
  
  calculate_metrics(
    df$Distance,
    cv_predictions
  ) %>%
    mutate(Model = "M6: Direct Back-Transformation"),
  
  calculate_metrics(
    df$Distance,
    cv_bias_adjusted
  ) %>%
    mutate(Model = "M6: Mean Bias Adjustment")
  
) %>%
  select(Model, everything())

cat("\n========================================\n")
cat("FINAL CROSS-VALIDATION RESULTS\n")
cat("========================================\n")

print(cv_comparison)

write.csv(
  cv_data,
  "results/final_cross_validation_predictions.csv",
  row.names = FALSE
)

write.csv(
  cv_comparison,
  "results/final_cross_validation_metrics.csv",
  row.names = FALSE
)


# 27. Cross-Validated Actual vs Predicted Plot ----

p_actual_predicted <- ggplot(
  cv_data,
  aes(
    x = Actual,
    y = Bias_Adjusted_Prediction
  )
) +
  geom_point(
    color = "steelblue",
    size = 3,
    alpha = 0.8
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  coord_equal() +
  labs(
    title = "Final Model: Actual vs Predicted Distance",
    subtitle = "Leave-One-Out Cross-Validation",
    x = "Actual Distance (inches)",
    y = "Predicted Mean Distance (inches)",
    caption = paste(
      "Predictions include the transformed-scale",
      "residual variance adjustment."
    )
  )

ggsave(
  "figures/06_final_actual_vs_predicted.png",
  p_actual_predicted,
  width = 8,
  height = 7,
  dpi = 300
)


# 28. Calculate Predictive Improvement ----

original_metrics <- cv_comparison %>%
  filter(Model == "M1: Original")

selected_metrics <- cv_comparison %>%
  filter(Model == "M6: Mean Bias Adjustment")

improvement_table <- data.frame(
  Metric = c("RMSE", "MAE"),
  
  Original = c(
    original_metrics$RMSE,
    original_metrics$MAE
  ),
  
  Final = c(
    selected_metrics$RMSE,
    selected_metrics$MAE
  )
) %>%
  mutate(
    Absolute_Reduction = Original - Final,
    
    Percent_Improvement =
      100 * (Original - Final) / Original
  )

cat("\n========================================\n")
cat("PREDICTIVE PERFORMANCE IMPROVEMENT\n")
cat("========================================\n")

print(improvement_table)

write.csv(
  improvement_table,
  "results/final_model_improvement.csv",
  row.names = FALSE
)


# 29. Final LINE Assumption Summary ----

line_summary <- data.frame(
  Assumption = c(
    "Linearity / Mean Model Adequacy",
    "Independence",
    "Normality",
    "Equal Variance"
  ),
  
  Evidence = c(
    "Residuals versus fitted values",
    
    paste(
      "Experimental randomization, replicate adjustment,",
      "and actual run-order residual plot"
    ),
    
    paste(
      "Shapiro-Wilk p =",
      round(normality_p, 5)
    ),
    
    paste(
      "Brown-Forsythe p =",
      round(variance_p, 5)
    )
  ),
  
  Conclusion = c(
    "Requires visual review",
    
    "Requires experimental justification",
    
    ifelse(
      normality_p < alpha,
      "Reject normality",
      "Normality not rejected"
    ),
    
    ifelse(
      variance_p < alpha,
      "Reject equal variance",
      "Equal variance not rejected"
    )
  )
)

cat("\n========================================\n")
cat("FINAL LINE ASSUMPTION SUMMARY\n")
cat("========================================\n")

print(line_summary)

write.csv(
  line_summary,
  "results/final_LINE_assumptions.csv",
  row.names = FALSE
)


# 30. Generate Final Model Documentation ----

final_report <- c(
  
  "SE375 DESIGN OF EXPERIMENTS PROJECT",
  
  "FINAL REGRESSION MODEL",
  
  "========================================",
  
  "",
  
  "Selected model: M6 - Square Root + Replicate",
  
  "",
  
  "Model equation:",
  
  equation,
  
  "",
  
  paste("Observations:", N),
  
  paste("Model parameters:", P),
  
  paste(
    "R-squared (square root scale):",
    round(final_summary$r.squared, 6)
  ),
  
  paste(
    "Adjusted R-squared:",
    round(final_summary$adj.r.squared, 6)
  ),
  
  paste(
    "Residual standard deviation (square root scale):",
    round(sigma(final_model), 6)
  ),
  
  "",
  
  paste(
    "Shapiro-Wilk p-value:",
    round(normality_p, 6)
  ),
  
  paste(
    "Brown-Forsythe p-value:",
    round(variance_p, 6)
  ),
  
  "",
  
  paste(
    "Bias-adjusted cross-validation RMSE:",
    round(selected_metrics$RMSE, 4),
    "inches"
  ),
  
  paste(
    "Bias-adjusted cross-validation MAE:",
    round(selected_metrics$MAE, 4),
    "inches"
  ),
  
  "",
  
  hierarchy_statement,
  
  "",
  
  "Prediction limitations:",
  
  paste(
    "Replicate is modeled as a fixed effect.",
    "Predictions are conditional on observed",
    "replicate groups or averaged across them."
  ),
  
  paste(
    "Prediction intervals do not include uncertainty",
    "from an entirely new replicate group."
  ),
  
  paste(
    "Confidence intervals for replicate-averaged",
    "mean distances use a parametric bootstrap."
  ),
  
  paste(
    "Formal assumption tests provide supporting",
    "evidence but do not prove assumptions."
  ),
  
  paste(
    "Independence requires justification from",
    "the experimental design and actual run order."
  )
)

writeLines(
  final_report,
  "results/final_model_report.txt"
)


# 31. Final Console Summary ----

cat("\n========================================\n")
cat("FINAL MODEL ANALYSIS COMPLETE\n")
cat("========================================\n")

cat("Selected Model: M6 - Square Root + Replicate\n")

cat("Observations:", N, "\n")

cat("Parameters:", P, "\n")

cat(
  "R-squared:",
  round(final_summary$r.squared, 6),
  "\n"
)

cat(
  "Adjusted R-squared:",
  round(final_summary$adj.r.squared, 6),
  "\n"
)

cat(
  "Shapiro-Wilk p-value:",
  round(normality_p, 6),
  "\n"
)

cat(
  "Brown-Forsythe p-value:",
  round(variance_p, 6),
  "\n"
)

cat(
  "Final CV RMSE:",
  round(selected_metrics$RMSE, 4),
  "inches\n"
)

cat(
  "Final CV MAE:",
  round(selected_metrics$MAE, 4),
  "inches\n"
)

cat(
  "Potentially flagged observations:",
  nrow(flagged_observations),
  "\n"
)

cat(
  "Treatment combinations evaluated:",
  nrow(treatment_predictions),
  "\n"
)

cat("\nAll results saved to results/.\n")

cat("All figures saved to figures/.\n")

cat("Final model saved as final_model.rds.\n")

cat("\n========================================\n")


# 32. Display Key Figures in RStudio ----

print(p_residuals)

print(p_qq)

print(p_scale)

print(p_order)

print(p_replicate)

print(p_treatment)

print(p_cooks)

print(p_predictions)

print(p_intervals)

print(p_actual_predicted)


# ============================================================
# END OF SCRIPT
# ============================================================
