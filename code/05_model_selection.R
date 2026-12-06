
# ============================================================
# SE375: Statistics for Engineers
# Design of Experiments Project
# Script: 05_model_selection.R
#
# Purpose:
#   1. Compare candidate regression models
#   2. Investigate potential replicate effects
#   3. Evaluate response transformations
#   4. Compare statistical assumptions
#   5. Evaluate predictive accuracy using LOOCV
#   6. Support final model selection
# ============================================================


# 1. Load Required Libraries ----

library(dplyr)
library(ggplot2)
library(broom)

# Verify that MASS is installed.

if (!requireNamespace("MASS", quietly = TRUE)) {
  install.packages("MASS")
}

# Ensure output directories exist.

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


# 2. Import and Validate Cleaned Data ----

df <- read.csv("data/cleaned_data.csv")

df <- df %>%
  mutate(
    Hook = factor(Hook, levels = c("#1", "#5")),
    Stop = factor(Stop, levels = c("#3", "#5")),
    Arm = factor(Arm, levels = c(25, 45)),
    Replicate = factor(Replicate),
    Treatment = interaction(Hook, Stop, Arm)
  )

# Statistical parameters.

alpha <- 0.05
confidence_level <- 0.95

# Validate experimental data.

stopifnot(nrow(df) == 32)
stopifnot(all(df$Distance > 0))
stopifnot(!anyNA(df))
stopifnot(length(unique(df$Treatment)) == 8)
stopifnot(all(table(df$Treatment) == 4))
stopifnot(all(table(df$Treatment, df$Replicate) == 1))

cat("\nData successfully imported and validated.\n")
cat("Observations:", nrow(df), "\n")
cat("Treatment combinations:", 
    length(unique(df$Treatment)), "\n")


# 3. Construct Candidate Models ----

# M1: Original full factorial model.
# Store the response and QR decomposition explicitly
# to prevent errors during Box-Cox analysis.

model_original <- lm(
  Distance ~ A * B * C,
  data = df,
  y = TRUE,
  qr = TRUE
)

# M2: Full factorial with replicate effect.

model_replicate <- lm(
  Distance ~ A * B * C + Replicate,
  data = df,
  y = TRUE,
  qr = TRUE
)

# M3: Log-transformed response.

model_log <- lm(
  log(Distance) ~ A * B * C,
  data = df,
  y = TRUE,
  qr = TRUE
)

# M4: Square-root-transformed response.

model_sqrt <- lm(
  sqrt(Distance) ~ A * B * C,
  data = df,
  y = TRUE,
  qr = TRUE
)

cat("\nAll four candidate models constructed.\n")


# 4. Replicate Effect Analysis ----

# Compare the original model against the model
# containing replicate as a categorical variable.

replicate_comparison <- anova(
  model_original,
  model_replicate
)

cat("\n================================\n")
cat("REPLICATE EFFECT ANALYSIS\n")
cat("================================\n")

print(replicate_comparison)

replicate_pvalue <-
  replicate_comparison[2, "Pr(>F)"]

cat("\nReplicate effect p-value:",
    replicate_pvalue, "\n")

if (replicate_pvalue < alpha) {
  cat("Evidence of a systematic replicate effect.\n")
} else {
  cat("Insufficient evidence of a replicate effect.\n")
}

# Calculate reduction in residual sum of squares.

original_SSE <- sum(residuals(model_original)^2)

replicate_SSE <- sum(residuals(model_replicate)^2)

SSE_reduction <- 100 *
  (original_SSE - replicate_SSE) / original_SSE

cat("Original SSE:", original_SSE, "\n")
cat("Replicate model SSE:", replicate_SSE, "\n")
cat("Percentage reduction in SSE:",
    SSE_reduction, "%\n")

# Display replicate model summary.

print(summary(model_replicate))

# Save replicate model comparison.

write.csv(
  as.data.frame(replicate_comparison),
  "results/replicate_model_comparison.csv"
)

# Save replicate model coefficients.

replicate_coefficients <- broom::tidy(
  model_replicate,
  conf.int = TRUE,
  conf.level = confidence_level
)

write.csv(
  replicate_coefficients,
  "results/replicate_model_coefficients.csv",
  row.names = FALSE
)


# 5. Box-Cox Transformation Analysis ----

# The original model explicitly stores its response
# and QR decomposition, preventing the previous
# model reconstruction error.

boxcox_result <- MASS::boxcox(
  model_original,
  lambda = seq(-2, 2, by = 0.01),
  plotit = FALSE
)

# Identify optimal lambda.

optimal_lambda <- boxcox_result$x[
  which.max(boxcox_result$y)
]

# Calculate approximate 95% profile likelihood
# confidence interval for lambda.

likelihood_cutoff <-
  max(boxcox_result$y) -
  qchisq(confidence_level, df = 1) / 2

acceptable_lambda <- boxcox_result$x[
  boxcox_result$y >= likelihood_cutoff
]

lambda_lower <- min(acceptable_lambda)
lambda_upper <- max(acceptable_lambda)

# Warn if the confidence interval reaches the
# boundary of the evaluated lambda range.

if (
  lambda_lower == min(boxcox_result$x) ||
  lambda_upper == max(boxcox_result$x)
) {
  warning(
    "Box-Cox interval reaches the search boundary."
  )
}

# Determine which transformations are supported.

original_supported <-
  lambda_lower <= 1 & lambda_upper >= 1

log_supported <-
  lambda_lower <= 0 & lambda_upper >= 0

sqrt_supported <-
  lambda_lower <= 0.5 & lambda_upper >= 0.5

cat("\n================================\n")
cat("BOX-COX TRANSFORMATION ANALYSIS\n")
cat("================================\n")

cat("Optimal lambda:", optimal_lambda, "\n")

cat("95% confidence interval:",
    lambda_lower, "to", lambda_upper, "\n")

cat("Original response supported:",
    original_supported, "\n")

cat("Log transformation supported:",
    log_supported, "\n")

cat("Square-root transformation supported:",
    sqrt_supported, "\n")

# Create Box-Cox summary table.

boxcox_summary <- data.frame(
  Optimal_Lambda = optimal_lambda,
  CI_Lower = lambda_lower,
  CI_Upper = lambda_upper,
  Original_Supported = original_supported,
  Log_Supported = log_supported,
  Square_Root_Supported = sqrt_supported
)

print(boxcox_summary)

write.csv(
  boxcox_summary,
  "results/boxcox_summary.csv",
  row.names = FALSE
)


# 6. Generate Box-Cox Figure ----

boxcox_data <- data.frame(
  Lambda = boxcox_result$x,
  Log_Likelihood = boxcox_result$y
)

boxcox_plot <- ggplot(
  boxcox_data,
  aes(x = Lambda, y = Log_Likelihood)
) +
  geom_line(
    color = "steelblue",
    linewidth = 1.2
  ) +
  geom_hline(
    yintercept = likelihood_cutoff,
    linetype = "dashed",
    color = "black"
  ) +
  geom_vline(
    xintercept = optimal_lambda,
    color = "red",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = c(lambda_lower, lambda_upper),
    color = "darkgreen",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  scale_x_continuous(
    breaks = seq(-2, 2, by = 0.5)
  ) +
  labs(
    title = "Box-Cox Transformation Analysis",
    subtitle = paste0(
      "Optimal lambda = ", round(optimal_lambda, 2),
      " | 95% CI: [",
      round(lambda_lower, 2), ", ",
      round(lambda_upper, 2), "]"
    ),
    x = "Transformation Parameter (Lambda)",
    y = "Profile Log-Likelihood",
    caption = paste(
      "Red line represents optimal lambda.",
      "Green lines represent the approximate",
      "95% confidence interval."
    )
  ) +
  theme_minimal(base_size = 13)

print(boxcox_plot)

ggsave(
  "figures/boxcox_analysis.png",
  plot = boxcox_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# 7. Candidate Model Diagnostic Comparison ----

# Function to evaluate the statistical assumptions
# and model fit of each candidate model.

evaluate_model <- function(
    model,
    model_name,
    response_scale
) {
  
  model_residuals <- residuals(model)
  
  # Shapiro-Wilk normality test.
  
  shapiro_result <- shapiro.test(
    model_residuals
  )
  
  shapiro_p <- shapiro_result$p.value
  
  # Brown-Forsythe equal variance diagnostic.
  # Calculate absolute deviations from the
  # median residual within each treatment.
  
  diagnostic_data <- data.frame(
    Residual = model_residuals,
    Treatment = df$Treatment
  )
  
  diagnostic_data <- diagnostic_data %>%
    group_by(Treatment) %>%
    mutate(
      Absolute_Deviation =
        abs(Residual - median(Residual))
    ) %>%
    ungroup()
  
  bf_model <- aov(
    Absolute_Deviation ~ Treatment,
    data = diagnostic_data
  )
  
  bf_table <- summary(bf_model)[[1]]
  
  bf_statistic <- bf_table[1, "F value"]
  
  bf_p <- bf_table[1, "Pr(>F)"]
  
  # Extract model fit statistics.
  
  fit <- summary(model)
  
  data.frame(
    Model = model_name,
    Response_Scale = response_scale,
    Parameters = length(coef(model)),
    Error_DF = df.residual(model),
    R_Squared = fit$r.squared,
    Adjusted_R_Squared = fit$adj.r.squared,
    Residual_SD = fit$sigma,
    Shapiro_Statistic =
      as.numeric(shapiro_result$statistic),
    Shapiro_P = shapiro_p,
    Brown_Forsythe_Statistic = bf_statistic,
    Brown_Forsythe_P = bf_p,
    Normality_Not_Rejected = shapiro_p >= alpha,
    Equal_Variance_Not_Rejected = bf_p >= alpha
  )
}

# Evaluate all four candidate models.

model_comparison <- bind_rows(
  
  evaluate_model(
    model_original,
    "M1: Original",
    "Inches"
  ),
  
  evaluate_model(
    model_replicate,
    "M2: Replicate",
    "Inches"
  ),
  
  evaluate_model(
    model_log,
    "M3: Log",
    "Log inches"
  ),
  
  evaluate_model(
    model_sqrt,
    "M4: Square Root",
    "Square root inches"
  )
  
)

cat("\n================================\n")
cat("CANDIDATE MODEL DIAGNOSTICS\n")
cat("================================\n")

print(as.data.frame(model_comparison))

write.csv(
  model_comparison,
  "results/model_comparison.csv",
  row.names = FALSE
)

# R-squared and residual standard deviations
# should not be directly compared across
# different response transformations.
#
# Residual-based assumption tests are
# exploratory diagnostics, especially
# for the replicate-adjusted model.


# 8. Visual Comparison of Candidate Models ----

# Create diagnostic data for each model.

create_diagnostic_data <- function(model, name) {
  
  data.frame(
    Model = name,
    Fitted = fitted(model),
    Residual = residuals(model),
    Standardized_Residual = rstandard(model)
  )
  
}

comparison_data <- bind_rows(
  
  create_diagnostic_data(
    model_original,
    "M1: Original"
  ),
  
  create_diagnostic_data(
    model_replicate,
    "M2: Replicate"
  ),
  
  create_diagnostic_data(
    model_log,
    "M3: Log"
  ),
  
  create_diagnostic_data(
    model_sqrt,
    "M4: Square Root"
  )
  
)

comparison_data$Model <- factor(
  comparison_data$Model,
  levels = c(
    "M1: Original",
    "M2: Replicate",
    "M3: Log",
    "M4: Square Root"
  )
)

# Generate comparative scale-location plots.

comparison_plot <- ggplot(
  comparison_data,
  aes(
    x = Fitted,
    y = sqrt(abs(Standardized_Residual))
  )
) +
  geom_point(
    color = "steelblue",
    size = 2.5
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    color = "red"
  ) +
  facet_wrap(
    ~ Model,
    scales = "free_x",
    ncol = 2
  ) +
  labs(
    title = "Candidate Model Comparison",
    subtitle = "Scale-Location Diagnostic Plots",
    x = "Fitted Response (Model Scale)",
    y = "Square Root of Absolute Standardized Residual",
    caption = paste(
      "A relatively horizontal trend supports",
      "the constant variance assumption."
    )
  ) +
  theme_minimal(base_size = 13)

print(comparison_plot)

ggsave(
  "figures/model_comparison.png",
  plot = comparison_plot,
  width = 11,
  height = 8,
  dpi = 300
)


# 9. Comparative Normal Q-Q Plots ----

qq_comparison_plot <- ggplot(
  comparison_data,
  aes(sample = Standardized_Residual)
) +
  stat_qq(
    color = "steelblue",
    size = 2
  ) +
  stat_qq_line(
    color = "red",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ Model,
    ncol = 2
  ) +
  labs(
    title = "Normality Comparison of Candidate Models",
    subtitle = "Normal Q-Q Plots",
    x = "Theoretical Quantiles",
    y = "Standardized Residuals",
    caption = paste(
      "Points following the reference line",
      "support approximate normality."
    )
  ) +
  theme_minimal(base_size = 13)

print(qq_comparison_plot)

ggsave(
  "figures/model_qq_comparison.png",
  plot = qq_comparison_plot,
  width = 11,
  height = 8,
  dpi = 300
)


# 10. Leave-One-Out Cross-Validation ----

# Each observation is removed individually.
# The model is fitted using the remaining
# 31 observations.
#
# Predictions are converted back to inches
# before evaluating predictive accuracy.

loocv <- function(formula, transformation, name) {
  
  predictions <- numeric(nrow(df))
  
  for (i in seq_len(nrow(df))) {
    
    # Create training and testing datasets.
    
    training_data <- df[-i, ]
    
    testing_data <- df[i, , drop = FALSE]
    
    # Fit candidate model.
    
    cv_model <- lm(
      formula,
      data = training_data
    )
    
    # Predict the excluded observation.
    
    prediction <- as.numeric(
      predict(
        cv_model,
        newdata = testing_data
      )
    )
    
    # Back-transform predictions to inches.
    
    if (transformation == "log") {
      
      # Pooled smearing correction to estimate
      # the mean response on the original scale.
      
      smearing_factor <- mean(
        exp(residuals(cv_model))
      )
      
      prediction <-
        exp(prediction) * smearing_factor
      
    } else if (transformation == "sqrt") {
      
      # Approximate bias correction for
      # square-root back-transformation.
      
      prediction <-
        prediction^2 +
        mean(residuals(cv_model)^2)
      
    }
    
    predictions[i] <- prediction
    
  }
  
  # Calculate prediction errors.
  
  errors <- df$Distance - predictions
  
  # Create observation-level results.
  
  prediction_details <- data.frame(
    Model = name,
    Trial = df$Trial,
    Actual = df$Distance,
    Predicted = predictions,
    Error = errors,
    Absolute_Error = abs(errors),
    Squared_Error = errors^2
  )
  
  # Calculate model performance metrics.
  
  metrics <- data.frame(
    Model = name,
    RMSE = sqrt(mean(errors^2)),
    MAE = mean(abs(errors)),
    Mean_Error = mean(errors)
  )
  
  return(
    list(
      Metrics = metrics,
      Predictions = prediction_details
    )
  )
  
}

# Perform LOOCV for each candidate model.

cv_original <- loocv(
  Distance ~ A * B * C,
  "none",
  "M1: Original"
)

cv_replicate <- loocv(
  Distance ~ A * B * C + Replicate,
  "none",
  "M2: Replicate"
)

cv_log <- loocv(
  log(Distance) ~ A * B * C,
  "log",
  "M3: Log"
)

cv_sqrt <- loocv(
  sqrt(Distance) ~ A * B * C,
  "sqrt",
  "M4: Square Root"
)

# Combine cross-validation performance metrics.

cv_results <- bind_rows(
  cv_original$Metrics,
  cv_replicate$Metrics,
  cv_log$Metrics,
  cv_sqrt$Metrics
) %>%
  arrange(RMSE)

# Combine individual cross-validation predictions.

cv_predictions <- bind_rows(
  cv_original$Predictions,
  cv_replicate$Predictions,
  cv_log$Predictions,
  cv_sqrt$Predictions
)

cat("\n================================\n")
cat("CROSS-VALIDATION RESULTS\n")
cat("================================\n")

print(cv_results)

write.csv(
  cv_results,
  "results/cross_validation.csv",
  row.names = FALSE
)

write.csv(
  cv_predictions,
  "results/cross_validation_predictions.csv",
  row.names = FALSE
)

# Note:
# The replicate model's LOOCV performance applies
# to predictions within existing replicate groups.
# It does not independently validate predictions
# for an entirely new replicate.
#
# The back-transformation corrections assume
# pooled transformed-scale error behavior.


# 11. Cross-Validation Performance Figure ----

cv_plot_data <- cv_results %>%
  select(Model, RMSE, MAE) %>%
  tidyr::pivot_longer(
    cols = c(RMSE, MAE),
    names_to = "Metric",
    values_to = "Error"
  )

cv_plot <- ggplot(
  cv_plot_data,
  aes(
    x = Model,
    y = Error,
    fill = Metric
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.2f", Error)),
    position = position_dodge(width = 0.8),
    vjust = -0.4,
    size = 3.8
  ) +
  scale_fill_manual(
    values = c(
      "RMSE" = "steelblue",
      "MAE" = "darkorange"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Cross-Validation Model Performance",
    subtitle = "Leave-One-Out Cross-Validation",
    x = "Candidate Model",
    y = "Prediction Error (inches)",
    fill = "Error Metric",
    caption = paste(
      "Lower RMSE and MAE indicate",
      "better cross-validated predictive accuracy."
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_text(
      angle = 15,
      hjust = 1
    )
  )

print(cv_plot)

ggsave(
  "figures/cross_validation_comparison.png",
  plot = cv_plot,
  width = 11,
  height = 6,
  dpi = 300
)


# 12. Actual Versus Predicted Figure ----

prediction_plot <- ggplot(
  cv_predictions,
  aes(x = Actual, y = Predicted)
) +
  geom_point(
    color = "steelblue",
    size = 2.5,
    alpha = 0.8
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ Model,
    ncol = 2
  ) +
  coord_equal() +
  labs(
    title = "Cross-Validated Predictions",
    subtitle = "Actual Versus Predicted Projectile Distance",
    x = "Actual Distance (inches)",
    y = "Predicted Distance (inches)",
    caption = paste(
      "The red dashed line represents",
      "perfect prediction."
    )
  ) +
  theme_minimal(base_size = 13)

print(prediction_plot)

ggsave(
  "figures/actual_vs_predicted.png",
  plot = prediction_plot,
  width = 10,
  height = 9,
  dpi = 300
)


# 13. Combined Model Selection Table ----

# Combine assumption diagnostics and
# cross-validation results into one table.

selection_table <- model_comparison %>%
  left_join(
    cv_results,
    by = "Model"
  ) %>%
  arrange(RMSE)

cat("\n================================\n")
cat("COMBINED MODEL SELECTION TABLE\n")
cat("================================\n")

print(as.data.frame(selection_table))

write.csv(
  selection_table,
  "results/model_selection_summary.csv",
  row.names = FALSE
)

# Model selection should consider:
#
# 1. Statistical assumptions
# 2. Predictive accuracy
# 3. Model interpretability
# 4. Experimental design
# 5. Whether replicate is a meaningful block
# 6. Model complexity
#
# Do not automatically select a model solely
# because it has the highest R-squared,
# highest assumption-test p-values,
# or lowest cross-validation RMSE.


# 14. Final Model Comparison Summary ----

cat("\n================================\n")
cat("MODEL COMPARISON COMPLETE\n")
cat("================================\n")

cat("Observations analyzed:",
    nrow(df), "\n")

cat("Candidate models evaluated:",
    nrow(model_comparison), "\n")

cat("Replicate effect p-value:",
    replicate_pvalue, "\n")

cat("Percentage reduction in SSE:",
    round(SSE_reduction, 2), "%\n")

cat("Optimal Box-Cox lambda:",
    optimal_lambda, "\n")

cat("Lambda confidence interval:",
    lambda_lower, "to", lambda_upper, "\n")

cat("Original response supported:",
    original_supported, "\n")

cat("Log transformation supported:",
    log_supported, "\n")

cat("Square-root transformation supported:",
    sqrt_supported, "\n")

cat("Lowest cross-validation RMSE model:",
    cv_results$Model[1], "\n")

cat("Lowest cross-validation RMSE:",
    round(cv_results$RMSE[1], 4),
    "inches\n")

cat("Lowest cross-validation MAE model:",
    cv_results$Model[which.min(cv_results$MAE)],
    "\n")

cat("================================\n")

print(as.data.frame(model_comparison))

print(cv_results)


# 15. Verify Generated Output Files ----

expected_results <- c(
  "results/replicate_model_comparison.csv",
  "results/replicate_model_coefficients.csv",
  "results/boxcox_summary.csv",
  "results/model_comparison.csv",
  "results/cross_validation.csv",
  "results/cross_validation_predictions.csv",
  "results/model_selection_summary.csv"
)

expected_figures <- c(
  "figures/boxcox_analysis.png",
  "figures/model_comparison.png",
  "figures/model_qq_comparison.png",
  "figures/cross_validation_comparison.png",
  "figures/actual_vs_predicted.png"
)

stopifnot(all(file.exists(expected_results)))

stopifnot(all(file.exists(expected_figures)))

cat("\n================================\n")
cat("PHASE 5 SUCCESSFULLY COMPLETED\n")
cat("================================\n")

cat("Results tables generated:",
    length(expected_results), "\n")

cat("Figures generated:",
    length(expected_figures), "\n")

cat("Total output files:",
    length(expected_results) +
      length(expected_figures), "\n")

cat("================================\n")

cat("\nFinal model selection requires interpretation",
    "of the generated results.\n")

# 16. Combined Transformation and Replicate Models ----

# Construct two additional candidate models.

model_log_replicate <- lm(
  log(Distance) ~ A * B * C + Replicate,
  data = df,
  y = TRUE,
  qr = TRUE
)

model_sqrt_replicate <- lm(
  sqrt(Distance) ~ A * B * C + Replicate,
  data = df,
  y = TRUE,
  qr = TRUE
)


# 17. Replicate-Adjusted Box-Cox Analysis ----

boxcox_adjusted <- MASS::boxcox(
  model_replicate,
  lambda = seq(-2, 2, by = 0.01),
  plotit = FALSE
)

adjusted_lambda <- boxcox_adjusted$x[
  which.max(boxcox_adjusted$y)
]

adjusted_cutoff <- max(boxcox_adjusted$y) -
  qchisq(0.95, df = 1) / 2

adjusted_interval <- range(
  boxcox_adjusted$x[
    boxcox_adjusted$y >= adjusted_cutoff
  ]
)

adjusted_boxcox_summary <- data.frame(
  Optimal_Lambda = adjusted_lambda,
  CI_Lower = adjusted_interval[1],
  CI_Upper = adjusted_interval[2]
)

print(adjusted_boxcox_summary)

write.csv(
  adjusted_boxcox_summary,
  "results/boxcox_replicate_summary.csv",
  row.names = FALSE
)

png(
  "figures/boxcox_replicate.png",
  width = 2400,
  height = 1600,
  res = 250
)

plot(
  boxcox_adjusted$x,
  boxcox_adjusted$y,
  type = "l",
  lwd = 2,
  col = "steelblue",
  xlab = "Lambda",
  ylab = "Profile Log-Likelihood",
  main = "Box-Cox Analysis with Replicate Effect"
)

abline(h = adjusted_cutoff, lty = 2)
abline(v = adjusted_lambda, col = "red", lwd = 2)
abline(v = adjusted_interval, col = "darkgreen", lty = 2)

dev.off()


# 18. Evaluate Additional Model Diagnostics ----

additional_comparison <- bind_rows(
  
  evaluate_model(
    model_log_replicate,
    "M5: Log + Replicate",
    "Log inches"
  ),
  
  evaluate_model(
    model_sqrt_replicate,
    "M6: Sqrt + Replicate",
    "Square root inches"
  )
  
)

extended_comparison <- bind_rows(
  model_comparison,
  additional_comparison
)

print(as.data.frame(extended_comparison))


# 19. Cross-Validate Additional Models ----

cv_log_replicate <- loocv(
  log(Distance) ~ A * B * C + Replicate,
  "log",
  "M5: Log + Replicate"
)

cv_sqrt_replicate <- loocv(
  sqrt(Distance) ~ A * B * C + Replicate,
  "sqrt",
  "M6: Sqrt + Replicate"
)

extended_cv <- bind_rows(
  cv_results,
  cv_log_replicate$Metrics,
  cv_sqrt_replicate$Metrics
) %>%
  arrange(RMSE)

print(extended_cv)


# 20. Extended Model Selection Table ----

extended_selection <- extended_comparison %>%
  left_join(
    extended_cv,
    by = "Model"
  ) %>%
  arrange(RMSE)

print(as.data.frame(extended_selection))

write.csv(
  extended_selection,
  "results/extended_model_selection.csv",
  row.names = FALSE
)


# 21. Extended Cross-Validation Figure ----

extended_plot_data <- extended_cv %>%
  dplyr::select(Model, RMSE, MAE) %>%
  tidyr::pivot_longer(
    cols = c(RMSE, MAE),
    names_to = "Metric",
    values_to = "Error"
  )

extended_cv_plot <- ggplot(
  extended_plot_data,
  aes(x = Model, y = Error, fill = Metric)
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.2f", Error)),
    position = position_dodge(width = 0.8),
    vjust = -0.4,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "RMSE" = "steelblue",
      "MAE" = "darkorange"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Extended Model Comparison",
    subtitle = "Six Candidate Regression Models",
    x = "Candidate Model",
    y = "Cross-Validated Error (inches)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_text(
      angle = 25,
      hjust = 1
    )
  )

print(extended_cv_plot)

ggsave(
  "figures/extended_model_comparison.png",
  plot = extended_cv_plot,
  width = 12,
  height = 7,
  dpi = 300
)


# 22. Extended Diagnostic Plots ----

extended_diagnostics <- bind_rows(
  
  comparison_data,
  
  create_diagnostic_data(
    model_log_replicate,
    "M5: Log + Replicate"
  ),
  
  create_diagnostic_data(
    model_sqrt_replicate,
    "M6: Sqrt + Replicate"
  )
  
)

extended_scale_plot <- ggplot(
  extended_diagnostics,
  aes(
    x = Fitted,
    y = sqrt(abs(Standardized_Residual))
  )
) +
  geom_point(color = "steelblue", size = 2) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    color = "red"
  ) +
  facet_wrap(
    ~ Model,
    scales = "free_x",
    ncol = 2
  ) +
  labs(
    title = "Extended Scale-Location Comparison",
    x = "Fitted Response (Model Scale)",
    y = "Square Root of Absolute Standardized Residual"
  ) +
  theme_minimal(base_size = 12)

print(extended_scale_plot)

ggsave(
  "figures/extended_scale_location.png",
  plot = extended_scale_plot,
  width = 11,
  height = 12,
  dpi = 300
)


# 23. Extended Normal Q-Q Comparison ----

extended_qq_plot <- ggplot(
  extended_diagnostics,
  aes(sample = Standardized_Residual)
) +
  stat_qq(color = "steelblue", size = 2) +
  stat_qq_line(color = "red") +
  facet_wrap(~ Model, ncol = 2) +
  labs(
    title = "Extended Normality Comparison",
    x = "Theoretical Quantiles",
    y = "Standardized Residuals"
  ) +
  theme_minimal(base_size = 12)

print(extended_qq_plot)

ggsave(
  "figures/extended_qq_comparison.png",
  plot = extended_qq_plot,
  width = 11,
  height = 12,
  dpi = 300
)


# 24. Extended Model Selection Summary ----

cat("\n================================\n")
cat("EXTENDED MODEL COMPARISON COMPLETE\n")
cat("================================\n")

cat("Candidate models evaluated:",
    nrow(extended_selection), "\n")

cat("Best cross-validation RMSE model:",
    extended_cv$Model[1], "\n")

cat("Best cross-validation RMSE:",
    extended_cv$RMSE[1], "inches\n")

cat("Replicate-adjusted Box-Cox lambda:",
    adjusted_lambda, "\n")

cat("Adjusted lambda confidence interval:",
    adjusted_interval[1], "to",
    adjusted_interval[2], "\n")

print(as.data.frame(extended_selection))

cat("================================\n")

