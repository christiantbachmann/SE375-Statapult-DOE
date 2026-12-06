
# ============================================================
# SE375: Statistics for Engineers
# Design of Experiments Project
# Script: 07_target_analysis.R
# Purpose: Evaluate treatment configurations relative
#          to an assigned target distance
# ============================================================


# 1. User Adjustable Parameters ----

# CHANGE THESE VALUES IF NECESSARY

target_distance <- 80

target_tolerance <- 5

additional_tolerances <- c(2, 5, 10, 15)

alpha <- 0.05

simulation_count <- 20000

random_seed <- 375


# 2. Load Required Libraries ----

library(dplyr)
library(ggplot2)
library(tidyr)

set.seed(random_seed)

stopifnot(target_distance > 0)
stopifnot(target_tolerance > 0)
stopifnot(all(additional_tolerances > 0))

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


# 3. Import and Validate Cleaned Data ----

df <- read.csv("data/cleaned_data.csv")

df <- df %>%
  mutate(
    Hook = factor(
      Hook,
      levels = c("#1", "#5")
    ),
    
    Stop = factor(
      Stop,
      levels = c("#3", "#5")
    ),
    
    Arm = factor(
      Arm,
      levels = c(25, 45)
    ),
    
    Replicate = factor(Replicate),
    
    A = ifelse(Hook == "#1", -1, 1),
    
    B = ifelse(Stop == "#3", -1, 1),
    
    C = ifelse(Arm == "25", -1, 1),
    
    Treatment = interaction(
      Hook,
      Stop,
      Arm
    )
  )

stopifnot(nrow(df) == 32)

stopifnot(all(df$Distance > 0))

stopifnot(
  !anyNA(
    df[, c(
      "Hook",
      "Stop",
      "Arm",
      "Replicate",
      "A",
      "B",
      "C",
      "Distance"
    )]
  )
)

stopifnot(
  all(
    table(
      df$Treatment,
      df$Replicate
    ) == 1
  )
)

cat("\nDATA VALIDATION COMPLETE\n")

cat("Target distance:",
    target_distance, "inches\n")

cat("Target tolerance: +/-",
    target_tolerance, "inches\n")


# 4. Reconstruct Final Regression Model ----

final_model <- lm(
  sqrt(Distance) ~ A * B * C + Replicate,
  data = df
)

residual_variance <- sigma(final_model)^2

residual_sd <- sigma(final_model)

error_df <- df.residual(final_model)

cat("\nFINAL MODEL SUMMARY\n")

print(summary(final_model))


# 5. Construct Prediction Grid ----

prediction_grid <- expand.grid(
  Hook = levels(df$Hook),
  
  Stop = levels(df$Stop),
  
  Arm = levels(df$Arm),
  
  Replicate = levels(df$Replicate),
  
  stringsAsFactors = FALSE
)

prediction_grid <- prediction_grid %>%
  mutate(
    Hook = factor(
      Hook,
      levels = levels(df$Hook)
    ),
    
    Stop = factor(
      Stop,
      levels = levels(df$Stop)
    ),
    
    Arm = factor(
      Arm,
      levels = levels(df$Arm)
    ),
    
    Replicate = factor(
      Replicate,
      levels = levels(df$Replicate)
    ),
    
    A = ifelse(Hook == "#1", -1, 1),
    
    B = ifelse(Stop == "#3", -1, 1),
    
    C = ifelse(Arm == "25", -1, 1),
    
    Treatment_Key = paste(
      Hook,
      Stop,
      Arm,
      sep = " | "
    )
  )


# 6. Generate Conditional Predictions ----

prediction_grid$Predicted_Sqrt <-
  predict(
    final_model,
    newdata = prediction_grid
  )

prediction_grid <- prediction_grid %>%
  mutate(
    
    # Expected distance after back-transformation
    
    Predicted_Distance =
      Predicted_Sqrt^2 +
      residual_variance,
    
    # Variance of squared normal random variable
    
    Predicted_Variance =
      2 * residual_variance^2 +
      4 * Predicted_Sqrt^2 *
      residual_variance,
    
    Predicted_SD =
      sqrt(Predicted_Variance),
    
    Signed_Target_Error =
      Predicted_Distance -
      target_distance,
    
    Absolute_Target_Error =
      abs(Signed_Target_Error),
    
    # Expected squared error combines
    # accuracy and precision
    
    Expected_Squared_Error =
      Predicted_Variance +
      Signed_Target_Error^2,
    
    Expected_Target_RMSE =
      sqrt(Expected_Squared_Error)
  )


# 7. Probability of Hitting Target ----

# Under the fitted model:
#
# sqrt(Distance) follows an approximately
# normal distribution.
#
# Squaring this variable gives a scaled
# noncentral chi-square distribution.
#
# This accounts for the nonlinear
# back-transformation.

target_probability <- function(
    mu,
    sigma,
    target,
    tolerance
) {
  
  lower <- max(0, target - tolerance)
  
  upper <- target + tolerance
  
  probability <-
    pchisq(
      upper / sigma^2,
      df = 1,
      ncp = (mu / sigma)^2
    ) -
    
    pchisq(
      lower / sigma^2,
      df = 1,
      ncp = (mu / sigma)^2
    )
  
  return(probability)
}

prediction_grid$Hit_Probability <-
  target_probability(
    mu = prediction_grid$Predicted_Sqrt,
    sigma = residual_sd,
    target = target_distance,
    tolerance = target_tolerance
  )


# 8. Conditional Prediction Intervals ----

sqrt_prediction_intervals <- predict(
  final_model,
  newdata = prediction_grid,
  interval = "prediction",
  level = 1 - alpha
)

prediction_grid$PI_Lower <- ifelse(
  sqrt_prediction_intervals[, "lwr"] <= 0 &
    sqrt_prediction_intervals[, "upr"] >= 0,
  
  0,
  
  pmin(
    sqrt_prediction_intervals[, "lwr"]^2,
    sqrt_prediction_intervals[, "upr"]^2
  )
)

prediction_grid$PI_Upper <- pmax(
  sqrt_prediction_intervals[, "lwr"]^2,
  sqrt_prediction_intervals[, "upr"]^2
)


# 9. Replicate-Averaged Treatment Analysis ----

# Equal weighting is assigned to the four
# observed replicate groups.
#
# Total variance includes both within-group
# variation and between-group variation.

target_analysis <- prediction_grid %>%
  group_by(
    Hook,
    Stop,
    Arm,
    Treatment_Key
  ) %>%
  summarise(
    
    Mean_Prediction =
      mean(Predicted_Distance),
    
    Minimum_Replicate_Prediction =
      min(Predicted_Distance),
    
    Maximum_Replicate_Prediction =
      max(Predicted_Distance),
    
    Within_Replicate_Variance =
      mean(Predicted_Variance),
    
    Between_Replicate_Variance =
      mean(
        (
          Predicted_Distance -
            mean(Predicted_Distance)
        )^2
      ),
    
    Expected_Squared_Error =
      mean(Expected_Squared_Error),
    
    Worst_Replicate_Hit_Probability =
      min(Hit_Probability),
    
    Best_Replicate_Hit_Probability =
      max(Hit_Probability),
    
    Hit_Probability =
      mean(Hit_Probability),
    
    .groups = "drop"
  ) %>%
  mutate(
    
    Predicted_Distance =
      Mean_Prediction,
    
    Total_Predicted_Variance =
      Within_Replicate_Variance +
      Between_Replicate_Variance,
    
    Total_Predicted_SD =
      sqrt(Total_Predicted_Variance),
    
    Signed_Target_Error =
      Predicted_Distance -
      target_distance,
    
    Absolute_Target_Error =
      abs(Signed_Target_Error),
    
    Expected_Target_RMSE =
      sqrt(Expected_Squared_Error),
    
    Hit_Percent =
      100 * Hit_Probability,
    
    Worst_Replicate_Hit_Percent =
      100 * Worst_Replicate_Hit_Probability,
    
    Best_Replicate_Hit_Percent =
      100 * Best_Replicate_Hit_Probability
  )


# 10. Calculate Observed Treatment Performance ----

observed_performance <- df %>%
  group_by(
    Hook,
    Stop,
    Arm
  ) %>%
  summarise(
    
    Observations = n(),
    
    Observed_Mean =
      mean(Distance),
    
    Observed_SD =
      sd(Distance),
    
    Observed_Minimum =
      min(Distance),
    
    Observed_Maximum =
      max(Distance),
    
    Observed_MAE =
      mean(
        abs(Distance - target_distance)
      ),
    
    Observed_Target_RMSE =
      sqrt(
        mean(
          (Distance - target_distance)^2
        )
      ),
    
    Observed_Hits =
      sum(
        abs(Distance - target_distance)
        <= target_tolerance
      ),
    
    Observed_Hit_Percent =
      100 * Observed_Hits / n(),
    
    .groups = "drop"
  )

target_analysis <- target_analysis %>%
  left_join(
    observed_performance,
    by = c("Hook", "Stop", "Arm")
  )


# 11. Rank Treatment Configurations ----

# No arbitrary weighted composite score
# is used.
#
# Each engineering objective receives
# its own independent ranking.

target_analysis <- target_analysis %>%
  mutate(
    
    Accuracy_Rank =
      min_rank(Absolute_Target_Error),
    
    Precision_Rank =
      min_rank(Total_Predicted_SD),
    
    Expected_Loss_Rank =
      min_rank(Expected_Squared_Error),
    
    Hit_Probability_Rank =
      min_rank(desc(Hit_Probability)),
    
    Robustness_Rank =
      min_rank(
        desc(Worst_Replicate_Hit_Probability)
      )
  ) %>%
  arrange(
    Expected_Loss_Rank,
    Hit_Probability_Rank
  )

best_accuracy <- target_analysis %>%
  slice_min(
    Absolute_Target_Error,
    n = 1,
    with_ties = FALSE
  )

best_expected_loss <- target_analysis %>%
  slice_min(
    Expected_Squared_Error,
    n = 1,
    with_ties = FALSE
  )

best_hit_probability <- target_analysis %>%
  slice_max(
    Hit_Probability,
    n = 1,
    with_ties = FALSE
  )

best_robustness <- target_analysis %>%
  slice_max(
    Worst_Replicate_Hit_Probability,
    n = 1,
    with_ties = FALSE
  )


# 12. Tolerance Sensitivity Analysis ----

tolerance_values <- sort(
  unique(
    c(
      additional_tolerances,
      target_tolerance
    )
  )
)

tolerance_analysis <- bind_rows(
  
  lapply(
    tolerance_values,
    
    function(tol) {
      
      prediction_grid %>%
        mutate(
          
          Tolerance = tol,
          
          Probability =
            target_probability(
              mu = Predicted_Sqrt,
              sigma = residual_sd,
              target = target_distance,
              tolerance = tol
            )
        ) %>%
        group_by(
          Hook,
          Stop,
          Arm,
          Treatment_Key,
          Tolerance
        ) %>%
        summarise(
          
          Hit_Probability =
            mean(Probability),
          
          Worst_Replicate_Probability =
            min(Probability),
          
          .groups = "drop"
        ) %>%
        mutate(
          
          Hit_Percent =
            100 * Hit_Probability
        )
    }
  )
)

tolerance_analysis <- tolerance_analysis %>%
  group_by(Tolerance) %>%
  mutate(
    Rank = min_rank(desc(Hit_Probability))
  ) %>%
  ungroup()

tolerance_winners <- tolerance_analysis %>%
  group_by(Tolerance) %>%
  slice_max(
    Hit_Probability,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()


# 13. Predictive Simulation ----

# Simulate future individual launches.
#
# Coefficient uncertainty is incorporated
# through multivariate t draws.
#
# Residual variance uncertainty is incorporated
# using scaled inverse chi-square draws.
#
# Replicate groups are sampled equally.
#
# Results are conditional on the four
# observed replicate groups.

set.seed(random_seed)

X_grid <- model.matrix(
  delete.response(terms(final_model)),
  data = prediction_grid,
  contrasts.arg = final_model$contrasts,
  xlev = final_model$xlevels
)

beta_hat <- coef(final_model)

cov_beta <- vcov(final_model)

p <- length(beta_hat)

variance_draws <-
  error_df * residual_variance /
  rchisq(
    simulation_count,
    df = error_df
  )

standard_draws <- matrix(
  rnorm(simulation_count * p),
  nrow = simulation_count,
  ncol = p
)

coefficient_deviations <-
  standard_draws %*% chol(cov_beta)

coefficient_deviations <- sweep(
  coefficient_deviations,
  1,
  sqrt(
    variance_draws /
      residual_variance
  ),
  "*"
)

beta_draws <- sweep(
  coefficient_deviations,
  2,
  beta_hat,
  "+"
)

treatment_keys <- unique(
  prediction_grid$Treatment_Key
)

simulation_data <- bind_rows(
  
  lapply(
    
    treatment_keys,
    
    function(key) {
      
      rows <- which(
        prediction_grid$Treatment_Key == key
      )
      
      sampled_rows <- sample(
        rows,
        size = simulation_count,
        replace = TRUE
      )
      
      sampled_X <- X_grid[
        sampled_rows,
        ,
        drop = FALSE
      ]
      
      simulated_mu <- rowSums(
        sampled_X * beta_draws
      )
      
      simulated_sqrt <-
        simulated_mu +
        rnorm(
          simulation_count,
          mean = 0,
          sd = sqrt(variance_draws)
        )
      
      simulated_distance <-
        simulated_sqrt^2
      
      data.frame(
        
        Treatment_Key = key,
        
        Simulated_Distance =
          simulated_distance,
        
        Target_Error =
          simulated_distance -
          target_distance
      )
    }
  )
)

simulation_summary <- simulation_data %>%
  group_by(Treatment_Key) %>%
  summarise(
    
    Simulated_Mean =
      mean(Simulated_Distance),
    
    Simulated_SD =
      sd(Simulated_Distance),
    
    Simulated_Median =
      median(Simulated_Distance),
    
    Predictive_Lower =
      quantile(
        Simulated_Distance,
        alpha / 2
      ),
    
    Predictive_Upper =
      quantile(
        Simulated_Distance,
        1 - alpha / 2
      ),
    
    Simulated_MAE =
      mean(abs(Target_Error)),
    
    Simulated_Target_RMSE =
      sqrt(mean(Target_Error^2)),
    
    Simulated_Hit_Percent =
      100 * mean(
        abs(Target_Error) <=
          target_tolerance
      ),
    
    .groups = "drop"
  )

target_analysis <- target_analysis %>%
  left_join(
    simulation_summary,
    by = "Treatment_Key"
  )


# 14. Configure Plot Theme ----

project_theme <- theme_minimal(
  base_size = 13
) +
  theme(
    
    plot.title =
      element_text(
        size = 17,
        face = "bold"
      ),
    
    plot.subtitle =
      element_text(size = 12),
    
    panel.grid.minor =
      element_blank(),
    
    legend.position = "bottom"
  )

target_subtitle <- paste0(
  "Target = ",
  target_distance,
  " inches | Tolerance = +/- ",
  target_tolerance,
  " inches"
)


# 15. Plot Predicted Distances vs Target ----

p_target_distance <- ggplot(
  
  target_analysis,
  
  aes(
    x = Predicted_Distance,
    
    y = reorder(
      Treatment_Key,
      Predicted_Distance
    )
  )
) +
  
  annotate(
    "rect",
    
    xmin = max(
      0,
      target_distance -
        target_tolerance
    ),
    
    xmax = target_distance +
      target_tolerance,
    
    ymin = -Inf,
    
    ymax = Inf,
    
    fill = "darkseagreen3",
    
    alpha = 0.25
  ) +
  
  geom_col(
    fill = "steelblue",
    width = 0.65
  ) +
  
  geom_vline(
    xintercept = target_distance,
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  
  geom_text(
    aes(
      label = sprintf(
        "%.1f",
        Predicted_Distance
      )
    ),
    hjust = -0.15,
    size = 3.8
  ) +
  
  scale_x_continuous(
    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +
  
  labs(
    title =
      "Predicted Treatment Distances vs Target",
    
    subtitle = target_subtitle,
    
    x = "Predicted Distance (inches)",
    
    y = "Hook | Stop | Arm",
    
    caption =
      "Green region represents acceptable target tolerance."
  ) +
  
  project_theme

print(p_target_distance)

ggsave(
  "figures/07_target_distance_comparison.png",
  p_target_distance,
  width = 11,
  height = 7,
  dpi = 300
)


# 16. Plot Expected Target RMSE ----

p_expected_loss <- ggplot(
  
  target_analysis,
  
  aes(
    x = Expected_Target_RMSE,
    
    y = reorder(
      Treatment_Key,
      -Expected_Target_RMSE
    ),
    
    fill = Expected_Loss_Rank == 1
  )
) +
  
  geom_col(width = 0.65) +
  
  geom_text(
    aes(
      label = sprintf(
        "%.2f",
        Expected_Target_RMSE
      )
    ),
    hjust = -0.15,
    size = 3.8
  ) +
  
  scale_fill_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "seagreen4"
    ),
    guide = "none"
  ) +
  
  scale_x_continuous(
    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +
  
  labs(
    
    title =
      "Expected Error Relative to Target",
    
    subtitle = target_subtitle,
    
    x =
      "Expected Target RMSE (inches)",
    
    y = "Hook | Stop | Arm",
    
    caption =
      "Lower values indicate a better combination of accuracy and precision."
  ) +
  
  project_theme

print(p_expected_loss)

ggsave(
  "figures/07_expected_target_error.png",
  p_expected_loss,
  width = 11,
  height = 7,
  dpi = 300
)


# 17. Plot Probability of Hitting Target ----

p_hit_probability <- ggplot(
  
  target_analysis,
  
  aes(
    
    x = Hit_Percent,
    
    y = reorder(
      Treatment_Key,
      Hit_Percent
    ),
    
    fill = Hit_Probability_Rank == 1
  )
) +
  
  geom_col(width = 0.65) +
  
  geom_text(
    aes(
      label = sprintf(
        "%.1f%%",
        Hit_Percent
      )
    ),
    hjust = -0.15,
    size = 3.8
  ) +
  
  scale_fill_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "seagreen4"
    ),
    guide = "none"
  ) +
  
  scale_x_continuous(
    limits = c(0, 110),
    
    breaks = seq(0, 100, 20)
  ) +
  
  labs(
    
    title =
      "Probability of Achieving Target Distance",
    
    subtitle = target_subtitle,
    
    x =
      "Estimated Hit Probability (%)",
    
    y = "Hook | Stop | Arm",
    
    caption =
      "Probabilities are model-based and averaged over observed replicate groups."
  ) +
  
  project_theme

print(p_hit_probability)

ggsave(
  "figures/07_target_hit_probability.png",
  p_hit_probability,
  width = 11,
  height = 7,
  dpi = 300
)


# 18. Plot Accuracy vs Precision ----

p_accuracy_precision <- ggplot(
  
  target_analysis,
  
  aes(
    
    x = Absolute_Target_Error,
    
    y = Total_Predicted_SD,
    
    color = Expected_Loss_Rank == 1
  )
) +
  
  geom_point(size = 4) +
  
  geom_text(
    aes(label = Treatment_Key),
    
    nudge_y = 0.5,
    
    check_overlap = TRUE,
    
    size = 3.4,
    
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "seagreen4"
    ),
    guide = "none"
  ) +
  
  scale_y_continuous(
    expand = expansion(
      mult = c(0.1, 0.2)
    )
  ) +
  
  labs(
    
    title =
      "Accuracy and Precision Tradeoff",
    
    subtitle = target_subtitle,
    
    x =
      "Absolute Mean Target Error (inches)",
    
    y =
      "Predicted Standard Deviation (inches)",
    
    caption =
      "Configurations closer to the lower-left corner have lower bias and variability."
  ) +
  
  project_theme

print(p_accuracy_precision)

ggsave(
  "figures/07_accuracy_precision_tradeoff.png",
  p_accuracy_precision,
  width = 11,
  height = 7,
  dpi = 300
)


# 19. Plot Tolerance Sensitivity ----

p_tolerance <- ggplot(
  
  tolerance_analysis,
  
  aes(
    
    x = Tolerance,
    
    y = Hit_Percent,
    
    color = Treatment_Key,
    
    group = Treatment_Key
  )
) +
  
  geom_line(linewidth = 1) +
  
  geom_point(size = 2.5) +
  
  geom_vline(
    
    xintercept = target_tolerance,
    
    linetype = "dashed",
    
    color = "gray40"
  ) +
  
  scale_x_continuous(
    breaks = tolerance_values
  ) +
  
  scale_y_continuous(
    limits = c(0, 100)
  ) +
  
  labs(
    
    title =
      "Sensitivity to Target Tolerance",
    
    subtitle = paste(
      "Target distance:",
      target_distance,
      "inches"
    ),
    
    x = "Tolerance (+/- inches)",
    
    y = "Estimated Hit Probability (%)",
    
    color = "Hook | Stop | Arm"
  ) +
  
  project_theme

print(p_tolerance)

ggsave(
  "figures/07_tolerance_sensitivity.png",
  p_tolerance,
  width = 11,
  height = 7,
  dpi = 300
)


# 20. Plot Replicate Sensitivity ----

p_replicate <- ggplot(
  
  prediction_grid,
  
  aes(
    
    x = Replicate,
    
    y = Treatment_Key,
    
    fill = 100 * Hit_Probability
  )
) +
  
  geom_tile(
    color = "white",
    linewidth = 0.7
  ) +
  
  geom_text(
    
    aes(
      label = sprintf(
        "%.1f%%",
        100 * Hit_Probability
      )
    ),
    
    size = 3.7
  ) +
  
  scale_fill_gradient(
    
    low = "white",
    
    high = "steelblue",
    
    limits = c(0, 100)
  ) +
  
  labs(
    
    title =
      "Target Performance by Replicate",
    
    subtitle = target_subtitle,
    
    x = "Replicate Group",
    
    y = "Hook | Stop | Arm",
    
    fill = "Hit Probability (%)"
  ) +
  
  project_theme

print(p_replicate)

ggsave(
  "figures/07_replicate_sensitivity.png",
  p_replicate,
  width = 11,
  height = 7,
  dpi = 300
)


# 21. Plot Predictive Distributions ----

p_distribution <- ggplot(
  
  simulation_data,
  
  aes(x = Simulated_Distance)
) +
  
  annotate(
    
    "rect",
    
    xmin = max(
      0,
      target_distance -
        target_tolerance
    ),
    
    xmax = target_distance +
      target_tolerance,
    
    ymin = -Inf,
    
    ymax = Inf,
    
    fill = "darkseagreen3",
    
    alpha = 0.3
  ) +
  
  geom_density(
    
    fill = "steelblue",
    
    alpha = 0.5,
    
    linewidth = 0.7
  ) +
  
  geom_vline(
    
    xintercept = target_distance,
    
    color = "red",
    
    linetype = "dashed",
    
    linewidth = 0.8
  ) +
  
  facet_wrap(
    ~ Treatment_Key,
    ncol = 2
  ) +
  
  labs(
    
    title =
      "Predictive Distributions by Treatment",
    
    subtitle = target_subtitle,
    
    x = "Future Distance (inches)",
    
    y = "Probability Density",
    
    caption =
      "Simulations incorporate coefficient and residual variance uncertainty."
  ) +
  
  project_theme

print(p_distribution)

ggsave(
  "figures/07_predictive_distributions.png",
  p_distribution,
  width = 12,
  height = 10,
  dpi = 300
)


# 22. Plot Predictive Intervals ----

p_predictive_intervals <- ggplot(
  
  target_analysis,
  
  aes(
    
    x = Simulated_Mean,
    
    y = reorder(
      Treatment_Key,
      Simulated_Mean
    )
  )
) +
  
  annotate(
    
    "rect",
    
    xmin = max(
      0,
      target_distance -
        target_tolerance
    ),
    
    xmax = target_distance +
      target_tolerance,
    
    ymin = -Inf,
    
    ymax = Inf,
    
    fill = "darkseagreen3",
    
    alpha = 0.25
  ) +
  
  geom_errorbar(
    
    aes(
      
      xmin = Predictive_Lower,
      
      xmax = Predictive_Upper
    ),
    
    orientation = "y",
    
    width = 0.2,
    
    color = "steelblue",
    
    linewidth = 0.9
  ) +
  
  geom_point(size = 3) +
  
  geom_vline(
    
    xintercept = target_distance,
    
    color = "red",
    
    linetype = "dashed"
  ) +
  
  labs(
    
    title =
      "Future Launch Prediction Intervals",
    
    subtitle = target_subtitle,
    
    x = "Predicted Distance (inches)",
    
    y = "Hook | Stop | Arm",
    
    caption =
      "Intervals describe individual future launches under observed replicate conditions."
  ) +
  
  project_theme

print(p_predictive_intervals)

ggsave(
  "figures/07_predictive_intervals.png",
  p_predictive_intervals,
  width = 11,
  height = 7,
  dpi = 300
)


# 23. Create Decision Summary ----

decision_summary <- bind_rows(
  
  best_accuracy %>%
    mutate(
      Objective =
        "Closest Predicted Mean"
    ),
  
  best_expected_loss %>%
    mutate(
      Objective =
        "Minimum Expected Squared Error"
    ),
  
  best_hit_probability %>%
    mutate(
      Objective =
        "Maximum Target Hit Probability"
    ),
  
  best_robustness %>%
    mutate(
      Objective =
        "Maximum Worst-Replicate Probability"
    )
) %>%
  select(
    
    Objective,
    
    Hook,
    
    Stop,
    
    Arm,
    
    Predicted_Distance,
    
    Absolute_Target_Error,
    
    Total_Predicted_SD,
    
    Expected_Target_RMSE,
    
    Hit_Percent,
    
    Worst_Replicate_Hit_Percent
  )


# 24. Export All Results ----

write.csv(
  
  target_analysis,
  
  "results/target_analysis.csv",
  
  row.names = FALSE
)

write.csv(
  
  prediction_grid,
  
  "results/target_conditional_predictions.csv",
  
  row.names = FALSE
)

write.csv(
  
  tolerance_analysis,
  
  "results/target_tolerance_sensitivity.csv",
  
  row.names = FALSE
)

write.csv(
  
  tolerance_winners,
  
  "results/target_tolerance_winners.csv",
  
  row.names = FALSE
)

write.csv(
  
  simulation_summary,
  
  "results/target_simulation_summary.csv",
  
  row.names = FALSE
)

write.csv(
  
  decision_summary,
  
  "results/target_decision_summary.csv",
  
  row.names = FALSE
)

analysis_parameters <- data.frame(
  
  Target_Distance = target_distance,
  
  Target_Tolerance = target_tolerance,
  
  Alpha = alpha,
  
  Simulation_Count = simulation_count,
  
  Random_Seed = random_seed
)

write.csv(
  
  analysis_parameters,
  
  "results/target_analysis_parameters.csv",
  
  row.names = FALSE
)


# 25. Print Final Results ----

cat(
  "\n========================================\n"
)

cat("TARGET DISTANCE ANALYSIS\n")

cat(
  "========================================\n"
)

cat(
  "Target:",
  target_distance,
  "inches\n"
)

cat(
  "Tolerance: +/-",
  target_tolerance,
  "inches\n"
)

cat("\nTREATMENT PERFORMANCE\n")

print(
  
  as.data.frame(
    
    target_analysis %>%
      select(
        
        Hook,
        
        Stop,
        
        Arm,
        
        Predicted_Distance,
        
        Absolute_Target_Error,
        
        Total_Predicted_SD,
        
        Expected_Target_RMSE,
        
        Hit_Percent,
        
        Worst_Replicate_Hit_Percent,
        
        Expected_Loss_Rank,
        
        Hit_Probability_Rank
      )
  )
)

cat("\nOBSERVED TREATMENT PERFORMANCE\n")

print(
  as.data.frame(observed_performance)
)

cat("\nDECISION SUMMARY\n")

print(
  as.data.frame(decision_summary)
)

cat("\nTOLERANCE SENSITIVITY WINNERS\n")

print(
  as.data.frame(tolerance_winners)
)

cat("\nPREDICTIVE SIMULATION SUMMARY\n")

print(
  as.data.frame(simulation_summary)
)

cat("\nMINIMUM EXPECTED LOSS CONFIGURATION\n")

print(
  
  as.data.frame(
    
    best_expected_loss %>%
      select(
        
        Hook,
        
        Stop,
        
        Arm,
        
        Predicted_Distance,
        
        Absolute_Target_Error,
        
        Total_Predicted_SD,
        
        Expected_Target_RMSE,
        
        Hit_Percent
      )
  )
)

cat("\nMAXIMUM HIT PROBABILITY CONFIGURATION\n")

print(
  
  as.data.frame(
    
    best_hit_probability %>%
      select(
        
        Hook,
        
        Stop,
        
        Arm,
        
        Predicted_Distance,
        
        Hit_Percent,
        
        Worst_Replicate_Hit_Percent
      )
  )
)

cat(
  "\n========================================\n"
)

cat("PHASE 7 COMPLETE\n")

cat("Results saved to results/ directory.\n")

cat("Figures saved to figures/ directory.\n")

cat(
  "========================================\n"
)
