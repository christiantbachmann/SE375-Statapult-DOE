
# SE375 — Statapult Design of Experiments

## Project Information

**Course:** SE375 — Design of Experiments  
**Institution:** United States Military Academy  
**Group Members:** [Christian Bachmann, Derrick Knox, Isaiah Ruiz]  
**Assigned Target Distance:** 80 inches  

## Presentation Video

[[Watch our project presentation]([url](https://usarmywestpoint-my.sharepoint.com/:v:/g/personal/isaiah_ruiz_westpoint_edu/IQCApnbksEgoRL2wQ6D4rpwFASGAu3beJ5uqMdT8payd-yk?e=FNS2L4&nav=eyJyZWZlcnJhbEluZm8iOnsicmVmZXJyYWxBcHAiOiJTdHJlYW1XZWJBcHAiLCJyZWZlcnJhbFZpZXciOiJTaGFyZURpYWxvZy1MaW5rIiwicmVmZXJyYWxBcHBQbGF0Zm9ybSI6IldlYiIsInJlZmVycmFsTW9kZSI6InZpZXcifX0%3D&referrer=Outlook.Web&referrerScenario=email-linkwithembed))]((https://usarmywestpoint-my.sharepoint.com/:v:/g/personal/isaiah_ruiz_westpoint_edu/IQCApnbksEgoRL2wQ6D4rpwFASGAu3beJ5uqMdT8payd-yk?e=FNS2L4&nav=eyJyZWZlcnJhbEluZm8iOnsicmVmZXJyYWxBcHAiOiJTdHJlYW1XZWJBcHAiLCJyZWZlcnJhbFZpZXciOiJTaGFyZURpYWxvZy1MaW5rIiwicmVmZXJyYWxBcHBQbGF0Zm9ybSI6IldlYiIsInJlZmVycmFsTW9kZSI6InZpZXcifX0%3D&referrer=Outlook.Web&referrerScenario=email-linkwithembed))

---

## Executive Summary

The purpose of this project was to conduct a designed experiment to determine how different Statapult configurations influence projectile launch distance and develop a statistical model to identify the configuration most likely to achieve an assigned target distance of 80 inches.

A replicated 2³ full-factorial experiment was conducted using three experimental factors and four replicates, resulting in 32 observations. Exploratory data analysis, factorial analysis of variance (ANOVA), and regression modeling were used to identify significant factors and interactions.

Stop angle was identified as the most influential factor, accounting for approximately 76.40% of the total observed variation in launch distance.

The final selected regression model incorporated a square-root response transformation, factorial interactions, and replicate effects. The model achieved an R² of 96.41%, an adjusted R² of 94.70%, and a cross-validation RMSE of approximately 7.53 inches.

Based on the statistical analysis, the recommended configuration was:

| Factor | Recommended Setting |
|---|---|
| Hook Position | #1 |
| Stop Angle | #3 |
| Arm Angle | 25° |
| Tension Pin | #1 — verify |
| Projectile Type | Dimpled |

The predicted mean launch distance was 84.06 inches. During the Lesson 29 confirmation experiment, the recommended configuration produced an average launch distance of 77.33 inches, resulting in an absolute target error of 2.67 inches.

---

## Table of Contents

1. [Problem Definition](#1-problem-definition)
2. [Experimental Design](#2-experimental-design)
3. [Data Collection and Preparation](#3-data-collection-and-preparation)
4. [Exploratory Data Analysis](#4-exploratory-data-analysis)
5. [Factorial Analysis of Variance](#5-factorial-analysis-of-variance)
6. [Model Development and Selection](#6-model-development-and-selection)
7. [Final Regression Model](#7-final-regression-model)
8. [Target Analysis](#8-target-analysis)
9. [Confirmation Experiment](#9-confirmation-experiment)
10. [Conclusions and Recommendations](#10-conclusions-and-recommendations)
11. [Limitations](#11-limitations)
12. [Repository Structure](#12-repository-structure)
13. [Reproducing the Analysis](#13-reproducing-the-analysis)
14. [References and Documentation](#14-references-and-documentation)

---

## 1. Problem Definition

The Statapult is a mechanical projectile-launching system with several adjustable components that influence the distance traveled by a projectile.

The objective of this experiment was to determine how selected Statapult factors influence launch distance and develop a statistically supported recommendation for achieving an assigned target distance of 80 inches.

### Research Objectives

- Determine which experimental factors significantly influence launch distance.
- Identify significant interactions between experimental factors.
- Quantify the relative contribution of each factor to overall variation.
- Develop a regression model capable of predicting projectile launch distance.
- Evaluate the predictive performance of the selected model.
- Recommend the experimental configuration most likely to achieve the assigned target distance.
- Evaluate the recommendation through a three-launch confirmation experiment.

### Response Variable

The response variable was the horizontal distance traveled by the projectile, measured in inches.

---

## 2. Experimental Design

### 2.1 Full-Factorial Design

A replicated 2³ full-factorial experimental design was used. Three factors were investigated at two levels each, producing eight unique treatment combinations.

Each treatment combination was replicated four times.

$$
N = 2^3(4) = 32
$$

The full-factorial design allowed all main effects, two-factor interactions, and the three-factor interaction to be estimated without aliasing among the investigated factorial effects.

### 2.2 Experimental Factors

| Factor | Description | Low Level (-1) | High Level (+1) |
|---|---|---|---|
| A | Hook Position | #1 | #5 |
| B | Stop Angle | #3 | #5 |
| C | Arm Angle Before Release | 25° | 45° |

### 2.3 Control Variables

The remaining adjustable factors were held constant throughout the experiment to reduce uncontrolled variation.

| Control Variable | Fixed Setting |
|---|---|
| Tension Pin | #1 — verify before submission |
| Projectile Type | Dimpled |

### 2.4 Treatment Combinations

| Treatment | Hook Position | Stop Angle | Arm Angle | Replicates |
|---|---|---|---|---:|
| 1 | #1 | #3 | 25° | 4 |
| 2 | #1 | #3 | 45° | 4 |
| 3 | #1 | #5 | 25° | 4 |
| 4 | #1 | #5 | 45° | 4 |
| 5 | #5 | #3 | 25° | 4 |
| 6 | #5 | #3 | 45° | 4 |
| 7 | #5 | #5 | 25° | 4 |
| 8 | #5 | #5 | 45° | 4 |
| **Total** | | | | **32** |

### 2.5 Design Justification

The full-factorial design was selected because it allowed the individual and combined effects of the experimental factors to be investigated within the 32-observation constraint.

Replication provided an estimate of experimental error and supported statistical hypothesis testing.

The balanced design also ensured that each treatment combination was represented equally in the dataset.

---

## 3. Data Collection and Preparation

The experimental data were collected and recorded in Microsoft Excel before being imported into RStudio for statistical analysis.

The data preparation process included:

- Importing the experimental dataset.
- Verifying the number of observations.
- Checking for missing or invalid values.
- Confirming the experimental factor levels.
- Converting experimental factors into coded variables.
- Verifying that each treatment combination contained four observations.
- Documenting data corrections.
- Exporting the cleaned dataset for subsequent analysis.


### 3.1 Data Files

- [Experimental Data](data/experimental_data.xlsx)
- [Cleaned Data](data/cleaned_data.csv)
- [Data Correction Log](results/data_correction_log.csv)
- [Treatment Counts](results/treatment_counts.csv)

**Associated R Script:**  
[01_data_preparation.R](code/01_data_preparation.R)

---

## 4. Exploratory Data Analysis

Exploratory data analysis was conducted to understand the distribution of launch distances, identify potential relationships between experimental factors, and guide subsequent statistical analysis.

### 4.1 Descriptive Statistics

| Statistic | Value |
|---|---:|
| Number of Observations | 32 |
| Mean | 65.63 in |
| Median | 61.00 in |
| Standard Deviation | 25.94 in |
| Variance | 672.69 in² |
| Minimum | 33.00 in |
| Maximum | 124.00 in |
| Range | 91.00 in |
| First Quartile | 43.25 in |
| Third Quartile | 81.50 in |
| Interquartile Range | 38.25 in |

### 4.2 Distribution of Launch Distances

![Distribution of Launch Distances](figures/distance_histogram.png)

The distribution demonstrates substantial variation in projectile launch distance across the tested experimental configurations.

The overall standard deviation includes variation caused by changing experimental settings and should not be interpreted solely as random launch error.

### 4.3 Main Effects

![Main Effects Plot](figures/main_effects_plot.png)

The main effects plot illustrates how average launch distance changes between the low and high levels of each experimental factor.

| Factor | Low-Level Mean | High-Level Mean | Estimated Effect |
|---|---:|---:|---:|
| Hook Position | 71.69 | 59.56 | -12.13 |
| Stop Angle | 87.94 | 43.31 | -44.63 |
| Arm Angle | 59.13 | 72.13 | +13.00 |

The exploratory analysis indicated that:

- Increasing hook position from #1 to #5 decreased average launch distance.
- Increasing stop angle from #3 to #5 substantially decreased average launch distance.
- Increasing arm angle from 25° to 45° increased average launch distance.
- Stop angle appeared to have the greatest influence on launch distance.

### 4.4 Factor-Level Distributions

![Factor Boxplots](figures/factor_boxplots.png)

The boxplots provide an additional comparison of the distributions and variability associated with each experimental factor level.

The separation between the stop angle distributions further supports the preliminary conclusion that stop angle is the dominant experimental factor.

### 4.5 Interaction Effects

#### Hook Position and Stop Angle (AB)

![Hook and Stop Interaction](figures/interaction_AB.png)

The nonparallel lines indicate that the effect of hook position changes depending on the stop angle setting.

#### Hook Position and Arm Angle (AC)

![Hook and Arm Interaction](figures/interaction_AC.png)

The interaction between hook position and arm angle appears weaker than the other two-factor interactions.

#### Stop Angle and Arm Angle (BC)

![Stop and Arm Interaction](figures/interaction_BC.png)

The plot indicates that the effect of arm angle depends on the selected stop angle.

These observations motivated the inclusion of interaction terms in the factorial analysis.

**Associated R Script:**  
[02_exploratory_analysis.R](code/02_exploratory_analysis.R)

---

## 5. Factorial Analysis of Variance

A full-factorial analysis of variance was conducted to determine which experimental factors and interactions significantly influenced projectile launch distance.

### 5.1 Hypothesis Testing

For each factorial effect:

$$
H_0: \text{Factorial effect} = 0
$$

$$
H_a: \text{Factorial effect} \neq 0
$$

The significance level was:

$$
\alpha = 0.05
$$

Effects with p-values below 0.05 were considered statistically significant under the fitted ANOVA model.

### 5.2 Factorial ANOVA Results

| Effect | Estimated Effect | Sum of Squares | F-Statistic | P-Value | Significant |
|---|---:|---:|---:|---:|---|
| A | -12.125 | 1176.125 | 22.958 | 0.000071 | Yes |
| B | -44.625 | 15931.125 | 310.978 | < 0.000001 | Yes |
| C | 13.000 | 1352.000 | 26.391 | 0.000029 | Yes |
| AB | 7.750 | 480.500 | 9.379 | 0.005346 | Yes |
| AC | -2.125 | 36.125 | 0.705 | 0.409341 | No |
| BC | -7.125 | 406.125 | 7.928 | 0.009575 | Yes |
| ABC | 5.500 | 242.000 | 4.724 | 0.039841 | Yes |
| Residual Error | — | 1229.500 | — | — | — |

The results indicate that all three main effects, two of the two-factor interactions, and the three-factor interaction were statistically significant.

The AC interaction was not statistically significant.

### 5.3 Magnitude of Factorial Effects

![Factorial Effects](figures/factorial_effects.png)

Stop angle had the largest estimated factorial effect, decreasing average launch distance by approximately 44.63 inches when changed from its low level to its high level.

### 5.4 Percentage Contribution

![Percentage Contribution](figures/percentage_contribution.png)

| Effect | Contribution to Total Variation |
|---|---:|
| Stop Angle (B) | 76.40% |
| Arm Angle (C) | 6.48% |
| Hook Position (A) | 5.64% |
| AB | 2.30% |
| BC | 1.95% |
| ABC | 1.16% |
| AC | 0.17% |
| Residual Error | 5.90% |

Stop angle accounted for approximately three-quarters of the total observed variation in launch distance.

However, the significant interaction effects demonstrate that experimental factors cannot be evaluated entirely independently.

The significant three-factor interaction also supports retaining the lower-order interaction terms to preserve model hierarchy.

### Supporting Results

- [Factorial Effects](results/factorial_effects.csv)
- [ANOVA Results](results/manual_anova.csv)
- [Percentage Contribution](results/percentage_contribution.csv)

**Associated R Script:**  
[03_factorial_anova.R](code/03_factorial_anova.R)

---

## 6. Model Development and Selection

### 6.1 Initial Regression Model

The initial regression model incorporated all three experimental factors and their interactions.

$$
Y = \beta_0 + \beta_A A + \beta_B B + \beta_C C
+ \beta_{AB}AB + \beta_{AC}AC
+ \beta_{BC}BC + \beta_{ABC}ABC + \epsilon
$$

Where:

- Y represents projectile launch distance.
- A, B, and C represent the coded experimental factors.
- AB, AC, BC, and ABC represent factorial interactions.
- The beta coefficients represent estimated regression parameters.
- Epsilon represents random experimental error.

### 6.2 Initial Model Diagnostics

![Initial Model Diagnostics](figures/combined_diagnostics.png)

The initial regression model was evaluated using residual plots and other diagnostic outputs.

The diagnostics were used to investigate:

- Adequacy of the fitted mean model.
- Independence of experimental errors.
- Normality of residuals.
- Constant error variance.
- Potentially influential observations.

The diagnostic results motivated the evaluation of alternative response transformations and replicate adjustments.

### 6.3 Replicate Effects

A regression model incorporating replicate effects was compared with the original factorial regression model.

| Statistic | Value |
|---|---:|
| F-Statistic | 3.642 |
| P-Value | 0.0294 |

The replicate effect was statistically significant at the 0.05 significance level in this comparison.

This provided evidence that accounting for differences between replicate groups could improve the regression model.


### 6.4 Response Transformation

The initial regression diagnostics indicated that a response transformation could improve the model's performance.

Three response forms were evaluated:

- Original launch distance
- Logarithmic transformation
- Square-root transformation

Each response form was evaluated with and without replicate effects.

The square-root transformation with replicate effects was ultimately selected based on residual diagnostics, regression performance, and predictive accuracy.

### 6.5 Candidate Regression Models

Six candidate regression models were evaluated.

| Model | Response Transformation | Replicate Effects |
|---|---|---|
| M1 | None | No |
| M2 | None | Yes |
| M3 | Logarithmic | No |
| M4 | Square Root | No |
| M5 | Logarithmic | Yes |
| M6 | Square Root | Yes |

### 6.6 Model Comparison

| Model | R² | Adjusted R² | Cross-Validation RMSE (in) |
|---|---:|---:|---:|
| M1: Original | 0.9410 | 0.9238 | 8.265 |
| M2: Replicate | 0.9612 | 0.9427 | 7.661 |
| M3: Log | 0.9380 | 0.9199 | 8.263 |
| M4: Square Root | 0.9428 | 0.9261 | 8.259 |
| M5: Log + Replicate | 0.9613 | 0.9428 | 7.532 |
| **M6: Square Root + Replicate** | **0.9641** | **0.9470** | **7.530** |

![Cross-Validation Model Comparison](figures/cross_validation_comparison.png)

Because the models use different response scales, their R² values should not be treated as directly comparable measures of predictive accuracy.

Cross-validation RMSE was evaluated on the original distance scale, allowing a more meaningful comparison of predictive performance.

### 6.7 Final Model Selection

Model M6 was selected because it:

- Achieved the lowest cross-validation RMSE.
- Accounted for differences between replicate groups.
- Produced acceptable residual diagnostics.
- Retained the factorial interaction structure.
- Improved predictive performance relative to the original model.

The predictive performance of M5 and M6 was nearly identical. Therefore, the selection of M6 does not imply that it was substantially superior to M5.

### Supporting Results

- [Replicate Model Comparison](results/replicate_model_comparison.csv)
- [Extended Model Selection](results/extended_model_selection.csv)
- [Cross-Validation Results](results/cross_validation.csv)

**Associated R Scripts:**

- [04_model_diagnostics.R](code/04_model_diagnostics.R)
- [05_model_selection.R](code/05_model_selection.R)

---

## 7. Final Regression Model

The selected regression model used a square-root transformation of projectile launch distance and incorporated all factorial effects and replicate adjustments.

### 7.1 Regression Equation

$$
\begin{aligned}
\widehat{\sqrt{Y}} ={}&
7.63256 - 0.34144A - 1.38844B \\
&+ 0.37763C + 0.17674AB \\
&- 0.02003AC - 0.14968BC \\
&+ 0.15228ABC \\
&+ 0.63392R_2 + 0.28043R_3 \\
&+ 0.36069R_4
\end{aligned}
$$

Where:

| Variable | Definition |
|---|---|
| A | Hook position, coded -1 or +1 |
| B | Stop angle, coded -1 or +1 |
| C | Arm angle, coded -1 or +1 |
| AB | Hook and stop interaction |
| AC | Hook and arm interaction |
| BC | Stop and arm interaction |
| ABC | Three-factor interaction |
| R₂ | Indicator for Replicate 2 |
| R₃ | Indicator for Replicate 3 |
| R₄ | Indicator for Replicate 4 |

Replicate 1 is the reference group.

### 7.2 Regression Coefficients

| Term | Estimated Coefficient |
|---|---:|
| Intercept | 7.63256 |
| A | -0.34144 |
| B | -1.38844 |
| C | 0.37763 |
| AB | 0.17674 |
| AC | -0.02003 |
| BC | -0.14968 |
| ABC | 0.15228 |
| Replicate 2 | 0.63392 |
| Replicate 3 | 0.28043 |
| Replicate 4 | 0.36069 |

The regression coefficients are expressed on the square-root response scale.

Predictions were converted back to the original distance scale for practical interpretation.

A bias adjustment was applied when estimating expected launch distance:

$$
\widehat{E[Y]} = \hat{z}^{\,2} + \hat{\sigma}^{\,2}
$$

Where z is the predicted square-root response and the residual variance estimate is approximately 0.13149.

### 7.3 Regression Model Performance

| Statistic | Value |
|---|---:|
| Observations | 32 |
| Regression Parameters | 11 |
| Model Degrees of Freedom | 10 |
| Error Degrees of Freedom | 21 |
| R² | 0.9641 |
| Adjusted R² | 0.9470 |
| Residual Standard Error | 0.3626 |
| Mean Squared Error | 0.13149 |
| Overall F-Statistic | 56.345 |
| Overall Model P-Value | 6.977 × 10⁻¹³ |
| Cross-Validation RMSE | 7.530 in |
| Cross-Validation MAE | 5.917 in |

The R², adjusted R², residual standard error, and mean squared error describe model fit on the transformed response scale.

The cross-validation RMSE and MAE are reported in inches.

### 7.4 Model Utility Test

The overall regression model was evaluated using an F-test.

$$
H_0: \beta_1 = \beta_2 = \cdots = \beta_{10} = 0
$$

$$
H_a: \text{At least one slope coefficient is nonzero}
$$

The resulting test statistic was:

$$
F = 56.345
$$

With a p-value substantially below 0.05, the null hypothesis was rejected.

The results provide evidence that the regression model is statistically useful for explaining variation in projectile launch distance.

### 7.5 Actual Versus Predicted Distance

![Final Actual Versus Predicted Distance](figures/06_final_actual_vs_predicted.png)

The actual-versus-predicted plot compares observed launch distances with the fitted regression predictions.

Observations located close to the reference line indicate agreement between the observed and predicted distances.

The plot demonstrates that the model captures much of the variation associated with the experimental configurations. However, prediction errors remain.

### 7.6 Final Model Diagnostics

![Final Regression Diagnostics](figures/06_final_model_diagnostics.png)

The final model was evaluated using the LINE assumptions:

- **Linearity:** Adequacy of the fitted regression relationship.
- **Independence:** Independence of experimental errors.
- **Normality:** Approximate normality of residuals.
- **Equal Variance:** Approximately constant residual variance.

The residual diagnostics supported using the final model, although some residual variation remained.

Independence cannot be established solely through regression plots and depends on the experimental collection procedures.

### 7.7 Predictive Improvement

| Metric | Original Model | Final Model |
|---|---:|---:|
| Cross-Validation RMSE | 8.265 in | 7.530 in |
| Cross-Validation MAE | 6.583 in | 5.917 in |

The final model reduced cross-validation RMSE by approximately 8.89% and MAE by approximately 10.13% relative to the original factorial regression model.

This improvement supported using the selected regression model for target analysis.

### Supporting Results

- [Final Model Coefficients](results/final_model_coefficients.csv)
- [Final Model Fit](results/final_model_fit.csv)
- [Final Model ANOVA](results/final_model_anova.csv)
- [Final Cross-Validation Metrics](results/final_cross_validation_metrics.csv)

**Associated R Script:**  
[06_final_model.R](code/06_final_model.R)

---

## 8. Target Analysis

The final regression model was used to evaluate the eight experimental treatment combinations and identify the configuration most likely to achieve the assigned target distance.

### 8.1 Decision Criteria

The treatment combinations were evaluated using four decision criteria:

1. Minimum absolute difference between the predicted mean and the target.
2. Minimum expected squared error relative to the target.
3. Maximum estimated probability of landing within the target tolerance.
4. Maximum worst-replicate target hit probability.

The assigned target distance was 80 inches.

A tolerance of ±5 inches was used as an analytical measure of individual-launch performance.

### 8.2 Predicted Launch Distances

![Predicted Treatment Distances](figures/07_target_distance_comparison.png)

The predicted mean distances were compared with the assigned target to identify configurations capable of producing launch distances near 80 inches.

### 8.3 Accuracy and Precision

![Accuracy and Precision Tradeoff](figures/07_accuracy_precision_tradeoff.png)

Accuracy describes how close a treatment's predicted mean is to the assigned target.

Precision describes the variability associated with repeated launches.

A configuration with a predicted mean close to the target may still perform poorly if its launch distances exhibit substantial variability.

### 8.4 Expected Target Error

Expected squared error incorporates both prediction variability and the difference between the predicted mean and target.

$$
E[(Y-T)^2] = Var(Y) + (E[Y]-T)^2
$$

Where:

- Y represents the future launch distance.
- T represents the assigned target.
- Var(Y) represents predicted launch variability.
- E[Y] represents the predicted mean distance.

Taking the square root produces an expected target RMSE in inches.

![Expected Target Error](figures/07_expected_target_error.png)

The configuration consisting of Hook #1, Stop #3, and Arm Angle 25° produced the lowest expected target RMSE.

### 8.5 Target Hit Probability

![Target Hit Probability](figures/07_target_hit_probability.png)

The estimated probability of an individual launch landing between 75 and 85 inches was calculated for each treatment combination.

The recommended treatment achieved the highest estimated individual-launch hit probability of approximately 43.26%.

This probability is a model-based estimate rather than a guaranteed success rate.

### 8.6 Comparison of Leading Configurations

| Metric | #1 / #3 / 25° | #5 / #3 / 45° | #5 / #3 / 25° |
|---|---:|---:|---:|
| Predicted Mean (in) | 84.06 | 84.39 | 71.87 |
| Absolute Target Error (in) | 4.06 | 4.39 | 8.13 |
| Predicted SD (in) | 7.83 | 7.84 | 7.24 |
| Expected Target RMSE (in) | 8.82 | 8.99 | 10.89 |
| Estimated Hit Probability | 43.26% | 42.44% | 28.86% |

The recommended treatment performed best across all four decision criteria.

However, the first and second treatments produced similar predicted performance. This indicates that the recommendation is supported by the model but is subject to uncertainty.

### 8.7 Prediction Uncertainty

![Predictive Intervals](figures/07_predictive_intervals.png)

The prediction intervals illustrate the uncertainty associated with future individual launches.

Although the recommended treatment has a predicted mean near the assigned target, individual launches may deviate substantially from that mean.

### 8.8 Tolerance Sensitivity

![Tolerance Sensitivity](figures/07_tolerance_sensitivity.png)

The treatment rankings were evaluated under multiple target tolerances.

| Target Tolerance | Recommended Treatment Hit Probability |
|---|---:|
| ±2 inches | 18.12% |
| ±5 inches | 43.26% |
| ±10 inches | 74.51% |
| ±15 inches | 91.05% |

The recommended treatment remained the highest-ranked configuration by estimated hit probability across the evaluated tolerances.

### 8.9 Recommended Configuration

Based on the statistical analysis, the following configuration was selected for the Lesson 29 confirmation experiment.

| Factor | Setting |
|---|---|
| Hook Position | **#1** |
| Stop Angle | **#3** |
| Arm Angle | **25°** |
| Predicted Mean Distance | **84.06 inches** |
| Predicted Absolute Target Error | **4.06 inches** |
| Expected Target RMSE | **8.82 inches** |

The recommendation was based on predictive performance rather than simply selecting the treatment with the closest observed experimental mean.

### Supporting Results

- [Target Analysis](results/target_analysis.csv)
- [Target Decision Summary](results/target_decision_summary.csv)
- [Target Simulation Summary](results/target_simulation_summary.csv)
- [Tolerance Sensitivity Results](results/target_tolerance_sensitivity.csv)

**Associated R Script:**  
[07_target_analysis.R](code/07_target_analysis.R)

---

## 9. Confirmation Experiment

During Lesson 29, three additional launches were conducted using the recommended experimental configuration.

The objective was to achieve an average launch distance as close as possible to the assigned target of 80 inches.

### 9.1 Experimental Configuration

| Factor | Setting |
|---|---|
| Hook Position | #1 |
| Stop Angle | #3 |
| Arm Angle | 25° |

### 9.2 Confirmation Results

| Trial | Observed Distance (in) | Signed Target Error (in) |
|---|---:|---:|
| 1 | 81 | +1 |
| 2 | 75 | -5 |
| 3 | 76 | -4 |
| **Average** | **77.33** | **-2.67** |

### 9.3 Observed Mean

$$
\bar{Y} = \frac{81+75+76}{3} = 77.33
$$

### 9.4 Absolute Target Error

$$
|77.33-80| = 2.67 \text{ inches}
$$

### 9.5 Percentage Target Error

$$
\frac{|77.33-80|}{80}\times100 = 3.33\%
$$

### 9.6 Confirmation Performance

| Performance Metric | Result |
|---|---:|
| Assigned Target | 80.00 in |
| Predicted Mean | 84.06 in |
| Observed Mean | 77.33 in |
| Observed Sample Standard Deviation | 3.21 in |
| Absolute Target Error | 2.67 in |
| Percentage Target Error | 3.33% |
| Launches Within ±5 Inches | 3 of 3 |

The observed mean was approximately 6.72 inches below the predicted mean.

Despite this difference, the observed average was closer to the assigned target than the model's predicted average.

All three confirmation launches landed within the analytical tolerance of ±5 inches.

The confirmation experiment demonstrates that the recommended configuration performed effectively during the three observed launches. However, the small confirmation sample does not establish a long-term success probability.

The confirmation observations were kept separate from the original 32-observation dataset and were not used to refit or select the predictive regression model.

---

## 10. Conclusions and Recommendations

### 10.1 Conclusions

The designed experiment successfully identified the experimental factors and interactions influencing Statapult launch distance.

The major findings were:

1. Stop angle was the dominant experimental factor, accounting for approximately 76.40% of total observed variation.

2. Hook position, stop angle, and arm angle were statistically significant main effects.

3. Significant interaction effects demonstrated that the experimental factors influenced launch distance jointly.

4. Incorporating a square-root response transformation and replicate effects improved predictive performance relative to the original factorial regression model.

5. The selected regression model achieved an adjusted R² of 94.70% on the transformed response scale and a cross-validation RMSE of approximately 7.53 inches.

6. The recommended configuration ranked first across all four target decision criteria.

7. The confirmation experiment achieved an average distance of 77.33 inches, resulting in an absolute target error of 2.67 inches.

### 10.2 Final Recommendation

For an assigned target distance of 80 inches, we recommend the following Statapult configuration:

- Hook Position: #1
- Stop Angle: #3
- Arm Angle: 25°

The recommendation is supported by the factorial analysis, regression model, target analysis, and observed confirmation experiment.

Future experiments should prioritize investigating stop angle because of its substantial contribution to variation in launch distance.

Additional confirmation trials would provide a more reliable estimate of the configuration's repeatability and long-term performance.

---

## 11. Limitations

Several limitations should be considered when interpreting the experimental results.

### Sample Size

The original experiment contained 32 observations, with four observations per treatment combination.

Although sufficient to estimate the investigated factorial effects, the sample size limits the precision of estimated treatment variability.

### Experimental Factor Levels

Only two levels of each experimental factor were investigated.

The model should primarily be used to compare the tested configurations rather than extrapolate to untested settings.

### Uncontrolled Experimental Variation

Differences in projectile placement, release technique, equipment condition, and measurement procedures may contribute to unexplained variation.

These are potential sources of error rather than independently verified causes.

### Replicate Effects

The selected model treats replicate groups as fixed effects.

Predictions averaged across replicate groups represent the conditions observed during the original experiment and may not fully capture variability associated with entirely new experimental conditions.

### Model Uncertainty

The two highest-ranked configurations produced similar predictive performance.

Therefore, the selected configuration should be interpreted as the best-supported recommendation among the tested alternatives rather than a guaranteed global optimum.

### Confirmation Sample Size

Only three confirmation launches were conducted.

Although all three landed within the analytical tolerance, additional observations would be required to estimate long-term success probability reliably.

### Target Objective

The assignment's confirmation objective was based on the average of three launches.

The individual-launch hit probabilities and expected target errors used in the predictive analysis are supporting decision measures, not direct estimates of the probability that a three-launch average will achieve the target.

---

## 12. Repository Structure

```text
SE375-Statapult-DOE/
│
├── code/
│   ├── 01_data_preparation.R
│   ├── 02_exploratory_analysis.R
│   ├── 03_factorial_anova.R
│   ├── 04_model_diagnostics.R
│   ├── 05_model_selection.R
│   ├── 06_final_model.R
│   └── 07_target_analysis.R
│
├── data/
│   ├── experimental_data.xlsx
│   └── cleaned_data.csv
│
├── figures/
│   └── Generated statistical figures
│
├── results/
│   └── Generated statistical tables and outputs
│
├── .gitignore
├── README.md
└── SE375_DOE_Project.Rproj
```

### Code Description

| Script | Purpose |
|---|---|
| 01_data_preparation.R | Imports, cleans, validates, and prepares the experimental data |
| 02_exploratory_analysis.R | Generates descriptive statistics and exploratory visualizations |
| 03_factorial_anova.R | Calculates factorial effects, ANOVA results, and percentage contributions |
| 04_model_diagnostics.R | Evaluates initial regression model diagnostics |
| 05_model_selection.R | Compares regression models, transformations, and replicate adjustments |
| 06_final_model.R | Develops and evaluates the selected regression model |
| 07_target_analysis.R | Evaluates treatment configurations and recommends target settings |

---

## 13. Reproducing the Analysis

### 13.1 Software Requirements

The analysis was conducted using R and RStudio.

### 13.2 Required R Packages

Install the required packages using:

```r
install.packages(c(
  "readxl",
  "dplyr",
  "ggplot2",
  "tidyr",
  "broom",
  "knitr",
  "MASS",
  "car"
))
```

### 13.3 Running the Analysis

Clone or download the repository and open:

```text
SE375_DOE_Project.Rproj
```

Ensure that the working directory is the project root.

Execute the following scripts in numerical order:

```r
source("code/01_data_preparation.R")
source("code/02_exploratory_analysis.R")
source("code/03_factorial_anova.R")
source("code/04_model_diagnostics.R")
source("code/05_model_selection.R")
source("code/06_final_model.R")
source("code/07_target_analysis.R")
```

The scripts are designed to generate the cleaned dataset, statistical tables, regression results, and figures used throughout this report.

Generated figures are stored in the `figures/` directory.

Generated statistical results are stored in the `results/` directory.

### 13.4 Target Analysis Parameters

The target analysis was conducted using the following parameters:

| Parameter | Value |
|---|---:|
| Target Distance | 80 inches |
| Analytical Target Tolerance | ±5 inches |
| Significance Level | 0.05 |
| Simulation Count | 20,000 |
| Random Seed | 375 |

The target distance and tolerance can be modified in the target analysis script to evaluate alternative objectives.

---

## 14. References and Documentation

### Course References

- United States Military Academy. SE375 Design of Experiments Project Handout, AY 2026–2027.
- United States Military Academy. SE375 Reference Handbook, AY 2026–2027.
- SE375 course lesson slides and RStudio tutorials.

### Software

- R Statistical Computing Environment.
- RStudio Integrated Development Environment.
- Microsoft Excel.
- GitHub.

### Academic Documentation

Generative AI was used to assist with the development, organization, and interpretation of the R codebase, statistical analysis, analytical README, and presentation slides.

The experimental observations and confirmation experiment results were collected and provided by the project group.

The project group is responsible for verifying the accuracy of the analysis, statistical interpretations, and final conclusions.

All assistance is documented separately in accordance with the applicable Documentation and Acknowledgment of Academic Work requirements.

[Insert any additional required acknowledgment or documentation references here.]

---

## Project Presentation

[View the recorded SE375 Statapult Decision Brief](INSERT_VIDEO_LINK_HERE)

---

United States Military Academy  
Department of Systems Engineering  
SE375 — Design of Experiments
