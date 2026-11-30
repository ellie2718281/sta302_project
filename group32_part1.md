---
title: "Group 32 – Part 1"
author: "Group 32"
date: "2026-11-29"
output: pdf_document
geometry: margin=0.5in
urlcolor: blue
---




``` r
####################################
### uncomment and run once, then comment back ###
## ALL YOUR TESTS WILL FAIL IF YOU LEAVE THESE LINES UNCOMMENTED ##
# install.packages("NHANES")
# install.packages("cowplot")
# install.packages("car")
####################################
library(NHANES)
library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)
library(knitr)
library(cowplot)
library(car)
```

## 1. Data Preparation


``` r
model_vars <- c("BPSysAve", "Age", "BMI", "DirectChol", "TotChol", "Poverty",
                "SleepHrsNight", "AlcoholYear", "Gender", "Smoke100", "PhysActive")

adult_cc <- NHANES %>%
  filter(Age >= 20) %>%
  select(ID, all_of(model_vars)) %>%
  na.omit()

stopifnot(nrow(distinct(adult_cc)) == n_distinct(adult_cc$ID))

nhanes_adult <- adult_cc %>%
  distinct(ID, .keep_all = TRUE) %>%
  select(-ID)

cat("Adults 20+, complete cases (with repeats): n =", nrow(adult_cc), "\n")
```

```
## Adults 20+, complete cases (with repeats): n = 5131
```

``` r
cat("Model sample, unique participants:         n =", nrow(nhanes_adult), "\n")
```

```
## Model sample, unique participants:         n = 3203
```

## 2. Predictor Variables

### 2.1 Numeric Predictors


``` r
num_vars <- c("Age", "BMI", "DirectChol", "TotChol",
              "Poverty", "SleepHrsNight", "AlcoholYear")

skewness <- function(x) {
  x <- x[!is.na(x)]
  mean((x - mean(x))^3) / sd(x)^3
}

nhanes_adult %>%
  select(all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "x") %>%
  group_by(Variable) %>%
  summarise(
    Mean     = round(mean(x, na.rm = TRUE), 2),
    SD       = round(sd(x, na.rm = TRUE), 2),
    Median   = round(median(x, na.rm = TRUE), 2),
    IQR      = round(IQR(x, na.rm = TRUE), 2),
    Min      = round(min(x, na.rm = TRUE), 2),
    Max      = round(max(x, na.rm = TRUE), 2),
    Skewness = round(skewness(x), 2),
    .groups  = "drop"
  ) %>%
  kable(caption = paste0("Summary statistics for numeric predictors (model sample, n = ", format(nrow(nhanes_adult), big.mark = ","), ")."))
```



Table: Summary statistics for numeric predictors (model sample, n = 3,203).

|Variable      |  Mean|     SD| Median|    IQR|   Min|    Max| Skewness|
|:-------------|-----:|------:|------:|------:|-----:|------:|--------:|
|Age           | 47.05|  17.04|  46.00|  27.50| 20.00|  80.00|     0.26|
|AlcoholYear   | 72.08| 101.52|  24.00| 101.50|  0.00| 364.00|     1.65|
|BMI           | 28.93|   6.66|  27.87|   7.92| 15.02|  69.00|     1.25|
|DirectChol    |  1.36|   0.42|   1.29|   0.52|  0.39|   4.03|     1.08|
|Poverty       |  2.88|   1.66|   2.77|   3.50|  0.00|   5.00|    -0.02|
|SleepHrsNight |  6.87|   1.34|   7.00|   2.00|  2.00|  12.00|    -0.29|
|TotChol       |  5.07|   1.07|   4.99|   1.43|  1.53|  13.65|     0.76|


``` r
p_hist_pred <- nhanes_adult %>%
  select(all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "value") %>%
  ggplot(aes(x = value)) +
  geom_histogram(bins = 30, fill = "grey70", colour = "white") +
  facet_wrap(~ Variable, scales = "free", ncol = 4) +
  labs(title = "Histograms of Numeric Predictors", x = NULL, y = "Count") +
  theme_bw()
print(p_hist_pred)
```

<div class="figure" style="text-align: center">
<img src="results/s02-1_num_pred_histograms.png" alt="plot of chunk hist-predictors"  />
<p class="caption">plot of chunk hist-predictors</p>
</div>


``` r
nhanes_adult %>%
  select(all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "value") %>%
  ggplot(aes(y = value)) +
  geom_boxplot(fill = "grey85") +
  facet_wrap(~ Variable, scales = "free", ncol = 4) +
  labs(title = "Boxplots of Numeric Predictors", y = NULL) +
  theme_bw() +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
```

<div class="figure" style="text-align: center">
<img src="results/s02-1_num_pred_boxplots.png" alt="plot of chunk box-predictors"  />
<p class="caption">plot of chunk box-predictors</p>
</div>

### 2.2 Categorical Predictors


``` r
cat_vars <- c("Gender", "Smoke100", "PhysActive")

nhanes_adult %>%
  select(all_of(cat_vars)) %>%
  mutate(across(everything(), as.character)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Level") %>%
  count(Variable, Level) %>%
  group_by(Variable) %>%
  mutate(Percent = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  rename(N = n) %>%
  kable(caption = "Frequency counts for categorical predictors (model sample).")
```



Table: Frequency counts for categorical predictors (model sample).

|Variable   |Level  |    N| Percent|
|:----------|:------|----:|-------:|
|Gender     |female | 1511|    47.2|
|Gender     |male   | 1692|    52.8|
|PhysActive |No     | 1478|    46.1|
|PhysActive |Yes    | 1725|    53.9|
|Smoke100   |No     | 1660|    51.8|
|Smoke100   |Yes    | 1543|    48.2|


``` r
nhanes_adult %>%
  select(all_of(cat_vars)) %>%
  mutate(across(everything(), as.character)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Level") %>%
  ggplot(aes(x = Level)) +
  geom_bar(fill = "grey70") +
  facet_wrap(~ Variable, scales = "free_x", ncol = 3) +
  labs(title = "Categorical Predictors", x = NULL, y = "Count") +
  theme_bw()
```

<div class="figure" style="text-align: center">
<img src="results/s02-2_cat_pred_barplots.png" alt="plot of chunk bar-predictors"  />
<p class="caption">plot of chunk bar-predictors</p>
</div>

## 3. Research Question: SBP vs Age by Gender


``` r
p_sbp_age <- ggplot(nhanes_adult,
       aes(x = Age, y = BPSysAve, colour = Gender)) +
  geom_point(alpha = 0.15, size = 0.8) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.2) +
  labs(title = "SBP vs Age by Gender (Linear Fits)",
       x = "Age (years)", y = "Systolic BP (mm Hg)") +
  theme_bw()
print(p_sbp_age)
```

<div class="figure" style="text-align: center">
<img src="results/s03_sbp_vs_age_gender_linear.png" alt="plot of chunk sbp-age-lm"  />
<p class="caption">plot of chunk sbp-age-lm</p>
</div>


``` r
ggplot(nhanes_adult,
       aes(x = Age, y = BPSysAve, colour = Gender)) +
  geom_smooth(method = "loess", se = TRUE, linewidth = 1.2) +
  labs(title = "Mean SBP by Age and Gender (Loess)",
       x = "Age (years)", y = "Systolic BP (mm Hg)") +
  theme_bw()
```

<div class="figure" style="text-align: center">
<img src="results/s03_sbp_vs_age_gender_loess.png" alt="plot of chunk sbp-age-loess"  />
<p class="caption">plot of chunk sbp-age-loess</p>
</div>


``` r
nhanes_adult %>%
  group_by(Gender) %>%
  summarise(
    `Age slope (β)` = round(coef(lm(BPSysAve ~ Age))[2], 3),
    n = n()
  ) %>%
  kable(caption = "Simple age slope within each gender group.")
```



Table: Simple age slope within each gender group.

|Gender | Age slope (β)|    n|
|:------|-------------:|----:|
|female |         0.530| 1511|
|male   |         0.289| 1692|

## 4. Data Cleaning and Analysis

### 4.1 Cleaning steps


``` r
n0 <- nrow(NHANES)
n1 <- NHANES %>% filter(Age >= 20) %>% nrow()
n2 <- NHANES %>% filter(Age >= 20) %>%
  select(ID, all_of(model_vars)) %>% na.omit() %>% nrow()
n3 <- nrow(nhanes_adult)

cleaning_log <- tibble(
  Step = c("Raw data",
           "Age >= 20",
           "Complete cases (no missing in any model variable)",
           "Unique participant IDs"),
  `Rows remaining` = c(n0, n1, n2, n3),
  `Rows removed`   = c(NA, n0 - n1, n1 - n2, n2 - n3)
)

kable(cleaning_log, caption = "Number of rows remaining after each cleaning step.")
```



Table: Number of rows remaining after each cleaning step.

|Step                                              | Rows remaining| Rows removed|
|:-------------------------------------------------|--------------:|------------:|
|Raw data                                          |          10000|           NA|
|Age >= 20                                         |           7235|         2765|
|Complete cases (no missing in any model variable) |           5131|         2104|
|Unique participant IDs                            |           3203|         1928|

``` r
write.csv(cleaning_log, "results/cleaning_log.csv", row.names = FALSE)
```

### 4.2 Cleaned response variable


``` r
par(mfrow = c(1, 2))
hist(nhanes_adult$BPSysAve, breaks = 40, freq = FALSE, col = "steelblue", border = "white",
     main = "Distribution of SBP", xlab = "Systolic BP (mm Hg)")
lines(density(nhanes_adult$BPSysAve), lwd = 1.5)
qqnorm(nhanes_adult$BPSysAve, main = "Normal Q-Q Plot of SBP")
qqline(nhanes_adult$BPSysAve, col = "red")
```

<div class="figure" style="text-align: center">
<img src="results/s04-2_cleaned_sbp.png" alt="plot of chunk fig-response"  />
<p class="caption">plot of chunk fig-response</p>
</div>

``` r
par(mfrow = c(1, 1))
```

### 4.3 Cleaned predictor variables


``` r
cont_long <- nhanes_adult %>%
  select(all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value")

cat_long <- nhanes_adult %>%
  select(all_of(cat_vars)) %>%
  mutate(across(everything(), as.character)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "level")

p2a <- ggplot(cont_long, aes(value)) +
  geom_histogram(bins = 30, fill = "steelblue", colour = "white") +
  facet_wrap(~ variable, scales = "free", ncol = 4) +
  labs(title = "Continuous Predictors", x = NULL, y = "Count")

p2b <- ggplot(cat_long, aes(level)) +
  geom_bar(fill = "darkorange") +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.3, size = 3) +
  facet_wrap(~ variable, scales = "free_x", nrow = 1) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Categorical Predictors", x = NULL, y = "Count")

ggsave("results/s04-3_cleaned_pred_combined.png",
       plot_grid(p2a, p2b, ncol = 1, rel_heights = c(2, 1)),
       width = 11, height = 9, bg = "white")
```

<div class="figure" style="text-align: center">
<img src="results/s04-3_cleaned_pred_combined.png" alt="plot of chunk fig-predictors-show"  />
<p class="caption">plot of chunk fig-predictors-show</p>
</div>


``` r
ggplot(cont_long, aes(x = "", y = value)) +
  geom_boxplot(fill = "lightblue", outlier.colour = "red", outlier.alpha = 0.4) +
  facet_wrap(~ variable, scales = "free_y", nrow = 2) +
  labs(title = "Boxplots of Continuous Predictors", x = NULL, y = NULL)
```

<div class="figure" style="text-align: center">
<img src="results/s04-3_cleaned_pred_boxplots.png" alt="plot of chunk fig-boxplots"  />
<p class="caption">plot of chunk fig-boxplots</p>
</div>


``` r
nhanes_adult %>%
  select(BPSysAve, all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "value") %>%
  group_by(Variable) %>%
  summarise(
    Mean   = round(mean(value), 2),
    SD     = round(sd(value), 2),
    Min    = round(min(value), 2),
    Median = round(median(value), 2),
    Max    = round(max(value), 2),
    .groups = "drop"
  ) %>%
  kable(caption = "Summary statistics for SBP and the continuous predictors (cleaned data).")
```



Table: Summary statistics for SBP and the continuous predictors (cleaned data).

|Variable      |   Mean|     SD|   Min| Median|    Max|
|:-------------|------:|------:|-----:|------:|------:|
|Age           |  47.05|  17.04| 20.00|  46.00|  80.00|
|AlcoholYear   |  72.08| 101.52|  0.00|  24.00| 364.00|
|BMI           |  28.93|   6.66| 15.02|  27.87|  69.00|
|BPSysAve      | 121.00|  16.97| 78.00| 119.00| 226.00|
|DirectChol    |   1.36|   0.42|  0.39|   1.29|   4.03|
|Poverty       |   2.88|   1.66|  0.00|   2.77|   5.00|
|SleepHrsNight |   6.87|   1.34|  2.00|   7.00|  12.00|
|TotChol       |   5.07|   1.07|  1.53|   4.99|  13.65|

### 4.4 Cleaned age by gender interaction


``` r
ggplot(nhanes_adult, aes(x = Age, y = BPSysAve, colour = Gender)) +
  geom_point(alpha = 0.15, size = 0.8) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.1) +
  labs(title = "SBP vs Age by Gender",
       x = "Age (years)", y = "Systolic BP (mm Hg)") +
  theme_bw()
```

<div class="figure" style="text-align: center">
<img src="results/s04-4_cleaned_age_gender.png" alt="plot of chunk fig-age-gender"  />
<p class="caption">plot of chunk fig-age-gender</p>
</div>

### 4.5 Save the cleaned data


``` r
write.csv(nhanes_adult, "NHANES_cleaned.csv", row.names = FALSE)
```

## 5. Preliminary Model


``` r
model_prelim <- lm(
  BPSysAve ~ Age + BMI + DirectChol + TotChol + Poverty +
    SleepHrsNight + AlcoholYear +
    Gender + Smoke100 + PhysActive +
    Gender:Age,
  data = nhanes_adult
)

b <- coef(model_prelim)
slope_f   <- unname(b["Age"])
slope_m   <- unname(b["Age"] + b["Age:Gendermale"])
cross_age <- unname(-b["Gendermale"] / b["Age:Gendermale"])
mean_age  <- mean(nhanes_adult$Age)
gap_mean  <- unname(b["Gendermale"] + b["Age:Gendermale"] * mean_age)

kable(
  tibble(
    Quantity = c("Female age slope (mm Hg/yr)", "Male age slope (mm Hg/yr)",
                 "Male − female gap at mean age (mm Hg)",
                 "Age at which fitted gap reaches 0",
                 "Participants in model sample"),
    Value = c(sprintf("%.3f", slope_f), sprintf("%.3f", slope_m),
              sprintf("%.2f", gap_mean), sprintf("%.1f", cross_age),
              format(nrow(nhanes_adult), big.mark = ","))
  ),
  caption = "Quantities derived from the preliminary model, used in the written discussion."
)
```



Table: Quantities derived from the preliminary model, used in the written discussion.

|Quantity                              |Value |
|:-------------------------------------|:-----|
|Female age slope (mm Hg/yr)           |0.522 |
|Male age slope (mm Hg/yr)             |0.301 |
|Male − female gap at mean age (mm Hg) |5.14  |
|Age at which fitted gap reaches 0     |70.3  |
|Participants in model sample          |3,203 |

## 6. Model Results


``` r
term_labels <- c(
  "(Intercept)"    = "Intercept",
  "Age"            = "Age (years) [female slope]",
  "BMI"            = "BMI (kg/m²)",
  "DirectChol"     = "HDL cholesterol (mmol/L)",
  "TotChol"        = "Total cholesterol (mmol/L)",
  "Poverty"        = "Poverty ratio",
  "SleepHrsNight"  = "Sleep (hours/night)",
  "AlcoholYear"    = "Alcohol (days/year)",
  "Gendermale"     = "Male (ref = female)",
  "Smoke100Yes"    = "Ever smoked 100+ cigarettes (ref = no)",
  "PhysActiveYes"  = "Physically active (ref = no)",
  "Age:Gendermale" = "Age × Male"
)

coef_tab <- tidy(model_prelim, conf.int = TRUE) %>%
  mutate(
    term    = dplyr::recode(term, !!!term_labels),
    `95% CI` = sprintf("[%.3f, %.3f]", conf.low, conf.high),
    p.value = ifelse(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
  ) %>%
  select(Predictor = term, Estimate = estimate, SE = std.error,
         `95% CI`, `p-value` = p.value)

fit <- glance(model_prelim)

kable(
  coef_tab, digits = 3, align = "lrrcr",
  caption = sprintf(
    "Table 1. Preliminary model of systolic blood pressure (mm Hg), adults 20+, n = %s. R² = %.3f, adjusted R² = %.3f, residual SE = %.2f.",
    format(nobs(model_prelim), big.mark = ","), fit$r.squared,
    fit$adj.r.squared, fit$sigma)
)
```



Table: Table 1. Preliminary model of systolic blood pressure (mm Hg), adults 20+, n = 3,203. R² = 0.225, adjusted R² = 0.223, residual SE = 14.96.

|Predictor                              | Estimate|    SE|      95% CI      | p-value|
|:--------------------------------------|--------:|-----:|:----------------:|-------:|
|Intercept                              |   83.135| 2.769| [77.707, 88.564] | < 0.001|
|Age (years) [female slope]             |    0.522| 0.023|  [0.476, 0.567]  | < 0.001|
|BMI (kg/m²)                            |    0.246| 0.043|  [0.161, 0.331]  | < 0.001|
|HDL cholesterol (mmol/L)               |    1.075| 0.764| [-0.423, 2.572]  |   0.159|
|Total cholesterol (mmol/L)             |    0.934| 0.257|  [0.430, 1.437]  | < 0.001|
|Poverty ratio                          |   -1.081| 0.170| [-1.414, -0.748] | < 0.001|
|Sleep (hours/night)                    |   -0.103| 0.199| [-0.494, 0.288]  |   0.606|
|Alcohol (days/year)                    |    0.008| 0.003|  [0.003, 0.014]  |   0.004|
|Male (ref = female)                    |   15.542| 1.575| [12.454, 18.629] | < 0.001|
|Ever smoked 100+ cigarettes (ref = no) |    0.117| 0.553| [-0.967, 1.201]  |   0.833|
|Physically active (ref = no)           |    0.820| 0.565| [-0.289, 1.928]  |   0.147|
|Age × Male                             |   -0.221| 0.031| [-0.283, -0.159] | < 0.001|

``` r
write.csv(coef_tab, "results/table1_coefficients.csv", row.names = FALSE)
```



## 7. Assumption Assessment

### 7.1 Conditions


``` r
plot(fitted(model_prelim), nhanes_adult$BPSysAve,
     main = "Observed vs Fitted", xlab = "Fitted SBP (mm Hg)",
     ylab = "Observed SBP (mm Hg)", pch = ".", col = rgb(0, 0, 0, 0.3))
abline(0, 1, col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s07-1_conditions.png" alt="plot of chunk conditions"  />
<p class="caption">plot of chunk conditions</p>
</div>


``` r
pairs(nhanes_adult[, num_vars], pch = ".", col = rgb(0, 0, 0, 0.3),
      main = "Pairwise plots of numeric predictors", gap = 0.3)
```

<div class="figure" style="text-align: center">
<img src="results/s07-1_pairs_plot.png" alt="plot of chunk pairs-plot"  />
<p class="caption">plot of chunk pairs-plot</p>
</div>

### 7.2 Residual plots


``` r
par(mfrow = c(1, 2))
plot(fitted(model_prelim), resid(model_prelim),
     main = "Residuals vs Fitted", xlab = "Fitted SBP (mm Hg)", ylab = "Residuals",
     pch = ".", col = rgb(0, 0, 0, 0.3))
abline(h = 0, col = "red", lty = 2)
qqnorm(rstandard(model_prelim), main = "Normal Q-Q",
       xlab = "Theoretical quantiles", ylab = "Standardized residuals",
       pch = ".", col = rgb(0, 0, 0, 0.3))
qqline(rstandard(model_prelim), col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s07-2_resid_fitted_qq.png" alt="plot of chunk resid-fitted-qq"  />
<p class="caption">plot of chunk resid-fitted-qq</p>
</div>

``` r
par(mfrow = c(1, 1))
```


``` r
par(mfrow = c(2, 4))
for (v in num_vars) {
  plot(nhanes_adult[[v]], resid(model_prelim),
       main = paste("Residuals vs", v), xlab = v, ylab = "Residuals",
       pch = ".", col = rgb(0, 0, 0, 0.3))
  abline(h = 0, col = "red", lty = 2)
}
par(mfrow = c(1, 1))
```

<div class="figure" style="text-align: center">
<img src="results/s07-2_resid_num_predictors.png" alt="plot of chunk resid-predictors-num"  />
<p class="caption">plot of chunk resid-predictors-num</p>
</div>


``` r
par(mfrow = c(1, 3))
for (v in cat_vars) {
  boxplot(resid(model_prelim) ~ nhanes_adult[[v]],
          main = paste("Residuals vs", v), xlab = v, ylab = "Residuals",
          col = "grey85")
  abline(h = 0, col = "red", lty = 2)
}
```

<div class="figure" style="text-align: center">
<img src="results/s07-2_resid_cat_predictors.png" alt="plot of chunk resid-predictors-cat"  />
<p class="caption">plot of chunk resid-predictors-cat</p>
</div>

``` r
par(mfrow = c(1, 1))
```


``` r
diag_df <- augment(model_prelim)
diag_df %>%
  mutate(`Fitted quintile` = ntile(.fitted, 5)) %>%
  group_by(`Fitted quintile`) %>%
  summarise(`Fitted range` = sprintf("%.0f–%.0f", min(.fitted), max(.fitted)),
            `Residual SD` = round(sd(.resid), 2), .groups = "drop") %>%
  kable(caption = "Residual spread by fitted-value quintile.")
```



Table: Residual spread by fitted-value quintile.

| Fitted quintile|Fitted range | Residual SD|
|---------------:|:------------|-----------:|
|               1|97–114       |       10.67|
|               2|114–119      |       12.63|
|               3|119–124      |       14.12|
|               4|124–128      |       15.90|
|               5|128–141      |       19.70|

## 8. Addressing Non-linearity in Age


``` r
model_quad <- lm(
  BPSysAve ~ Age + I(Age^2) + BMI + DirectChol + TotChol + Poverty +
    SleepHrsNight + AlcoholYear +
    Gender + Smoke100 + PhysActive +
    Gender:Age + Gender:I(Age^2),
  data = nhanes_adult
)
```


``` r
fit_prelim <- glance(model_prelim)
fit_quad   <- glance(model_quad)

tibble(
  Model        = c("Linear Age", "Quadratic Age"),
  `R²`         = round(c(fit_prelim$r.squared, fit_quad$r.squared), 4),
  `Adj. R²`    = round(c(fit_prelim$adj.r.squared, fit_quad$adj.r.squared), 4),
  AIC          = round(c(fit_prelim$AIC, fit_quad$AIC), 1),
  `Resid. SE`  = round(c(fit_prelim$sigma, fit_quad$sigma), 3)
) %>%
  kable(caption = "Model comparison: linear vs quadratic Age term.")
```



Table: Model comparison: linear vs quadratic Age term.

|Model         |     R²| Adj. R²|     AIC| Resid. SE|
|:-------------|------:|-------:|-------:|---------:|
|Linear Age    | 0.2253|  0.2226| 26435.8|    14.963|
|Quadratic Age | 0.2341|  0.2309| 26403.4|    14.883|


``` r
par(mfrow = c(1, 2))
plot(fitted(model_quad), resid(model_quad),
     main = "Residuals vs Fitted (Quadratic)", xlab = "Fitted SBP (mm Hg)", ylab = "Residuals",
     pch = ".", col = rgb(0, 0, 0, 0.3))
abline(h = 0, col = "red", lty = 2)
plot(nhanes_adult$Age, resid(model_quad),
     main = "Residuals vs Age (Quadratic)", xlab = "Age (years)", ylab = "Residuals",
     pch = ".", col = rgb(0, 0, 0, 0.3))
abline(h = 0, col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s08_resid_quad_age.png" alt="plot of chunk resid-quad"  />
<p class="caption">plot of chunk resid-quad</p>
</div>

``` r
par(mfrow = c(1, 1))
```

## 9. Box-Cox Transformation

### 9.1 Response Transformation


``` r
####################################
### uncomment and run to view Box-Cox profile, then comment back ###
# summary(powerTransform(model_prelim))
# MASS::boxcox(model_prelim, lambda = seq(-2, 2, by = 0.05))
####################################

suppressWarnings(summary(powerTransform(model_prelim)))
```

```
## bcPower Transformation to Normality 
##    Est Power Rounded Pwr Wald Lwr Bnd Wald Upr Bnd
## Y1   -0.9496          -1      -1.1332      -0.7661
## 
## Likelihood ratio test that transformation parameter is equal to 0
##  (log transformation)
##                            LRT df       pval
## LR test, lambda = (0) 105.9884  1 < 2.22e-16
## 
## Likelihood ratio test that no transformation is needed
##                            LRT df       pval
## LR test, lambda = (1) 462.2178  1 < 2.22e-16
```

``` r
MASS::boxcox(model_prelim, lambda = seq(-2, 2, by = 0.05))
```

<div class="figure" style="text-align: center">
<img src="results/s09-1_boxcox_profile.png" alt="plot of chunk boxcox-response"  />
<p class="caption">plot of chunk boxcox-response</p>
</div>


``` r
SBP_inv <- 1 / nhanes_adult$BPSysAve

model_bc <- lm(
  SBP_inv ~ Age + BMI + DirectChol + TotChol + Poverty +
    SleepHrsNight + AlcoholYear +
    Gender + Smoke100 + PhysActive +
    Gender:Age,
  data = nhanes_adult
)
```

#### Residuals vs Fitted and Q-Q Plot


``` r
par(mfrow = c(1, 2))
plot(fitted(model_bc), resid(model_bc),
     main = "Residuals vs Fitted (Inverse SBP)",
     xlab = "Fitted 1/SBP", ylab = "Residuals",
     pch = ".", col = rgb(0, 0, 0, 0.3))
abline(h = 0, col = "red", lty = 2)
qqnorm(rstandard(model_bc), main = "Normal Q-Q (Inverse SBP)",
       xlab = "Theoretical quantiles", ylab = "Standardized residuals",
       pch = ".", col = rgb(0, 0, 0, 0.3))
qqline(rstandard(model_bc), col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s09-1_transformed_resid_qq.png" alt="plot of chunk bc-resid-qq"  />
<p class="caption">plot of chunk bc-resid-qq</p>
</div>

``` r
par(mfrow = c(1, 1))
```

#### Residuals vs Predictors


``` r
par(mfrow = c(2, 4))
for (v in num_vars) {
  plot(nhanes_adult[[v]], resid(model_bc),
       main = paste("Residuals vs", v), xlab = v, ylab = "Residuals",
       pch = ".", col = rgb(0, 0, 0, 0.3))
  abline(h = 0, col = "red", lty = 2)
}
par(mfrow = c(1, 1))
```

<div class="figure" style="text-align: center">
<img src="results/s09-1_transformed_resid_num.png" alt="plot of chunk bc-resid-num"  />
<p class="caption">plot of chunk bc-resid-num</p>
</div>


``` r
par(mfrow = c(1, 3))
for (v in cat_vars) {
  boxplot(resid(model_bc) ~ nhanes_adult[[v]],
          main = paste("Residuals vs", v), xlab = v, ylab = "Residuals",
          col = "grey85")
  abline(h = 0, col = "red", lty = 2)
}
```

<div class="figure" style="text-align: center">
<img src="results/s09-1_transformed_resid_cat.png" alt="plot of chunk bc-resid-cat"  />
<p class="caption">plot of chunk bc-resid-cat</p>
</div>

``` r
par(mfrow = c(1, 1))
```

#### Constant Variance Check


``` r
data.frame(fitted_bc = fitted(model_bc), resid_bc = resid(model_bc)) %>%
  mutate(quintile = ntile(fitted_bc, 5)) %>%
  group_by(quintile) %>%
  summarise(`Fitted range` = sprintf("%.5f–%.5f", min(fitted_bc), max(fitted_bc)),
            `Residual SD` = round(sd(resid_bc), 6), .groups = "drop") %>%
  kable(caption = "Residual spread by fitted-value quintile (inverse SBP model).")
```



Table: Residual spread by fitted-value quintile (inverse SBP model).

| quintile|Fitted range    | Residual SD|
|--------:|:---------------|-----------:|
|        1|0.00710–0.00796 |    0.001121|
|        2|0.00796–0.00823 |    0.000984|
|        3|0.00823–0.00849 |    0.000954|
|        4|0.00849–0.00884 |    0.000881|
|        5|0.00884–0.01005 |    0.000875|

### 9.2 Predictor Transformations


``` r
pos_vars <- c("Age", "BMI", "DirectChol", "TotChol", "SleepHrsNight")

####################################
### uncomment and run to view suggested lambdas, then comment back ###
# summary(powerTransform(nhanes_adult[, pos_vars]))
####################################
# AlcoholYear and Poverty contain zeros, so powerTransform cannot be applied; left untransformed.
# BMI: suggested lambda is near 1 (identity transformation); left untransformed.
```


``` r
Age_bc        <- nhanes_adult$Age^(1/3)
DirectChol_bc <- log(nhanes_adult$DirectChol)
TotChol_bc    <- log(nhanes_adult$TotChol)
SleepHrs_bc   <- nhanes_adult$SleepHrsNight^(3/2)

model_all_bc <- lm(
  SBP_inv ~ Age_bc + BMI + DirectChol_bc + TotChol_bc + Poverty +
    SleepHrs_bc + AlcoholYear +
    Gender + Smoke100 + PhysActive +
    Gender:Age_bc,
  data = nhanes_adult
)
```

### 9.3 Model Comparison


``` r
par(mfrow = c(5, 3))

plot(fitted(model_prelim), resid(model_prelim), main = "Untransformed",
     xlab = "Fitted", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(fitted(model_bc), resid(model_bc), main = "Transformed Y only",
     xlab = "Fitted", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(fitted(model_all_bc), resid(model_all_bc), main = "All Transformed",
     xlab = "Fitted", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)

plot(nhanes_adult$Age, resid(model_prelim), main = "Untransformed",
     xlab = "Age", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(nhanes_adult$Age, resid(model_bc), main = "Transformed Y only",
     xlab = "Age", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(Age_bc, resid(model_all_bc), main = "All Transformed",
     xlab = "Age^(1/3)", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)

plot(nhanes_adult$DirectChol, resid(model_prelim), main = "Untransformed",
     xlab = "DirectChol", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(nhanes_adult$DirectChol, resid(model_bc), main = "Transformed Y only",
     xlab = "DirectChol", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(DirectChol_bc, resid(model_all_bc), main = "All Transformed",
     xlab = "log(DirectChol)", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)

plot(nhanes_adult$TotChol, resid(model_prelim), main = "Untransformed",
     xlab = "TotChol", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(nhanes_adult$TotChol, resid(model_bc), main = "Transformed Y only",
     xlab = "TotChol", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(TotChol_bc, resid(model_all_bc), main = "All Transformed",
     xlab = "log(TotChol)", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)

plot(nhanes_adult$SleepHrsNight, resid(model_prelim), main = "Untransformed",
     xlab = "SleepHrsNight", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(nhanes_adult$SleepHrsNight, resid(model_bc), main = "Transformed Y only",
     xlab = "SleepHrsNight", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
plot(SleepHrs_bc, resid(model_all_bc), main = "All Transformed",
     xlab = "Sleep^(3/2)", ylab = "Residuals", pch = ".", col = rgb(0,0,0,0.3))
abline(h = 0, col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s09-3_model_comparison_resid.png" alt="plot of chunk boxcox-compare"  />
<p class="caption">plot of chunk boxcox-compare</p>
</div>

``` r
par(mfrow = c(1, 1))
```


``` r
par(mfrow = c(1, 3))
qqnorm(rstandard(model_prelim), main = "Untransformed",
       pch = ".", col = rgb(0,0,0,0.3))
qqline(rstandard(model_prelim), col = "red", lty = 2)
qqnorm(rstandard(model_bc), main = "Transformed Y only",
       pch = ".", col = rgb(0,0,0,0.3))
qqline(rstandard(model_bc), col = "red", lty = 2)
qqnorm(rstandard(model_all_bc), main = "All Transformed",
       pch = ".", col = rgb(0,0,0,0.3))
qqline(rstandard(model_all_bc), col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s09-3_model_comparison_qq.png" alt="plot of chunk boxcox-qq"  />
<p class="caption">plot of chunk boxcox-qq</p>
</div>

``` r
par(mfrow = c(1, 1))
```

## 10. Leverage, Outliers, Influence and Collinearity


``` r
nhanes_t <- nhanes_adult %>%
  mutate(SBP_inv       = 1 / BPSysAve,
         Age_bc        = Age^(1/3),
         DirectChol_bc = log(DirectChol),
         TotChol_bc    = log(TotChol),
         SleepHrs_bc   = SleepHrsNight^(3/2))

model_work <- lm(
  SBP_inv ~ Age_bc + BMI + DirectChol_bc + TotChol_bc + Poverty +
    SleepHrs_bc + AlcoholYear + Gender + Smoke100 + PhysActive +
    Gender:Age_bc,
  data = nhanes_t
)

n <- nobs(model_work)
p <- length(coef(model_work)) - 1
```

### 10.1 Leverage


``` r
h <- hatvalues(model_work)
h_cut <- 2 * (p + 1) / n

cat("Cutoff 2(p+1)/n =", round(h_cut, 4), "\n")
```

```
## Cutoff 2(p+1)/n = 0.0075
```

``` r
cat("High leverage points (> 2(p+1)/n):", sum(h > h_cut), "\n")
```

```
## High leverage points (> 2(p+1)/n): 63
```

``` r
cat("Very high leverage (> 3(p+1)/n):  ", sum(h > 1.5 * h_cut), "\n")
```

```
## Very high leverage (> 3(p+1)/n):   15
```

``` r
cat("Maximum leverage:", round(max(h), 4), "\n")
```

```
## Maximum leverage: 0.016
```

``` r
plot(h, pch = ".", cex = 3, col = rgb(0, 0, 0, 0.4),
     main = "Leverage (hat values)", xlab = "Observation", ylab = expression(h[ii]))
abline(h = c(h_cut, 1.5 * h_cut), col = c("orange", "red"), lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s10-1_leverage.png" alt="plot of chunk leverage"  />
<p class="caption">plot of chunk leverage</p>
</div>


``` r
nhanes_t %>%
  mutate(row = row_number(), leverage = h) %>%
  arrange(desc(leverage)) %>%
  select(row, leverage, BPSysAve, Age, BMI, DirectChol, TotChol, Poverty,
         SleepHrsNight, AlcoholYear, Gender) %>%
  head(15) %>%
  { lev_tab <<- .; . } %>%
  kable(digits = 3, caption = "15 highest-leverage observations.")
```



Table: 15 highest-leverage observations.

|  row| leverage| BPSysAve| Age|   BMI| DirectChol| TotChol| Poverty| SleepHrsNight| AlcoholYear|Gender |
|----:|--------:|--------:|---:|-----:|----------:|-------:|-------:|-------------:|-----------:|:------|
| 2653|    0.016|      148|  46| 62.80|       1.55|    5.56|    3.78|             4|         364|female |
| 1323|    0.015|      124|  39| 67.83|       0.96|    6.10|    1.02|            10|           2|female |
|  647|    0.015|      134|  60| 66.96|       1.84|    5.38|    0.84|             6|          12|female |
| 1300|    0.015|       92|  37| 63.91|       1.37|    3.96|    1.81|             3|         104|male   |
|  491|    0.014|       95|  70| 53.78|       2.97|    5.15|    5.00|             7|         364|female |
| 1712|    0.014|      139|  43| 28.82|       0.62|   13.65|    1.12|             8|         208|male   |
| 2784|    0.014|      108|  30| 69.00|       0.96|    4.42|    1.52|             8|           5|female |
|  375|    0.014|      124|  70| 63.89|       1.40|    3.70|    3.43|             5|           0|female |
| 2473|    0.014|       98|  25| 21.50|       0.83|    1.53|    0.22|             5|           2|female |
| 2439|    0.012|      129|  80| 23.50|       0.67|    2.30|    1.63|             8|           0|female |
| 2919|    0.012|      132|  31| 63.30|       0.93|    3.90|    2.72|             6|         156|male   |
| 2040|    0.012|      120|  50| 36.50|       0.70|   12.28|    0.73|             5|           0|female |
| 1031|    0.012|      141|  80| 15.86|       2.38|    6.36|    5.00|            12|          12|female |
| 1896|    0.011|      132|  72| 41.70|       0.67|    2.40|    1.12|             5|           0|female |
| 1569|    0.011|      103|  22| 61.01|       0.80|    3.49|    0.66|             6|           1|female |

``` r
write.csv(lev_tab, "results/leverage_top15.csv", row.names = FALSE)
```

### 10.2 Outliers (standardized residuals)


``` r
r <- rstandard(model_work)

tibble(Threshold = c("|r| > 2", "|r| > 3", "|r| > 4"),
       Count     = c(sum(abs(r) > 2), sum(abs(r) > 3), sum(abs(r) > 4)),
       Percent   = round(100 * Count / n, 2),
       `Expected if normal (%)` = c(4.55, 0.27, 0.006)) %>%
  kable(caption = "Standardized-residual outliers.")
```



Table: Standardized-residual outliers.

|Threshold         | Count| Percent| Expected if normal (%)|
|:-----------------|-----:|-------:|----------------------:|
|&#124;r&#124; > 2 |   171|    5.34|                  4.550|
|&#124;r&#124; > 3 |    25|    0.78|                  0.270|
|&#124;r&#124; > 4 |     6|    0.19|                  0.006|

``` r
par(mfrow = c(1, 2))
plot(fitted(model_work), r, pch = ".", cex = 3, col = rgb(0, 0, 0, 0.4),
     main = "Standardized residuals vs Fitted", xlab = "Fitted 1/SBP", ylab = "Standardized residual")
abline(h = c(-4, 4), col = "red", lty = 2)
plot(h, r, pch = ".", cex = 3, col = rgb(0, 0, 0, 0.4),
     main = "Leverage vs standardized residual", xlab = "Leverage", ylab = "Standardized residual")
abline(h = c(-4, 4), v = h_cut, col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s10-2_outliers.png" alt="plot of chunk outliers"  />
<p class="caption">plot of chunk outliers</p>
</div>

``` r
par(mfrow = c(1, 1))
```


``` r
nhanes_t %>%
  mutate(row = row_number(), std_resid = r) %>%
  filter(abs(std_resid) > 4) %>%
  arrange(desc(abs(std_resid))) %>%
  select(row, std_resid, BPSysAve, Age, Gender, BMI, DirectChol, TotChol, Poverty) %>%
  head(20) %>%
  { out_tab <<- .; . } %>%
  kable(digits = 2, caption = "Observations with |standardized residual| > 4 (course cutoff for n >= 50).")
```



Table: Observations with |standardized residual| > 4 (course cutoff for n >= 50).

|  row| std_resid| BPSysAve| Age|Gender |   BMI| DirectChol| TotChol| Poverty|
|----:|---------:|--------:|---:|:------|-----:|----------:|-------:|-------:|
|  451|      4.82|       80|  76|male   | 32.15|       1.45|    4.60|    2.75|
| 2564|      4.67|       81|  63|male   | 20.60|       1.40|    4.97|    0.81|
|   47|      4.63|       80|  70|female | 40.46|       0.98|    3.80|    5.00|
| 1172|      4.56|       78|  51|female | 18.62|       1.32|    6.88|    0.00|
|  266|      4.39|       82|  66|male   | 32.14|       1.45|    4.47|    5.00|
|  278|      4.23|       82|  68|female | 31.04|       0.85|    3.47|    2.40|

``` r
write.csv(out_tab, "results/outliers_std_resid.csv", row.names = FALSE)
```

### 10.3 Influence


``` r
cd <- cooks.distance(model_work)
dffits_v <- dffits(model_work)
dfb <- dfbetas(model_work)

cd_cut     <- qf(0.5, p + 1, n - p - 1)
dffits_cut <- 2 * sqrt((p + 1) / n)
dfb_cut    <- 2 / sqrt(n)
int_col    <- "Age_bc:Gendermale"

cat("Cook's D cutoff qf(0.5, p+1, n-p-1) =", round(cd_cut, 4), "\n")
```

```
## Cook's D cutoff qf(0.5, p+1, n-p-1) = 0.9452
```

``` r
cat("Cook's D > cutoff:", sum(cd > cd_cut), "  Max Cook's D:", round(max(cd), 4), "\n")
```

```
## Cook's D > cutoff: 0   Max Cook's D: 0.0131
```

``` r
cat("|DFFITS| > 2*sqrt((p+1)/n):", sum(abs(dffits_v) > dffits_cut), "\n")
```

```
## |DFFITS| > 2*sqrt((p+1)/n): 187
```

``` r
cat("|DFBETAS| > 2/sqrt(n) (any coefficient):", sum(apply(abs(dfb) > dfb_cut, 1, any)), "\n\n")
```

```
## |DFBETAS| > 2/sqrt(n) (any coefficient): 750
```

``` r
cat("Leverage h_ii > cutoff:\n"); print(unname(which(h > h_cut)))
```

```
## Leverage h_ii > cutoff:
```

```
##  [1]   67  115  136  214  240  316  375  470  491  495  508  514  524  643  647
## [16]  850  866  953 1031 1056 1062 1174 1191 1197 1198 1203 1300 1323 1337 1492
## [31] 1519 1523 1569 1642 1676 1712 1749 1878 1887 1896 2015 2020 2040 2110 2218
## [46] 2310 2370 2439 2460 2473 2527 2542 2582 2633 2653 2678 2715 2731 2784 2910
## [61] 2919 2973 3067
```

``` r
cat("Outliers |r_i| > 4:\n"); print(unname(which(abs(r) > 4)))
```

```
## Outliers |r_i| > 4:
```

```
## [1]   47  266  278  451 1172 2564
```

``` r
cat("Cook's D > cutoff:\n"); print(unname(which(cd > cd_cut)))
```

```
## Cook's D > cutoff:
```

```
## integer(0)
```

``` r
cat("|DFFITS| > cutoff:\n"); print(unname(which(abs(dffits_v) > dffits_cut)))
```

```
## |DFFITS| > cutoff:
```

```
##   [1]   11   17   41   47   53   56   71   82   95  100  162  174  199  229  245
##  [16]  252  266  278  300  302  307  313  316  378  410  411  417  431  446  451
##  [31]  452  456  475  491  508  530  562  580  603  610  624  637  643  676  696
##  [46]  705  719  755  778  788  807  827  848  849  866  880  888  915  936  961
##  [61] 1002 1009 1022 1036 1052 1062 1066 1075 1078 1095 1130 1133 1172 1191 1197
##  [76] 1198 1210 1216 1295 1296 1300 1303 1308 1332 1386 1408 1414 1428 1431 1435
##  [91] 1437 1438 1447 1448 1464 1489 1518 1521 1524 1557 1558 1567 1572 1584 1587
## [106] 1602 1603 1608 1715 1746 1800 1816 1844 1846 1867 1911 1921 1923 1947 1974
## [121] 2031 2037 2046 2052 2090 2098 2137 2175 2180 2194 2196 2205 2207 2217 2230
## [136] 2299 2341 2380 2386 2412 2426 2515 2520 2530 2532 2534 2537 2564 2588 2592
## [151] 2593 2603 2629 2637 2641 2647 2653 2658 2660 2673 2706 2715 2807 2814 2836
## [166] 2842 2843 2845 2856 2877 2906 2913 2915 2936 2944 2973 3020 3031 3049 3057
## [181] 3058 3067 3088 3092 3094 3155 3190
```

``` r
for (j in seq_len(ncol(dfb))) {
  cat("|DFBETAS| Beta", j - 1, "(", colnames(dfb)[j], "):\n")
  print(unname(which(abs(dfb[, j]) > dfb_cut)))
}
```

```
## |DFBETAS| Beta 0 ( (Intercept) ):
##   [1]   22   30   41   47   53   56   72   77   82  138  157  162  174  200  225
##  [16]  254  281  288  302  307  319  358  387  418  434  441  446  464  475  478
##  [31]  491  510  524  562  575  580  586  593  603  610  616  676  682  687  709
##  [46]  719  730  755  773  788  798  827  880  936  961  964  966 1009 1015 1027
##  [61] 1031 1036 1056 1064 1078 1095 1130 1164 1188 1198 1224 1264 1300 1301 1321
##  [76] 1329 1338 1361 1408 1428 1438 1444 1466 1491 1493 1587 1602 1608 1676 1698
##  [91] 1699 1736 1738 1746 1767 1795 1800 1805 1833 1845 1846 1867 1921 1947 1963
## [106] 1967 1974 1993 2037 2074 2098 2163 2175 2180 2182 2195 2196 2201 2205 2212
## [121] 2243 2276 2291 2294 2295 2299 2313 2324 2350 2355 2376 2404 2412 2414 2463
## [136] 2514 2534 2537 2540 2558 2564 2582 2584 2588 2592 2619 2623 2628 2629 2649
## [151] 2658 2660 2661 2715 2724 2749 2756 2782 2843 2876 2877 2878 2895 2899 2906
## [166] 2909 2913 2914 2925 2934 2936 2944 2953 2963 2973 2993 3013 3029 3030 3043
## [181] 3049 3051 3057 3058 3070 3088 3093 3094 3113 3126 3139 3174 3190
## |DFBETAS| Beta 1 ( Age_bc ):
##   [1]   22   30   47   53   77   82   83   95  115  138  143  157  161  162  174
##  [16]  214  227  254  263  278  281  288  316  319  324  343  358  387  418  446
##  [31]  491  493  508  517  562  567  580  593  597  603  615  616  624  635  673
##  [46]  677  682  700  709  710  730  750  755  772  773  788  793  798  830  848
##  [61]  849  890  906  936  961  964  987 1002 1009 1014 1015 1027 1036 1052 1064
##  [76] 1075 1078 1080 1095 1098 1111 1164 1179 1198 1216 1224 1227 1297 1301 1321
##  [91] 1361 1408 1428 1444 1464 1482 1491 1518 1521 1543 1560 1561 1584 1587 1602
## [106] 1604 1608 1625 1698 1699 1736 1771 1782 1785 1795 1800 1842 1845 1867 1921
## [121] 1927 1930 1963 1967 2035 2037 2074 2090 2123 2161 2163 2175 2180 2194 2195
## [136] 2205 2221 2243 2250 2294 2295 2301 2324 2330 2342 2350 2375 2376 2404 2414
## [151] 2426 2451 2463 2465 2497 2537 2540 2558 2574 2584 2628 2629 2649 2690 2724
## [166] 2749 2756 2843 2876 2877 2895 2909 2912 2913 2915 2925 2934 2944 2948 2953
## [181] 2960 2963 3009 3010 3013 3029 3030 3043 3049 3051 3058 3066 3086 3088 3092
## [196] 3094 3102 3126 3160 3174 3190 3199
## |DFBETAS| Beta 2 ( BMI ):
##   [1]   11   47   48   53   56   62   93  115  150  162  174  211  214  225  233
##  [16]  266  270  278  284  288  294  300  302  307  316  323  333  375  377  431
##  [31]  446  451  452  456  457  460  465  470  475  491  508  562  579  595  597
##  [46]  610  624  643  699  708  719  728  788  807  847  866  892  915  922  936
##  [61]  956  961 1009 1052 1075 1078 1095 1108 1120 1135 1154 1172 1174 1178 1198
##  [76] 1216 1264 1288 1295 1300 1308 1414 1431 1464 1521 1529 1543 1549 1555 1567
##  [91] 1569 1622 1629 1664 1669 1707 1715 1746 1753 1788 1805 1846 1878 1884 1906
## [106] 1954 1963 1974 2035 2046 2060 2066 2090 2096 2107 2137 2163 2170 2201 2205
## [121] 2217 2230 2263 2299 2347 2380 2443 2463 2507 2515 2520 2527 2532 2534 2537
## [136] 2564 2567 2588 2623 2637 2653 2657 2673 2690 2715 2767 2784 2797 2842 2859
## [151] 2877 2912 2913 2925 2936 3020 3049 3057 3060 3088 3093 3094 3107 3133 3139
## [166] 3179 3190
## |DFBETAS| Beta 3 ( DirectChol_bc ):
##   [1]    4   11   14   30   47   56   64   71   76   82   95  125  127  157  200
##  [16]  211  214  246  252  254  266  278  285  288  300  302  333  370  393  419
##  [31]  446  451  452  456  475  491  577  579  643  651  665  676  682  696  699
##  [46]  705  708  719  730  738  739  754  763  764  781  788  798  825  941  956
##  [61]  961 1005 1009 1022 1027 1052 1062 1066 1074 1095 1133 1154 1172 1174 1181
##  [76] 1197 1210 1216 1230 1233 1263 1288 1296 1300 1303 1306 1308 1343 1346 1354
##  [91] 1368 1426 1435 1437 1438 1441 1445 1447 1464 1489 1507 1529 1555 1557 1558
## [106] 1572 1583 1587 1589 1599 1602 1603 1633 1667 1681 1685 1712 1715 1721 1758
## [121] 1800 1867 1903 1904 1911 1936 1954 1960 1974 1982 2031 2035 2037 2090 2137
## [136] 2163 2175 2180 2197 2207 2217 2220 2334 2343 2386 2482 2483 2532 2534 2547
## [151] 2548 2567 2576 2582 2584 2588 2589 2606 2612 2629 2636 2637 2647 2673 2710
## [166] 2715 2749 2756 2797 2802 2807 2814 2827 2842 2925 2936 2964 3020 3058 3112
## [181] 3123 3124 3141 3190
## |DFBETAS| Beta 4 ( TotChol_bc ):
##   [1]   41   47   54   72   93   95  161  162  199  225  235  240  254  266  278
##  [16]  285  300  302  316  326  411  417  452  456  464  475  491  516  517  520
##  [31]  562  595  603  610  637  643  676  705  788  807  827  848  849  864  866
##  [46]  880  890  915  922  939  961  969  987  994 1003 1005 1009 1022 1027 1029
##  [61] 1036 1052 1075 1095 1098 1130 1154 1172 1174 1175 1179 1185 1202 1210 1259
##  [76] 1260 1297 1300 1303 1308 1311 1332 1338 1348 1361 1379 1386 1427 1428 1435
##  [91] 1438 1447 1480 1500 1509 1518 1524 1529 1536 1538 1542 1557 1560 1586 1587
## [106] 1589 1603 1606 1608 1625 1666 1670 1699 1712 1746 1785 1805 1844 1846 1885
## [121] 1921 1923 1947 1960 1972 2046 2052 2066 2087 2098 2109 2110 2170 2194 2196
## [136] 2201 2203 2205 2207 2212 2217 2220 2231 2238 2341 2342 2375 2386 2412 2426
## [151] 2473 2527 2532 2538 2582 2583 2588 2592 2593 2603 2606 2619 2629 2636 2647
## [166] 2658 2660 2673 2706 2767 2809 2836 2837 2845 2926 2936 2943 2944 2968 2973
## [181] 2993 3010 3020 3042 3067 3068 3088 3092 3143
## |DFBETAS| Beta 5 ( Poverty ):
##   [1]   30   41   42   47   62   82  143  199  229  252  266  300  302  313  316
##  [16]  378  387  410  417  431  437  446  491  516  530  585  589  593  601  603
##  [31]  615  616  624  637  643  651  665  676  696  699  778  788  847  848  850
##  [46]  860  864  866  888  915  948  961  967  994 1000 1002 1009 1052 1053 1062
##  [61] 1064 1066 1075 1078 1095 1106 1108 1115 1130 1154 1172 1181 1202 1207 1210
##  [76] 1292 1295 1296 1332 1343 1354 1370 1379 1386 1402 1431 1437 1447 1448 1462
##  [91] 1464 1491 1524 1541 1557 1558 1568 1572 1574 1587 1602 1603 1608 1685 1746
## [106] 1758 1800 1805 1816 1842 1867 1947 1974 1982 2031 2032 2044 2048 2052 2060
## [121] 2066 2074 2109 2149 2196 2205 2207 2217 2220 2243 2248 2341 2380 2416 2442
## [136] 2515 2517 2520 2532 2537 2538 2564 2593 2603 2623 2637 2641 2649 2658 2660
## [151] 2673 2706 2712 2715 2726 2753 2756 2782 2825 2836 2842 2843 2845 2877 2883
## [166] 2887 2915 2943 2993 3023 3049 3057 3058 3067 3088 3092 3094 3141 3167 3174
## [181] 3183 3190 3203
## |DFBETAS| Beta 6 ( SleepHrs_bc ):
##   [1]    5   11   14   22   53   54   80   82   87  100  127  162  174  178  237
##  [16]  240  252  266  286  290  302  307  316  326  378  386  410  411  440  446
##  [31]  451  457  475  478  495  508  524  530  567  603  632  661  665  666  673
##  [46]  676  694  696  719  755  773  778  783  788  819  850  939  961  967  983
##  [61]  989 1000 1002 1008 1031 1052 1057 1066 1073 1106 1130 1133 1160 1172 1181
##  [76] 1191 1198 1207 1260 1288 1295 1296 1300 1325 1329 1338 1343 1386 1431 1437
##  [91] 1445 1447 1521 1547 1562 1584 1598 1602 1608 1642 1669 1676 1701 1715 1732
## [106] 1739 1745 1746 1771 1800 1805 1816 1846 1867 1884 1903 1906 1921 1923 1963
## [121] 1965 1974 1985 1993 2015 2046 2059 2090 2134 2144 2163 2194 2217 2230 2243
## [136] 2299 2350 2376 2460 2482 2515 2520 2564 2583 2588 2592 2612 2618 2637 2641
## [151] 2653 2657 2658 2660 2673 2680 2706 2715 2797 2807 2845 2901 2915 2937 2943
## [166] 2944 2964 2978 2998 3009 3010 3029 3049 3082 3092 3094 3106 3155 3193
## |DFBETAS| Beta 7 ( AlcoholYear ):
##   [1]   10   17   56   62   66   76   82   83   90   95  115  125  127  162  164
##  [16]  174  199  229  245  252  262  266  287  300  302  313  316  386  410  411
##  [31]  451  457  491  495  501  507  558  562  580  633  665  676  696  738  745
##  [46]  749  818  866  874  888  954  974 1000 1009 1020 1022 1056 1062 1075 1082
##  [61] 1127 1130 1133 1191 1197 1210 1216 1218 1230 1239 1252 1259 1295 1308 1332
##  [76] 1357 1391 1407 1408 1414 1448 1480 1492 1518 1519 1521 1524 1541 1549 1558
##  [91] 1567 1572 1576 1584 1597 1642 1673 1715 1758 1800 1816 1883 1884 1885 1891
## [106] 1904 1907 1911 1923 1936 1947 1954 2098 2134 2137 2140 2174 2194 2198 2203
## [121] 2207 2242 2268 2278 2334 2341 2347 2368 2380 2383 2390 2412 2419 2448 2489
## [136] 2520 2532 2548 2559 2564 2574 2603 2629 2641 2647 2653 2658 2660 2731 2777
## [151] 2797 2805 2825 2835 2836 2842 2843 2906 2924 2934 2937 2958 2960 2975 3025
## [166] 3031 3038 3049 3058 3067 3078 3155
## |DFBETAS| Beta 8 ( Gendermale ):
##   [1]   17   22   30   47   53   80   82   83   95  100  157  161  162  174  199
##  [16]  229  240  245  254  265  266  278  285  300  302  313  316  319  358  378
##  [31]  410  411  418  446  451  475  491  494  508  530  580  597  603  610  637
##  [46]  643  673  677  696  700  709  719  730  754  755  788  827  830  849  880
##  [61]  888  890  936  961  987 1027 1036 1052 1066 1078 1080 1095 1164 1179 1210
##  [76] 1216 1224 1254 1264 1300 1301 1319 1321 1332 1339 1386 1417 1428 1444 1462
##  [91] 1464 1491 1587 1602 1603 1604 1608 1625 1698 1699 1715 1729 1746 1753 1756
## [106] 1771 1800 1832 1842 1844 1867 1884 1904 1911 1921 1927 1963 1967 2037 2063
## [121] 2074 2090 2109 2128 2161 2163 2172 2175 2180 2194 2201 2205 2243 2250 2294
## [136] 2324 2342 2350 2414 2426 2442 2451 2530 2537 2538 2540 2548 2558 2564 2582
## [151] 2593 2618 2628 2629 2649 2658 2660 2749 2756 2814 2843 2845 2856 2858 2872
## [166] 2877 2909 2912 2913 2924 2925 2939 2944 3030 3031 3043 3049 3051 3058 3067
## [181] 3088 3092 3094 3126 3155 3167 3174 3178 3190
## |DFBETAS| Beta 9 ( Smoke100Yes ):
##   [1]   11   23   30   41   42   47   56   95  100  102  125  161  162  245  266
##  [16]  278  307  364  386  410  411  417  431  446  451  464  475  478  491  494
##  [31]  530  562  579  580  585  593  603  624  637  696  705  709  745  778  807
##  [46]  827  847  849  866  880  888  906  935  939  961  967  994 1002 1009 1022
##  [61] 1052 1053 1066 1075 1078 1095 1130 1160 1172 1191 1197 1207 1210 1216 1223
##  [76] 1232 1254 1296 1300 1308 1343 1361 1386 1417 1426 1431 1437 1438 1462 1464
##  [91] 1489 1518 1521 1524 1529 1541 1555 1558 1567 1587 1602 1608 1685 1699 1715
## [106] 1739 1746 1800 1805 1833 1842 1844 1846 1873 1921 1947 1954 1974 2031 2037
## [121] 2044 2046 2048 2052 2066 2090 2103 2109 2137 2180 2196 2205 2230 2291 2299
## [136] 2328 2334 2347 2375 2380 2390 2412 2426 2463 2484 2517 2520 2530 2532 2537
## [151] 2574 2593 2603 2637 2647 2673 2706 2756 2814 2825 2836 2842 2845 2858 2877
## [166] 2906 2913 2915 2936 2943 2971 2993 3020 3029 3049 3057 3058 3067 3092 3094
## [181] 3106 3155
## |DFBETAS| Beta 10 ( PhysActiveYes ):
##   [1]   11   17   41   47   48   54   56   80   82   95  100  162  164  174  229
##  [16]  245  252  266  278  296  300  302  307  313  347  393  410  411  417  431
##  [31]  437  440  446  451  452  491  494  579  589  593  603  610  615  616  624
##  [46]  637  665  676  750  788  827  848  863  864  866  915  928  936  961  967
##  [61]  994 1002 1009 1036 1052 1053 1062 1064 1066 1073 1078 1080 1095 1130 1143
##  [76] 1172 1198 1202 1207 1210 1216 1264 1295 1296 1303 1332 1339 1343 1414 1417
##  [91] 1428 1431 1437 1438 1447 1448 1464 1489 1555 1557 1559 1567 1572 1587 1597
## [106] 1602 1603 1604 1608 1666 1685 1699 1715 1739 1805 1832 1842 1844 1867 1921
## [121] 1923 1965 2031 2037 2044 2052 2066 2098 2101 2103 2137 2140 2180 2205 2217
## [136] 2220 2230 2250 2299 2324 2334 2341 2347 2380 2386 2390 2442 2515 2520 2534
## [151] 2537 2548 2564 2582 2588 2603 2606 2623 2637 2647 2712 2720 2726 2805 2836
## [166] 2842 2845 2856 2876 2877 2913 2926 2936 2943 2967 3025 3029 3030 3049 3058
## [181] 3063 3067 3082 3092 3094 3124 3140 3155 3190
## |DFBETAS| Beta 11 ( Age_bc:Gendermale ):
##   [1]   17   22   30   47   53   80   82   83   95  100  143  157  161  162  174
##  [16]  199  229  240  245  265  266  278  285  300  302  313  316  319  358  378
##  [31]  410  411  418  446  451  475  491  493  494  508  530  562  580  597  603
##  [46]  610  616  637  643  673  677  696  700  709  719  730  754  755  784  788
##  [61]  827  830  849  880  888  890  936  961  987  994 1001 1027 1036 1052 1066
##  [76] 1075 1078 1080 1095 1179 1210 1216 1224 1225 1254 1264 1300 1301 1319 1321
##  [91] 1332 1339 1386 1417 1428 1431 1444 1462 1464 1491 1521 1584 1602 1603 1604
## [106] 1608 1625 1698 1699 1715 1729 1746 1753 1756 1771 1800 1832 1844 1867 1884
## [121] 1904 1911 1921 1923 1927 1963 1967 2035 2037 2063 2074 2090 2109 2128 2163
## [136] 2175 2180 2194 2201 2205 2243 2250 2324 2350 2380 2414 2426 2442 2517 2530
## [151] 2537 2538 2540 2548 2558 2564 2582 2592 2593 2612 2618 2628 2629 2649 2658
## [166] 2660 2749 2756 2814 2843 2845 2856 2858 2872 2876 2877 2909 2912 2913 2924
## [181] 2925 2926 2939 2944 3010 3029 3030 3031 3043 3049 3051 3058 3067 3088 3092
## [196] 3094 3124 3126 3155 3167 3174 3178 3190 3199 3200
```

``` r
par(mfrow = c(1, 2))
plot(cd, type = "h", main = "Cook's distance", xlab = "Observation", ylab = "Cook's D")
abline(h = cd_cut, col = "red", lty = 2)
plot(dfb[, int_col], type = "h", main = "DFBETAS: Age x Male", xlab = "Observation", ylab = "DFBETAS")
abline(h = c(-dfb_cut, dfb_cut), col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s10-3_influence_cooks_dfbetas.png" alt="plot of chunk influence"  />
<p class="caption">plot of chunk influence</p>
</div>

``` r
par(mfrow = c(1, 1))
```

### 10.4 Refit without unusual points


``` r
drop_idx <- which(cd > cd_cut | (h > h_cut & abs(r) > 4))
cat("Observations flagged by primary criterion:", length(drop_idx),
    sprintf("(%.1f%% of n)\n", 100 * length(drop_idx) / n))
```

```
## Observations flagged by primary criterion: 0 (0.0% of n)
```

``` r
if (length(drop_idx) > 0) {
  model_trim <- update(model_work, data = nhanes_t[-drop_idx, ])

  comp <- bind_rows(
    tidy(model_work, conf.int = TRUE) %>% mutate(Model = "Full"),
    tidy(model_trim, conf.int = TRUE) %>% mutate(Model = "Without flagged")
  ) %>%
    select(Model, term, estimate, conf.low, conf.high, p.value) %>%
    pivot_wider(names_from = Model,
                values_from = c(estimate, conf.low, conf.high, p.value)) %>%
    mutate(`% change in estimate` =
             round(100 * (`estimate_Without flagged` - estimate_Full) / abs(estimate_Full), 1))

  comp %>%
    select(term, estimate_Full, `estimate_Without flagged`, `% change in estimate`,
           p.value_Full, `p.value_Without flagged`) %>%
    kable(digits = 5, caption = "Coefficients with and without influential points.")

  comp %>%
    filter((p.value_Full < 0.05) != (`p.value_Without flagged` < 0.05) |
             sign(estimate_Full) != sign(`estimate_Without flagged`)) %>%
    select(term, estimate_Full, `estimate_Without flagged`, p.value_Full, `p.value_Without flagged`)
} else {
  cat("No observations meet the primary criterion.\n")
  cat("Alternative check: dropping", sum(abs(r) > 4), "outliers (|r| > 4) and",
      sum(h > 1.5 * h_cut), "very-high-leverage points (> 3(p+1)/n).\n\n")

  drop_alt <- which(abs(r) > 4 | h > 1.5 * h_cut)
  model_trim <- update(model_work, data = nhanes_t[-drop_alt, ])

  comp <- bind_rows(
    tidy(model_work, conf.int = TRUE) %>% mutate(Model = "Full"),
    tidy(model_trim, conf.int = TRUE) %>% mutate(Model = "Sensitivity")
  ) %>%
    select(Model, term, estimate, conf.low, conf.high, p.value) %>%
    pivot_wider(names_from = Model,
                values_from = c(estimate, conf.low, conf.high, p.value)) %>%
    mutate(`% change` =
             round(100 * (estimate_Sensitivity - estimate_Full) / abs(estimate_Full), 1))

  comp %>%
    select(term, estimate_Full, estimate_Sensitivity, `% change`,
           p.value_Full, p.value_Sensitivity) %>%
    kable(digits = 5, caption = "Coefficients: full model vs alternative sensitivity check (outliers + very-high-leverage removed).")

  comp %>%
    filter((p.value_Full < 0.05) != (p.value_Sensitivity < 0.05) |
             sign(estimate_Full) != sign(estimate_Sensitivity)) %>%
    select(term, estimate_Full, estimate_Sensitivity, p.value_Full, p.value_Sensitivity)
}
```

```
## No observations meet the primary criterion.
## Alternative check: dropping 6 outliers (|r| > 4) and 15 very-high-leverage points (> 3(p+1)/n).
```

```
## # A tibble: 0 × 5
## # ℹ 5 variables: term <chr>, estimate_Full <dbl>, estimate_Sensitivity <dbl>,
## #   p.value_Full <dbl>, p.value_Sensitivity <dbl>
```


``` r
par(mfrow = c(1, 2))
plot(fitted(model_trim), resid(model_trim), pch = ".", cex = 3, col = rgb(0, 0, 0, 0.4),
     main = "Residuals vs Fitted (sensitivity check)", xlab = "Fitted", ylab = "Residuals")
abline(h = 0, col = "red", lty = 2)
qqnorm(rstandard(model_trim), pch = ".", cex = 3, col = rgb(0, 0, 0, 0.4),
       main = "Normal Q-Q (sensitivity check)")
qqline(rstandard(model_trim), col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s10-4_refit_sensitivity.png" alt="plot of chunk refit-plots"  />
<p class="caption">plot of chunk refit-plots</p>
</div>

``` r
par(mfrow = c(1, 1))
```

### 10.5 Collinearity


``` r
cor_mat <- cor(nhanes_t[, c("Age", "BMI", "DirectChol", "TotChol", "Poverty",
                            "SleepHrsNight", "AlcoholYear")])
kable(round(cor_mat, 2), caption = "Correlation matrix of numeric predictors (original scale).")
```



Table: Correlation matrix of numeric predictors (original scale).

|              |  Age|   BMI| DirectChol| TotChol| Poverty| SleepHrsNight| AlcoholYear|
|:-------------|----:|-----:|----------:|-------:|-------:|-------------:|-----------:|
|Age           | 1.00|  0.05|       0.11|    0.13|    0.15|          0.06|        0.09|
|BMI           | 0.05|  1.00|      -0.33|    0.01|   -0.08|         -0.05|       -0.15|
|DirectChol    | 0.11| -0.33|       1.00|    0.19|    0.14|          0.05|        0.24|
|TotChol       | 0.13|  0.01|       0.19|    1.00|    0.03|          0.01|        0.07|
|Poverty       | 0.15| -0.08|       0.14|    0.03|    1.00|          0.07|        0.17|
|SleepHrsNight | 0.06| -0.05|       0.05|    0.01|    0.07|          1.00|        0.05|
|AlcoholYear   | 0.09| -0.15|       0.24|    0.07|    0.17|          0.05|        1.00|

``` r
cor_bc <- cor(nhanes_t[, c("Age_bc", "BMI", "DirectChol_bc", "TotChol_bc",
                            "Poverty", "SleepHrs_bc", "AlcoholYear")])
kable(round(cor_bc, 2), caption = "Correlation matrix of numeric predictors (transformed scale, as used in model_work).")
```



Table: Correlation matrix of numeric predictors (transformed scale, as used in model_work).

|              | Age_bc|   BMI| DirectChol_bc| TotChol_bc| Poverty| SleepHrs_bc| AlcoholYear|
|:-------------|------:|-----:|-------------:|----------:|-------:|-----------:|-----------:|
|Age_bc        |   1.00|  0.06|          0.10|       0.15|    0.17|        0.05|        0.09|
|BMI           |   0.06|  1.00|         -0.34|       0.02|   -0.08|       -0.04|       -0.15|
|DirectChol_bc |   0.10| -0.34|          1.00|       0.19|    0.15|        0.05|        0.23|
|TotChol_bc    |   0.15|  0.02|          0.19|       1.00|    0.04|        0.01|        0.07|
|Poverty       |   0.17| -0.08|          0.15|       0.04|    1.00|        0.06|        0.17|
|SleepHrs_bc   |   0.05| -0.04|          0.05|       0.01|    0.06|        1.00|        0.05|
|AlcoholYear   |   0.09| -0.15|          0.23|       0.07|    0.17|        0.05|        1.00|

``` r
write.csv(as.data.frame(round(cor_bc, 2)), "results/correlation_matrix_transformed.csv")

model_noint <- update(model_work, . ~ . - Gender:Age_bc)
vif_tab <- car::vif(model_noint)
kable(round(vif_tab, 2), caption = "VIF (GVIF for factors) from the model without the interaction. > 5 is a concern, > 10 is severe.")
```



Table: VIF (GVIF for factors) from the model without the interaction. > 5 is a concern, > 10 is severe.

|              |    x|
|:-------------|----:|
|Age_bc        | 1.15|
|BMI           | 1.19|
|DirectChol_bc | 1.47|
|TotChol_bc    | 1.06|
|Poverty       | 1.15|
|SleepHrs_bc   | 1.02|
|AlcoholYear   | 1.19|
|Gender        | 1.23|
|Smoke100      | 1.09|
|PhysActive    | 1.14|

``` r
write.csv(as.data.frame(round(vif_tab, 2)), "results/vif_model_work.csv")

fs <- summary(model_work)$fstatistic
cat("Overall F =", round(fs[1], 1), "on", fs[2], "and", fs[3], "df, p =",
    format.pval(pf(fs[1], fs[2], fs[3], lower.tail = FALSE)), "\n")
```

```
## Overall F = 82.2 on 11 and 3191 df, p = < 2.22e-16
```

``` r
cat("Predictors with t-test p < 0.05:", sum(tidy(model_work)$p.value[-1] < 0.05), "of", p, "\n")
```

```
## Predictors with t-test p < 0.05: 7 of 11
```

### 10.6 Summary of findings


``` r
sink("results/section11_results.txt")
cat("=== Section 10: Leverage, Outliers, Influence, Collinearity ===\n\n")

cat("--- 10.1 Leverage ---\n")
cat("Cutoff 2(p+1)/n =", round(h_cut, 4), "\n")
cat("High leverage (> 2(p+1)/n):", sum(h > h_cut), "\n")
cat("Very high leverage (> 3(p+1)/n):", sum(h > 1.5 * h_cut), "\n")
cat("Maximum leverage:", round(max(h), 4), "\n\n")

cat("--- 10.2 Outliers ---\n")
cat("|r| > 2:", sum(abs(r) > 2), sprintf("(%.1f%%)\n", 100 * sum(abs(r) > 2) / n))
cat("|r| > 3:", sum(abs(r) > 3), sprintf("(%.1f%%)\n", 100 * sum(abs(r) > 3) / n))
cat("|r| > 4:", sum(abs(r) > 4), sprintf("(%.1f%%)\n\n", 100 * sum(abs(r) > 4) / n))

cat("--- 10.3 Influence ---\n")
cat("Cook's D cutoff qf(0.5, p+1, n-p-1) =", round(cd_cut, 4), "\n")
cat("Cook's D > cutoff:", sum(cd > cd_cut), "\n")
cat("Cook's D > 0.5:", sum(cd > 0.5), "  Max:", round(max(cd), 4), "\n")
cat("|DFFITS| > cutoff:", sum(abs(dffits_v) > dffits_cut), "\n")
cat("|DFBETAS| > cutoff (any coeff):", sum(apply(abs(dfb) > dfb_cut, 1, any)), "\n\n")

cat("--- 10.4 Refit sensitivity ---\n")
cat("Observations flagged for removal:", length(drop_idx),
    sprintf("(%.1f%% of n)\n\n", 100 * length(drop_idx) / n))

cat("--- 10.5 Collinearity ---\n")
cat("VIF table:\n")
print(round(vif_tab, 2))
cat("Overall F significant, number of significant t-tests:",
    sum(tidy(model_work)$p.value[-1] < 0.05), "of", p, "\n")
sink()
cat("Results written to results/section11_results.txt\n")
```

```
## Results written to results/section11_results.txt
```

## 11. Final Model: Predictor Selection, Interaction Retest, Curvature and Final Checks


### 11.1 Reduced model: partial F-test and the size of the dropped effects


``` r
model_red <- update(model_work,
                    . ~ . - DirectChol_bc - SleepHrs_bc - Smoke100 - PhysActive)

# Both main effects of the interaction stay in the model
c(Age_bc_kept = "Age_bc" %in% names(coef(model_red)),
  Gender_kept = "Gendermale" %in% names(coef(model_red)))
```

```
## Age_bc_kept Gender_kept 
##        TRUE        TRUE
```

``` r
# Partial F-test. H0: the four dropped coefficients are all 0
pf_out <- anova(model_red, model_work)
cat(sprintf("Partial F-test (drop DirectChol, SleepHrs, Smoke100, PhysActive): F(%d, %d) = %.3f, p = %.3f\n",
            pf_out$Df[2], pf_out$Res.Df[2], pf_out$F[2], pf_out$`Pr(>F)`[2]))
```

```
## Partial F-test (drop DirectChol, SleepHrs, Smoke100, PhysActive): F(4, 3191) = 0.571, p = 0.684
```

``` r
# Overall F-test of each model (H0: all slopes = 0), to quote in the text
overall_F <- function(m, label) {
  fs <- summary(m)$fstatistic
  cat(sprintf("Overall F-test, %s: F(%d, %d) = %.1f, p = %.2g\n", label, fs[2], fs[3], fs[1],
              pf(fs[1], fs[2], fs[3], lower.tail = FALSE)))
}
overall_F(model_work, "full"); overall_F(model_red, "reduced")
```

```
## Overall F-test, full: F(11, 3191) = 82.2, p = 7.2e-164
```

```
## Overall F-test, reduced: F(7, 3195) = 128.9, p = 1.7e-167
```

``` r
coef_cmp <- full_join(
  tidy(model_work, conf.int = TRUE) %>%
    transmute(term, Full_est = estimate, Full_SE = std.error,
              Full_CI = sprintf("[%.5f, %.5f]", conf.low, conf.high), Full_p = p.value),
  tidy(model_red, conf.int = TRUE) %>%
    transmute(term, Red_est = estimate, Red_SE = std.error,
              Red_CI = sprintf("[%.5f, %.5f]", conf.low, conf.high), Red_p = p.value),
  by = "term")
kable(coef_cmp, digits = 5, caption = "Coefficients, full vs reduced model (NA = predictor dropped).")
```



Table: Coefficients, full vs reduced model (NA = predictor dropped).

|term              | Full_est| Full_SE|Full_CI              |  Full_p|  Red_est|  Red_SE|Red_CI               |   Red_p|
|:-----------------|--------:|-------:|:--------------------|-------:|--------:|-------:|:--------------------|-------:|
|(Intercept)       |  0.01403| 0.00024|[0.01356, 0.01451]   | 0.00000|  0.01396| 0.00023|[0.01351, 0.01441]   | 0.00000|
|Age_bc            | -0.00126| 0.00006|[-0.00138, -0.00115] | 0.00000| -0.00125| 0.00006|[-0.00137, -0.00114] | 0.00000|
|BMI               | -0.00002| 0.00000|[-0.00002, -0.00001] | 0.00000| -0.00002| 0.00000|[-0.00002, -0.00001] | 0.00000|
|DirectChol_bc     | -0.00004| 0.00007|[-0.00018, 0.00010]  | 0.58761|       NA|      NA|NA                   |      NA|
|TotChol_bc        | -0.00031| 0.00009|[-0.00048, -0.00014] | 0.00029| -0.00032| 0.00008|[-0.00048, -0.00015] | 0.00017|
|Poverty           |  0.00007| 0.00001|[0.00005, 0.00009]   | 0.00000|  0.00006| 0.00001|[0.00004, 0.00009]   | 0.00000|
|SleepHrs_bc       |  0.00000| 0.00000|[-0.00001, 0.00001]  | 0.91649|       NA|      NA|NA                   |      NA|
|AlcoholYear       |  0.00000| 0.00000|[-0.00000, -0.00000] | 0.00059|  0.00000| 0.00000|[-0.00000, -0.00000] | 0.00010|
|Gendermale        | -0.00261| 0.00028|[-0.00315, -0.00206] | 0.00000| -0.00261| 0.00028|[-0.00315, -0.00206] | 0.00000|
|Smoke100Yes       | -0.00001| 0.00004|[-0.00008, 0.00006]  | 0.78934|       NA|      NA|NA                   |      NA|
|PhysActiveYes     | -0.00005| 0.00004|[-0.00012, 0.00002]  | 0.17060|       NA|      NA|NA                   |      NA|
|Age_bc:Gendermale |  0.00062| 0.00008|[0.00047, 0.00078]   | 0.00000|  0.00063| 0.00008|[0.00047, 0.00078]   | 0.00000|


``` r
drop_terms <- c("DirectChol_bc", "SleepHrs_bc", "Smoke100Yes", "PhysActiveYes")
spread_used <- c(DirectChol_bc = IQR(nhanes_t$DirectChol_bc), SleepHrs_bc = IQR(nhanes_t$SleepHrs_bc),
                 Smoke100Yes = 1, PhysActiveYes = 1)
ci_full <- confint(model_work)[drop_terms, ]
age_effect <- abs(unname(coef(model_work)["Age_bc"])) * IQR(nhanes_t$Age_bc)

yard <- tibble(Predictor = drop_terms, Spread = unname(spread_used),
               CI_low = ci_full[, 1], CI_high = ci_full[, 2]) %>%
  mutate(`Largest plausible effect` = pmax(abs(CI_low), abs(CI_high)) * Spread,
         `% of Age effect` = 100 * `Largest plausible effect` / age_effect)
kable(yard, digits = c(0, 3, 5, 5, 6, 1),
      caption = "Largest plausible effect of each dropped predictor, compared with the Age effect (women, Age IQR).")
```



Table: Largest plausible effect of each dropped predictor, compared with the Age effect (women, Age IQR).

|Predictor     | Spread|   CI_low| CI_high| Largest plausible effect| % of Age effect|
|:-------------|------:|--------:|-------:|------------------------:|---------------:|
|DirectChol_bc |  0.399| -0.00018|   1e-04|                 0.000071|             7.7|
|SleepHrs_bc   |  7.930| -0.00001|   1e-05|                 0.000055|             6.0|
|Smoke100Yes   |  1.000| -0.00008|   6e-05|                 0.000080|             8.8|
|PhysActiveYes |  1.000| -0.00012|   2e-05|                 0.000123|            13.4|

### 11.2 Retest the Age x Gender interaction (first look: reduced model, linear in Age^(1/3))


``` r
ggplot(nhanes_t, aes(x = Age_bc, y = SBP_inv, colour = Gender)) +
  geom_point(alpha = 0.15, size = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
  labs(title = "1/SBP vs Age^(1/3) by gender (unadjusted)", x = "Age^(1/3)", y = "1/SBP") +
  theme_bw()
```

<div class="figure" style="text-align: center">
<img src="results/s11-2_interaction_age_gender.png" alt="plot of chunk interaction-plot"  />
<p class="caption">plot of chunk interaction-plot</p>
</div>


``` r
int_name <- "Age_bc:Gendermale"

# t-test of H0: beta_int = 0, conditional on the other predictors in each model
get_int <- function(m, label, term = int_name) {
  s  <- summary(m)$coefficients[term, ]
  ci <- confint(m)[term, ]
  tibble(Model = label, Term = term, Estimate = unname(s["Estimate"]), SE = unname(s["Std. Error"]),
         t = unname(s["t value"]), df = df.residual(m), p = unname(s["Pr(>|t|)"]),
         CI_low = unname(ci[1]), CI_high = unname(ci[2]))
}
kable(bind_rows(get_int(model_work, "Full"), get_int(model_red, "Reduced")),
      digits = 6, caption = "First look: t-test of the Age x Gender interaction (1/SBP scale), linear models.")
```



Table: First look: t-test of the Age x Gender interaction (1/SBP scale), linear models.

|Model   |Term              | Estimate|      SE|        t|   df|  p|   CI_low|  CI_high|
|:-------|:-----------------|--------:|-------:|--------:|----:|--:|--------:|--------:|
|Full    |Age_bc:Gendermale | 0.000624| 7.8e-05| 8.007992| 3191|  0| 0.000472| 0.000777|
|Reduced |Age_bc:Gendermale | 0.000627| 7.8e-05| 8.042597| 3195|  0| 0.000474| 0.000779|

``` r
# Age slope for each gender: female = beta_Age, male = beta_Age + beta_int
# (the CI uses Var and Cov of the estimates)
slope_tab <- function(m, label) {
  b <- coef(m); V <- vcov(m); tq <- qt(0.975, df.residual(m))
  f_est <- unname(b["Age_bc"]);               f_se <- sqrt(V["Age_bc", "Age_bc"])
  m_est <- unname(b["Age_bc"] + b[int_name])
  m_se  <- sqrt(V["Age_bc", "Age_bc"] + V[int_name, int_name] + 2 * V["Age_bc", int_name])
  tibble(Model = label, Group = c("Female", "Male"), Slope = c(f_est, m_est), SE = c(f_se, m_se),
         CI_low = Slope - tq * SE, CI_high = Slope + tq * SE)
}
kable(bind_rows(slope_tab(model_work, "Full"), slope_tab(model_red, "Reduced")),
      digits = 6, caption = "First look: slope of 1/SBP per unit of Age^(1/3) by gender (linear models).")
```



Table: First look: slope of 1/SBP per unit of Age^(1/3) by gender (linear models).

|Model   |Group  |     Slope|      SE|    CI_low|   CI_high|
|:-------|:------|---------:|-------:|---------:|---------:|
|Full    |Female | -0.001263| 5.8e-05| -0.001376| -0.001149|
|Full    |Male   | -0.000638| 5.6e-05| -0.000748| -0.000529|
|Reduced |Female | -0.001254| 5.7e-05| -0.001366| -0.001143|
|Reduced |Male   | -0.000628| 5.4e-05| -0.000735| -0.000521|

``` r
# VIF (Module 7): VIF_j = 1 / (1 - R_j^2), where R_j^2 comes from regressing predictor j on the
# remaining predictors. Numeric predictors only; the interaction is left out (structural
# multicollinearity). Concern if VIF > 5.
num_f <- c("Age_bc", "BMI", "TotChol_bc", "Poverty", "AlcoholYear")
vif_num <- sapply(num_f, function(v) {
  others <- c(setdiff(num_f, v), "Gender")
  r2 <- summary(lm(reformulate(others, response = v), data = nhanes_t))$r.squared
  1 / (1 - r2)
})
kable(data.frame(VIF = round(vif_num, 2)),
      caption = "VIF of the numeric predictors, reduced model without the interaction.")
```



Table: VIF of the numeric predictors, reduced model without the interaction.

|            |  VIF|
|:-----------|----:|
|Age_bc      | 1.06|
|BMI         | 1.03|
|TotChol_bc  | 1.04|
|Poverty     | 1.06|
|AlcoholYear | 1.08|

### 11.3 Curvature in Age: do we need Age^2 and Age^2 x Gender?


``` r
# candidates: linear -> + Age^2 -> + Age^2 x Gender
model_qc1   <- lm(SBP_inv ~ Age_bc + I(Age_bc^2) + Gender + Age_bc:Gender +
                    BMI + TotChol_bc + Poverty + AlcoholYear, data = nhanes_t)
model_qfull <- lm(SBP_inv ~ Age_bc + I(Age_bc^2) + Gender + Age_bc:Gender + I(Age_bc^2):Gender +
                    BMI + TotChol_bc + Poverty + AlcoholYear, data = nhanes_t)
# quadratic model with NO Age x Gender terms, to test whether any interaction remains
model_qn    <- lm(SBP_inv ~ Age_bc + I(Age_bc^2) + Gender +
                    BMI + TotChol_bc + Poverty + AlcoholYear, data = nhanes_t)

# Pairwise partial F-tests: in each, the larger model supplies the residual mean square
a_age2  <- anova(model_red, model_qc1)       # H0: Age^2 coefficient = 0
a_age2g <- anova(model_qc1, model_qfull)     # H0: Age^2 x Gender coefficient = 0
a_int   <- anova(model_qn, model_qfull)      # H0: both Age x Gender terms = 0
a_2df   <- anova(model_red, model_qfull)     # H0: both Age^2 terms = 0 (2-df joint test)
kable(tibble(
  Test = c("Age^2 (same curvature for both genders)", "Age^2 x Gender (curvature differs by gender)",
           "Any Age x Gender term (both interaction terms = 0)",
           "Any Age^2 term: Age^2 + Age^2 x Gender (2-df joint test)"),
  df1 = c(a_age2$Df[2], a_age2g$Df[2], a_int$Df[2], a_2df$Df[2]),
  df2 = c(a_age2$Res.Df[2], a_age2g$Res.Df[2], a_int$Res.Df[2], a_2df$Res.Df[2]),
  F   = c(a_age2$F[2], a_age2g$F[2], a_int$F[2], a_2df$F[2]),
  p   = c(a_age2$`Pr(>F)`[2], a_age2g$`Pr(>F)`[2], a_int$`Pr(>F)`[2], a_2df$`Pr(>F)`[2])
), digits = 4, caption = "Partial F-tests for the Age^2 terms and for the Age x Gender interaction.")
```



Table: Partial F-tests for the Age^2 terms and for the Age x Gender interaction.

|Test                                                     | df1|  df2|       F|      p|
|:--------------------------------------------------------|---:|----:|-------:|------:|
|Age^2 (same curvature for both genders)                  |   1| 3194| 52.4129| 0.0000|
|Age^2 x Gender (curvature differs by gender)             |   1| 3193|  7.0225| 0.0081|
|Any Age x Gender term (both interaction terms = 0)       |   2| 3193| 33.2710| 0.0000|
|Any Age^2 term: Age^2 + Age^2 x Gender (2-df joint test) |   2| 3193| 29.7671| 0.0000|

``` r
mod_stats <- function(m, label) {
  s <- summary(m)
  tibble(Model = label, n = nobs(m), p = length(coef(m)) - 1,
         Adj_R2 = s$adj.r.squared, Residual_SE = s$sigma,
         AIC = extractAIC(m, k = 2)[2], BIC = extractAIC(m, k = log(nobs(m)))[2])
}
kable(bind_rows(mod_stats(model_work, "Full, linear"), mod_stats(model_red, "Reduced, linear"),
                mod_stats(model_qc1, "Reduced + Age^2"), mod_stats(model_qfull, "Reduced + Age^2 + Age^2 x Gender")),
      digits = 3, caption = "Model selection criteria (response 1/SBP): lower AIC/BIC and higher Adj R^2 are better.")
```



Table: Model selection criteria (response 1/SBP): lower AIC/BIC and higher Adj R^2 are better.

|Model                            |    n|  p| Adj_R2| Residual_SE|       AIC|       BIC|
|:--------------------------------|----:|--:|------:|-----------:|---------:|---------:|
|Full, linear                     | 3203| 11|  0.218|       0.001| -44402.69| -44329.83|
|Reduced, linear                  | 3203|  7|  0.219|       0.001| -44408.40| -44359.83|
|Reduced + Age^2                  | 3203|  8|  0.231|       0.001| -44458.54| -44403.89|
|Reduced + Age^2 + Age^2 x Gender | 3203|  9|  0.232|       0.001| -44463.58| -44402.86|


``` r
alpha <- 0.05
p_age2  <- a_age2$`Pr(>F)`[2]; p_age2g <- a_age2g$`Pr(>F)`[2]
p_2df   <- a_2df$`Pr(>F)`[2]
if (p_age2 < alpha && p_age2g < alpha) {
  model_chosen <- model_qfull; chosen_label <- "Reduced + Age^2 + Age^2 x Gender"
} else if (p_age2 < alpha) {
  model_chosen <- model_qc1;   chosen_label <- "Reduced + Age^2"
} else if (p_2df < alpha) {
  # Age^2 alone is non-significant but the 2-df joint test detects gender-specific curvature
  model_chosen <- model_qfull; chosen_label <- "Reduced + Age^2 + Age^2 x Gender"
} else {
  model_chosen <- model_red;   chosen_label <- "Reduced, linear"
}
cat("Chosen model:", chosen_label, "\n")
```

```
## Chosen model: Reduced + Age^2 + Age^2 x Gender
```

``` r
overall_F(model_chosen, "chosen model")
```

```
## Overall F-test, chosen model: F(9, 3193) = 108.7, p = 4.3e-178
```

``` r
# interaction terms of the chosen model, and the same model without them (used for the headline joint test)
term_labels <- attr(terms(model_chosen), "term.labels")
int_labels  <- grep(":", term_labels, value = TRUE)
int_coefs   <- grep(":", names(coef(model_chosen)), value = TRUE)
model_chosen_noint <- update(model_chosen, reformulate(setdiff(term_labels, int_labels), response = "SBP_inv"))

a_head <- anova(model_chosen_noint, model_chosen)
cat(sprintf("Headline test, any Age x Gender term in the chosen model: F(%d, %d) = %.2f, p = %.2g\n",
            a_head$Df[2], a_head$Res.Df[2], a_head$F[2], a_head$`Pr(>F)`[2]))
```

```
## Headline test, any Age x Gender term in the chosen model: F(2, 3193) = 33.27, p = 5e-15
```


``` r
# GVIF from car::vif; for terms with df > 1, GVIF^(1/(2*df)) is comparable to sqrt(VIF)
vif_final <- car::vif(model_chosen)
print(round(vif_final, 3))
```

```
##             Age_bc        I(Age_bc^2)             Gender                BMI 
##            553.826            549.312           3908.502              1.046 
##         TotChol_bc            Poverty        AlcoholYear      Age_bc:Gender 
##              1.115              1.090              1.084          16694.592 
## I(Age_bc^2):Gender 
##           4736.334
```

``` r
# Age_bc, I(Age_bc^2) and their interactions have high GVIF because Age_bc in [2.7, 4.3]
# (not centred), making Age_bc and Age_bc^2 nearly collinear. This is structural: joint
# F-tests and fitted curves are unaffected. Non-Age predictors (BMI, TotChol_bc,
# Poverty, AlcoholYear, Gender) should all be below 5.
non_age <- c("BMI", "TotChol_bc", "Poverty", "AlcoholYear")
vif_non_age <- sapply(non_age, function(v) {
  others <- c(setdiff(non_age, v), "Gender")
  r2 <- summary(lm(reformulate(others, response = v), data = nhanes_t))$r.squared
  1 / (1 - r2)
})
kable(data.frame(VIF = round(vif_non_age, 2)),
      caption = "VIF of non-Age numeric predictors in the chosen model (structural Age collinearity excluded).")
```



Table: VIF of non-Age numeric predictors in the chosen model (structural Age collinearity excluded).

|            |  VIF|
|:-----------|----:|
|BMI         | 1.03|
|TotChol_bc  | 1.02|
|Poverty     | 1.03|
|AlcoholYear | 1.08|

### 11.4 What the Age^2 terms change


``` r
ages_grid <- seq(20, 80, by = 0.5)

mk_nd <- function(ages, g) {
  tibble(Age = ages, Age_bc = ages^(1/3)) %>%
    mutate(Gender = factor(g, levels = levels(nhanes_t$Gender)),
           BMI = mean(nhanes_t$BMI), TotChol_bc = mean(nhanes_t$TotChol_bc),
           Poverty = mean(nhanes_t$Poverty), AlcoholYear = mean(nhanes_t$AlcoholYear)) %>%
    as.data.frame()
}
pred_curve <- function(m, label) {
  bind_rows(lapply(c("female", "male"), function(g)
    tibble(Model = label, Gender = g, Age = ages_grid, fit = predict(m, mk_nd(ages_grid, g)))))
}
curves <- bind_rows(pred_curve(model_red, "Linear (reduced)"), pred_curve(model_chosen, "Chosen model"))

ggplot(curves, aes(Age, fit, colour = Gender, linetype = Model)) +
  geom_line(linewidth = 1) +
  labs(title = "Fitted 1/SBP by age and gender: linear vs chosen model",
       subtitle = "Other predictors held at their means", x = "Age (years)", y = "Fitted 1/SBP") +
  theme_bw()
```

<div class="figure" style="text-align: center">
<img src="results/s11-4_age2_fitted_curves.png" alt="plot of chunk age2-curves"  />
<p class="caption">plot of chunk age2-curves</p>
</div>


``` r
gap_curve <- function(m, ages, label) {
  tt <- delete.response(terms(m))
  D  <- model.matrix(tt, mk_nd(ages, "male")) - model.matrix(tt, mk_nd(ages, "female"))
  est <- drop(D %*% coef(m))
  se  <- sqrt(rowSums((D %*% vcov(m)) * D))
  tq  <- qt(0.975, df.residual(m))
  tibble(Model = label, Age = ages, est = est, lo = est - tq * se, hi = est + tq * se)
}

# Where the estimated difference changes sign, and where the 95% CI excludes 0
gap_summary <- function(gd) {
  gd %>% group_by(Model) %>%
    summarise(`Estimate crosses 0 at age` = paste(Age[which(diff(sign(est)) != 0)], collapse = ", "),
              `Men clearly higher up to age` = ifelse(any(hi < 0), max(Age[hi < 0]), NA),
              `Women clearly higher from age` = ifelse(any(lo > 0), min(Age[lo > 0]), NA),
              .groups = "drop")
}

gap_df <- bind_rows(gap_curve(model_red, ages_grid, "Linear (reduced)"),
                    gap_curve(model_chosen, ages_grid, "Chosen model"))

ggplot(gap_df, aes(Age, est, colour = Model, fill = Model)) +
  geom_hline(yintercept = 0, linetype = 2) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  labs(title = "Male minus female difference in 1/SBP, with 95% CI",
       subtitle = "Below 0 = men have higher SBP", x = "Age (years)", y = "Male - female (1/SBP)") +
  theme_bw()
```

<div class="figure" style="text-align: center">
<img src="results/s11-4_age2_gender_gap.png" alt="plot of chunk age2-gap"  />
<p class="caption">plot of chunk age2-gap</p>
</div>

``` r
gap_df %>% filter(Model == "Chosen model", Age %in% c(30, 40, 50, 60, 70, 80)) %>%
  select(Age, `Male - female (1/SBP)` = est, CI_low = lo, CI_high = hi) %>%
  kable(digits = 6, caption = "Chosen model: male - female difference (1/SBP) at selected ages.")
```



Table: Chosen model: male - female difference (1/SBP) at selected ages.

| Age| Male - female (1/SBP)|    CI_low|   CI_high|
|---:|---------------------:|---------:|---------:|
|  30|             -0.000671| -0.000766| -0.000575|
|  40|             -0.000560| -0.000656| -0.000465|
|  50|             -0.000397| -0.000490| -0.000304|
|  60|             -0.000202| -0.000292| -0.000112|
|  70|              0.000013| -0.000109|  0.000135|
|  80|              0.000243|  0.000050|  0.000436|

``` r
kable(gap_summary(gap_df),
      caption = "Where the difference changes sign and where its 95% CI excludes 0 (nearest 0.5 year; NA = never).")
```



Table: Where the difference changes sign and where its 95% CI excludes 0 (nearest 0.5 year; NA = never).

|Model            |Estimate crosses 0 at age | Men clearly higher up to age| Women clearly higher from age|
|:----------------|:-------------------------|----------------------------:|-----------------------------:|
|Chosen model     |69                        |                         64.5|                            77|
|Linear (reduced) |72                        |                         64.0|                            NA|


``` r
ages_sel <- c(30, 40, 50, 60, 70, 80)
female_fit <- predict(model_chosen, mk_nd(ages_sel, "female"))  # fitted 1/SBP for female

gap_sel <- gap_df %>%
  filter(Model == "Chosen model", Age %in% ages_sel) %>%
  arrange(Age) %>%
  mutate(
    female_fit   = female_fit,
    # 1/y is monotone decreasing: add est to 1/SBP_female gives male 1/SBP
    # so male SBP = 1/(female_fit + est); gap in mm Hg = male_SBP - female_SBP
    male_fit     = female_fit + est,
    gap_mmhg     = 1 / male_fit - 1 / female_fit,
    # CI endpoints swap because 1/y reverses order
    gap_lo_mmhg  = 1 / (female_fit + hi) - 1 / female_fit,
    gap_hi_mmhg  = 1 / (female_fit + lo) - 1 / female_fit
  )

gap_sel %>%
  select(Age,
         `Male - female (mm Hg)` = gap_mmhg,
         `95% CI low`             = gap_lo_mmhg,
         `95% CI high`            = gap_hi_mmhg) %>%
  kable(digits = 2,
        caption = "Chosen model: male minus female gap in SBP (mm Hg) at selected ages. These are medians (1/E[1/SBP]), not means. CI endpoints swap because 1/y is monotone decreasing.")
```



Table: Chosen model: male minus female gap in SBP (mm Hg) at selected ages. These are medians (1/E[1/SBP]), not means. CI endpoints swap because 1/y is monotone decreasing.

| Age| Male - female (mm Hg)| 95% CI low| 95% CI high|
|---:|---------------------:|----------:|-----------:|
|  30|                  8.57|       7.27|        9.90|
|  40|                  7.45|       6.11|        8.82|
|  50|                  5.60|       4.24|        6.99|
|  60|                  3.06|       1.68|        4.47|
|  70|                 -0.22|      -2.18|        1.81|
|  80|                 -4.36|      -7.63|       -0.93|

### 11.5 Confirm the final model: problematic observations


``` r
n_f <- nobs(model_chosen); p_f <- length(coef(model_chosen)) - 1
h_f  <- hatvalues(model_chosen); r_f <- rstandard(model_chosen)
cd_f <- cooks.distance(model_chosen); dff_f <- dffits(model_chosen); dfb_f <- dfbetas(model_chosen)

h_cut   <- 2 * (p_f + 1) / n_f
r_cut   <- 4                                      # n >= 50: standardized residual outside [-4, 4]
cd_cut  <- qf(0.5, p_f + 1, n_f - p_f - 1)        # median of F(p+1, n-p-1)
dff_cut <- 2 * sqrt((p_f + 1) / n_f)
dfb_cut <- 2 / sqrt(n_f)

base_rows <- tibble(
  Measure = c("Leverage h_ii", "|Standardized residual|", "Cook's D", "|DFFITS|"),
  Cutoff  = c("2(p+1)/n", "4 (n >= 50)", "F_0.5(p+1, n-p-1)", "2*sqrt((p+1)/n)"),
  Value   = round(c(h_cut, r_cut, cd_cut, dff_cut), 5),
  Count   = c(sum(h_f > h_cut), sum(abs(r_f) > r_cut), sum(cd_f > cd_cut), sum(abs(dff_f) > dff_cut)))
dfb_rows <- tibble(
  Measure = paste0("|DFBETAS| (", int_coefs, ")"), Cutoff = "2/sqrt(n)", Value = round(dfb_cut, 5),
  Count   = sapply(int_coefs, function(k) sum(abs(dfb_f[, k]) > dfb_cut)))
any_row <- tibble(Measure = "|DFBETAS| (any coefficient)", Cutoff = "2/sqrt(n)", Value = round(dfb_cut, 5),
                  Count = sum(apply(abs(dfb_f) > dfb_cut, 1, any)))
kable(bind_rows(base_rows, dfb_rows, any_row), caption = "Problematic points in the chosen model.")
```



Table: Problematic points in the chosen model.

|Measure                                      |Cutoff            |   Value| Count|
|:--------------------------------------------|:-----------------|-------:|-----:|
|Leverage h_ii                                |2(p+1)/n          | 0.00624|   194|
|&#124;Standardized residual&#124;            |4 (n >= 50)       | 4.00000|     8|
|Cook's D                                     |F_0.5(p+1, n-p-1) | 0.93438|     0|
|&#124;DFFITS&#124;                           |2*sqrt((p+1)/n)   | 0.11175|   185|
|&#124;DFBETAS&#124; (Age_bc:Gendermale)      |2/sqrt(n)         | 0.03534|   194|
|&#124;DFBETAS&#124; (I(Age_bc^2):Gendermale) |2/sqrt(n)         | 0.03534|   197|
|&#124;DFBETAS&#124; (any coefficient)        |2/sqrt(n)         | 0.03534|   628|

``` r
cat("Maximum Cook's D:", round(max(cd_f), 4), "\n")
```

```
## Maximum Cook's D: 0.0131
```


``` r
tibble(h = h_f, r = r_f) %>%
  filter(h > h_cut) %>%
  mutate(Type = ifelse(abs(r) > r_cut, "Bad leverage (|r| > 4)", "Good leverage (|r| <= 4)")) %>%
  count(Type, name = "Count") %>%
  kable(caption = "High-leverage points (h_ii > 2(p+1)/n), classified by standardized residual.")
```



Table: High-leverage points (h_ii > 2(p+1)/n), classified by standardized residual.

|Type                               | Count|
|:----------------------------------|-----:|
|Good leverage (&#124;r&#124; <= 4) |   194|

``` r
nhanes_t %>%
  mutate(row = row_number(), leverage = h_f, std_resid = r_f, cooks_D = cd_f) %>%
  filter(rank(-leverage) <= 10 | abs(std_resid) > r_cut) %>%
  arrange(desc(leverage)) %>%
  select(row, leverage, std_resid, cooks_D, BPSysAve, Age, Gender, BMI, TotChol, Poverty, AlcoholYear) %>%
  kable(digits = 3, caption = "Ten highest-leverage observations and all |standardized residual| > 4, original scale.")
```



Table: Ten highest-leverage observations and all |standardized residual| > 4, original scale.

|  row| leverage| std_resid| cooks_D| BPSysAve| Age|Gender |   BMI| TotChol| Poverty| AlcoholYear|
|----:|--------:|---------:|-------:|--------:|---:|:------|-----:|-------:|-------:|-----------:|
| 2653|    0.014|    -1.188|   0.002|      148|  46|female | 62.80|    5.56|    3.78|         364|
| 2784|    0.013|     0.872|   0.001|      108|  30|female | 69.00|    4.42|    1.52|           5|
| 1569|    0.013|     1.047|   0.001|      103|  22|female | 61.01|    3.49|    0.66|           1|
| 2473|    0.013|     0.400|   0.000|       98|  25|female | 21.50|    1.53|    0.22|           2|
|  115|    0.013|    -0.588|   0.000|      125|  21|female | 45.27|    5.38|    0.39|         364|
| 1323|    0.012|    -0.013|   0.000|      124|  39|female | 67.83|    6.10|    1.02|           2|
|  375|    0.012|     0.780|   0.001|      124|  70|female | 63.89|    3.70|    3.43|           0|
|  647|    0.011|     0.085|   0.000|      134|  60|female | 66.96|    5.38|    0.84|          12|
| 2919|    0.011|    -0.307|   0.000|      132|  31|male   | 63.30|    3.90|    2.72|         156|
| 2439|    0.011|    -0.025|   0.000|      129|  80|female | 23.50|    2.30|    1.63|           0|
| 2564|    0.005|     4.685|   0.011|       81|  63|male   | 20.60|    4.97|    0.81|         364|
| 2217|    0.005|    -4.093|   0.008|      209|  44|female | 47.00|    3.96|    5.00|           1|
|   47|    0.004|     4.828|   0.011|       80|  70|female | 40.46|    3.80|    5.00|           0|
| 1172|    0.004|     4.431|   0.008|       78|  51|female | 18.62|    6.88|    0.00|           0|
|  451|    0.004|     4.989|   0.010|       80|  76|male   | 32.15|    4.60|    2.75|           3|
|  278|    0.003|     4.319|   0.006|       82|  68|female | 31.04|    3.47|    2.40|           0|
|  603|    0.003|    -4.147|   0.005|      226|  55|female | 31.98|    3.90|    0.85|           0|
|  266|    0.002|     4.449|   0.005|       82|  66|male   | 32.14|    4.47|    5.00|         208|


``` r
drop_f <- which(cd_f > cd_cut | (h_f > h_cut & abs(r_f) > r_cut))
drop_g <- which(abs(dff_f) > dff_cut | rowSums(abs(dfb_f[, int_coefs, drop = FALSE]) > dfb_cut) > 0)

refit_check <- function(drop_idx, label) {
  d  <- if (length(drop_idx) > 0) nhanes_t[-drop_idx, ] else nhanes_t   # guard: x[-integer(0), ] would drop everything
  m  <- update(model_chosen, data = d)
  m0 <- update(model_chosen_noint, data = d)
  aj <- anova(m0, m)
  list(int   = bind_rows(lapply(int_coefs, function(k) get_int(m, label, k))),
       joint = tibble(Check = label, Removed = length(drop_idx), F = aj$F[2], df1 = aj$Df[2],
                      df2 = aj$Res.Df[2], p = aj$`Pr(>F)`[2]),
       gap   = gap_curve(m, ages_grid, label))
}
chk <- list(refit_check(integer(0), "1. Chosen model, nothing removed"),
            refit_check(drop_f,     "2. Without Cook's D / bad-leverage points"),
            refit_check(drop_g,     "3. Without DFFITS / DFBETAS-flagged points"))

cat("Removed in check 2:", length(drop_f), sprintf("(%.1f%% of n)\n", 100 * length(drop_f) / n_f))
```

```
## Removed in check 2: 0 (0.0% of n)
```

``` r
cat("Removed in check 3:", length(drop_g), sprintf("(%.1f%% of n)\n", 100 * length(drop_g) / n_f))
```

```
## Removed in check 3: 275 (8.6% of n)
```

``` r
kable(bind_rows(lapply(chk, `[[`, "int")), digits = 6,
      caption = "Interaction terms of the chosen model with and without the flagged points.")
```



Table: Interaction terms of the chosen model with and without the flagged points.

|Model                                      |Term                   |  Estimate|       SE|         t|   df|        p|    CI_low|   CI_high|
|:------------------------------------------|:----------------------|---------:|--------:|---------:|----:|--------:|---------:|---------:|
|1. Chosen model, nothing removed           |Age_bc:Gendermale      | -0.002638| 0.001223| -2.157032| 3193| 0.031078| -0.005037| -0.000240|
|1. Chosen model, nothing removed           |I(Age_bc^2):Gendermale |  0.000458| 0.000173|  2.650009| 3193| 0.008089|  0.000119|  0.000797|
|2. Without Cook's D / bad-leverage points  |Age_bc:Gendermale      | -0.002638| 0.001223| -2.157032| 3193| 0.031078| -0.005037| -0.000240|
|2. Without Cook's D / bad-leverage points  |I(Age_bc^2):Gendermale |  0.000458| 0.000173|  2.650009| 3193| 0.008089|  0.000119|  0.000797|
|3. Without DFFITS / DFBETAS-flagged points |Age_bc:Gendermale      | -0.002217| 0.001097| -2.020457| 2918| 0.043427| -0.004369| -0.000065|
|3. Without DFFITS / DFBETAS-flagged points |I(Age_bc^2):Gendermale |  0.000404| 0.000156|  2.592803| 2918| 0.009567|  0.000098|  0.000709|

``` r
kable(bind_rows(lapply(chk, `[[`, "joint")), digits = 4,
      caption = "Joint test of all Age x Gender terms with and without the flagged points.")
```



Table: Joint test of all Age x Gender terms with and without the flagged points.

|Check                                      | Removed|       F| df1|  df2|  p|
|:------------------------------------------|-------:|-------:|---:|----:|--:|
|1. Chosen model, nothing removed           |       0| 33.2710|   2| 3193|  0|
|2. Without Cook's D / bad-leverage points  |       0| 33.2710|   2| 3193|  0|
|3. Without DFFITS / DFBETAS-flagged points |     275| 45.7957|   2| 2918|  0|

``` r
kable(gap_summary(bind_rows(lapply(chk, `[[`, "gap"))),
      caption = "Sign change and CI-based ages with and without the flagged points.")
```



Table: Sign change and CI-based ages with and without the flagged points.

|Model                                      |Estimate crosses 0 at age | Men clearly higher up to age| Women clearly higher from age|
|:------------------------------------------|:-------------------------|----------------------------:|-----------------------------:|
|1. Chosen model, nothing removed           |69                        |                         64.5|                          77.0|
|2. Without Cook's D / bad-leverage points  |69                        |                         64.5|                          77.0|
|3. Without DFFITS / DFBETAS-flagged points |67.5                      |                         63.5|                          74.5|

### 11.6 Final residual plots


``` r
par(mfrow = c(1, 2))
plot(fitted(model_chosen), resid(model_chosen), pch = ".", col = rgb(0, 0, 0, 0.3),
     main = "Final: Residuals vs Fitted", xlab = "Fitted 1/SBP", ylab = "Residuals")
abline(h = 0, col = "red", lty = 2)
qqnorm(rstandard(model_chosen), pch = ".", col = rgb(0, 0, 0, 0.3),
       main = "Final: Normal Q-Q", xlab = "Theoretical quantiles", ylab = "Standardized residuals")
qqline(rstandard(model_chosen), col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s11-6_final_resid_qq.png" alt="plot of chunk final-resid-main"  />
<p class="caption">plot of chunk final-resid-main</p>
</div>

``` r
par(mfrow = c(1, 1))
```


``` r
par(mfrow = c(2, 3))
for (v in c("Age_bc", "BMI", "TotChol_bc", "Poverty", "AlcoholYear")) {
  plot(nhanes_t[[v]], resid(model_chosen), pch = ".", col = rgb(0, 0, 0, 0.3),
       main = paste0("Residuals vs ", v), xlab = v, ylab = "Residuals")
  abline(h = 0, col = "red", lty = 2)
}
boxplot(resid(model_chosen) ~ nhanes_t$Gender, main = "Residuals vs Gender",
        xlab = "Gender", ylab = "Residuals", col = "grey85")
abline(h = 0, col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s11-6_final_resid_predictors.png" alt="plot of chunk final-resid-pred"  />
<p class="caption">plot of chunk final-resid-pred</p>
</div>

``` r
par(mfrow = c(1, 1))
```


``` r
mods <- list(list(model_prelim, "Preliminary"), list(model_bc, "Transformed Y only"),
             list(model_chosen, "Final"))
par(mfrow = c(2, 3))
for (pair in mods) {
  plot(fitted(pair[[1]]), resid(pair[[1]]), pch = ".", col = rgb(0, 0, 0, 0.3),
       main = paste0(pair[[2]], ": Residuals vs Fitted"), xlab = "Fitted", ylab = "Residuals")
  abline(h = 0, col = "red", lty = 2)
}
for (pair in mods) {
  qqnorm(rstandard(pair[[1]]), pch = ".", col = rgb(0, 0, 0, 0.3), main = paste0(pair[[2]], ": Normal Q-Q"))
  qqline(rstandard(pair[[1]]), col = "red", lty = 2)
}
```

<div class="figure" style="text-align: center">
<img src="results/s11-6_model_comparison_resid.png" alt="plot of chunk final-compare"  />
<p class="caption">plot of chunk final-compare</p>
</div>

``` r
par(mfrow = c(1, 1))
```


``` r
bc_formula <- reformulate(attr(terms(model_chosen), "term.labels"), response = "BPSysAve")
bc_check   <- lm(bc_formula, data = nhanes_t)
summary(car::powerTransform(bc_check))
```

```
## bcPower Transformation to Normality 
##    Est Power Rounded Pwr Wald Lwr Bnd Wald Upr Bnd
## Y1   -0.9288          -1      -1.1123      -0.7452
## 
## Likelihood ratio test that transformation parameter is equal to 0
##  (log transformation)
##                            LRT df       pval
## LR test, lambda = (0) 101.4284  1 < 2.22e-16
## 
## Likelihood ratio test that no transformation is needed
##                            LRT df       pval
## LR test, lambda = (1) 453.0002  1 < 2.22e-16
```

``` r
MASS::boxcox(bc_check, lambda = seq(-2, 1, by = 0.05))
abline(v = -1, col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/s11-6_boxcox_recheck.png" alt="plot of chunk boxcox-recheck"  />
<p class="caption">plot of chunk boxcox-recheck</p>
</div>

### 11.7 Answer to the research question


``` r
cat(sprintf("Chosen model: %s (adjusted R^2 = %.4f, n = %d)\n", chosen_label,
            summary(model_chosen)$adj.r.squared, nobs(model_chosen)))
```

```
## Chosen model: Reduced + Age^2 + Age^2 x Gender (adjusted R^2 = 0.2324, n = 3203)
```

``` r
cat(sprintf("Does the age-SBP association differ by gender? Joint test of all Age x Gender terms: F(%d, %d) = %.2f, p = %.2g\n",
            a_head$Df[2], a_head$Res.Df[2], a_head$F[2], a_head$`Pr(>F)`[2]))
```

```
## Does the age-SBP association differ by gender? Joint test of all Age x Gender terms: F(2, 3193) = 33.27, p = 5e-15
```

``` r
cat("The size and direction of the difference are shown by the male - female gap (11.4):\n")
```

```
## The size and direction of the difference are shown by the male - female gap (11.4):
```

``` r
gap_df %>% filter(Model == "Chosen model", Age %in% c(30, 40, 50, 60, 70, 80)) %>%
  select(Age, `Male - female (1/SBP)` = est, CI_low = lo, CI_high = hi) %>%
  kable(digits = 6, caption = "Answer: male - female difference in 1/SBP by age (negative = men higher SBP).")
```



Table: Answer: male - female difference in 1/SBP by age (negative = men higher SBP).

| Age| Male - female (1/SBP)|    CI_low|   CI_high|
|---:|---------------------:|---------:|---------:|
|  30|             -0.000671| -0.000766| -0.000575|
|  40|             -0.000560| -0.000656| -0.000465|
|  50|             -0.000397| -0.000490| -0.000304|
|  60|             -0.000202| -0.000292| -0.000112|
|  70|              0.000013| -0.000109|  0.000135|
|  80|              0.000243|  0.000050|  0.000436|

### 11.8 Model Validation


``` r
set.seed(302)
train_idx    <- sample(seq_len(nrow(nhanes_t)), size = floor(0.8 * nrow(nhanes_t)))
nhanes_train <- nhanes_t[train_idx, ]
nhanes_test  <- nhanes_t[-train_idx, ]

mod_train <- lm(formula(model_chosen), data = nhanes_train)
mod_test  <- lm(formula(model_chosen), data = nhanes_test)

pred_train <- predict(mod_train, newdata = nhanes_train)
pred_test  <- predict(mod_train, newdata = nhanes_test)

mse_train <- mean((nhanes_train$SBP_inv - pred_train)^2)
mse_test  <- mean((nhanes_test$SBP_inv  - pred_test)^2)

# LOOCV via hat-matrix shortcut: avoids fitting n models
mse_loocv <- mean((residuals(model_chosen) / (1 - hatvalues(model_chosen)))^2)

kable(tibble(
  Method = c("Training MSE (80%)", "Test MSE (20%)", "LOOCV MSE (full data)"),
  MSE    = c(mse_train, mse_test, mse_loocv)
), digits = 10, caption = "Model validation: MSE on training/test sets and LOOCV (response scale: 1/SBP).")
```



Table: Model validation: MSE on training/test sets and LOOCV (response scale: 1/SBP).

|Method                |       MSE|
|:---------------------|---------:|
|Training MSE (80%)    | 9.355e-07|
|Test MSE (20%)        | 9.122e-07|
|LOOCV MSE (full data) | 9.362e-07|

``` r
cat(sprintf("Test/Train MSE ratio: %.3f\n", mse_test / mse_train))
```

```
## Test/Train MSE ratio: 0.975
```


``` r
# Compare coefficient stability: training model vs full model
coef_val <- full_join(
  tidy(model_chosen) %>% transmute(term, Full_est = estimate, Full_SE = std.error),
  tidy(mod_train)    %>% transmute(term, Train_est = estimate, Train_SE = std.error),
  by = "term"
) %>% mutate(Diff = Train_est - Full_est)
kable(coef_val, digits = 6,
      caption = "Coefficient stability: full model vs training-set model.")
```



Table: Coefficient stability: full model vs training-set model.

|term                   |  Full_est|  Full_SE| Train_est| Train_SE|      Diff|
|:----------------------|---------:|--------:|---------:|--------:|---------:|
|(Intercept)            |  0.003261| 0.001553|  0.002328| 0.001723| -0.000933|
|Age_bc                 |  0.005041| 0.000898|  0.005610| 0.000995|  0.000568|
|I(Age_bc^2)            | -0.000887| 0.000126| -0.000971| 0.000140| -0.000084|
|Gendermale             |  0.003102| 0.002137|  0.005033| 0.002386|  0.001931|
|BMI                    | -0.000020| 0.000003| -0.000021| 0.000003| -0.000001|
|TotChol_bc             | -0.000438| 0.000086| -0.000418| 0.000098|  0.000021|
|Poverty                |  0.000051| 0.000011|  0.000060| 0.000012|  0.000009|
|AlcoholYear            | -0.000001| 0.000000| -0.000001| 0.000000|  0.000000|
|Age_bc:Gendermale      | -0.002638| 0.001223| -0.003785| 0.001367| -0.001147|
|I(Age_bc^2):Gendermale |  0.000458| 0.000173|  0.000624| 0.000193|  0.000166|

### Appendix: Conditions 1 and 2 (chosen model)


``` r
# Condition 1: 1/SBP vs fitted values
plot(fitted(model_chosen), nhanes_t$SBP_inv, pch = ".", col = rgb(0, 0, 0, 0.3),
     main = "Condition 1: 1/SBP vs fitted (final)", xlab = "Fitted 1/SBP", ylab = "Observed 1/SBP")
abline(0, 1, col = "red", lty = 2)
```

<div class="figure" style="text-align: center">
<img src="results/appendix_condition1_fitted.png" alt="plot of chunk appendix-conditions"  />
<p class="caption">plot of chunk appendix-conditions</p>
</div>


``` r
# Condition 2: pairs plot of the numeric predictors in the chosen model
pairs(nhanes_t[, c("Age_bc", "BMI", "TotChol_bc", "Poverty", "AlcoholYear")],
      pch = ".", col = rgb(0, 0, 0, 0.3), gap = 0.3,
      main = "Pairwise plots of numeric predictors (final model)")
```

<div class="figure" style="text-align: center">
<img src="results/appendix_condition2_pairs.png" alt="plot of chunk appendix-pairs"  />
<p class="caption">plot of chunk appendix-pairs</p>
</div>
