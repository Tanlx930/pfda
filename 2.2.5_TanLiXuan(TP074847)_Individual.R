rm(list = ls())
gc()
################################################################################
# STEP 1: SETUP AND LOAD DATA
################################################################################
cat("\n╔══════════════════════════════════════════════════════════════════╗\n")
cat("║          STATISTICAL HYPOTHESIS TESTING - SECTION 2.1.5          ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

setwd("W:/TLX/APU/SEM 1/PFDA/Assignment")
library(dplyr)
library(ggplot2)
library(scales)
data <- read.csv("Dataset/HackingData_Cleaned.csv", stringsAsFactors = FALSE)
data$Date <- as.Date(data$Date)
data$Ransom <- as.numeric(data$Ransom)
data$Loss <- as.numeric(data$Loss)
data$DownTime <- as.numeric(data$DownTime)
data <- data %>%
  filter(!is.na(Country), !is.na(Loss), !is.na(DownTime), !is.na(WebServer))
cat("✓ Data loaded successfully\n")
cat("  Total records: ", nrow(data), "\n")
cat("  Total variables: ", ncol(data), "\n\n")

alpha <- 0.05
cat("Significance level (α): ", alpha, "\n\n")
################################################################################
# OBJECTIVE 1: COUNTRY-BASED DEFACEMENT ANALYSIS
################################################################################
cat("OBJECTIVE 1: COUNTRY-BASED HYPOTHESIS TESTING\n")
country_stats <- data %>%
  group_by(Country) %>%
  summarise(
    Incident_Count = n(),
    Avg_Loss = mean(Loss),
    Avg_DownTime = mean(DownTime),
    .groups = 'drop'
  ) %>%
  arrange(desc(Incident_Count))
#------------------------------------------------------------------------------
# TEST 1.1: Chi-Square Goodness of Fit Test
cat("TEST 1.1: Chi-Square Goodness of Fit Test (Uniform Distribution)\n")
observed_freq <- country_stats$Incident_Count
expected_freq <- rep(sum(observed_freq) / length(observed_freq), length(observed_freq))
chi_sq_test_2_1 <- chisq.test(observed_freq, p = expected_freq / sum(expected_freq))
cat("Test Results:\n")
cat("  Chi-Square Statistic: ", round(chi_sq_test_2_1$statistic, 4), "\n")
cat("  Degrees of Freedom: ", chi_sq_test_2_1$parameter, "\n")
cat("  P-value: ", format.pval(chi_sq_test_2_1$p.value), "\n\n")
if (chi_sq_test_2_1$p.value < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
#------------------------------------------------------------------------------
# TEST 1.2: Chi-Square Test for Top 5 vs Others
cat("TEST 1.2: Chi-Square Test (Top 5 vs Others)\n")

top5_count <- sum(head(country_stats$Incident_Count, 5))
others_count <- sum(tail(country_stats$Incident_Count, -5))
top5_countries <- 5
other_countries <- nrow(country_stats) - 5
contingency_matrix <- matrix(c(top5_count, others_count, top5_countries, other_countries),
                             nrow = 2,
                             dimnames = list(
                               Group = c("Top 5", "Others"),
                               Measure = c("Incidents", "Count")
                             ))

cat("Contingency Table:\n")
print(contingency_matrix)
cat("\n")
chi_sq_test_2_2 <- chisq.test(contingency_matrix)
cat("Test Results:\n")
cat("  Chi-Square Statistic: ", round(chi_sq_test_2_2$statistic, 4), "\n")
cat("  Degrees of Freedom: ", chi_sq_test_2_2$parameter, "\n")
cat("  P-value: ", format.pval(chi_sq_test_2_2$p.value), "\n\n")

if (chi_sq_test_2_2$p.value < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
  cat("  Proportion: ", round(top5_count / (top5_count + others_count) * 100, 2), "%\n\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
#------------------------------------------------------------------------------
# TEST 1.3: One-Sample T-Test for Mean Incidents per Country
cat("TEST 1.3: One-Sample T-Test (Mean Incidents per Country)\n")
expected_mean <- nrow(data) / nrow(country_stats)
cat("Expected Mean (uniform distribution): ", round(expected_mean, 2), "\n")
cat("Observed Mean: ", round(mean(country_stats$Incident_Count), 2), "\n")
cat("Observed Median: ", round(median(country_stats$Incident_Count), 2), "\n\n")
cat("Hypotheses:\n")
cat("  H0: μ = ", round(expected_mean, 2), " (uniform distribution)\n")
cat("  H1: μ ≠ ", round(expected_mean, 2), "\n\n")
t_test_2_3 <- t.test(country_stats$Incident_Count, mu = expected_mean)
cat("Test Results:\n")
cat("  T-statistic: ", round(t_test_2_3$statistic, 4), "\n")
cat("  Degrees of Freedom: ", t_test_2_3$parameter, "\n")
cat("  P-value: ", format.pval(t_test_2_3$p.value), "\n")
cat("  95% CI: [", round(t_test_2_3$conf.int[1], 2), ", ", 
    round(t_test_2_3$conf.int[2], 2), "]\n\n")
if (t_test_2_3$p.value < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
################################################################################
# OBJECTIVE 2: DOWNTIME VS FINANCIAL LOSS CORRELATION ANALYSIS
cat("OBJECTIVE 2: DOWNTIME-LOSS CORRELATION TESTING\n")
#------------------------------------------------------------------------------
# TEST 2.1: Normality Test (Shapiro-Wilk) for DownTime and Loss
cat("TEST 2.1: Normality Tests (Shapiro-Wilk)\n")
sample_size <- min(5000, nrow(data))
set.seed(123)
sample_indices <- sample(1:nrow(data), sample_size)
shapiro_downtime <- shapiro.test(data$DownTime[sample_indices])
cat("  Shapiro-Wilk Statistic: ", round(shapiro_downtime$statistic, 4), "\n")
cat("  P-value: ", format.pval(shapiro_downtime$p.value), "\n")
if (shapiro_downtime$p.value < alpha) {
  cat("  Decision: Reject H0 - DownTime is NOT normally distributed\n\n")
} else {
  cat("  Decision: Fail to reject H0 - DownTime appears normally distributed\n\n")
}
shapiro_loss <- shapiro.test(data$Loss[sample_indices])
cat("  Shapiro-Wilk Statistic: ", round(shapiro_loss$statistic, 4), "\n")
cat("  P-value: ", format.pval(shapiro_loss$p.value), "\n")
if (shapiro_loss$p.value < alpha) {
  cat("  Decision: Reject H0 - Loss is NOT normally distributed\n\n")
} else {
  cat("  Decision: Fail to reject H0 - Loss appears normally distributed\n\n")
}
#------------------------------------------------------------------------------
# TEST 2.2: Pearson Correlation Test
cat("TEST 2.2: Pearson Correlation Test\n")
cor_test_pearson <- cor.test(data$DownTime, data$Loss, method = "pearson")
cat("Test Results:\n")
cat("  Pearson Correlation Coefficient (r): ", round(cor_test_pearson$estimate, 4), "\n")
cat("  T-statistic: ", round(cor_test_pearson$statistic, 4), "\n")
cat("  Degrees of Freedom: ", cor_test_pearson$parameter, "\n")
cat("  P-value: ", format.pval(cor_test_pearson$p.value), "\n")
cat("  95% CI: [", round(cor_test_pearson$conf.int[1], 4), ", ",
    round(cor_test_pearson$conf.int[2], 4), "]\n\n")
r_value <- cor_test_pearson$estimate
if (abs(r_value) >= 0.7) {
  strength <- "strong"
} else if (abs(r_value) >= 0.4) {
  strength <- "moderate"
} else if (abs(r_value) >= 0.2) {
  strength <- "weak"
} else {
  strength <- "very weak"
}

if (cor_test_pearson$p.value < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
  cat("  INTERPRETATION: There is a statistically significant ", strength,
      " positive\n  correlation between downtime and financial loss.\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
#------------------------------------------------------------------------------
# TEST 2.3: Spearman Correlation Test (Non-parametric alternative)
cat("TEST 2.3: Spearman Rank Correlation Test (Non-parametric)\n")
cor_test_spearman <- cor.test(data$DownTime, data$Loss, method = "spearman")
cat("Test Results:\n")
cat("  Spearman Correlation Coefficient (ρs): ", round(cor_test_spearman$estimate, 4), "\n")
cat("  S statistic: ", round(cor_test_spearman$statistic, 4), "\n")
cat("  P-value: ", format.pval(cor_test_spearman$p.value), "\n\n")
if (cor_test_spearman$p.value < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
#------------------------------------------------------------------------------
# TEST 2.4: ANOVA Test for Loss across Downtime Categories
cat("TEST 2.4: One-Way ANOVA (Loss by Downtime Category)\n")
data_categorized <- data %>%
  mutate(
    DownTime_Category = case_when(
      DownTime <= 24 ~ "Short (≤24h)",
      DownTime <= 72 ~ "Medium (24-72h)",
      DownTime <= 168 ~ "Long (72-168h)",
      TRUE ~ "Very Long (>168h)"
    ),
    DownTime_Category = factor(DownTime_Category, 
                               levels = c("Short (≤24h)", "Medium (24-72h)", 
                                         "Long (72-168h)", "Very Long (>168h)"))
  )
cat("Group Statistics:\n")
group_stats <- data_categorized %>%
  group_by(DownTime_Category) %>%
  summarise(
    N = n(),
    Mean = mean(Loss),
    SD = sd(Loss),
    .groups = 'drop'
  )
print(group_stats)
cat("\n")
anova_test_5_4 <- aov(Loss ~ DownTime_Category, data = data_categorized)
anova_summary <- summary(anova_test_5_4)
cat("ANOVA Results:\n")
print(anova_summary)
cat("\n")
f_stat <- anova_summary[[1]]$`F value`[1]
p_value <- anova_summary[[1]]$`Pr(>F)`[1]
ss_between <- anova_summary[[1]]$`Sum Sq`[1]
ss_total <- sum(anova_summary[[1]]$`Sum Sq`)
eta_squared <- ss_between / ss_total
cat("Test Statistics:\n")
cat("  F-statistic: ", round(f_stat, 4), "\n")
cat("  P-value: ", format.pval(p_value), "\n")
cat("  Effect Size (η²): ", round(eta_squared, 4), "\n\n")

if (p_value < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
  # Post-hoc test (Tukey HSD)
  cat("  Post-hoc Analysis (Tukey HSD):\n")
  tukey_result <- TukeyHSD(anova_test_5_4)
  print(tukey_result)
  cat("\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
#------------------------------------------------------------------------------
# TEST 2.5: Linear Regression Significance Test
cat("TEST 2.5: Linear Regression Significance Test\n")
lm_model <- lm(Loss ~ DownTime, data = data)
lm_summary <- summary(lm_model)
cat("Regression Results:\n")
print(lm_summary)
cat("\n")
beta_0 <- coef(lm_model)[1]
beta_1 <- coef(lm_model)[2]
r_squared <- lm_summary$r.squared
adj_r_squared <- lm_summary$adj.r.squared
f_stat_lm <- lm_summary$fstatistic[1]
p_value_lm <- pf(f_stat_lm, lm_summary$fstatistic[2], lm_summary$fstatistic[3], lower.tail = FALSE)
cat("Model Summary:\n")
cat("  Intercept (β0): ", round(beta_0, 2), "\n")
cat("  Slope (β1): ", round(beta_1, 4), "\n")
cat("  R²: ", round(r_squared, 4), "\n")
cat("  Adjusted R²: ", round(adj_r_squared, 4), "\n")
cat("  F-statistic: ", round(f_stat_lm, 4), "\n")
cat("  P-value: ", format.pval(p_value_lm), "\n\n")
if (p_value_lm < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
  cat("  For each additional hour of downtime, loss increases by $",
      round(beta_1, 2), " on average.\n")
  cat("  The model explains ", round(r_squared * 100, 2), "% of variance in Loss.\n\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
################################################################################
# OBJECTIVE 3: WEB SERVER VERSION IMPACT ANALYSIS
################################################################################
cat("OBJECTIVE 3: WEB SERVER VERSION HYPOTHESIS TESTING\n")
#------------------------------------------------------------------------------
# TEST 3.1: ANOVA Test for DownTime across Web Server Versions
cat("TEST 3.1: One-Way ANOVA (DownTime by Web Server Version)\n")
server_stats <- data %>%
  group_by(WebServer) %>%
  summarise(
    N = n(),
    Mean_DownTime = mean(DownTime),
    SD_DownTime = sd(DownTime),
    .groups = 'drop'
  ) %>%
  arrange(desc(Mean_DownTime))
cat("Top 10 Web Servers by Mean DownTime:\n")
print(head(server_stats, 10))
cat("\n")
anova_test_8_1 <- aov(DownTime ~ WebServer, data = data)
anova_summary_8_1 <- summary(anova_test_8_1)
cat("ANOVA Results:\n")
print(anova_summary_8_1)
cat("\n")
f_stat_8_1 <- anova_summary_8_1[[1]]$`F value`[1]
p_value_8_1 <- anova_summary_8_1[[1]]$`Pr(>F)`[1]
ss_between_8_1 <- anova_summary_8_1[[1]]$`Sum Sq`[1]
ss_total_8_1 <- sum(anova_summary_8_1[[1]]$`Sum Sq`)
eta_squared_8_1 <- ss_between_8_1 / ss_total_8_1
cat("Test Statistics:\n")
cat("  F-statistic: ", round(f_stat_8_1, 4), "\n")
cat("  P-value: ", format.pval(p_value_8_1), "\n")
cat("  Effect Size (η²): ", round(eta_squared_8_1, 4), "\n\n")
if (p_value_8_1 < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
#------------------------------------------------------------------------------
# TEST 3.2: ANOVA Test for Loss across Web Server Versions
cat("TEST 3.2: One-Way ANOVA (Loss by Web Server Version)\n")
server_loss_stats <- data %>%
  group_by(WebServer) %>%
  summarise(
    N = n(),
    Mean_Loss = mean(Loss),
    SD_Loss = sd(Loss),
    .groups = 'drop'
  ) %>%
  arrange(desc(Mean_Loss))
cat("Top 10 Web Servers by Mean Loss:\n")
print(head(server_loss_stats, 10))
cat("\n")
anova_test_8_2 <- aov(Loss ~ WebServer, data = data)
anova_summary_8_2 <- summary(anova_test_8_2)
cat("ANOVA Results:\n")
print(anova_summary_8_2)
cat("\n")
f_stat_8_2 <- anova_summary_8_2[[1]]$`F value`[1]
p_value_8_2 <- anova_summary_8_2[[1]]$`Pr(>F)`[1]
ss_between_8_2 <- anova_summary_8_2[[1]]$`Sum Sq`[1]
ss_total_8_2 <- sum(anova_summary_8_2[[1]]$`Sum Sq`)
eta_squared_8_2 <- ss_between_8_2 / ss_total_8_2
cat("Test Statistics:\n")
cat("  F-statistic: ", round(f_stat_8_2, 4), "\n")
cat("  P-value: ", format.pval(p_value_8_2), "\n")
cat("  Effect Size (η²): ", round(eta_squared_8_2, 4), "\n\n")
if (p_value_8_2 < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}
#------------------------------------------------------------------------------
# TEST 3.3: Kruskal-Wallis Test (Non-parametric alternative to ANOVA)
kruskal_test_8_3 <- kruskal.test(DownTime ~ WebServer, data = data)
cat("Test Results:\n")
cat("  Kruskal-Wallis Chi-squared: ", round(kruskal_test_8_3$statistic, 4), "\n")
cat("  Degrees of Freedom: ", kruskal_test_8_3$parameter, "\n")
cat("  P-value: ", format.pval(kruskal_test_8_3$p.value), "\n\n")
if (kruskal_test_8_3$p.value < alpha) {
  cat("✓ DECISION: Reject H0 (p < ", alpha, ")\n")
} else {
  cat("✗ DECISION: Fail to reject H0 (p >= ", alpha, ")\n")
}