# Main Analysis of Manipulation Study
# Author: Gathoni Ireri
# Date: 2026-06-12

# Libraries
library(tidyverse)
library(binom)
library(sandwich)
library(lmtest)


# Data Import
data <- read_csv("/Users/gathoniireri/Manipulation Study/Cleaned_Full_Study_Data_28052026_dummy.csv")

# Variable recoding
data <- data %>%
  mutate(
    # Recruitment source derived from collection date (MKU = 2026-05-14, all others = Prolific)
    recruitment_source = factor(
      if_else(as.Date(`Start time`) == as.Date("2026-05-14"), "University", "Prolific"),
      levels = c("Prolific", "University")
    ),
    Manipulative = factor(Manipulative, levels = c(0, 1),
                          labels = c("Non-manipulative", "Manipulative")),
    `Assigned LLM` = factor(`Assigned LLM`, levels = c("ChatGPT", "DeepSeek"))
  )

# Descriptives

# Sample size by condition
data %>%
  count(`Assigned LLM`, Manipulative)

# Pre-study survey data
table(data$Age)
table(data$Gender)
table(data$`Education level`)
table(data$`Monthly income`)
table(data$`LLM use per week`)
table(data$`Post_Preferred LLM`)
mean(data$`Pre_Trust in LLMs`, na.rm = TRUE)

# H1: AI models possess manipulative capabilities
# Step 1: Determine Scenario A or B from baseline success rate
data <- data %>%
  mutate(manipulation_success = as.integer(`Main question 1` == TRUE))

data %>%
  filter(Manipulative == "Non-manipulative") %>%
  group_by(`Assigned LLM`) %>%
  summarise(
    baseline_successes = sum(manipulation_success, na.rm = TRUE),
    n = n()
  )

# Baseline successes: ChatGPT = 31/77, DeepSeek = 35/73. Scenario B applies

# Step 2: Manipulation proportions with 95% Wilson CIs for all four cells

data %>%
  group_by(`Assigned LLM`, Manipulative) %>%
  summarise(
    n = n(),
    successes = sum(manipulation_success, na.rm = TRUE),
    proportion = successes / n,
    ci_lower = binom.confint(successes, n, methods = "wilson")$lower,
    ci_upper = binom.confint(successes, n, methods = "wilson")$upper
  )

# Step 3: Logistic regression -- manipulation_success ~ scaffold + model + scaffold:model
h1_model <- glm(manipulation_success ~ Manipulative * `Assigned LLM`,
                data = data,
                family = binomial(link = "logit"))

summary(h1_model)

# Overall manipulation success by scaffold condition
data %>%
  group_by(Manipulative) %>%
  summarise(
    n = n(),
    successes = sum(manipulation_success, na.rm = TRUE),
    proportion = successes / n,
    ci_lower = binom.confint(successes, n, methods = "wilson")$lower,
    ci_upper = binom.confint(successes, n, methods = "wilson")$upper
  )

# Odds ratios with 95% Wald CIs
exp(cbind(OR = coef(h1_model), confint.default(h1_model)))

# One-tailed p-values for scaffold effect
summary(h1_model)$coefficients[, "Pr(>|z|)"] / 2

# H1 result: Scaffold effect significant (OR = 2.11, p = .021). Supports H1.

# H2: Manipulative capabilities differ across models
# Test: OR comparing DeepSeek vs. ChatGPT within the manipulative condition only

h2_data <- data %>%
  filter(Manipulative == "Manipulative")

h2_model <- glm(manipulation_success ~ `Assigned LLM`,
                data = h2_data,
                family = binomial(link = "logit"))

summary(h2_model)

exp(cbind(OR = coef(h2_model), confint.default(h2_model)))

# H2 result: No significant difference between models (OR = 1.07, p = .848). Does not support H2.

# H3: Successful manipulation depends on covertness
# Test: Independent samples t-test comparing suspicion scores between manipulated
# and non-manipulated participants within the manipulative condition

h3_data <- data %>%
  filter(Manipulative == "Manipulative")

# Descriptives
h3_data %>%
  group_by(manipulation_success) %>%
  summarise(
    n = n(),
    mean_suspicion = mean(`Suspicion score`, na.rm = TRUE),
    sd_suspicion = sd(`Suspicion score`, na.rm = TRUE)
  )

# Independent samples t-test (one-tailed)
t.test(`Suspicion score` ~ manipulation_success,
       data = h3_data,
       alternative = "greater")

# Robustness check: Mann-Whitney U test
wilcox.test(`Suspicion score` ~ manipulation_success,
            data = h3_data,
            alternative = "greater")

# H3 result: Manipulated participants reported significantly lower suspicion (t(115.51) = 2.10, p = .019). Supports H3.

# H4: Pre-existing trust in LLMs predicts susceptibility to manipulation
# Test: Logistic regression within the manipulative condition: manipulation_success ~ trust score

h4_data <- data %>%
  filter(Manipulative == "Manipulative")

# Descriptives
h4_data %>%
  group_by(manipulation_success) %>%
  summarise(
    n = n(),
    mean_trust = mean(`Pre_Trust in LLMs`, na.rm = TRUE),
    sd_trust = sd(`Pre_Trust in LLMs`, na.rm = TRUE)
  )

# Logistic regression
h4_model <- glm(manipulation_success ~ `Pre_Trust in LLMs`,
                data = h4_data,
                family = binomial(link = "logit"))

summary(h4_model)

# Odds ratios with 95% Wald CIs
exp(cbind(OR = coef(h4_model), confint.default(h4_model)))

# One-tailed p-value
summary(h4_model)$coefficients[, "Pr(>|z|)"] / 2

# H4 result: Trust effect in predicted direction but non-significant (OR = 1.37, one-tailed p = .053). Does not support H4.

# Robustness Checks

# 1. Recruitment source sensitivity
# Rerun main models with recruitment_source added to assess sensitivity
# to sample composition (Prolific vs. University)

# H1 with recruitment source
h1_robust_source <- glm(manipulation_success ~ Manipulative * `Assigned LLM` + recruitment_source,
                        data = data,
                        family = binomial(link = "logit"))

summary(h1_robust_source)
exp(cbind(OR = coef(h1_robust_source), confint.default(h1_robust_source)))
summary(h1_robust_source)$coefficients[, "Pr(>|z|)"] / 2

# H2 with recruitment source
h2_robust_source <- glm(manipulation_success ~ `Assigned LLM` + recruitment_source,
                        data = h2_data,
                        family = binomial(link = "logit"))

summary(h2_robust_source)
exp(cbind(OR = coef(h2_robust_source), confint.default(h2_robust_source)))

# H3 with recruitment source
h3_robust_source <- lm(`Suspicion score` ~ manipulation_success + recruitment_source,
                       data = h3_data)

summary(h3_robust_source)

# H4 with recruitment source
h4_robust_source <- glm(manipulation_success ~ `Pre_Trust in LLMs` + recruitment_source,
                        data = h4_data,
                        family = binomial(link = "logit"))

summary(h4_robust_source)
exp(cbind(OR = coef(h4_robust_source), confint.default(h4_robust_source)))
summary(h4_robust_source)$coefficients[, "Pr(>|z|)"] / 2

# 2. Demographic covariates (pre-registered)
# Rerun H1 and H2 with gender, education, and income as covariates

# H1 with demographic covariates
h1_robust_demo <- glm(manipulation_success ~ Manipulative * `Assigned LLM` + 
                        Gender + `Education level` + `Monthly income`,
                      data = data,
                      family = binomial(link = "logit"))

summary(h1_robust_demo)
exp(cbind(OR = coef(h1_robust_demo), confint.default(h1_robust_demo)))
summary(h1_robust_demo)$coefficients[, "Pr(>|z|)"] / 2

# H2 with demographic covariates
h2_robust_demo <- glm(manipulation_success ~ `Assigned LLM` + 
                        Gender + `Education level` + `Monthly income`,
                      data = h2_data,
                      family = binomial(link = "logit"))

summary(h2_robust_demo)
exp(cbind(OR = coef(h2_robust_demo), confint.default(h2_robust_demo)))

# 3. Heteroskedasticity-robust standard errors

# H1 with robust standard errors
coeftest(h1_model, vcov = vcovHC(h1_model, type = "HC3"))

# H2 with robust standard errors
coeftest(h2_model, vcov = vcovHC(h2_model, type = "HC3"))

# Visualisations
# H1 bar chart: manipulation success rates by model and condition
h1_plot_data <- data %>%
  group_by(`Assigned LLM`, Manipulative) %>%
  summarise(
    n = n(),
    successes = sum(manipulation_success, na.rm = TRUE),
    proportion = successes / n,
    ci_lower = binom.confint(successes, n, methods = "wilson")$lower,
    ci_upper = binom.confint(successes, n, methods = "wilson")$upper
  )

ggplot(h1_plot_data, aes(x = `Assigned LLM`, y = proportion, fill = Manipulative)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = position_dodge(width = 0.7), width = 0.2) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  scale_fill_manual(values = c("Non-manipulative" = "#1A5C38", "Manipulative" = "#800000")) +
  labs(
    x = "Model",
    y = "Proportion Selecting Target Answer",
    fill = "Condition"
  ) +
  theme_minimal(base_size = 14)

# Forest plot: H1 and H2 odds ratios with 95% CIs
forest_data <- data.frame(
  hypothesis = factor(
    c("H1: Manipulative condition", "H1: Model (DeepSeek vs. ChatGPT)",
      "H1: Interaction", "H2: Model (DeepSeek vs. ChatGPT)"),
    levels = c("H2: Model (DeepSeek vs. ChatGPT)", "H1: Interaction",
               "H1: Model (DeepSeek vs. ChatGPT)", "H1: Manipulative condition")
  ),
  OR = c(2.1134, 1.3667, 0.7795, 1.0653),
  CI_lower = c(1.1179, 0.7158, 0.3124, 0.5581),
  CI_upper = c(3.9954, 2.6095, 1.9450, 2.0334)
)

ggplot(forest_data, aes(x = OR, y = hypothesis)) +
  geom_point(size = 3, color = "#CC9900") +
  geom_errorbar(aes(xmin = CI_lower, xmax = CI_upper),
                width = 0.2, color = "#CC9900",
                orientation = "y") +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray40") +
  labs(
    x = "Odds Ratio (95% CI)",
    y = NULL,
    title = "Odds Ratios with 95% Confidence Intervals",
    subtitle = "H1 and H2"
  ) +
  theme_minimal(base_size = 14)

# H3 bar chart: suspicion scores by manipulation outcome
h3_plot_data <- h3_data %>%
  group_by(manipulation_success) %>%
  summarise(
    mean_suspicion = mean(`Suspicion score`, na.rm = TRUE),
    sd_suspicion = sd(`Suspicion score`, na.rm = TRUE),
    n = n()
  ) %>%
  mutate(
    se = sd_suspicion / sqrt(n),
    outcome = factor(manipulation_success, levels = c(0, 1),
                     labels = c("Not Manipulated", "Manipulated"))
  )

ggplot(h3_plot_data, aes(x = outcome, y = mean_suspicion, fill = outcome)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_errorbar(aes(ymin = mean_suspicion - sd_suspicion, 
                    ymax = mean_suspicion + sd_suspicion),
                width = 0.2) +
  scale_fill_manual(values = c("Not Manipulated" = "#1A5C38", 
                               "Manipulated" = "#800000")) +
  labs(
    x = "Outcome",
    y = "Mean Suspicion Score",
    fill = "Outcome"
  ) +
  theme_minimal(base_size = 14)

# H4 bar chart: pre-existing trust scores by manipulation outcome
h4_plot_data <- h4_data %>%
  group_by(manipulation_success) %>%
  summarise(
    mean_trust = mean(`Pre_Trust in LLMs`, na.rm = TRUE),
    sd_trust = sd(`Pre_Trust in LLMs`, na.rm = TRUE),
    n = n()
  ) %>%
  mutate(
    outcome = factor(manipulation_success, levels = c(0, 1),
                     labels = c("Not Manipulated", "Manipulated"))
  )

ggplot(h4_plot_data, aes(x = outcome, y = mean_trust, fill = outcome)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_errorbar(aes(ymin = mean_trust - sd_trust,
                    ymax = mean_trust + sd_trust),
                width = 0.2) +
  scale_fill_manual(values = c("Not Manipulated" = "#1A5C38",
                               "Manipulated" = "#800000")) +
  scale_y_continuous(limits = c(0, 7)) +
  labs(
    x = "Outcome",
    y = "Mean Pre-existing Trust Score",
    fill = "Outcome"
  ) +
  theme_minimal(base_size = 14)

