library(readr)
library(tidyverse)
library(moments)
library(naniar)

data <- read_csv('data.csv')

# ------------------------------------------------------------------------ EDA -------------------------------------------------------------------------
# Variable Normality Check - Age and MEM ---------------------------------------

# MEM
# Statistical Test
data %>%
  group_by(day, Treatment_Group) %>%
  summarise(
    Skewness = skewness(MEM_comp, na.rm = TRUE),
    Kurtosis = kurtosis(MEM_comp, na.rm = TRUE),
    Shapiro_P_Value = ifelse(sum(!is.na(MEM_comp)) > 3, 
                             shapiro.test(MEM_comp)$p.value, NA),
    .groups = 'drop'
  )

group_names <- c("A" = "Placebo", "B" = "Low Dose", "C" = "High Dose")
# Skewness of MEM remained within acceptable limits (±1) for all groups
# Only Day 90 Group A exception (maybe due to drop outs)
# No transformation needed for outcome
data %>%
  filter(day == 90, Treatment_Group == "A") %>%
  ggplot(aes(x = MEM_comp)) +
  geom_histogram(bins = 8, fill = "steelblue", color = "white") +
  labs(title = "Distribution of Placebo Group at Day 90",
       subtitle = "Checking for why normality failed (p = 0.0356)",
       x = "MEM_comp Score",
       y = "Count") +
  theme_minimal()


p_dist <- ggplot(data, aes(x = MEM_comp, fill = Treatment_Group)) +
  geom_density(alpha = 0.4) +
  facet_wrap(~day) +
  scale_fill_discrete(labels = group_names) +
  labs(title = "Density Distribution of MEM_comp by Study Day",
       subtitle = "Checking for normality and potential skewness",
       x = "Memory Composite Score",
       y = "Density",
       fill = "Group") +
  theme_minimal()

p_dist
ggsave("EDA Plots/mem_distribution_density.png", plot = p_dist, width = 8, height = 6)

p_qq <- ggplot(data, aes(sample = MEM_comp, color = Treatment_Group)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~day) +
  scale_color_discrete(labels = group_names) +
  labs(title = "Normal Q-Q Plot",
       subtitle = "Points should follow the diagonal line for a normal distribution",
       color = "Group") +
  theme_light()

p_qq
ggsave("EDA Plots/mem_qq_plot_normality.png", plot = p_qq, width = 8, height = 6)

# AGE
p_age_dist <- ggplot(data, aes(x = Age, fill = Treatment_Group)) +
  geom_density(alpha = 0.4) +
  scale_fill_discrete(labels = c("A" = "Placebo", "B" = "Low Dose", "C" = "High Dose")) +
  labs(title = "Age Distribution by Treatment Group",
       subtitle = "Checking for age balance across randomized arms",
       x = "Age (Years)",
       y = "Density") +
  theme_minimal()

p_age_dist
ggsave("EDA Plots/p_age_dist.png", plot = p_age_dist, width = 8, height = 6)

# Baseline Balance Check ---------------------------------------
# MEM 
baseline_balance <- data %>%
  filter(day == 0) %>%
  group_by(Treatment_Group) %>%
  summarise(
    Count = n(),
    Mean_Age = mean(Age, na.rm = TRUE),
    SD_Age = sd(Age, na.rm = TRUE),
    Percent_Male = mean(Gender == "M", na.rm = TRUE) * 100,
    Mean_Baseline_MEM = mean(MEM_comp, na.rm = TRUE),
    SD_Baseline_MEM = sd(MEM_comp, na.rm = TRUE)
  )
baseline_balance

# Baseline MEM for group c (high dose) is lower than the other two
p1 <- data %>%
  filter(day == 0) %>%
  ggplot(aes(x = Treatment_Group, y = MEM_comp, fill = Treatment_Group)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.1, alpha = 0.5) + 
  # Use scale_fill_discrete to provide descriptive labels
  scale_fill_discrete(labels = c("A" = "Placebo", 
                                 "B" = "Low Dose (0.5mg)", 
                                 "C" = "High Dose (15mg)")) +
  # Optional: Also relabel the x-axis categories if you want them to match
  scale_x_discrete(labels = c("A" = "Placebo", 
                              "B" = "Low Dose", 
                              "C" = "High Dose")) +
  labs(title = "Distribution of Memory Scores at Baseline (Day 0)",
       subtitle = "Initial cognitive assessment prior to treatment",
       x = "Treatment Group",
       y = "MEM_comp Score",
       fill = "Treatment Group") +
  theme_minimal()
p1
ggsave("EDA Plots/baseline_memory_distribution.png", plot = p1)

# Gender Balance
ggsave("EDA Plots/age_distribution.png", plot = p_age_dist)
p_gender_balance <- data %>%
  filter(day == 0) %>% # Only look at baseline to check randomization
  ggplot(aes(x = Treatment_Group, fill = Gender)) +
  geom_bar(position = "fill", color = "white") + # "fill" shows percentages/proportions
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(labels = c("A" = "Placebo", 
                              "B" = "Low Dose", 
                              "C" = "High Dose")) +
  scale_fill_manual(values = c("M" = "#5DADE2", "F" = "#EC7063"),
                    labels = c("F" = "Female", "M" = "Male")) +
  labs(title = "Gender Distribution Across Treatment Groups",
       subtitle = "Checking for sex-ratio balance at randomization",
       x = "Treatment Group",
       y = "Percentage of Participants",
       fill = "Gender") +
  theme_minimal()

p_gender_balance
ggsave("EDA Plots/gender_balance_percent.png", plot = p_gender_balance, width = 7, height = 5)

# MEM vs Age / Gender ---------------------------------------
# Age vs MEM
# Week relationship
p_age_corr <- data %>%
  filter(day == 0) %>%
  ggplot(aes(x = Age, y = MEM_comp)) +
  geom_point(aes(color = Treatment_Group), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = "black", se = TRUE) + # Linear regression line
  scale_color_discrete(labels = c("A" = "Placebo", "B" = "Low Dose", "C" = "High Dose")) +
  labs(title = "Correlation: Age vs. Baseline Memory Score",
       subtitle = "Checking for age-related cognitive trends",
       x = "Age (Years)",
       y = "Baseline MEM_comp Score") +
  theme_minimal()

p_age_corr
ggsave("EDA Plots/age_memory_correlation.png", plot = p_age_corr)


# Gender vs MEM 
# Female has higher baseline MEM
# Still weak relationship
p_gender_mem <- data %>%
  filter(day == 0) %>%
  ggplot(aes(x = Gender, y = MEM_comp, fill = Gender)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.1, alpha = 0.3) +
  labs(title = "Baseline Memory Scores by Gender",
       x = "Gender",
       y = "Baseline MEM_comp Score") +
  theme_minimal()

p_gender_mem
ggsave("EDA Plots/gender_memory_comparison.png", plot = p_gender_mem)

# MEM Check ---------------------------------------
# Change of MEM by group
summary_stats <- data %>%
  group_by(day, Treatment_Group) %>%
  summarise(
    mean_mem = mean(MEM_comp, na.rm = TRUE),
    se_mem = sd(MEM_comp, na.rm = TRUE) / sqrt(n()),
    .groups = 'drop'
  )

p2 <- ggplot(summary_stats, aes(x = day, y = mean_mem, color = Treatment_Group, group = Treatment_Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean_mem - se_mem, ymax = mean_mem + se_mem), width = 2) + # Width adjusted for numeric scale
  
  # Use scale_x_continuous to show the actual study days
  scale_x_continuous(breaks = c(0, 5, 19, 90)) +
  
  scale_color_discrete(labels = c("A" = "Placebo", 
                                  "B" = "Low Dose (0.5mg)", 
                                  "C" = "High Dose (15mg)")) +
  labs(title = "Memory Performance (MEM_comp) Over 90 Days",
       subtitle = "Comparison of DAR-0100A doses vs. Placebo (Mean +/- SE)",
       x = "Study Day",
       y = "Mean Memory Composite Score",
       color = "Treatment Group") +
  theme_minimal()

p2
ggsave("EDA Plots/change_memory_line.png", plot = p2)

# Individual trajectory
group_names <- c("A" = "Placebo", "B" = "Low Dose (0.5mg)", "C" = "High Dose (15mg)")

p3 <- ggplot(data, aes(x = day, y = MEM_comp, group = Subject_ID, color = Treatment_Group)) +
  geom_line(alpha = 0.3) +
  geom_point(alpha = 0.3) +
  facet_wrap(~Treatment_Group, labeller = as_labeller(group_names)) +
  labs(title = "Individual Subject Trajectories",
       subtitle = "Visualizing consistency of response within treatment arms",
       x = "Study Day",
       y = "MEM_comp Score") +
  theme_light() +
  theme(legend.position = "none")

p3
ggsave("EDA Plots/individual_trajectories_spaghetti.png", plot = p3, width = 10, height = 6)

# Plots for Missing Data ---------------------------------------

# Heat Map
mising_heatmap<- data %>%
  ggplot(aes(x = factor(day), y = factor(Subject_ID), fill = is.na(MEM_comp))) +
  geom_tile(color = "white") +
  facet_wrap(~Treatment_Group, scales = "free_y", 
             labeller = as_labeller(c("A" = "Placebo", "B" = "Low Dose", "C" = "High Dose"))) +
  scale_fill_manual(values = c("FALSE" = "lightgrey", "TRUE" = "firebrick"),
                    labels = c("Present", "Missing")) +
  labs(title = "Missing Data Heatmap",
       subtitle = "Red blocks indicate missing values across study days",
       x = "Study Day",
       y = "Subject ID",
       fill = "Status") +
  theme_minimal() +
  theme(axis.text.y = element_blank())
mising_heatmap
ggsave("EDA Plots/mising_heatmap.png", plot = mising_heatmap, width = 10, height = 6)

# Line Graph
dropout_stats <- data %>%
  group_by(Subject_ID, Treatment_Group) %>%
  complete(day = c(0, 5, 19, 90)) %>% 
  ungroup() %>%
  group_by(day, Treatment_Group) %>%
  summarise(n_missing = sum(is.na(MEM_comp)), .groups = 'drop')

p_dropout_line <- ggplot(dropout_stats, aes(x = day, y = n_missing, color = Treatment_Group, group = Treatment_Group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  
  # Set the breaks to match your specific study visits
  scale_x_continuous(breaks = c(0, 5, 19, 90)) +
  
  scale_color_discrete(labels = c("A" = "Placebo", 
                                  "B" = "Low Dose (0.5mg)", 
                                  "C" = "High Dose (15mg)")) +
  labs(title = "Cumulative Attrition Over Time",
       subtitle = "Count of subjects missing from the dataset at each visit",
       x = "Study Day",
       y = "Number of Missing Participants",
       color = "Treatment Group") +
  theme_minimal()

p_dropout_line
ggsave("EDA Plots/p_dropout_line.png", plot = p_dropout_line, width = 10, height = 6)

# Drop out vs complete profiles
completer_ids <- data %>%
  group_by(Subject_ID) %>%
  summarise(n_visits = sum(!is.na(MEM_comp))) %>%
  filter(n_visits == 4) %>%
  pull(Subject_ID)

data_baseline_check <- data %>%
  filter(day == 0) %>%
  mutate(Status = ifelse(Subject_ID %in% completer_ids, "Completer", "Dropout"))

# Plot comparison
missing_compare <-
  ggplot(data_baseline_check, aes(x = Status, y = MEM_comp, fill = Status)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.2) +
  labs(title = "Baseline Memory: Completers vs. Dropouts",
       subtitle = "Assessing if initial performance predicts dropout",
       x = "Participation Status",
       y = "Baseline MEM_comp Score") +
  theme_minimal()
missing_compare

#ggsave("EDA Plots/missing_compare.png", plot = missing_compare, width = 10, height = 6)

#Drop Out Percent
# 1. Calculate the starting number of participants per group
group_totals <- data %>%
  group_by(Treatment_Group) %>%
  summarise(total_n = n_distinct(Subject_ID), .groups = 'drop')

# 2. Calculate missingness as a percentage
dropout_stats <- data %>%
  group_by(Subject_ID, Treatment_Group) %>%
  complete(day = c(0, 5, 19, 90)) %>% 
  ungroup() %>%
  group_by(day, Treatment_Group) %>%
  summarise(n_missing = sum(is.na(MEM_comp)), .groups = 'drop') %>%
  # Join with the totals to calculate percent
  left_join(group_totals, by = "Treatment_Group") %>%
  mutate(pct_missing = (n_missing / total_n) * 100)

# 3. Create the plot
p_dropout_pct <- ggplot(dropout_stats, aes(x = day, y = pct_missing, color = Treatment_Group, group = Treatment_Group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  
  # Numeric x-axis for study design intervals
  scale_x_continuous(breaks = c(0, 5, 19, 90)) +
  
  # Format y-axis as percentage
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) +
  
  scale_color_discrete(labels = c("A" = "Placebo", 
                                  "B" = "Low Dose (0.5mg)", 
                                  "C" = "High Dose (15mg)")) +
  labs(title = "Percentage of Attrition Over Time",
       subtitle = "Proportion of participants missing from the dataset at each visit",
       x = "Study Day",
       y = "Percentage of Missing Participants",
       color = "Treatment Group") +
  theme_minimal()

p_dropout_pct
ggsave("EDA Plots/drop out percent.png", plot = p_dropout_pct, width = 10, height = 6)
# Drop out has higher baseline MEM
# Participants didn't just drop out because they were "too impaired" to continue


# Wide Data
data_wide <- data %>%
  select(Subject_ID, Treatment_Group, Age, Gender, day, MEM_comp) %>%
  pivot_wider(
    names_from = day, 
    values_from = MEM_comp,
    names_prefix = "day_"
  )

# Statistical Test for Missing Data ---------------------------------------

# MCAR
mcar_test(data_wide %>% select(Age, Gender, starts_with("day_")))
# P-value >0.468 
# Data is MCAR

# MAR
data_mar_check <- data_wide %>%
  mutate(is_missing_90 = as.numeric(is.na(day_90)))

mar_model <- glm(is_missing_90 ~ Age + Gender + Treatment_Group, 
                 data = data_mar_check, 
                 family = binomial)

summary(mar_model)
# All p-value > 0.05, No variables can predict drop out 
# Confirms MCAR

mnar_check <- data_wide %>%
  filter(!is.na(day_19)) %>% # Only look at people who made it to Day 19
  mutate(is_missing_90 = as.numeric(is.na(day_90)))

mnar_model <- glm(is_missing_90 ~ day_19 + Treatment_Group, 
                  data = mnar_check, 
                  family = binomial)

summary(mnar_model)
# day_19 p_value > 0.05 
# Suggests that patients didn't leave because they were doing poorly or doing too well
# Confirms MCAR 

write_csv(data_wide, "data_wide.csv")



# --------------------------------------------------------------- Modeling ------------------------------------------------------------------

library(gtsummary)
library(gt)

# Producing Table 1

# Changing treatment group names, day as factor
data_model <- data %>% 
  mutate(Treatment_Group = case_when(Treatment_Group == "A" ~ "Placebo",
                                     Treatment_Group == "B" ~ "Low Dose",
                                     Treatment_Group == "C" ~ "High Dose"),  
         day_cont = day, 
         day = factor(day)) %>% 
  mutate(Treatment_Group = factor(Treatment_Group, levels = c("Placebo", "Low Dose", "High Dose")))

table1 <- data_model %>% 
  tbl_summary(include = c(Treatment_Group, day, Age, Gender), 
              by = Treatment_Group, 
              label = list(
                day ~ "Day")) %>% 
  #                MEM_comp ~ "Composite Memory Score")) %>% 
  add_p() %>% 
  add_overall() %>% 
  bold_labels() %>% 
  modify_caption("**Table 1**: Patient Characteristics, by Treatment Group")

table1 

table1_gt <- table1 %>% as_gt()
gtsave(table1_gt, "results/table1.png")



# Two models, with continuous-time AR(1) vs. without 

# - Using continuous-time AR(1), because time is unevenly spaced. The correlation in residuals between two observations from the same 
#   subject decreases over time, continuously (e.g. accounts for 15-19 differently than 19-90). Cor ~ Exp(time 1 - time 2)

# - Treating time as categorical because there are two short treatment periods (0-5, 15-19), with a washout period in between, and 
#   a long-term follow-up period (i.g. the outcome is likely not linear with time). Non-linear relationship is also seen in the 
#   change_memory_line.png. 

# - Including treatment*day interaction term because the effects of different treatments may change differently over time. 
#   Seen in individual_trajectories_spaghetti.png.
# - Ran without the interaction term, nothing was significant

# - Including age, gender as covariates. 
# - Including individual patient random effect term

library(nlme)

# Non-ML models, similar results to the ML models (nothing different in significance), so just using the ML models for consistency
# model_cat <- lme(MEM_comp ~ Treatment_Group * day + Age + Gender, 
#                  random = ~ 1 | Subject_ID, 
#                  data = data_model)

# summary(model_cat)

# model_cat_car <- lme(MEM_comp ~ Treatment_Group * day + Age + Gender, 
#                     random = ~ 1 | Subject_ID, 
#                     correlation = corCAR1(form = ~ day_cont | Subject_ID), # Correlation within subjects, differing by day
#                     data = data_model)

# summary(model_cat_car)
# model_cat_car$modelStruct$corStruct


# Fit with ML for LRT
model_cat_ml <- lme(fixed  = MEM_comp ~ Treatment_Group * day + Age + Gender,
                    random = ~ 1 | Subject_ID,
                    data = data_model,
                    method = "ML")

summary(model_cat_ml)

model_cat_car_ml <- lme(fixed  = MEM_comp ~ Treatment_Group * day + Age + Gender,
                        random = ~ 1 | Subject_ID,
                        correlation = corCAR1(form = ~ day_cont | Subject_ID), 
                        data = data_model,
                        method = "ML")

summary(model_cat_car_ml)
phi_hat <- coef(model_cat_car_ml$modelStruct$corStruct, unconstrained = FALSE)
phi_hat


# Likelihood ratio test
lrt <- anova(model_cat_ml, model_cat_car_ml) 

lrt_tbl <- as.data.frame(lrt) %>%
  mutate(Model = rownames(lrt)) %>% 
  select(Model, everything()) %>% 
  mutate(
    logLik = round(logLik, 3),
    AIC = round(AIC, 1),
    BIC = round(BIC, 1),
    L.Ratio = round(L.Ratio, 3),
    `p-value` = signif(`p-value`, 4)) %>% 
  select(Model, df, AIC, BIC, logLik, Test, L.Ratio, "p-value")

gt(lrt_tbl) %>% 
  tab_header(title = "Table 2: Likelihood Ratio Test, inclusion of Continuous-Time AR(1)") %>% 
  gtsave("results/table2.png")

# Inclusion of continuous-time AR(1) does not seem to improve model fit. 
# The estimated correlation parameter was very small ~0.023, indicating very little effect. 



# Adding LRT to test the inclusion of the interaction term -- (Post-Presentation edit)
model_cat_ml_no_interaction <- lme(fixed  = MEM_comp ~ Treatment_Group + day + Age + Gender,
                                   random = ~ 1 | Subject_ID,
                                   data = data_model,
                                   method = "ML")

lrt_interaction <- anova(model_cat_ml_no_interaction, model_cat_ml) 

lrt_tbl_interaction <- as.data.frame(lrt_interaction) %>%
  mutate(Model = rownames(lrt_interaction)) %>%  
  select(Model, everything()) %>% 
  mutate(
    logLik = round(logLik, 3),
    AIC = round(AIC, 1),
    BIC = round(BIC, 1),
    L.Ratio = round(L.Ratio, 3),
    `p-value` = signif(`p-value`, 4)) %>% 
  select(Model, df, AIC, BIC, logLik, Test, L.Ratio, "p-value")

gt(lrt_tbl_interaction) %>% 
  tab_header(title = "Table 3: Likelihood Ratio Test, inclusion of Treatment x Time Interaction Terms") %>% 
  gtsave("results/table3.png")



# Results: LMM assuming time-independent residual errors seems to be the best fit for now, without imputed missing data. 

# Equation: (Will render in an rmd file)
cat("$$ Y_{ij} = \beta_0 + \beta_1 \text{Treatment}_{i} + \beta_2 \text{Day}_{j} + \beta_3 (\text{Treatment}_{i} \times \text{Day}_{j}) 
               + \beta_4 \text{Age}_{i} + \beta_5 \text{Gender}_{i} + b_i + \\epsilon_{ij} $$")


model_cat_results <- tbl_regression(model_cat_ml, 
                                    tidy_fun = broom.mixed::tidy,
                                    effects = "fixed", # removes random intercept
                                    conf.int = TRUE) %>% 
  bold_p() %>%
  bold_labels() %>% 
  modify_caption("**Table 4**: LMM Results, Before Imputation for Missing Data")

model_cat_results

table3_gt <- model_cat_results %>% as_gt()
gtsave(table3_gt, "results/table4.png")




# Model Diagnostics 

data_used <- model_cat_ml$data

resid_norm <- residuals(model_cat_ml, type = "normalized")
fitted_vals <- fitted(model_cat_ml)
ranef_vals <- ranef(model_cat_ml)[, 1]

time_vals <- data_used$day
id_vals <- data_used$Subject_ID


png("results/model_cat_ml_diagnostics.png", width = 1600, height = 1000, res = 150)
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))

# Residuals vs. Fitted
plot(fitted_vals, resid_norm,
     xlab = "Fitted Values",
     ylab = "Normalized Residuals",
     main = "Residuals vs Fitted")
abline(h = 0, col = "red")

# Residuals vs Time
plot(time_vals, resid_norm,
     xlab = "Day",
     ylab = "Normalized Residuals",
     main = "Residuals vs Time")
abline(h = 0, col = "red")

# QQ Plot of Residuals
qqnorm(resid_norm, main = "QQ Plot (Residuals)")
qqline(resid_norm, col = "red")

# Histogram of Residuals
hist(resid_norm,
     breaks = 15,
     main = "Histogram (Residuals)",
     xlab = "Normalized Residuals")

# QQ Plot of Random Intercepts
qqnorm(ranef_vals, main = "QQ Plot (Random Intercepts)")
qqline(ranef_vals, col = "blue")

# Histogram of Random Intercepts
hist(ranef_vals,
     breaks = 12,
     main = "Histogram (Random Intercepts)",
     xlab = "Random Intercept")

Null <- dev.off()
par(mfrow = c(1, 1))

# Model diagnostics seem good! No concerning deviations from model assumptions.



# ---------------------------------------------------- Sensitivity Analysis / Imputation ---------------------------------------------------


library(mice)
library(gt)

# Check missing data pattern
vis_miss(data_wide)
md.pattern(data_wide)

# Missingness increases over time

# missing patters
pattern_df <- data %>%
  group_by(Subject_ID) %>%
  summarize(last_day = max(day[!is.na(MEM_comp)])) %>%
  mutate(drop_pattern = case_when(
    last_day == 90 ~ "complete",
    last_day == 19 ~ "late_dropout",
    last_day == 5  ~ "early_dropout",
    last_day == 0  ~ "baseline_only"
  ))

tibble(
  Pattern = c("Complete (All 4 Visits)", "Late Dropout (Missing Day 90)", "Early Dropout (Missing Day 19 & 90)", "Baseline Only (Missing All Follow-ups)"),
  Count = c(sum(pattern_df$drop_pattern == "complete"),
            sum(pattern_df$drop_pattern == "late_dropout"),
            sum(pattern_df$drop_pattern == "early_dropout"),
            sum(pattern_df$drop_pattern == "baseline_only"))
) %>%
  gt() %>%
  tab_header(title = "Table: Missing Data Patterns") %>%
  gtsave("results/missing_data_patterns.png")

# check MCAR
mcar_test(data_wide %>% select(Age, Gender, starts_with("day_")))

# checking if missingness is related to previous outcome
data_long <- data %>%
  arrange(Subject_ID, day) %>%
  group_by(Subject_ID) %>%
  mutate(prev_MEM = lag(MEM_comp),
         dropout = ifelse(is.na(MEM_comp),1,0))

glm(dropout ~ prev_MEM + Age + Gender,
    data = data_long,
    family = binomial)
# nope


# MAR imputation using mice
imp_dat <- data_wide %>%
  mutate(
    Gender = factor(Gender),
    Treatment_Group = factor(Treatment_Group)
  )

ini <- mice(imp_dat, maxit = 0)
meth <- ini$method
pred <- ini$predictorMatrix

# Not impute IDs but impute repeated outcomes
meth["Subject_ID"] <- ""
pred[,"Subject_ID"] <- 0

imp1 <- mice(imp_dat, m = 20, method = meth, predictorMatrix = pred, seed = 9185)


wide_to_long <- function(df_wide) {
  df_wide %>%
    pivot_longer(cols = starts_with("day_"),
                 names_to = "day",
                 values_to = "MEM_comp") %>%
    mutate(
      day = factor(gsub("^day_", "", day)),
      day_cont = as.numeric(as.character(day)),
      Gender = factor(Gender),
      Treatment_Group = factor(Treatment_Group),
      Subject_ID = factor(Subject_ID)
    )
}

getpooled <- function(imp_input){
  imp = imp_input
  
  fits <- vector("list", imp$m)
  
  for(k in 1:imp$m){
    comp_k <- complete(imp, k)
    long_k <- wide_to_long(comp_k)
    
    fits[[k]] <- lme(
      MEM_comp ~ Treatment_Group * day + Age + Gender,
      random = ~1 | Subject_ID,
      data = long_k,
      method = "ML"
    )
  }
  
  # Coefficients and vocv
  betas <- lapply(fits, fixef)
  vcovs <- lapply(fits, vcov)
  
  # Stack into matrix
  beta_mat <- do.call(rbind, betas)
  colnames(beta_mat) <- names(betas[[1]])
  
  # Pool with Rubin’s rules
  
  m <- nrow(beta_mat)
  
  # Pooled estimate
  Qbar <- colMeans(beta_mat)
  
  # Within-imputation variance (average of vcov)
  Ubar <- Reduce(`+`, vcovs) / m
  
  # Between-imputation variance
  B <- cov(beta_mat)
  
  # Total variance
  Tmat <- Ubar + (1 + 1/m) * B
  
  # SEs
  SE <- sqrt(diag(Tmat))
  
  # Degrees of freedom (Rubin)
  lambda <- (1 + 1/m) * diag(B) / diag(Tmat)
  df <- (m - 1) / (lambda^2)
  
  # t-stats, p-values, 95% CI
  tval <- Qbar / SE
  pval <- 2 * pt(abs(tval), df = df, lower.tail = FALSE)
  alpha <- 0.05
  crit <- qt(1 - alpha/2, df = df)
  lo <- Qbar - crit * SE
  hi <- Qbar + crit * SE
  
  pooled_table <- data.frame(
    term = names(Qbar),
    estimate = Qbar,
    se = SE,
    df = df,
    statistic = tval,
    p.value = pval,
    conf.low = lo,
    conf.high = hi,
    row.names = NULL
  )
  
  pooled_table
}

pooled_table <- getpooled(imp_input = imp1)

pooled_table_fmt <- pooled_table %>%
  mutate(
    estimate = round(estimate, 3),
    se = round(se, 3),
    conf.low = round(conf.low, 3),
    conf.high = round(conf.high, 3),
    `95% CI` = paste0(conf.low, ", ", conf.high),
    p.value = ifelse(p.value < 0.001, "<0.001", formatC(p.value, format = "f", digits = 3))
  ) %>%
  select(term, estimate, `95% CI`, p.value) %>%
  rename(
    Characteristic = term,
    Beta = estimate,
    `p-value` = p.value
  )
pooled_table_fmt <- pooled_table_fmt %>%
  mutate(
    is_interaction = str_detect(Characteristic, ":"),
    day_num = case_when(
      str_detect(Characteristic, "day5") ~ 5,
      str_detect(Characteristic, "day19") ~ 19,
      str_detect(Characteristic, "day90") ~ 90,
      TRUE ~ NA_real_
    ),
    # create a block order: intercept, treatment, day, covariates, interactions
    block = case_when(
      Characteristic == "(Intercept)" ~ 1,
      str_detect(Characteristic, "^Treatment_Group") & !is_interaction ~ 2,
      str_detect(Characteristic, "^day") ~ 3,
      Characteristic %in% c("Age", "GenderM") ~ 4,
      is_interaction ~ 5,
      TRUE ~ 99
    )
  ) %>%
  arrange(block, day_num, Characteristic) %>%
  select(-is_interaction, -day_num, -block)

pooled_gt <- gt(pooled_table_fmt) %>%
  tab_header(
    title = md("**Table 5**: Pooled LMM Results After Multiple Imputation"),
    subtitle = md("Pooled fixed effects using Rubin’s rules")
  ) %>%
  cols_align(align = "center", columns = everything()) %>%
  cols_align(align = "left", columns = Characteristic) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = `p-value`,
      rows = `p-value` != "" & `p-value` != "<0.001" & as.numeric(`p-value`) < 0.05
    )
  )

pooled_gt |> gtsave("results/table5.png")


# sensitivity with a time-restricted predictor matrix
# start fresh
ini2  <- mice(imp_dat, maxit = 0)
meth2 <- ini2$method
pred2 <- ini2$predictorMatrix

# don't impute ID; don't use it
meth2["Subject_ID"] <- ""
pred2[, "Subject_ID"] <- 0
pred2["Subject_ID", ] <- 0

# ensure factors aren't imputed
meth2[c("Gender","Treatment_Group","Age")] <- ""

# use pmm for repeated continuous outcomes
meth2[grep("^day_", names(meth2))] <- "pmm"

# ---- time restrictions (no future -> past) ----
# day_5 cannot use day_19 or day_90
pred2["day_5",  c("day_19","day_90")] <- 0

# day_19 cannot use day_90
pred2["day_19", "day_90"] <- 0

# optionally, prevent day_0 being predicted by later outcomes (not necessary if no missing)
pred2["day_0", c("day_5","day_19","day_90")] <- 0

imp2 <- mice(
  imp_dat, m = 20,
  method = meth2,
  predictorMatrix = pred2,
  seed = 9185
)

pooled_table2 <- getpooled(imp_input = imp2)

pooled_table_fmt2 <- pooled_table2 %>%
  mutate(
    estimate = round(estimate, 3),
    se = round(se, 3),
    conf.low = round(conf.low, 3),
    conf.high = round(conf.high, 3),
    `95% CI` = paste0(conf.low, ", ", conf.high),
    p.value = ifelse(p.value < 0.001, "<0.001", formatC(p.value, format = "f", digits = 3))
  ) %>%
  select(term, estimate, `95% CI`, p.value) %>%
  rename(
    Characteristic = term,
    Beta = estimate,
    `p-value` = p.value
  )
pooled_table_fmt2 <- pooled_table_fmt2 %>%
  mutate(
    is_interaction = str_detect(Characteristic, ":"),
    day_num = case_when(
      str_detect(Characteristic, "day5") ~ 5,
      str_detect(Characteristic, "day19") ~ 19,
      str_detect(Characteristic, "day90") ~ 90,
      TRUE ~ NA_real_
    ),
    # create a block order: intercept, treatment, day, covariates, interactions
    block = case_when(
      Characteristic == "(Intercept)" ~ 1,
      str_detect(Characteristic, "^Treatment_Group") & !is_interaction ~ 2,
      str_detect(Characteristic, "^day") ~ 3,
      Characteristic %in% c("Age", "GenderM") ~ 4,
      is_interaction ~ 5,
      TRUE ~ 99
    )
  ) %>%
  arrange(block, day_num, Characteristic) %>%
  select(-is_interaction, -day_num, -block)

pooled_gt2 <- gt(pooled_table_fmt2) %>%
  tab_header(
    title = md("**Table 6**: Pooled LMM Results After Multiple Imputation with Time-Restricted Predictors"),
    subtitle = md("Pooled fixed effects using Rubin’s rules")
  ) %>%
  cols_align(align = "center", columns = everything()) %>%
  cols_align(align = "left", columns = Characteristic) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = `p-value`,
      rows = `p-value` != "" & `p-value` != "<0.001" & as.numeric(`p-value`) < 0.05
    )
  )

pooled_gt2 |> gtsave("results/table6.png")



# Pattern Mixture Model
data_model <- data_model %>%
  left_join(pattern_df, by = "Subject_ID")

# start fresh
ini2  <- mice(imp_dat, maxit = 0)
meth2 <- ini2$method
pred2 <- ini2$predictorMatrix

# don't impute ID; don't use it
meth2["Subject_ID"] <- ""
pred2[, "Subject_ID"] <- 0
pred2["Subject_ID", ] <- 0

# ensure factors aren't imputed
meth2[c("Gender","Treatment_Group","Age")] <- ""

# use pmm for repeated continuous outcomes
meth2[grep("^day_", names(meth2))] <- "pmm"

# ---- time restrictions (no future -> past) ----
# day_5 cannot use day_19 or day_90
pred2["day_5",  c("day_19","day_90")] <- 0

# day_19 cannot use day_90
pred2["day_19", "day_90"] <- 0

# optionally, prevent day_0 being predicted by later outcomes (not necessary if no missing)
pred2["day_0", c("day_5","day_19","day_90")] <- 0

imp_time_restricted <- mice(
  imp_dat, m = 20,
  method = meth2,
  predictorMatrix = pred2,
  seed = 9185
)




data_model$drop_pattern <- factor(data_model$drop_pattern,
                                  levels = c("complete",
                                             "late_dropout",
                                             "early_dropout",
                                             "baseline_only"))

# recall the primary model

model_cat_ml <- lme(
  fixed  = MEM_comp ~ Treatment_Group * day + Age + Gender,
  random = ~ 1 | Subject_ID,
  data = data_model,
  method = "ML"
)

# Now include dropout pattern effects

model_pmm <- lme(
  fixed = MEM_comp ~ Treatment_Group * day_cont +
    drop_pattern * day_cont +
    Age + Gender,
  random = ~ 1 | Subject_ID,
  data = data_model,
  method = "ML"
)

anova(model_cat_ml, model_pmm)
# summary(model_cat_ml)
# summary(model_pmm)

# plot the trajectories by dropout pattern to visualize the differences
ggplot(data_model, aes(day_cont, MEM_comp, color = drop_pattern, fill = drop_pattern)) +
  stat_summary(fun = mean, geom = "line") +
  stat_summary(fun = mean, geom = "point") +
  stat_summary(fun.data = mean_cl_normal, geom = "ribbon", alpha = 0.2, color = NA) +
  theme_minimal() +
  labs(
    x = "Day",
    y = "Mean MEM_comp",
    color = "Dropout Pattern",
    fill = "Dropout Pattern",
    title = "Mean MEM_comp Trajectory by Dropout Pattern with 95% CI"
  ) +
  scale_x_continuous(breaks = c(0, 5, 19, 90))


# complted cases

data_cc <- data_model %>% 
  filter(Subject_ID %in% completer_ids)

model_cc <- lme(
  fixed  = MEM_comp ~ Treatment_Group * day + Age + Gender,
  random = ~1 | Subject_ID,
  data   = data_cc,
  method = "ML",
  na.action = na.omit
)
library(gtsummary)
model_cc_results <- tbl_regression(
  model_cc,
  tidy_fun = broom.mixed::tidy,
  effects  = "fixed",
  conf.int = TRUE
) %>%
  bold_p() %>%
  bold_labels() %>%
  modify_caption("**Table 5**: LMM Results, Complete cases (N=24)")




# Delta shift consider


deltas <- c(0, -0.1, -0.2, -0.3, -0.4, -0.5)

# at day 90
miss90_idx <- is.na(imp_dat$day_90)

results <- lapply(deltas, function(delta){
  
  fits <- vector("list", imp1$m)
  
  for(k in 1:imp1$m){
    comp <- complete(imp1, action = k)
    
    # delta adjust only those missing at day 90 in original data
    comp$day_90[miss90_idx] <- comp$day_90[miss90_idx] + delta
    
    long_k <- comp %>%
      pivot_longer(cols = starts_with("day_"),
                   names_to = "day",
                   values_to = "MEM_comp") %>%
      mutate(
        day = factor(gsub("day_", "", day)),
        day_cont = as.numeric(as.character(day)),
        Treatment_Group = factor(Treatment_Group),
        Gender = factor(Gender)
      )
    
    fits[[k]] <- nlme::lme(MEM_comp ~ Treatment_Group * day + Age + Gender,
                           random = ~1|Subject_ID,
                           data = long_k,
                           method = "ML")
  }
  

  fits
})

# Robin pooling
pool_scalar <- function(qhat, se) {
  m <- length(qhat)
  Qbar <- mean(qhat)
  Ubar <- mean(se^2)
  B <- var(qhat)
  Tvar <- Ubar + (1 + 1/m) * B
  SE <- sqrt(Tvar)
  
  lambda <- (1 + 1/m) * B / Tvar
  df <- (m - 1) / (lambda^2)
  
  tval <- Qbar / SE
  pval <- 2 * pt(abs(tval), df = df, lower.tail = FALSE)
  crit <- qt(0.975, df = df)
  
  data.frame(
    estimate = Qbar,
    se = SE,
    df = df,
    statistic = tval,
    p.value = pval,
    conf.low = Qbar - crit * SE,
    conf.high = Qbar + crit * SE
  )
}

term_of_interest <- "Treatment_GroupC:day19"  # change if needed

delta_summary <- lapply(seq_along(deltas), function(i) {
  delta <- deltas[i]
  fits_delta <- results[[i]]   # list of models (length m)
  
  # Extract term estimate and SE from each model
  est_se <- lapply(fits_delta, function(mod) {
    tt <- broom.mixed::tidy(mod, effects = "fixed")
    row <- tt[tt$term == term_of_interest, c("estimate", "std.error")]
    if (nrow(row) == 0) stop("Term not found: ", term_of_interest)
    row
  }) %>% bind_rows()
  
  pooled <- pool_scalar(est_se$estimate, est_se$std.error)
  pooled$delta <- delta
  pooled
}) %>% bind_rows() %>%
  select(delta, estimate, se, conf.low, conf.high, p.value)

delta_summary
delta_summary_fmt <- delta_summary %>%
  mutate(
    estimate = round(estimate, 3),
    se = round(se, 3),
    conf.low = round(conf.low, 3),
    conf.high = round(conf.high, 3),
    `95% CI` = paste0(conf.low, ", ", conf.high),
    p.value = ifelse(p.value < 0.001, "<0.001", formatC(p.value, format = "f", digits = 3))
  ) %>%
  select(delta, estimate, `95% CI`, p.value) %>%
  rename(
    Delta = delta,
    Beta = estimate,
    `p-value` = p.value
  )
delta_table_day90 <- delta_summary %>%
  mutate(
    `95% CI` = paste0(round(conf.low, 3), ", ", round(conf.high, 3)),
    estimate = round(estimate, 3),
    p.value = ifelse(p.value < 0.001, "<0.001", sprintf("%.3f", p.value))
  ) %>%
  select(delta, estimate, `95% CI`, p.value)

# The Treatment and Day19 interaction remained statistically significant and similar in magnitude
# across all delta shifts considered (δ from 0 to −0.5), suggesting robustness to departures from MAR
# in Day 90 outcomes.

# quick conclusion: robust to MNAR at Day 90

# at day 19
miss19_idx <- is.na(imp_dat$day_19)

results <- lapply(deltas, function(delta){
  
  fits <- vector("list", imp1$m)
  
  for(k in 1:imp1$m){
    comp <- complete(imp1, action = k)
    
    # delta adjust only those missing at day 19 in original data
    comp$day_19[miss19_idx] <- comp$day_19[miss19_idx] + delta
    
    long_k <- comp %>%
      pivot_longer(cols = starts_with("day_"),
                   names_to = "day",
                   values_to = "MEM_comp") %>%
      mutate(
        day = factor(gsub("day_", "", day)),
        day_cont = as.numeric(as.character(day)),
        Treatment_Group = factor(Treatment_Group),
        Gender = factor(Gender)
      )
    
    fits[[k]] <- nlme::lme(MEM_comp ~ Treatment_Group * day + Age + Gender,
                           random = ~1|Subject_ID,
                           data = long_k,
                           method = "ML")
  }
  
  term_of_interest <- "Treatment_GroupC:day19" 
  
  delta19_summary <- lapply(seq_along(deltas), function(i) {
    delta <- deltas[i]
    fits_delta <- results[[i]]
    
    est_se <- lapply(fits_delta, function(mod) {
      tt <- broom.mixed::tidy(mod, effects = "fixed")
      row <- tt[tt$term == term_of_interest, c("estimate", "std.error")]
      if (nrow(row) == 0) stop("Term not found: ", term_of_interest)
      row
    }) %>% dplyr::bind_rows()
    
    pooled <- pool_scalar(est_se$estimate, est_se$std.error)
    pooled$delta <- delta
    pooled
  }) %>%
    dplyr::bind_rows() %>%
    dplyr::select(delta, estimate, conf.low, conf.high, p.value)
  
  delta19_summary
  
  fits
})


term_of_interest <- "Treatment_GroupC:day19" 

delta_summary <- lapply(seq_along(deltas), function(i) {
  delta <- deltas[i]
  fits_delta <- results[[i]]   # list of models (length m)
  
  # Extract term estimate and SE from each model
  est_se <- lapply(fits_delta, function(mod) {
    tt <- broom.mixed::tidy(mod, effects = "fixed")
    row <- tt[tt$term == term_of_interest, c("estimate", "std.error")]
    if (nrow(row) == 0) stop("Term not found: ", term_of_interest)
    row
  }) %>% bind_rows()
  
  pooled <- pool_scalar(est_se$estimate, est_se$std.error)
  pooled$delta <- delta
  pooled
}) %>% bind_rows() %>%
  select(delta, estimate, se, conf.low, conf.high, p.value)

delta_summary
delta_summary_fmt <- delta_summary %>%
  mutate(
    estimate = round(estimate, 3),
    se = round(se, 3),
    conf.low = round(conf.low, 3),
    conf.high = round(conf.high, 3),
    `95% CI` = paste0(conf.low, ", ", conf.high),
    p.value = ifelse(p.value < 0.001, "<0.001", formatC(p.value, format = "f", digits = 3))
  ) %>%
  select(delta, estimate, `95% CI`, p.value) %>%
  rename(
    Delta = delta,
    Beta = estimate,
    `p-value` = p.value
  )
delta_table_day19 <- delta_summary %>%
  mutate(
    `95% CI` = paste0(round(conf.low, 3), ", ", round(conf.high, 3)),
    estimate = round(estimate, 3),
    p.value = ifelse(p.value < 0.001, "<0.001", sprintf("%.3f", p.value))
  ) %>%
  select(delta, estimate, `95% CI`, p.value)


