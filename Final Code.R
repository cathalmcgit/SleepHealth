#*******************************************************************************
#
#  Group 11 - Sleep Health Data Set Analysis	----
#  See Document Outline (☰) for chapters    ->>>>>
#
#*******************************************************************************

# Load Libraries ----
library(car)
library(dplyr)
library(ggplot2)
library(tidyverse)

#*******************************************************************************

# Importing, Cleaning & Preparing Data ----

# Import CSV file
sleep_health_original <- read.csv("data/SleepHealth.csv")

# Checks on imported data
head(sleep_health_original) # View the first few rows

# Overview of data set
str(sleep_health_original)
summary(sleep_health_original)

# Checking the number of rows, columns and unique IDs
nrow(sleep_health_original) 
ncol(sleep_health_original)
length(unique(sleep_health_original$Person.ID))

# Count missing values in each variable
colSums(is.na(sleep_health_original))

### Creating a data set with duplicate rows removed

sleep_health <- sleep_health_original %>%  
  distinct(across(-Person.ID), .keep_all = TRUE)

# Replacing "Normal Weight" with "Normal" in BMI.Category
sleep_health <- sleep_health %>% 
  mutate(BMI.Category = recode(BMI.Category,"Normal Weight" = "Normal"))

# Changing BMI.Category into an ordinal factor
sleep_health <- sleep_health %>% 
  mutate(BMI.Category = factor(BMI.Category,levels = c("Normal", "Overweight", "Obese"),ordered = TRUE))

# Changing Sleep.Disorder into an ordinal factor
sleep_health <- sleep_health %>% 
  mutate(Sleep.Disorder = factor(Sleep.Disorder,levels = c("None", "Sleep Apnea", "Insomnia"),ordered = TRUE))


# Creating quality of sleep categories using sleep scores 
sleep_health <- sleep_health %>% 
  mutate(sleep_quality = case_when( 
    Quality.of.Sleep %in% c(1, 2) ~ "Terrible", 
    Quality.of.Sleep %in% c(3, 4) ~ "Poor", 
    Quality.of.Sleep %in% c(5, 6) ~ "Fair", 
    Quality.of.Sleep %in% c(7, 8) ~ "Good", 
    Quality.of.Sleep %in% c(9, 10) ~ "Excellent", 
    TRUE ~ NA_character_ )) 


### Slide 4 ---- Overview of Sleep Health and Lifestyle Dataset ----
# overview of updated data set
str(sleep_health)
summary(sleep_health)

# # Splitting the blood pressure variable into systolic and diastolic
# # Will become two numeric variables
# sleep_health <- sleep_health %>% 
#   separate(col = Blood.Pressure,into = c("Systolic_BP", "Diastolic_BP"),sep = "/",convert = TRUE)

# doing some quick checks on imported data   
head(sleep_health) # View the first few rows
nrow(sleep_health) # Check the number of rows
ncol(sleep_health) # Check the number of columns / variables
str(sleep_health) # See the structure

summary(sleep_health)  ## Overview of data types etc 

save(sleep_health, file = 'data/SleepHealth_Updated.rda') 

#*******************************************************************************
#
#  Question 1	- Is there a relationship between quality of sleep and heart rate?	----
#
#*******************************************************************************

### Slide 6 ---- Q1 - Exploratory Data Analysis ---- 

# setting theme for plots
theme_set(theme_minimal(base_size = 16))

# ColorBrewer palettes: Set2 for filled areas, Dark2 for points and lines
dark2 <- RColorBrewer::brewer.pal(8, "Dark2")

# 1-2 terrible, 3-4 poor, 5-6 fair, 7-8 good, 9-10 excellent
sleep_health$Sleep.Quality.Cat <- cut(sleep_health$Quality.of.Sleep,
                                      breaks = c(0, 2, 4, 6, 8, 10),
                                      labels = c("Terrrible", "Poor", "Fair", "Good", "Excellent"))
print(table(sleep_health$Sleep.Quality.Cat))

### Slide 7 ---- 
# box plots for heart rate by sleep quality categories.
p_box <- ggplot(sleep_health, aes(Sleep.Quality.Cat, Heart.Rate, fill = Sleep.Quality.Cat)) +
  geom_boxplot(width = 0.55, outlier.shape = NA, show.legend = FALSE) +
  geom_jitter(width = 0.12, height = 0.25, alpha = 0.45, show.legend = FALSE) + 
  scale_fill_brewer(palette = "Dark2") +
  labs(title = "Heart rate by sleep quality category",
       x = "Sleep quality category", y = "Resting heart rate (bpm)") +
  theme_minimal()
print(p_box)

### Slide 6 ---- Plots (with fair and poor combined) ------------------------------------------------------------
 
# 3-6 poor/fair, 7-8 good, 9-10 excellent
# (poor and fair combined due to small counts in the poor category)
sleep_health$Sleep.Quality.Cat <- cut(sleep_health$Quality.of.Sleep,
                                      breaks = c(0, 2, 6, 8, 10),
                                      labels = c("Terrible", "Poor/Fair", "Good", "Excellent"))

print(table(sleep_health$Sleep.Quality.Cat))

### Slide 7 ---- 
# box plots for heart rate by sleep quality categories with poor and fair combined.
p_box <- ggplot(sleep_health, aes(Sleep.Quality.Cat, Heart.Rate, fill = Sleep.Quality.Cat)) +
  geom_boxplot(width = 0.55, outlier.shape = NA, show.legend = FALSE) +
  geom_jitter(width = 0.12, height = 0.25, alpha = 0.45, show.legend = FALSE) + 
  scale_fill_manual(values = RColorBrewer::brewer.pal(8, "Dark2")[-1]) +
  labs(title = "Heart rate by sleep quality category with poor and fair catgories combined",
       x = "Sleep quality category", y = "Resting heart rate (bpm)") +
  theme_minimal()

print(p_box)

### Slide 6 and 11 ---- Summary statistics -----------------------------------------------

hr_summary <- sleep_health %>%
  group_by(Sleep.Quality.Cat) %>%
  summarise(n = n(),
            mean = mean(Heart.Rate),
            sd = sd(Heart.Rate),
            se = sd / sqrt(n),
            median = median(Heart.Rate),
            IQR = IQR(Heart.Rate),
            min = min(Heart.Rate),
            max = max(Heart.Rate)) %>%
  mutate(ci_lower = mean - qt(0.975, n - 1) * se,
         ci_upper = mean + qt(0.975, n - 1) * se)
print(hr_summary)


### Slide 8 ---- Normality within groups -------------------------------------------

# checking for normality of heart rate within groups visually using historgrams
p_hist <- ggplot(sleep_health, aes(Heart.Rate, fill = Sleep.Quality.Cat)) +
  geom_histogram(binwidth = 2, colour = "white", show.legend = FALSE) +
  facet_wrap(~ Sleep.Quality.Cat, nrow = 1) +
  scale_fill_manual(values = RColorBrewer::brewer.pal(8, "Dark2")[-1])  +
  labs(title = "Histograms of heart rate by group", x = "Heart rate (bpm)", y = "Count")
print(p_hist)

### Slide 8 ---- Normality for full heart rate data -------------------------------------------
 
# checking for normality for full heart rate data using QQ-plot 
p_qq_all <- ggplot(sleep_health, aes(sample = Heart.Rate)) +
  stat_qq(colour = dark2[1]) +
  stat_qq_line(colour = "black") +
  labs(title = "Normal Q-Q plot of heart rate",
       x = "Theoretical quantiles", y = "Heart rate (bpm)")
print(p_qq_all)

### Slide 9 ---- Shapiro-Wilk normality test per group
print(tapply(sleep_health$Heart.Rate, sleep_health$Sleep.Quality.Cat, shapiro.test))

### Slide 10 ---- Kruskal-Wallis Test -------------------------------------------------

# Kruskal-Wallis Test as HR data was not normally distributed
kw.test = kruskal.test(Heart.Rate ~ Sleep.Quality.Cat, data = sleep_health)
print(kw.test)

### Slide 10 ---- Pairwise comparisons with Wilcoxon rank-sum test --------------------

# using Bonferroni correcion
pairwise_comparisons <- pairwise.wilcox.test(sleep_health$Heart.Rate, sleep_health$Sleep.Quality.Cat, p.adjust.method = "bonferroni")
print(pairwise_comparisons)


#*******************************************************************************
#
#  Question 2	- Is there a relationship between sleep disorders and BMI category?	----
#
#*******************************************************************************

## Q2 - Exploratory Data Analysis ----

### Slide 13 ---- Frequency Table and Bar Chart of Sleep Disorders ----

# Frequency table for Sleep Disorders
sleep_disorder_ftable  <- cbind(Frequency = table(sleep_health$Sleep.Disorder),
                                Percentage = paste0(round(prop.table(table(sleep_health$Sleep.Disorder)) * 100, 1),"%"))


# Bar Chart of Sleep Disorders - Displaying values and percentages
sleep_disorder_bar_chart <- ggplot(sleep_health, 
  aes(x = reorder(Sleep.Disorder, -table(Sleep.Disorder)[Sleep.Disorder]), fill = Sleep.Disorder)) + # Arranges bars in order of frequency
  geom_bar(width = 0.65) +
  geom_text(stat = "Count", aes(label = after_stat(paste0(count, " (", round(count / sum(count) * 100, 1), "%)"))), # Add counts & percentages as text to bars
            vjust = -0.5, size = 4.5) + # Formats text
  scale_fill_brewer(palette = "Dark2") +    # Allows each bar to be a different colour
  labs(title = "Number of Survey Respondents per Sleep Disorder",
       x = "Sleep Disorder",y = "Number of respondents") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none",plot.title = element_text(face = "bold")) # Remove legend and formats text

# Save image
ggsave("images/sleep_disorder_chart.png", width = 8, height = 6, dpi = 300)


### Slide 14 ---- Frequency Table and Bar Chart of BMI Categories ----

# Frequency table for BMI Category on Original Dataset
bmi_ftable <- cbind(Frequency = table(sleep_health$BMI.Category),
                    Percentage = paste0(round(prop.table(table(sleep_health$BMI.Category)) * 100, 1),"%"))


# Bar Chart of BMI Category - Displaying values and percentages
bmi_bar_chart<- ggplot(sleep_health, 
  aes(x = reorder(BMI.Category, -table(BMI.Category)[BMI.Category]), fill = BMI.Category)) + # Arranges bars in order of frequency
  geom_bar(width = 0.65) +
  geom_text(stat = "Count", aes(label = after_stat(paste0(count, " (", round(count/sum(count) * 100, 1), "%)"))), # Add counts & percentages as text to bars
            vjust = -0.5, size = 4.5) + # Formats text
  scale_fill_brewer(palette = "Dark2") +    # Allows each bar to be a different colour
  labs(title = "Number of Survey Respondents per BMI.Category",
       x = "BMI.Category",y = "Number of respondents") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none",plot.title = element_text(face = "bold")) # Remove legend and formats text

# Save image
ggsave("images/bmi_chart.png", width = 8, height = 6, dpi = 300)


### Slide 15 ---- Contingency Table of Sleep Disorders and BMI Categories ----

## Contingency Table
bmi_disorder_table <- table(Sleep_Disorder = sleep_health$Sleep.Disorder, BMI = sleep_health$BMI.Category)

# adding row and column sums
bmi_disorder_table_margins <- addmargins(table(Sleep_Disorder = sleep_health$Sleep.Disorder, BMI = sleep_health$BMI.Category), c(1,2))

bmi_disorder_table

# Calculate row percentages
percent_ctable <- round(prop.table(bmi_disorder_table[-nrow(bmi_disorder_table), -ncol(bmi_disorder_table)], 1) * 100, 1)

percent_ctable

### Slide 16 ---- Contingency Table of Sleep Disorders and BMI Categories ----

# Viewing contingency table
table(sleep_health$BMI.Category, sleep_health$Sleep.Disorder) 

# Create a new combined variable 
sleep_health$BMI_grouped <- ifelse(sleep_health$BMI.Category %in% c("Overweight", "Obese"), 
                                   "Overweight/Obese", "Normal") 

### Slide 16 ---- Contingency Table of Sleep Disorders and BMI Categories ----

# Viewing contingency table ahead of performing a Chi-Squared Test 
table(sleep_health$BMI_grouped, sleep_health$Sleep.Disorder) 

## Q2 - Hypothesis Testing (Chi-Squared (χ²) Test of Independence) ----

### Slide 17 ---- Results of Chi-Squared (χ²) Test ----

# Perform chi-squared test of independence 
chisq.test(sleep_health$BMI_grouped, sleep_health$Sleep.Disorder, correct = FALSE) 


#*******************************************************************************
#
#  Question 3	- Controlling for other factors, can decreasing your stress level increase your sleep duration?	----
#
#*******************************************************************************

## Q3 - Exploratory Data Analysis ----
# *** Descriptive stats for stress level --------------------------------------


# Slide 20 ----------------------------------------------------------------

# Summary statistics
summary(sleep_health$Stress.Level)


var(sleep_health$Stress.Level)
# Variance = 3.029

# Bar chart of stress level -----------------------------------------------
# Using a bar chart as it is an ordinal rating scale
# Shows it is not normally distributed

ggplot(sleep_health, aes(x = factor(Stress.Level))) +
  geom_bar(fill = "#1B9E77") +
  labs(
    x = "Self-reported Stress Level(1 = Low, 10 = High)",
    y = "Number of participants",
    title = "Distribution of self-reported Stress Level scores"
  ) + 
  theme_minimal(base_size = 14)

# Save image
ggsave("images/stress_level_chart.svg", width = 8, height = 6, dpi = 300)





# *** Descriptive stats for sleep duration --------------------------------------

# Summary statistics
summary(sleep_health$Sleep.Duration)

# Variance = 0.6011
var(sleep_health$Sleep.Duration)


# Histogram of sleep duration ---------------------------------------------
# Shows it is not normally distributed

ggplot(sleep_health, aes(x = Sleep.Duration)) +
  geom_histogram(fill = "#7570B3", 
                 colour = "white",
                 binwidth = 0.5
  ) +
  labs(
    x = "Sleep duration (hours)",
    y = "Number of participants",
    title = "Distribution of sleep duration"
  ) + 
  theme_minimal(base_size = 14)

# Save image
ggsave("images/sleep_duration_histogram.svg", width = 8, height = 6, dpi = 300)



# Slide 21 ----------------------------------------------------------------

# *** Exploration of relationship of sleep duration and stress ------------

# Scatterplot of sleep duration and stress level ---------------------------
# Shows a linear trend of decreasing sleep duration with increased stress level

ggplot(sleep_health, aes(x = Stress.Level, y = Sleep.Duration)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Scatterplot of Sleep Duration and Stress",
       x = "Stress Level (1 = Low, 10 = High)",
       y = "Sleep Duration (hours)") +
  theme_minimal(base_size = 14)

# Save image
ggsave("images/Q3/sleep_stress_scatter.svg", width = 8, height = 6, dpi = 300)



# Slide 22 ----------------------------------------------------------------

# ** Testing for normality ---------------------------------------------------


# QQ Plot for Sleep Duration ----------------------------------------------

# Generate QQ plot using ggplot for Sleep Duration
ggplot(sleep_health, aes(sample = Sleep.Duration)) +
  stat_qq(size = 2) +
  stat_qq_line(color = "#7570B3", linetype = "dashed", lwd = 1.1) +
  labs(title = "Normal QQ Plot of Sleep Duration",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme_minimal(base_size = 14)

# Save image
ggsave("images/Q3/sleep_duration_qqplot.svg", width = 8, height = 6, dpi = 300)

# Plot shows that Sleep Duration has observations which depart from normality


# Slide 22 ----------------------------------------------------------------


# Formal normality test - Shapiro-Wilk test -------------------------------
# Using Shapiro-Wilk as it is a reliable test of normality for small to 
# medium data sets.

shapiro.test(sleep_health$Sleep.Duration)

# This gives us a p-value of 0.0000368 which would suggest there is enough
# evidence to reject the null hypothesis (data is normally distributed) and 
# accept the alternative hypothesis that the sleep duration data significantly
# departs from normality.


# Calculating the initial correlation -------------------------------------
# As the data is not normally distributed, but there appears to be a linear 
# relationship and stress is ordinal data, Spearman Rank test will be used

cor(sleep_health$Stress.Level, 
    sleep_health$Sleep.Duration, 
    method = "spearman")

# Spearman Rank correlation = -0.8328656
# Indicates a strong correlation as is close to -1


# Slide 23 -----------------------------------------------------------

# *** Potential covariates -----------------------------------------------

# Age relationship with stress --------------------------------------------

# Visualisation of the relationship
ggplot(sleep_health, 
       aes(x = Age, y = Stress.Level)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Age and Stress Level",
    x = "Age (years)",
    y = "Stress Level (1–10)"
  ) +
  theme_minimal(base_size = 14)

# Spearman Rank test for correllation 
cor(sleep_health$Age, 
    sleep_health$Stress.Level, 
    method = "spearman")

# Spearman Rank value: -0.382 suggests a moderate negative correlation with stress



# Age relationship with Sleep Duration ------------------------------------

# Visualisation of the relationship
ggplot(sleep_health, 
       aes(x = Age, y = Sleep.Duration)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Age and Sleep Duration",
    x = "Age (years)",
    y = "Sleep Duration (hours)"
  ) +
  theme_minimal(base_size = 14)

# Spearman Rank test for correllation 
cor(sleep_health$Age, 
    sleep_health$Sleep.Duration, 
    method = "spearman")

# Spearman Rank value: 0.312 suggests a moderate positive correlation with stress



# Physical activity relationship with stress --------------------------------

# Visualisation of the relationship
ggplot(sleep_health, 
       aes(x = Physical.Activity.Level, y = Stress.Level)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Physical Activity and Stress Level",
    x = "Physical Activity Level (mins per day)",
    y = "Stress Level (1–10)"
  ) +
  theme_minimal(base_size = 14)

# Spearman Rank test for correlation 
cor(sleep_health$Physical.Activity.Level, 
    sleep_health$Stress.Level, 
    method = "spearman")

# Spearman Rank value: -0.119 suggests a weak negative correlation with stress



# Physical activity relationship with Sleep Duration ------------------

# Visualisation of the relationship
ggplot(sleep_health, 
       aes(x = Physical.Activity.Level, y = Sleep.Duration)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Physical Activity Level and Sleep Duration",
    x = "Physical Activity Level (mins per day)",
    y = "Sleep Duration (hours)"
  ) +
  theme_minimal(base_size = 14)

# Spearman Rank test for correllation 
cor(sleep_health$Physical.Activity.Level, 
    sleep_health$Sleep.Duration, 
    method = "spearman")

# Spearman Rank value: 0.277 suggests a weak positive correlation with stress

# Gender relationship with stress ------------------------------------

# Visualisation of the relationship
ggplot(sleep_health,
       aes(x = Gender, y = Stress.Level)) +
  geom_boxplot() +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(
    title = "Stress Level by Gender",
    x = "Gender",
    y = "Stress Level (1 = Low, 10 = High)"
  ) +
  theme_minimal(base_size = 14)

# Mann-Whitney U Test to compare sleeep duration by gender as not normally 
# distributed
wilcox.test(Stress.Level ~ Gender,
            data = sleep_health,
            conf.int = TRUE)

# p-value < 0.001 - significant difference between males and females
# females have a lower score of approximately 1 point

# Gender relationship with sleep duration ------------------------------------

# Visualisation of the relationship
ggplot(sleep_health,
       aes(x = Gender, y = Sleep.Duration)) +
  geom_boxplot() +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(
    title = "Sleep Duration by Gender",
    x = "Gender",
    y = "Sleep Duration (hours)"
  ) +
  theme_minimal(base_size = 14)

# Mann-Whitney U Test to compare sleeep duration by gender as not normally 
# distributed
wilcox.test(Sleep.Duration ~ Gender,
            data = sleep_health,
            conf.int = TRUE)

# p-value = 0.3328 - no significant difference between males and females



# BMI relationship with stress ------------------------------------

# Create a new combined variable 
sleep_health$BMI_grouped <- ifelse(sleep_health$BMI.Category %in% c("Overweight", "Obese"), 
                                   "Overweight/Obese", 
                                   "Normal") 

# Visualisation of the relationship
ggplot(sleep_health,
       aes(x = BMI_grouped, y = Stress.Level)) +
  geom_boxplot() +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(
    title = "Stress Level by BMI Category",
    x = "BMI Category",
    y = "Stress Level (1 = Low, 10 = High)"
  ) +
  theme_minimal(base_size = 14)

# Median is higher in Overweight/Obese category
# No variance IQR
# There is a lot of overlap with the boxes - unlikely to be a difference overall.

# BMI relationship with sleep duration ------------------------------------

# Visualisation of the relationship
ggplot(sleep_health,
       aes(x = BMI_grouped, y = Sleep.Duration)) +
  geom_boxplot() +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(
    title = "Sleep Duration by BMI Category",
    x = "BMI Category",
    y = "Sleep Duration (hours)"
  ) +
  theme_minimal(base_size = 14)

# There is greater differences among the medians
# Slight variation in IQR
# Slight overlap of boxes - potential for a significant difference# 




# Slide 24 & 25 -----------------------------------------------------------

#** Multivariable Linear Regression Model -----------------------------------

# Fitting a multivariable linear regression model to include the following variables:
# Stress Level, Age, Gender, Physical Activity and BMI Category

# Multivariable model -----------------------------------------------------
model_multi <- lm(Sleep.Duration ~ Stress.Level + Age + Gender + 
                    Physical.Activity.Level + BMI_grouped,
                  data = sleep_health)

# Summary of the fitted model
summary(model_multi)
# Confidence intervals for model
confint(model_multi)

# Results:
# When all covariates are equal to 0, predicted hours sleep is 7.4hrs.
# For every 1 unit increase in Stress Level, predicted hours sleep reduces 
# by 0.31 hrs (controlling for all other covariates). (p < 0.0001)
# For every 1 year increase in Age, predicted hours sleep increases by 0.03 hrs
# (controlling for all other covariates). (p < 0.0001)
# Males are predicted to get 0.33 hrs more sleep than females (controlling for 
# all other covariates). (p < 0.0001)
# For every 1 minute increase in Physical Activity, predicted hours sleep 
# increases by 0.005 hrs (controlling for all other covariates). (p = 0.00035)
# Overweight BMI has a predicted 0.57hrs less sleep than normal BMI (controlling 
# for all other covariates). (p < 0.0001)
# Obese BMI has a predicted 0.28hrs less sleep than normal BMI (controlling 
# for all other covariates). (p = 0.03465)

# Reviewing Gender variable to see why association has changed in model
t.test(sleep_health$Stress.Level ~ sleep_health$Gender)
t.test(sleep_health$Age ~ sleep_health$Gender)
t.test(sleep_health$Physical.Activity.Level ~ sleep_health$Gender)
table(sleep_health$Gender, sleep_health$BMI_grouped)
# Stress differs by gender significantly (p = 0.0002)
# Age also differs by gender significantly (p < 0.0001)
# As the stress coefficient does not change drastically when accounting for 
# gender then we can conclude that the stress-sleep association is not being 
# driven by gender.






# Slide 25  ---------------------------------------------------------------

## Q3 - Linear Regression ----


# **Fitting univariate models ----------------------------------------------


# Stress model ------------------------------------------------------------
uni_model_stress <- lm(Sleep.Duration ~ Stress.Level, data = sleep_health)

# Summary of the fitted model
summary(uni_model_stress)

# Results indicate that when stress level is at 0, the predicted sleep duration
# is 9.13 hours.
# For every 1 unit increase in stress level, sleep duration will decrease by 
# 0.37 hours.
# There is a highly significant association between stress level and sleep
# duration (p-value < 0.0001)


# Age model ---------------------------------------------------------------
uni_model_age <- lm(Sleep.Duration ~ Age, data = sleep_health)

# Summary of the fitted model
summary(uni_model_age)

# Results indicate that when age is 0, the predicted sleep duration
# is 5.82 hours.
# For every 1 year increase in age, sleep duration will increase by 
# 0.03 hours.
# There is a highly significant association between age and sleep
# duration (p-value < 0.0001)


# Physical activity model -------------------------------------------------
uni_model_activity <- lm(Sleep.Duration ~ Physical.Activity.Level, data = sleep_health)

# Summary of the fitted model
summary(uni_model_activity)

# Results indicate that when activity level is 0, the predicted sleep duration
# is 6.49 hours.
# For every 1 minute increase in activity level, sleep duration will increase by 
# 0.01 hours.
# There is a significant association between age and sleep
# duration (p-value = 0.0018)


# Gender model ------------------------------------------------------------
uni_model_gender <- lm(Sleep.Duration ~ Gender, data = sleep_health)

# Summary of the fitted model
summary(uni_model_gender)

# Results indicate that for females, the predicted sleep duration
# is 7.15 hours.
# Males are likely to have 0.14 hours less sleep than females.
# There is no significant difference between gender and sleep
# duration (p-value = 0.311)


# BMI model ---------------------------------------------------------------
uni_model_bmi <- lm(Sleep.Duration ~ BMI_grouped, data = sleep_health)

# Summary of the fitted model
summary(uni_model_bmi)

# A normal BMI would predict a sleep duration of 7.34 hrs
# An overweight/obese BMI would predict a sleep duration of 0.58 hrs less than those
# with a normal BMI which is significantly different (p-value < 0.0001)


# Type III test to investigate if BMI variable has an overall impact on
# sleep duration

car::Anova(uni_model_bmi, type = "III")

# BMI category has a Type III p-value < 0.0001 so has a highly significant 
# association with sleep duration



# Slide 26 & 27 -----------------------------------------------------------


# *** Evaluating the model assumptions ------------------------------------


# ** Linearity ------------------------------------------------------------
assumption_data <- data.frame(Fitted = fitted(model_multi),
                              Observed = sleep_health$Sleep.Duration)

# Scatterplot of observed and fitted data ---------------------------------
# Checking for linearity
ggplot(assumption_data, aes(x = Fitted, y = Observed)) +
  geom_point(color = "#1B9E77", size = 2.5) +
  geom_abline(intercept = 0, slope = 1,
              color = "#D95F02",
              linetype = "dashed",
              linewidth = 1.5) +
  labs(title = "Observed vs Fitted Values",
       x = "Fitted Values",
       y = "Observed Values") +
  theme_minimal(base_size = 18) +
  theme(panel.border = element_rect(colour = "black",
                                    fill = NA,
                                    linewidth = 2))


# Save image
ggsave("images/Q3/multi_model_scatter.png", 
       width = 6, 
       height = 4, 
       dpi = 300)


# As there is a close relationship between the observed and fitted values and 
# no trends deviating from the red line, we can conclude that the linearity 
# assumption appears to hold.



# Testing linearity with the stress level covariate -----------------------
car::crPlots(model_multi, terms = ~ Stress.Level,
             pch = 20,
             col = "black",
)

# Results: Dashed line is not horizontal, therefore indicates a linear
# relationship after adjusting for other covariates.
# There is a small departure of the purple line from the dashed, however
# this is only slight so unlikely to cause bias in the model.


# ** Independence ---------------------------------------------------------


# Durbin-Watson test ------------------------------------------------------
lmtest::dwtest(model_multi)

# Results: p-value = 0.0029 which suggests there is sufficient evidence the 
# residuals are not independent.
# It is possible this is due to the data being computer generated and it is
# duplicating a lot of values.
# Will check if the Durbin-Watson test is still significant after reordering
# the data.


# Randomly reorder observations
set.seed(123)

sleep_random <- sleep_health |>
  slice_sample(prop = 1)

# Refit the model
model_random <- lm(
  Sleep.Duration ~ Stress.Level + Age + Gender +
    Physical.Activity.Level + BMI.Category,
  data = sleep_random
)

# Repeat Durbin-Watson test
lmtest::dwtest(model_random)

# Result: The test is now not significant (p-value = 0.9107)
# 



# ** Normality ------------------------------------------------------------


# QQ Plot of model  -------------------------------------------------------
# saving the residuals into the assumption_data data frame
assumption_data$resid <- residuals(model_multi)

# Generate QQ plot
ggplot(assumption_data, aes(sample = resid)) +
  stat_qq(size = 1) +
  stat_qq_line(color = "#1B9E77",
               linetype = "dashed",
               lwd = 0.5) +
  labs(title = "Normal QQ Plot for Residuals",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme_minimal(base_size = 14)+
  theme(panel.border = element_rect(colour = "black", fill=NA, linewidth=2))

# Save image
ggsave("images/Q3/multi_model_qqplot.png", 
       width = 4.5, 
       height = 3, 
       dpi = 300)


# Results: Tails indicate there might be a slight skew to the distribution
# This can be tested formally using a shapiro-wilk test
shapiro.test(assumption_data$resid)

# Results: p-value = 0.02838 which would suggest there is enough evidence that
# the residuals are not normally distributed.



# ** Homoscedasticity -----------------------------------------------------

# Scale-location plot -----------------------------------------------------
# Checking for constant variance using a scale-location plot
plot(model_multi, 3)

# Results - this plot indicates that there may be some departure from the 
# constant variance assumption for the larger fitted values.


# Breusch-Pagan test for constant Variance --------------------------------
car::ncvTest(model_multi)

# Result: There is not enough evidence to suggest the constant variance 
# assumption has been broken (p-value = 0.34001). Homoscedasticity assumption 
# holds.



# ** Multicollinearity of covariates --------------------------------------

# VIF calculation ---------------------------------------------------------
# Checking Variance Inflation Factors (VIF) 
# This shows how much the variance is inflated by the existence of correlation
# among the covariates in the model.

car::vif(model_multi)

# All VIFs are < 4, there is no need for further investigation and the
# assumption of multicollinearity holds.