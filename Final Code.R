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


### Slide 2 ---- Overview of Sleep Health and Lifestyle Dataset ----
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

## Q1 - Exploratory Data Analysis ----

# setting theme for plots
theme_set(theme_minimal(base_size = 16))

# ColorBrewer palettes: Set2 for filled areas, Dark2 for points and lines
dark2 <- RColorBrewer::brewer.pal(8, "Dark2")

### Slide 6 ---- 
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

# ---- Plots (with fair and poor combined) ------------------------------------------------------------
### Slide 6 ---- 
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

# ---- Summary statistics -----------------------------------------------
### Slide 6 and 11 ---- 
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


# ---- Normality within groups -------------------------------------------
### Slide 8 ---- 
# checking for normality of heart rate within groups visually using historgrams
p_hist <- ggplot(sleep_health, aes(Heart.Rate, fill = Sleep.Quality.Cat)) +
  geom_histogram(binwidth = 2, colour = "white", show.legend = FALSE) +
  facet_wrap(~ Sleep.Quality.Cat, nrow = 1) +
  scale_fill_manual(values = RColorBrewer::brewer.pal(8, "Dark2")[-1])  +
  labs(title = "Histograms of heart rate by group", x = "Heart rate (bpm)", y = "Count")
print(p_hist)

# ---- Normality for full heart rate data -------------------------------------------
### Slide 8 ---- 
# checking for normality for full heart rate data using QQ-plot 
p_qq_all <- ggplot(sleep_health, aes(sample = Heart.Rate)) +
  stat_qq(colour = dark2[1]) +
  stat_qq_line(colour = "black") +
  labs(title = "Normal Q-Q plot of heart rate",
       x = "Theoretical quantiles", y = "Heart rate (bpm)")
print(p_qq_all)

### Slide 9 ---- 
# Shapiro-Wilk normality test per group
print(tapply(sleep_health$Heart.Rate, sleep_health$Sleep.Quality.Cat, shapiro.test))

# ---- Kruskal-Wallis Test -------------------------------------------------
### Slide 10 ---- 
# Kruskal-Wallis Test as HR data was not normally distributed
kw.test = kruskal.test(Heart.Rate ~ Sleep.Quality.Cat, data = sleep_health)
print(kw.test)

# ---- Pairwise comparisons with Wilcoxon rank-sum test --------------------
### Slide 10 ----
# using Bonferroni correcion
pairwise_comparisons <- pairwise.wilcox.test(sleep_health$Heart.Rate, sleep_health$Sleep.Quality.Cat, p.adjust.method = "bonferroni")
print(pairwise_comparisons)


#*******************************************************************************
#
#  Question 2	- Is there a relationship between sleep disorders and BMI category?	----
#
#*******************************************************************************

## Q2 - Exploratory Data Analysis ----

### Slide 14 ---- Frequency Table and Bar Chart of Sleep Disorders ----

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


### Slide 15 ---- Frequency Table and Bar Chart of BMI Categories ----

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

### Slide 17 ---- Contingency Table of Sleep Disorders and BMI Categories ----

# Viewing contingency table ahead of performing a Chi-Squared Test 
table(sleep_health$BMI_grouped, sleep_health$Sleep.Disorder) 

## Q2 - Hypothesis Testing (Chi-Squared (χ²) Test of Independence) ----

### Slide 18 ---- Results of Chi-Squared (χ²) Test ----

# Perform chi-squared test of independence 
chisq.test(sleep_health$BMI_grouped, sleep_health$Sleep.Disorder, correct = FALSE) 


#*******************************************************************************
#
#  Question 3	- Controlling for other factors, can decreasing your stress level increase your sleep duration?	----
#
#*******************************************************************************

## Q3 - Exploratory Data Analysis ----

## Q3 - Linear Regression ----