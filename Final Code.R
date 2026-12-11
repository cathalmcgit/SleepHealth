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



## Q1 - Hypothesis Testing (ANOVA) ----

# H0: mean heart rate is equal across sleep quality groups
# H1: at least one group mean differs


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