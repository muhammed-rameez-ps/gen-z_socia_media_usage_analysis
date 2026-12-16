# ==========================================
# GEN-Z SOCIAL MEDIA USAGE DATA ANALYSIS
# ==========================================

# STEP 1: Load libraries
library(dplyr)
library(ggplot2)

# STEP 2: Read CSV file
social_media_usage <- read.csv(file.choose())

# STEP 3: Display dataset
print(head(social_media_usage))
str(social_media_usage)

# Check missing values
print(colSums(is.na(social_media_usage)))

# STEP 4: Remove missing values
social_media_usage <- na.omit(social_media_usage)

# Remove duplicate records
social_media_usage <- social_media_usage[
  !duplicated(social_media_usage), ]

# STEP 5: Convert categorical variables into factors
social_media_usage$gender <- as.factor(social_media_usage$gender)
social_media_usage$country <- as.factor(social_media_usage$country)
social_media_usage$primary_platform <- as.factor(social_media_usage$primary_platform)
social_media_usage$purpose <- as.factor(social_media_usage$purpose)
social_media_usage$addiction_level <- as.factor(social_media_usage$addiction_level)

# Display summary
print(summary(social_media_usage))

# STEP 6: Filter records
filtered_data <- filter(
  social_media_usage,
  screen_time_before_sleep <= 10
)

print(head(filtered_data))

# STEP 7: Arrange data
arranged_data <- arrange(social_media_usage, gender)

print(head(arranged_data))

# STEP 8: Create a new column
social_media_usage <- mutate(
  social_media_usage,
  result = ifelse(
    screen_time_before_sleep <= 20,
    "less_time",
    "over_time"
  )
)

print(head(social_media_usage, 10))

# STEP 9: Descriptive statistics
print(summarise(
  social_media_usage,
  average = mean(avg_session_minutes),
  minimum = min(avg_session_minutes),
  maximum = max(avg_session_minutes),
  median = median(avg_session_minutes)
))

# Standard deviation
print(sd(social_media_usage$avg_session_minutes))

# STEP 10: Platform analysis
platform_analysis <- social_media_usage %>%
  group_by(primary_platform) %>%
  summarise(
    average_usage = mean(daily_usage_hours),
    average_session = mean(avg_session_minutes),
    .groups = "drop"
  )

print(platform_analysis)

# STEP 11: Histogram
p <- ggplot(social_media_usage,
            aes(x = avg_session_minutes)) +
  geom_histogram(
    bins = 30,
    fill = "skyblue",
    color = "black"
  ) +
  labs(
    title = "Gen-Z Social Media Usage",
    x = "Average Session Minutes",
    y = "Frequency"
  ) +
  theme_minimal()

print(p)

# STEP 12: Correlation
correlation <- cor(
  social_media_usage$avg_session_minutes,
  social_media_usage$screen_time_before_sleep
)

print(correlation)

# STEP 13: T-TEST
# Select two gender categories automatically

gender_counts <- table(social_media_usage$gender)

print(gender_counts)

if (length(gender_counts) >= 2) {
  
  selected_genders <- names(
    sort(gender_counts, decreasing = TRUE)
  )[1:2]
  
  gender_data <- social_media_usage %>%
    filter(gender %in% selected_genders) %>%
    droplevels()
  
  hypothesis_test <- t.test(
    daily_usage_hours ~ gender,
    data = gender_data
  )
  
  print(hypothesis_test)
  
} else {
  
  print("T-test cannot be performed because fewer than two gender groups exist.")
  
}

# STEP 14: GENDER AND PLATFORM ANALYSIS
gender_platform <- table(
  social_media_usage$gender,
  social_media_usage$primary_platform
)

print(gender_platform)

# Chi-square test
if (all(dim(gender_platform) >= 2)) {
  
  chi_test <- chisq.test(gender_platform)
  
  print(chi_test)
  
} else {
  
  print("Chi-square test requires at least two gender and two platform categories.")
  
}

# STEP 15: ANOVA TEST
anova_test <- aov(
  daily_usage_hours ~ addiction_level,
  data = social_media_usage
)

print(summary(anova_test))

# STEP 16: LINEAR REGRESSION
model <- lm(
  daily_usage_hours ~ mental_health_score,
  data = social_media_usage
)

print(summary(model))

# STEP 17: PREDICTION
prediction <- predict(
  model,
  newdata = data.frame(
    mental_health_score = 20
  )
)

print(prediction)

# STEP 18: DISPLAY FINAL MESSAGE
cat("\nDATA ANALYSIS COMPLETED SUCCESSFULLY!\n")