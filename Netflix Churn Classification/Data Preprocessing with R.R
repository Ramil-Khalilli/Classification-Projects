# Reading the dataset to the environment. The dataset is in csv format and is called ''.
original_data <- read.csv('C:/Users/RAMIL/Desktop/Data Science Project/netflix_customer_churn.csv')
# Observing the dataset.
head(original_data)

# Copying the dataset to work on.
data <- original_data

# Getting statistical information about the dataset.
summary(data)

# Checking for null values.
sum(is.na(data)) # There is no missing values in our dataset.

# Checking for duplicates.
data <- unique(data)

# Checking the datatypes of the columns.
str(data)

# Calling the necessary libraries.
library(dplyr)
library(tidyverse)
library(ggplot2)

# Changing the data type of target column to character.
data$churned <- as.character(data$churned)

# Selecting numerical and categorical columns.
numerical_columns <- data[, sapply(data, is.numeric)]
categorical_columns <- data[, sapply(data, is.character)]

# Checking for outliers.
long_data <- numerical_columns %>% pivot_longer(cols = everything(), names_to = 'variable', values_to = 'value')
long_data %>%
  ggplot(aes(x = variable, y = value)) +
  geom_boxplot(fill = 'lightblue') +
  theme_minimal() +
  labs(title = 'Boxplots of numerical columns', x = 'Variable', y= ' Value')

# We have got some outliers in avg_watch_time_per_day and watch_hours columns.
# Removing the outliers.
cols_with_outliers <- c('avg_watch_time_per_day', 'watch_hours')
for (col in cols_with_outliers){
  Q1 <- quantile(data[[col]], 0.25, na.rm = TRUE)
  Q3 <- quantile(data[[col]], 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - IQR*1.5
  upper_bound <- Q3 + IQR*1.5
  data <- data[data[[col]] >= lower_bound & data[[col]] <= upper_bound, ]
}

# Let's see the relationship of numerical feature columns to our binary target column.
for (col in colnames(numerical_columns)){
  cat('\nT-Test for ', col, '\n')
  print(t.test(data[[col]] ~ data$churned))
  cat('\n-------------------------------------\n')
}


# Let's see how our categorical columns relate to our binary target column.
for (col in colnames(categorical_columns)){
  cat('\nChi2 Test for ', col, '\n')
  print(chisq.test(table(data[[col]], data$churned)))
  cat('\n-------------------------------------\n')
}

# Let's store the cleaned version of our dataset.
write.csv(data, 'C:/Users/RAMIL/Desktop/Data Science Project/netflix_churn_data_cleaned.csv', row.names = FALSE)