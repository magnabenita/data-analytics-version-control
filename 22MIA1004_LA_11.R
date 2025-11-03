# Load required libraries
library(tidyverse)
library(dplyr)

# Read CSV and replace '?' with NA
df <- read.csv("D:/MIA/7th Sem/Foundations of data analytics/Lab/LAB 11/Automobile.csv", na.strings = "?")

# View missing value count per column
colSums(is.na(df))

# Remove columns with too many NAs (e.g., >20%)
threshold <- 0.2 * nrow(df)
df <- df[, colSums(is.na(df)) < threshold]

# Impute numeric columns with median
num_cols <- sapply(df, is.numeric)
df[, num_cols] <- lapply(df[, num_cols], function(x) ifelse(is.na(x), median(x, na.rm = TRUE), x))

# Drop remaining rows with NA
df <- na.omit(df)

summary(df)

#Outlier methods
#Box Plot
boxplot(df$price, main = "Boxplot of Price", col = "lightblue")

#IQR Method
Q1 <- quantile(df$price, 0.25)
Q3 <- quantile(df$price, 0.75)
IQR <- Q3 - Q1
# Define bounds
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR
# Filter out outliers
df_iqr <- df %>% filter(price >= lower_bound & price <= upper_bound)

#Z-score method
z_scores <- scale(df$price)
df_z <- df[abs(z_scores) < 3, ]

cat("Original:\n")
summary(df$price)
cat("\nAfter IQR Removal:\n")
summary(df_iqr$price)
cat("\nAfter Z-score Removal:\n")
summary(df_z$price)