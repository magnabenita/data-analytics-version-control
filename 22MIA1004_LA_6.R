library(readxl)   # for Excel
library(dplyr) 

# Read Excel file
basket <- read_excel("C:/Users/PRABHAKARAN/Downloads/BasketBall_NA.xlsx")

# Print number of NA values per row
na_counts <- apply(basket, 1, function(x) sum(is.na(x)))
cat("Number of NA values per row:\n")
print(na_counts)

# Impute NA values with column mean
basket_imputed <- basket %>%
  mutate(across(where(is.numeric),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .)))

cat("\nDataset after imputation:\n")
print(basket_imputed)

install.packages("readr")
library(readr) 

# Read CSV-like text file
sample_df <- read_csv("C:/Users/PRABHAKARAN/Downloads/sample.txt", col_names = FALSE)

# Assign column names (based on file: id, name, comment)
colnames(sample_df) <- c("ID", "Name", "Comment")

cat("\nOriginal dataset:\n")
print(sample_df)

# Remove spaces in every text item
sample_df <- sample_df %>%
  mutate(across(where(is.character), ~str_replace_all(., " ", "")))

# Impute missing values with most frequent item (mode) in each column
mode_func <- function(x) {
  ux <- na.omit(x)
  ux[which.max(tabulate(match(x, ux)))]
}

sample_df <- sample_df %>%
  mutate(across(everything(),
                ~ifelse(. == "" | is.na(.), mode_func(.), .)))

cat("\nCleaned dataset:\n")
print(sample_df)