# a) Load the dataset and print dimensions
df <- read.csv("/home/ex5/Downloads/Patient.csv", stringsAsFactors = FALSE)
cat("Original dimensions:", dim(df), "\n")



# b) Print dependent and independent variables
cat("Dependent variable: BloodPressure\n")
cat("Independent variables:", names(df)[names(df) %in% c("Age", "Height_cm", "Weight_kg", "Gender")], "\n")


# c) Remove duplicate rows
df <- df[!duplicated(df), ]
cat("After removing duplicates:", dim(df), "\n")


# d) Remove outliers (Age > 100 or Height_cm > 200)
df <- subset(df, Age <= 100 & Height_cm <= 200)
cat("After removing outliers:", dim(df), "\n")



# e) Handle missing values
# Numeric columns: mean imputation
num_cols <- sapply(df, is.numeric)
for (col in names(df)[num_cols]) {
  df[[col]][is.na(df[[col]])] <- mean(df[[col]], na.rm = TRUE)
}

# Categorical columns: mode imputation
get_mode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}
cat_cols <- sapply(df, is.character)
for (col in names(df)[cat_cols]) {
  df[[col]][is.na(df[[col]])] <- get_mode(df[[col]])
}


# f) Convert Gender to factor
df$Gender <- as.factor(df$Gender)



# g) Create BMI column
df$BMI <- round(df$Weight_kg / ((df$Height_cm / 100)^2), 2)


# h) Categorize BMI using WHO classification
df$BMI_Category <- cut(df$BMI,
                       breaks = c(-Inf, 18.5, 24.9, 29.9, Inf),
                       labels = c("Underweight", "Normal", "Overweight", "Obesity"))



# i) Print first 10 records and save new dataset
print(head(df, 10))
write.csv(df, "patient_cleaned.csv", row.names = FALSE)
