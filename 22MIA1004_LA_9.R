# Load required libraries
install.packages("tidyverse")
install.packages("caTools")

library(ggplot2)
library(corrplot)
library(dplyr)
library(caTools)

# Load the dataset
df <- read.csv("C:/Users/PRABHAKARAN/Downloads/Housing.csv")

#View Dataset
str(df)
head(df)


predictors <- colnames(df)[colnames(df) != "price"]
target <- "price"
cat("Predictors:\n")
print(predictors)
cat("\nTarget Variable:\n")
print(target)



# Correlation heatmap for numeric variables
num_vars <- sapply(df, is.numeric)
corr_matrix <- cor(df[, num_vars])
corrplot(corr_matrix, method = "color", addCoef.col = "black", tl.cex = 0.8)

# Relationship between price and area (example)
ggplot(df, aes(x = area, y = price)) +
  geom_point(alpha=0.6, color="blue") +
  geom_smooth(method="lm", se=FALSE, color="red") +
  theme_minimal()


# Convert categorical variables to factors
df$mainroad <- as.factor(df$mainroad)
df$guestroom <- as.factor(df$guestroom)
df$basement <- as.factor(df$basement)
df$hotwaterheating <- as.factor(df$hotwaterheating)
df$airconditioning <- as.factor(df$airconditioning)
df$prefarea <- as.factor(df$prefarea)
df$furnishingstatus <- as.factor(df$furnishingstatus)


# Check missing values
colSums(is.na(df))


# Scale numeric features
df_scaled <- df
df_scaled[, num_vars] <- scale(df[, num_vars])



# Train-test split (80/20)
set.seed(123)
split <- sample.split(df$price, SplitRatio = 0.8)
train <- subset(df, split == TRUE)
test  <- subset(df, split == FALSE)


# Train linear regression model
model <- lm(price ~ ., data = train)

# Model summary
summary(model)

# Predictions
pred <- predict(model, newdata = test)

# Evaluate model
rmse <- sqrt(mean((pred - test$price)^2))
r2 <- 1 - sum((pred - test$price)^2) / sum((mean(train$price) - test$price)^2)

cat("RMSE:", rmse, "\n")
cat("R²:", r2, "\n")

