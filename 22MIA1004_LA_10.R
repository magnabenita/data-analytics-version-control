# Load required libraries
library(tidyverse)
library(caret)
library(ggplot2)
library(corrplot)

df <- read.csv("D:/MIA/7th Sem/Foundations of data analytics/Lab/LAB 10/titanic/train.csv", stringsAsFactors = FALSE)

#DATA CLEANING

# Check for missing values
colSums(is.na(df))

# Fill missing Age with median
df$Age[is.na(df$Age)] <- median(df$Age, na.rm = TRUE)

# Fill missing Embarked with mode
mode_embarked <- names(sort(table(df$Embarked), decreasing = TRUE))[1]
df$Embarked[is.na(df$Embarked)] <- mode_embarked

# Drop column with too many missing values (Cabin)
df <- df %>% select(-Cabin)

# Remove duplicates
df <- df %>% distinct()

#DATA PREPROCESSING

# Encode Sex: Male = 1, Female = 0
df$Sex <- ifelse(df$Sex == "male", 1, 0)

# One-hot encode Embarked
df <- df %>% mutate(
  Embarked_C = ifelse(Embarked == "C", 1, 0),
  Embarked_Q = ifelse(Embarked == "Q", 1, 0),
  Embarked_S = ifelse(Embarked == "S", 1, 0)
)

# Normalize numerical features
num_cols <- c("Age", "Fare", "SibSp", "Parch")
df[num_cols] <- scale(df[num_cols])

# Feature selection
features <- c("Pclass", "Sex", "Age", "SibSp", "Parch", "Fare", "Embarked_C", "Embarked_Q", "Embarked_S")
X <- df[, features]
y <- df$Survived

install.packages("lava", dependencies = TRUE)
install.packages("parallelly", type = "source")
library(caret)

#TRAIN-TEST SPLIT

set.seed(42)
trainIndex <- createDataPartition(y, p = 0.8, list = FALSE)
X_train <- X[trainIndex, ]
X_test <- X[-trainIndex, ]
y_train <- y[trainIndex]
y_test <- y[-trainIndex]


#CORRELATION HEATMAP
corr_matrix <- cor(df[, c(features, "Survived")])
corrplot(corr_matrix, method = "color", tl.cex = 0.8)

#MACHINE LEARNING MODEL

# Train a Random Forest model
library(randomForest)
model <- randomForest(x = X_train, y = as.factor(y_train), ntree = 100)

# Predict and evaluate
pred <- predict(model, X_test)
confusionMatrix(pred, as.factor(y_test))
