#a.Load the dataset and distplay 5 records
data(mtcars)
head(mtcars,5)

#b.covariance

vars <- mtcars[, c("mpg","hp","wt","qsec")]
cov_matrix <- cov(vars)
cov_matrix

#mpg vs hp (-320.73): Strong negative covariance. As horsepower increases, fuel efficiency tends to decrease.
#mpg vs wt (-5.12): Slight negative covariance. Heavier cars tend to have lower fuel efficiency.
#mpg vs qsec (4.51): Positive covariance. Cars with higher mpg tend to have longer 1/4 mile times, possibly indicating less powerful engines.
#hp vs wt (44.19): Positive covariance. More powerful cars tend to be heavier.
#hp vs qsec (-86.77): Negative covariance. Higher horsepower cars complete the 1/4 mile faster.
#wt vs qsec (-0.31): Slight negative covariance. Heavier cars may be slightly slower in acceleration.
#Diagonal values: These represent the variance of each variable.


#c.correlation
# Correlation between pairs
cor_mpg_hp  <- cor(mtcars$mpg,  mtcars$hp)
cor_mpg_wt  <- cor(mtcars$mpg,  mtcars$wt)
cor_mpg_qsec<- cor(mtcars$mpg,  mtcars$qsec)

cor_hp_wt    <- cor(mtcars$hp,   mtcars$wt)
cor_hp_qsec  <- cor(mtcars$hp,   mtcars$qsec)

cor_wt_qsec  <- cor(mtcars$wt,   mtcars$qsec)

cor_pairs <- list(
  mpg_hp = cor_mpg_hp,
  mpg_wt = cor_mpg_wt,
  mpg_qsec = cor_mpg_qsec,
  hp_wt = cor_hp_wt,
  hp_qsec = cor_hp_qsec,
  wt_qsec = cor_wt_qsec
)

cor_pairs


#mpg vs hp (-0.776):Strong negative correlation.Cars with higher horsepower tend to have lower fuel efficiency.
#mpg vs wt (-0.868):Very strong negative correlation.Heavier cars are significantly less fuel efficient.
#mpg vs qsec (0.419):Moderate positive correlation.Cars with better fuel efficiency often have slower acceleration (longer quarter-mile time).
#hp vs wt (0.659):Strong positive correlation.More powerful cars tend to be heavier.
#hp vs qsec (-0.708):Strong negative correlation.Higher horsepower leads to faster acceleration (shorter quarter-mile time).
#wt vs qsec (-0.175):Weak negative correlation.Heavier cars may accelerate slightly slower, but the relationship is not strong.


#d.correlation matrix
cor_matrix <- cor(mtcars)
cor_matrix


#The strongest positive correlation: cyl with disp = 0.9020329
#The strongest negative correlation: mpg with wt = -0.8676594 (or mpg with disp = -0.8475514, depending on which is slightly larger in magnitude)

#e.corelation heat map

install.packages("corrplot")
library(corrplot)

corr_matrix <- cor(mtcars)
corrplot(corr_matrix, method = "color", tl.col = "black", addCoef.col = "black")


#weather
#a.load the dataset
weather <- read.csv("/home/ex5/Downloads/weather.csv", stringsAsFactors = FALSE)

# i. Rows and columns
dim(weather)
# ii. Numeric variables suitable for covariance/correlation
numeric_vars <- sapply(weather, is.numeric)
names(weather)[numeric_vars]
# iii. Missing values
sum(is.na(weather))


#b.min,max,mean of weather
min(weather$Temp, na.rm = TRUE)
max(weather$Temp, na.rm = TRUE)
mean(weather$Temp, na.rm = TRUE)

#c.preprocessing
weather_clean <- na.omit(weather)

#d.covariance matrix
cov_matrix <- cov(weather_clean[, numeric_vars])
print(cov_matrix)

# Find highest covariance pair
install.packages("reshape2")
library(reshape2)
cov_melt <- melt(cov_matrix)
cov_melt <- cov_melt[cov_melt$Var1 != cov_melt$Var2, ]
highest_cov <- cov_melt[which.max(cov_melt$value), ]
highest_cov

#e. Scatter plot: Rainfall vs Humidity
plot(weather_clean$Humidity, weather_clean$Rainfall,
     xlab = "Humidity", ylab = "Rainfall", main = "Rainfall vs Humidity")
pairs(weather_clean[, numeric_vars], main = "Weather Variables Scatter Plot")


#Temperature vs. Humidity:
#  Warmer days tend to be drier.
#  This inverse relationship is typical in many climates—higher temperatures can reduce relative humidity unless moisture is actively added to the air.

#Humidity vs. Rainfall:
#  Rainfall is more likely when humidity is high.
#  High humidity means the air is saturated with moisture, increasing the likelihood of precipitation.
