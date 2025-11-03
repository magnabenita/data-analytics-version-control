# a
day_names <- paste("Day", 1:10)
temperature_celsius <- c(32, 34, 36, 30, 28, 35, 37, 33, 31, 29)
rainfall_mm <- c(0, 5, 10, 0, 2, 15, 20, 0, 3, 8)
weather_condition <- c("Sunny", "Cloudy", "Sunny", "Rainy", "Rainy", "Rainy", "Sunny", "Cloudy", "Cloudy", "Rainy")

#b
convert_to_fahrenheit <- function(C) {
  return(C * 9/5 + 32)
}
temperature_fahrenheit <- convert_to_fahrenheit(temperature_celsius)
temperature_fahrenheit

# c
average_temperature <- function(C) {
  fahrenheit_vec <- convert_to_fahrenheit(C)
  cat("Average Temperature (°C):", mean(C), "\n")
  cat("Average Temperature (°F):", mean(fahrenheit_vec), "\n")
}

rainfall_summary <- function(rainfall_vec) {
  cat("Total Rainfall (mm):", sum(rainfall_vec), "\n")
  cat("Average Rainfall (mm):", mean(rainfall_vec), "\n")
}
rainfall_summary(rainfall_mm)

temperature_extremes <- function(x) {
  cat("Max Temperature (°C):", max(x), "\n")
  cat("Min Temperature (°C):", min(x), "\n")
}
temperature_extremes(temperature_celsius)

weather_count <- function(condition_vec) {
  print(table(condition_vec))
}
weather_count(weather_condition)

#d
get_hot_days <- function(days, temps) {
  return(days[temps > 35])
}
hot_days <- get_hot_days(day_names, temperature_celsius)

#e
rainfall_by_condition <- function(rainfall_vec, condition_vec) {
  tapply(rainfall_vec, condition_vec, sum)
}
rainfall_summary_by_condition <- rainfall_by_condition(rainfall_mm, weather_condition)

#f
most_frequent_condition <- names(which.max(table(weather_condition)))
most_frequent_condition

plot(temperature_celsius, rainfall_mm,
     main = "Rainfall vs Temperature",
     xlab = "Temperature (°C)",
     ylab = "Rainfall (mm)",
     pch = 19, col = "blue")




#Part B .Use dataframes
#a
weather_df <- data.frame(
  Day = day_names,
  Temperature_C = temperature_celsius,
  Rainfall_mm = rainfall_mm,
  Condition = weather_condition,
  stringsAsFactors = FALSE
)
weather_df

#b
str(weather_df)
summary(weather_df)

#c
weather_df$Temperature_F <- convert_to_fahrenheit(weather_df$Temperature_C)
weather_df

#d
hot_days_df <- subset(weather_df, Temperature_C > 35)
hot_days_df

#e
weather_sorted_df <- weather_df[order(-weather_df$Rainfall_mm), ]
weather_sorted_df

#f
aggregate(cbind(Temperature_C, Rainfall_mm) ~ Condition, data = weather_df, 
          FUN = function(x) c(mean = mean(x), total = sum(x)))

#g
rainy_days_count <- sum(weather_df$Condition == "Rainy")
rainy_days_count

