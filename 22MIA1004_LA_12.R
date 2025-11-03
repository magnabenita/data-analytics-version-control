# Load dataset
data(mtcars)
str(mtcars)

# Histogram of mpg
png("hist_mpg.png")
hist(mtcars$mpg,
     main = "Histogram of MPG",
     xlab = "Miles Per Gallon",
     col = "skyblue",
     border = "white")
dev.off()

# Scatter plot of mpg vs hp
png("scatter_mpg_hp.png")
plot(mtcars$hp, mtcars$mpg,
     main = "MPG vs Horsepower",
     xlab = "Horsepower",
     ylab = "Miles Per Gallon",
     col = "darkgreen",
     pch = 19)
dev.off()

# Boxplot of mpg by number of cylinders
png("boxplot_mpg_cyl.png")
boxplot(mpg ~ cyl, data = mtcars,
        main = "MPG by Number of Cylinders",
        xlab = "Cylinders",
        ylab = "Miles Per Gallon",
        col = c("orange", "purple", "cyan"))
dev.off()


chooseCRANmirror()
# Install and load ggplot2
install.packages("ggplot2", repos = "https://cran.rstudio.com/")
library(ggplot2)

# Load diamonds dataset
data(diamonds)

# Scatter plot: carat vs price colored by cut
ggplot(diamonds, aes(x = carat, y = price, color = cut)) +
  geom_point(alpha = 0.6) +
  labs(title = "Carat vs Price by Cut",
       x = "Carat",
       y = "Price") +
  theme_minimal()

# Boxplot: price by color
ggplot(diamonds, aes(x = color, y = price)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Price Distribution by Color",
       x = "Color",
       y = "Price") +
  theme_classic()

# Density plot: price filled by clarity
ggplot(diamonds, aes(x = price, fill = clarity)) +
  geom_density(alpha = 0.5) +
  labs(title = "Density Plot of Price by Clarity",
       x = "Price",
       y = "Density") +
  theme_light()


install.packages("plotly")
library(plotly)

iris_data <- read.csv("/home/ex5/Downloads/8836201-6f9306ad21398ea43cba4f7d537619d0e07d5ae3/iris.csv") 

# Interactive scatter plot
fig <- plot_ly(data = iris_data,
               x = ~sepal.length,
               y = ~sepal.width,
               color = ~variety,
               type = 'scatter',
               mode = 'markers',
               text = ~paste("Petal Length:", petal.length,
                             "<br>Petal Width:", petal.width,
                             "<br>Variety:", variety),
               hoverinfo = 'text')
# Save as HTML
htmlwidgets::saveWidget(fig, "interactive_iris_plot.html")
