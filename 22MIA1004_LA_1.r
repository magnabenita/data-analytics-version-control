#Getting started and basic operations
7+5 ; 6 - 3 * (8 / 2 - 1)
log(10) ; exp(-1) ; sqrt(25)
factorial(5)
choose(5,3) 
cos(pi) ; sin(pi/2)
a<-10 ; a=10 ;print(a)

#Variables and Data Types 
integer <- 40L
numerical_value <- 56.0987
complex_value <- 4+2i
logical_value <- (5+5)
chr_value <- ("Hii !")
mode(integer) ; class(integer)
mode(numerical_value) ; class(numerical_value)
mode(complex_value) ; class(complex_value)
mode(logical_value) ; class(logical_value)
mode(chr_value) ; class(chr_value)

b=NA
is.na(b)

x=4
x < -3
x<-3

c <- 5 
C <- 10 
print(c) ; print(C)

LETTERS ; letters ; month.abb ; month.name

#Vectors
c(5:15)
seq(-1.1,0.5,0.2)

x <- c(1,0,3,4,5,6,7,21,9)
x[2:5]
x[x>4]

a <- c(7,7,8,3)
b <- c(4,6,7,2)
r_add = a+b
r_add
r_sub = a-b
r_sub
r_mul = a*b
r_mul
r_div = a/b
r_div

max(a) ; median(a) ; sum(a) ; sd(a) ; IQR(a)

#Handling Missing values
x <- c(5,8,NA,12,18,97,34,65)
mean(x,na.rm=TRUE) ; is.na(x) ; which(is.na(x))

x[is.na(x)]=0
x

#Matrices
a <- c(1,2,5,7,89,0,3,24,7,9)
m <- matrix(a ,nrow=2,byrow=FALSE)
m

dim(m) ; nrow(m) ; ncol(m)

tm <- t(m)
tm

mul_matrix <- m%*%tm
mul_matrix

identity_matrix <- diag(3)
identity_matrix

det(identity_matrix)


shoes_sold  <- c(12, 15, 13, 10, 17, 20, 16)
shirts_sold <- c(20, 22, 19, 18, 24, 26, 25)
hats_sold   <- c(8,  7,  10, 9,  6,  11, 10)
days <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
sales_matrix <- rbind(shoes_sold, shirts_sold, hats_sold)
rownames(sales_matrix) <- c("Shoes", "Shirts", "Hats")
colnames(sales_matrix) <- days
sales_matrix

# Total units sold for each product
total <- rowSums(sales_matrix)
total

# Average daily sales per product
average <- rowMeans(sales_matrix)
average

# Day with Highest Overall Sales 
daily_totals <- colSums(sales_matrix)
highest_sales_day <- names(which.max(daily_totals))
highest_sales_day

# Best sales day per product
best_sales_day_each <- apply(sales_matrix, 1, function(x) names(which.max(x)))
best_sales_day_each

# Percentage contribution of each product to weekly sales
grand_total <- sum(total)
product_percent <- round((total / grand_total) * 100, 2)
product_percent
