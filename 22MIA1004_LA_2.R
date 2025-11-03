#1.CUMULATIVE SUM OF VECTORS
v <- c(1,2,3,4,5)
n <- length(v)
sums <- numeric(n)  
for (i in 1:n) {
  total <- 0
  for (j in i:n) {
    total <- total + v[j]
  }
  sums[i] <- total
}
print(sums)




#2.
v <- c(4,3,11,2,1,5)
k <- 1
n <- length(v)
result <- rep(NA, n)

for (i in 1:n) {
  val <- v[i]
  
  # 2*k
  shift_amount <- if (val %% 2 == 0) 2 * k else k
  new_index <- i + shift_amount
  
  # last
  if (new_index <= n) {
    result[new_index] <- val
  }
}

print(result)



#3
prices <- matrix(c(100, 200, 150, 120, 180,
                   90, 210, 160, 130, 170,
                   95, 205, 155, 125, 175), 
                 nrow = 3, byrow = TRUE)
discounts <- c(0.1, 0.05, 0.2, 0, 0.15)
discounted_prices <- prices * (1 - discounts)
total_costs <- rowSums(discounted_prices)
cheapest_shop <- which.min(total_costs)
print(paste("Cheapest shop is Shop", cheapest_shop))

#4
df <- data.frame(
  Name = c("Alice", "Bob", "Carol", "David", "Eva"),
  Math = c(85, 56, 90, 45, 75),
  Science = c(78, 67, 95, 50, 85),
  English = c(92, 72, 88, 60, 80)
)

df$Total <- df$Math + df$Science + df$English

df$Average <- df$Total / 3

df$Grade <- ifelse(df$Average >= 85, "A",
                   ifelse(df$Average >= 70, "B",
                          ifelse(df$Average >= 50, "C", "F")))

# Sort by Total descending
df_sorted <- df[order(-df$Total), ]

# Filter students with Grade "A"
grade_A_students <- subset(df_sorted, Grade == "A")

print("Sorted Data Frame:")
print(df_sorted)

print("Students with Grade A:")
print(grade_A_students)


#5
# Create the data frame
employees <- data.frame(
  EmpID = c(1, 2, 3, 4, 5, 6),
  Department = c("IT", "HR", "Finance", "IT", "HR", "Finance"),
  Salary = c(60000, 52000, 58000, 62000, 50000, 59000),
  Experience = c(2, 5, 4, 3, 6, 2),
  Rating = c(3, 4, 5, 2, 5, 4)
)

# a. Department with highest average salary (Experience > 3)
experienced <- subset(employees, Experience > 3)
avg_salary_by_dept <- aggregate(Salary ~ Department, data = experienced, mean)
highest_avg_dept <- avg_salary_by_dept[which.max(avg_salary_by_dept$Salary), "Department"]
print(paste("Department with highest average salary (Experience > 3):", highest_avg_dept))

# b. EmpID(s) with second highest salary
sorted_salaries <- sort(unique(employees$Salary), decreasing = TRUE)
second_highest <- sorted_salaries[2]
second_highest_emp <- employees$EmpID[employees$Salary == second_highest]

print("EmpID(s) with second highest salary:")
print(second_highest_emp)

# c. Add PromotionEligible column
employees$PromotionEligible <- ifelse(employees$Experience > 3 & employees$Rating >= 4, "Yes", "No")

print("Updated Employee Data Frame:")
print(employees)