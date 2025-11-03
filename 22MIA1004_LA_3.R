mat <-matrix(1:25,nrow=5,byrow = TRUE)
mat
result <- c()

top <- (mat[1,])

rightcol <- c()
for(i in 2:(nrow(mat)-1)){
  rightcol <-c(rightcol,mat[i,(ncol(mat))])
}

bottom <- rev(mat[nrow(mat),])

leftcol <- c()
for (i in (nrow(mat)-1):2){
  leftcol <- c(leftcol,rev(mat[i,1]))
}

result <- c(top,rightcol,bottom,leftcol)
result




#2
#install.packages("dplyr")
#library(dplyr)


df <- data.frame(
  emp_id = c(101, 102, 103, 104, 105),
  name = c("A", "B", "C", "D", "E"),
  department = c("IT", "HR", "Finance", "IT", "HR"),
  experience = c(2, 5, 4, 3, 6),
  rating = c(3.5, 4.7, 4.2, 3.8, 4.9)
)
df
#basicinfo
glimpse(df)

# Extract rows where rating >= 4.5
rating4.5 <- filter(df, rating >= 4.5)
print("Employees with rating >= 4.5:")
print(rating4.5)

# Add bonus_eligible column
df <- employee_df %>%
  mutate(bonus_eligible = ifelse(rating >= 4, "Yes", "No"))
df


# Average experience per department
avg_exp <- employee_df %>%
  group_by(department) %>%
  summarise(avg_experience = mean(experience))
avg_exp

print("Average experience per department:")
print(avg_exp)

# Remove employee with emp_id 104
df <- df %>%
  filter(emp_id != 104)
df

print("Updated Employee DataFrame:")
print(df)



#3
df <- data.frame(
  Region= c('Mumbai','Chennai','Cochin','Hyderabad','Delhi','Chennai'),
  Product=c('Laptop','Mouse','Keyboard','Laptop','Mouse','Keyboard'),
  Sales= c(1200,50,80,1500,60,90),
  Units= c(5,10,8,6,12,9),
  Date= c('2023-01-15','2023-01-16','2023-01-15','2023-01-17','2023-01-18','2023-01-19'))
df

#a
print(df[1:6,])
#b
summary(df)
#c
print(select(df,c(Region,Product,Sales)))
#d
sold <- filter(df,Units>8)
sold
#e
totalsales <- df %>% 
  group_by(Region) %>%
  summarise(totalsales=sum(Sales))
totalsales
#f
avg_units <- df %>%
  group_by(Product) %>%
  summarise(avg_units=mean(Units))
avg_units