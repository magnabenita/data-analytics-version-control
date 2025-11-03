#Creating dataframe:
df= data.frame(
  player = c("A","B","C","D","E","F","G","H","I","J"),
  runs=c(2000,4000,1000,6000,5000,3452,3975,1923,9325,1039),
  matches=c(201,409,99,500,499,321,393,194,50,100),
  balls_faced=c(1500,2500,950,7500,5012,3500,600,302,300,200),
  wickets=c(8,5,7,5,2,1,3,8,7,9)
)
df

#highest_batting average0
df$batting_avg=df$runs / df$matches
highest_batting_avg=which.max(df$batting_avg)
print(df$player[highest_batting_avg])

#total_number_of_runs
total_runs=df[,c("player","runs")]
total_runs

#maximum_wickets
maximum_wickets=which.max(df$wickets)
print(df$player[maximum_wickets])

#strike_rate
library(dplyr)
df %>%
  filter(runs>1000) %>%
  mutate(strike_rate=(runs/balls_faced)*100) %>%
  select(player,strike_rate)


#install.packages("readxl")
library(readxl)


basketball_df <- read_excel("D:/MIA/7th Sem/Foundations of data analytics/Lab/basketball.xlsx")
basketball_df

colnames(basketball_df)

summary(basketball_df)


basketball_df$points_pergame <- basketball_df$Points/basketball_df$Games_Played
highest_points_per_game <- which.max(basketball_df$points_pergame)
print(basketball_df$Player_Name[highest_points_per_game])


subset(basketball_df, Field_Goal_Percentage > 0.50)


basketball_df$avg_assists=basketball_df$Assists / basketball_df$Games_Played
print(basketball_df[,c("Player_Name","avg_assists")])

# Assuming there's a column named 'Double_Doubles'
most_dd <- basketball_df[which.max(basketball_df$Double_Doubles), ]
print(most_dd[c("Player_Name", "Double_Doubles")])