library(dplyr)

CashData <- liveCashClean(raw_data)

pairs(CashData %>% select(-c(Type, Location, Blinds)))
# There was nothing of great value added from this plot

# is there any normal data?
par(mfrow = c(2, 2))

qqnorm(CashData$Buyin, main = "QQ Buy-in")
qqline(CashData$Buyin)
qqnorm(CashData$Cashed.Out, main = "QQ Cash Out")
qqline(CashData$Cashed.Out)
qqnorm(CashData$Time, main = "QQ Time")
qqline(CashData$Time)
qqnorm(CashData$Profit, main = "QQ Profit")
qqline(CashData$Profit)

# from that time and Proft look like they could be normally distributed
# Buy-in and Cash out look to be not normally distributed but there will
# be a lot of correlation between the two

cor(CashData$Cashed.Out, CashData$Buyin)
# 0.6852007
# as buy in increases cashed out increases
# this is deceptive as if I buy in for £200 in a 1/2 game
# I will naturally cash out for more as the game is bigger
# However in a .2/.5 game buying in for 50 the cash out is likely less
# than in a 1/2 game

# Test for normality
par(mfrow = c(1,2))
hist(CashData$Profit, main = "Profit Hist")
# Looking at that there may be strong tails so it could be a t dist
hist(CashData$Time, main = "Time Hist")

# calculate sample mean and variance for profit
samp_mean_profit <- mean(CashData$Profit)
samp_var_profit <- var(CashData$Profit)

samp_mean_time <- mean(CashData$Time)
samp_var_time <- var(CashData$Time)

par(mfrow = c(1,2))
hist_data <- hist(CashData$Profit, main = "Profit Hist")
x_val <- seq(min(CashData$Profit), max(CashData$Profit), length = 100)
y_values <- dnorm(x_val, mean = samp_mean_profit, sd = sqrt(samp_var_profit)) 
y_values <- y_values * diff(hist_data$mids[1:2]) * length(CashData$Profit) 
lines(x_val, y_values, lwd = 2)

hist_data <- hist(CashData$Time, main = "Time Hist")
x_val <- seq(min(CashData$Profit), max(CashData$Profit), length = 100)
y_values <- dnorm(x_val, mean = samp_mean_time, sd = sqrt(samp_var_time)) 
y_values <- y_values * diff(hist_data$mids[1:2]) * length(CashData$Time) 
lines(x_val, y_values, lwd = 2)



# try a linear model
model <- lm(Profit ~ Time, data = CashData)
plot(CashData$Time, CashData$Profit, xlab = "Time (hours)", ylab = "Profit")
abline(model, col = "red")

# lets try cumulative profit and time
cuml_profit <- numeric(nrow(CashData))
for (i in seq_len(nrow(CashData))){
  if (i == 1){
    cuml_profit[i] <- CashData$Profit[i]
  } else {
    cuml_profit[i] <- cuml_profit[i - 1] + CashData$Profit[i]
  }
}

cuml_time <- numeric(nrow(CashData))
for (i in seq_len(nrow(CashData))){
  if (i == 1){
    cuml_time[i] <- CashData$Time[i]
  } else {
    cuml_time[i] <- cuml_time[i - 1] + CashData$Time[i]
  }
}

# add these to the data

model <- lm(cuml_profit ~ cuml_time)
plot(cuml_time, cuml_profit, type = "l",
     xlab = "Cumulative time (hours)", ylab = "Cumulative profit")
abline(model, col = "red")

CashData$Location <- factor(CashData$Location)
CashData$Blinds <- factor(CashData$Blinds)

table(CashData$Location, CashData$Blinds)

