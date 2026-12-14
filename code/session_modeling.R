library(dplyr)
library(lme4)
library(scatterplot3d)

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
# I have a lot of games that have straddles, so I want to collect by stake
# 0.05/0.1/0.2/0.5 0.1/0.2 0.1/0.2/0.5 0.1/0.2/0.5/1 0.2/0.5 0.2/0.5/1 are equivalent

CashData <- eqivblinds(CashData,
                       eqiv = c("0.01/0.02", "0.01/0.02/0.04"),
                       target = "0.01/0.02") %>%
            eqivblinds(eqiv = c("0.05/0.1/0.2/0.5", "0.1/0.2", "0.1/0.2/0.5", "0.1/0.2/0.5/1", "0.2/0.5", "0.2/0.5/1"),
                       target = "0.1/0.2") %>%
            profitBB() %>%
            buyinCashOutBB()

CashData$Blinds <- factor(CashData$Blinds)
# we want to now plot:
# split by location, colored by stake
# profit against hours

# before we do this we need to standadise across stakes so profit is in bb

# one colour and shape per stake, sized from the data so none are ever NA
stakes  <- levels(CashData$Blinds)
colours <- rep_len(c("black", "blue", "red3", "darkgreen", "orange", "purple"),
                   length(stakes))
shapes  <- seq_along(stakes) - 1   # pch 0, 1, 2, 3, ...

par(mfrow = c(1,3))

for(location in c("Home Game", "Psoc", "Grosvenor Leeds")){   # Loop over 3 locations.

  local <- CashData[CashData$Location == location, ]

  plot(local$Time, local$Profit.BB,
       col = colours[local$Blinds],
       pch = shapes[local$Blinds],
       xlim = range(CashData$Time), ylim = range(CashData$Profit.BB),
       xlab = "Time (hours)", ylab = "Profit (BB)",
       main = location)
  legend("topleft", legend = stakes, col = colours, pch = shapes, cex = 0.7)
}

# from the graph we can start to see that a lm is inappropriate for this exactly
# profit and hours are forming a bivariate normal distribution

# TODO: write some code here that estimates the dist and overlays it on the graph

# Lets insted look at cuml profit in BB vs cuml time in hours across the three 

# Cumulative profit (BB) against cumulative hours, per location, coloured by stake.
# Running totals are taken within each location, in the order the sessions
# appear in the data. Points only, no joining lines.
par(mfrow = c(1,3))

cuml_by_loc <- lapply(c("Home Game", "Psoc", "Grosvenor Leeds"), function(location){
  local <- CashData[CashData$Location == location, ]
  local$Cuml.Time      <- cumsum(local$Time)
  local$Cuml.Profit.BB <- cumsum(local$Profit.BB)
  local
})
cuml_all <- do.call(rbind, cuml_by_loc)

for (local in cuml_by_loc){
  plot(local$Cuml.Time, local$Cuml.Profit.BB,
       col = colours[local$Blinds],
       pch = shapes[local$Blinds],
       xlim = range(cuml_all$Cuml.Time),
       ylim = range(cuml_all$Cuml.Profit.BB),
       xlab = "Cumulative time (hours)", ylab = "Cumulative profit (BB)",
       main = local$Location[1])
  legend("topleft", legend = stakes, col = colours, pch = shapes, cex = 0.7)
}

# I would say that there is a pretty good linear relationship between the three
# and we could propose a multi-level model for this data.

# Three-level model of cumulative profit (BB) against cumulative time (hours):
#   level 1: sessions
#   level 2: stake, nested within location
#   level 3: location
#
# The slope of cumulative profit on cumulative time is a win rate in BB/hour,
# so the model gives an overall win rate (fixed effect), a deviation for each
# location, and a further deviation for each stake at that location.
#
# For a stake's slope to be its own win rate, the running totals must be
# taken within each location x stake (not within location, as in the plot
# above), so every stake's line starts from zero.
cuml_ls <- CashData %>%
  group_by(Location, Blinds) %>%
  mutate(Cuml.Time      = cumsum(Time),
         Cuml.Profit.BB = cumsum(Profit.BB)) %>%
  ungroup() %>%
  droplevels()

# Zero hours played means zero profit, so the lines go through the origin:
# no fixed or random intercepts, only slopes.
# (0 + Cuml.Time | Location/Blinds) expands to
#   (0 + Cuml.Time | Location) + (0 + Cuml.Time | Location:Blinds)
three_level_model <- lmer(Cuml.Profit.BB ~ 0 + Cuml.Time +
                            (0 + Cuml.Time | Location/Blinds),
                          data = cuml_ls)

summary(three_level_model)

# overall win rate (BB/hour) with a 95% Wald interval
fixef(three_level_model)
confint(three_level_model, parm = "Cuml.Time", method = "Wald")

# share of between-group slope variance at each level
VarCorr(three_level_model)

# win rate at each location, and at each stake within each location
# (fixed effect + random effects, i.e. the shrunken group estimates)
coef(three_level_model)$Location
coef(three_level_model)$`Blinds:Location`

# Plot each location's sessions with the fitted line for each stake.
stake_rates <- coef(three_level_model)$`Blinds:Location`
locations   <- levels(cuml_ls$Location)

par(mfrow = c(1, length(locations)))

for (location in locations){
  local <- cuml_ls[cuml_ls$Location == location, ]

  plot(local$Cuml.Time, local$Cuml.Profit.BB,
       col = colours[local$Blinds],
       pch = shapes[local$Blinds],
       xlim = c(0, max(cuml_ls$Cuml.Time)),
       ylim = range(c(0, cuml_ls$Cuml.Profit.BB)),
       xlab = "Cumulative time (hours)", ylab = "Cumulative profit (BB)",
       main = location)

  for (stake in unique(as.character(local$Blinds))){
    rate <- stake_rates[paste(stake, location, sep = ":"), "Cuml.Time"]
    abline(a = 0, b = rate, col = colours[match(stake, stakes)], lwd = 2)
  }

  legend("topleft", legend = stakes, col = colours, pch = shapes, cex = 0.7)
}

# Caveats:
# - With only a handful of locations, the location-level variance is poorly
#   estimated (it may come out as 0, giving a "singular fit" message).
# - Points on a cumulative curve are not independent: each one contains all
#   the sessions before it, so the residuals are strongly autocorrelated and
#   the standard errors above are too small. The slopes are still sensible
#   win-rate estimates, but treat the intervals as optimistic.

# ---- C1 ----

head(CashData)

X <- CashData[ , c("Buyin.BB","Cashed.Out.BB", "Time", "Profit.BB")]


for(i in 1:ncol(X)){  # A loop to make a plot for each column.
  
  # Plot a histogram for the i-th variable:
  hist(X[, i], freq = FALSE, xlab = colnames(X)[i])
  
  # Add a smooth curve to approximate the density function:
  lines(density(X[, i]), col = "red3")
}

pairs(X, panel = panel.smooth)

# what do we see??
#   There looks to be some relationship between Buyin.BB and Profit.BB with one outlier
#     that is moving the avg line up at the end
#   There appears to be a flat trend line between time and cashed out
#   There appears to be some trend line betwenn cashed out and profit

# all of these can be explained by heuristics of poker. (Above there is some debate weather time and profit follow a bivariate normal dist)

# lets look at the numerical estimates of the covariates
mean_vect <- c(mean(X[,1]), mean(X[,2]), mean(X[,3]), mean(X[,4]))

covarience_matrix <- cov(X)

correlation_matrix <- cor(X)
# interestingly time and profit have almost no correlation

# ---- C2 Normality -----
# what of out X data follows a normal dist

par(mfrow = c(2,4))
for (i in seq_len(ncol(X))){
  var_name <- colnames(X)[i]
  values <- X[, i]
  samplemean <- mean(values)
  samplevar <- var(values)
  qqnorm(values, main = paste("QQ", var_name))
  qqline(values)
  hist(values, freq = FALSE, breaks = "FD",
       main = paste("Histogram", var_name), xlab = var_name)
  curve(dnorm(x, mean = samplemean, sd = sqrt(samplevar)),
        add = TRUE, col = "blue")
}
par(mfrow = c(1, 1))

# from these plots we can see that Buyin and cashed out will not follow a normal distribution
# Time likely follows a normal distribution
# for profit it could follow a normal distribution but does appear to have hevier tails than a normal distribution
# a nomral assumption is likely fine for analysis but it may be more like a t distribution in practice

# what happens if we log buyin and cashed out

logged_covars <- data.frame(Log.Buyin.BB = log(X$Buyin.BB),
                            Log.Cashed.Out.BB = log(X$Cashed.Out.BB))

# one row per variable: buy-in on top, cashed out underneath
par(mfrow = c(2, 2))
for (i in seq_len(ncol(logged_covars))){
  var_name <- colnames(logged_covars)[i]
  values <- logged_covars[, i]
  # a cash out of 0 (busted) logs to -Inf, so drop those sessions here
  n_dropped <- sum(!is.finite(values))
  if (n_dropped > 0) message(var_name, ": dropped ", n_dropped, " session(s) with a value of 0")
  values <- values[is.finite(values)]
  samplemean <- mean(values)
  samplevar <- var(values)
  qqnorm(values, main = paste("QQ", var_name))
  qqline(values)
  hist(values, freq = FALSE, breaks = "FD",
       main = paste("Histogram", var_name), xlab = var_name)
  curve(dnorm(x, mean = samplemean, sd = sqrt(samplevar)),
        add = TRUE, col = "blue")
}
par(mfrow = c(1, 1))

# the log of buyin and cashed out looks a lot better


