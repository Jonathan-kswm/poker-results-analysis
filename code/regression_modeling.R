# ---- Set up ----
library(dplyr)
library(lme4)
library(scatterplot3d)
library(ggplot2)
source("code/data_clean.R")


CashData <- liveCashClean(raw_data)

CashData <- eqivblinds(CashData,
                       eqiv = c("0.01/0.02", "0.01/0.02/0.04"),
                       target = "0.01/0.02") %>%
  eqivblinds(eqiv = c("0.05/0.1/0.2/0.5", "0.1/0.2", "0.1/0.2/0.5", "0.1/0.2/0.5/1", "0.2/0.5", "0.2/0.5/1"),
             target = "0.1/0.2") %>%
  profitBB() %>%
  buyinCashOutBB()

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

# the log of buy in and cashed out looks a lot better

# if log buy-in and log cash-out, as well as time and profit are assumed to follow
#   a normal distribution, then I beleive that it follows that their pairs will
#   follow a bivariate normal distribution, and all together they will follow a
#   multivariate normal distribution

D <- cbind(logged_covars, X[, c("Time", "Profit.BB")])
D <- D[is.finite(rowSums(D)), ]
theta <- pi / 4; phi <- pi / 5   # view azimuth and tilt
rs <- function(v) 2 * (v - min(v)) / diff(range(v)) - 1

G <- do.call(rbind, lapply(combn(names(D), 2, simplify = FALSE), function(p) {
  mu <- colMeans(D[p]); S <- cov(D[p]); sdv <- sqrt(diag(S))
  g <- expand.grid(x = seq(mu[1] - 3 * sdv[1], mu[1] + 3 * sdv[1], length.out = 40),
                   y = seq(mu[2] - 3 * sdv[2], mu[2] + 3 * sdv[2], length.out = 40))
  g$md <- mahalanobis(g, mu, S)
  g$z <- exp(-g$md / 2) / (2 * pi * sqrt(det(S)))
  x <- rs(g$x); y <- rs(g$y)
  
  g$u <- x * cos(theta) - y * sin(theta) # tilt calculation
  g$v <- (x * sin(theta) + y * cos(theta)) * sin(phi) + rs(g$z) * cos(phi) # tilt calculation
  g$row <- rep(1:40, each = 40); g$col <- rep(1:40, times = 40)
  g$pair <- paste(p, collapse = " vs ")
  g
}))

ggplot(G, aes(u, v, colour = z)) +
  geom_path(aes(group = interaction(pair, row))) +
  geom_path(aes(group = interaction(pair, col))) +
  facet_wrap(~pair, nrow = 2) + theme_void() + theme(strip.text = element_text(face = "bold"))

ggplot(G, aes(x, y, z = sqrt(md))) +
  geom_contour(aes(colour = after_stat(level)), breaks = 1:3) +
  facet_wrap(~pair, nrow = 2, scales = "free") + labs(colour = "Mahalanobis")

# what do these plots tell us?
# The 3D plots are mostly for show, they are not that informative.
# The Mahalanonbis plots 
