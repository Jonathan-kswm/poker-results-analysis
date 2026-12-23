# ---- data setup ----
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


# Part 1: Bayesian statistics

# ---- B1: Winning Sessions ----
# Bayesian notes, Chapter 4. Uses: Won
# Let theta be the probability that a player makes a profit
# (a) Make the Won column from Profit: 1 for a winning session, 0 otherwise.
# (b) On paper, derive the posterior for theta with a Beta(a, b) prior.
# (c) Plot the prior and the posterior for three different Beta priors.
# (d) Update one session at a time, then shuffle the order. The final posterior must not change. This shows sufficiency.
# (e) Find a 95% posterior interval for theta.

won <- c()
for (i in CashData$Profit.BB){
  if (i > 0){
    won <- c(won, 1)
  } else {
    won <- c(won, 0)
  }
}

table(won)
ObsSessWoL <- data.frame(won = sum(won == 1), loss = sum(won == 0))

# Prior (beleifs before data)
# all below are run after 20 sessions

# I win less than I loose
# Say I win 30% of the time
a_loss <- 20 * 0.3
b_loss <- 20 * 0.7 
# given this as a prior we use the posterior beta(a_loss + y, b_loss + n - y)
# this comes from 4.6

par(mfrow = c(1,1))
dfd <- seq(0, 1, by = 0.01)
plot(dfd, 
     dbeta(dfd, a_loss + ObsSessWoL$won, b_loss + ObsSessWoL$loss),
     xlab = "X",
     ylab = "Beta Density", 
     type = "l", 
     col = "red")

MeanX <- (a_loss + ObsSessWoL$won)/((a_loss + ObsSessWoL$won)+(b_loss + ObsSessWoL$loss))
ModeX <- (a_loss + ObsSessWoL$won - 1)/((a_loss + ObsSessWoL$won)+(b_loss + ObsSessWoL$loss) - 2)
VarX <- MeanX*(1 - MeanX)/((a_loss + ObsSessWoL$won)+(b_loss + ObsSessWoL$loss)+1)

cat("Prior: Beta(6,14), 30% win rate, 20 session weight", "\n",
    "Posterior mean:     ", MeanX, "\n",
    "Posterior mode:     ", ModeX, "\n",
    "Posterior variance: ", VarX, "\n")

# I win as much as I loose
# Say I win 50% of the time
a_be <- 20 * 0.5
b_be <- 20 * 0.5

par(mfrow = c(1,1))
dfd <- seq(0, 1, by = 0.01)
plot(dfd, 
     dbeta(dfd, a_be + ObsSessWoL$won, b_be + ObsSessWoL$loss),
     xlab = "X",
     ylab = "Beta Density", 
     type = "l", 
     col = "red")

MeanX <- (a_be + ObsSessWoL$won)/((a_be + ObsSessWoL$won)+(b_be + ObsSessWoL$loss))
ModeX <- (a_be + ObsSessWoL$won - 1)/((a_be + ObsSessWoL$won)+(b_be + ObsSessWoL$loss) - 2)
VarX <- MeanX*(1 - MeanX)/((a_be + ObsSessWoL$won)+(b_be + ObsSessWoL$loss)+1)

cat("Prior: Beta(10,10), 50% win rate, 20 session weight", "\n",
    "Posterior mean:     ", MeanX, "\n",
    "Posterior mode:     ", ModeX, "\n",
    "Posterior variance: ", VarX, "\n")

# I win more than I loose
# Say I win 70% of the time 
a_w <- 20 * 0.7
b_w <- 20 * 0.3

par(mfrow = c(1,1))
dfd <- seq(0, 1, by = 0.01)
plot(dfd, 
     dbeta(dfd, a_w + ObsSessWoL$won, b_w + ObsSessWoL$loss),
     xlab = "X",
     ylab = "Beta Density", 
     type = "l", 
     col = "red")

MeanX <- (a_w + ObsSessWoL$won)/((a_w + ObsSessWoL$won)+(b_w + ObsSessWoL$loss))
ModeX <- (a_w + ObsSessWoL$won - 1)/((a_w + ObsSessWoL$won)+(b_w + ObsSessWoL$loss) - 2)
VarX <- MeanX*(1 - MeanX)/((a_w + ObsSessWoL$won)+(b_w + ObsSessWoL$loss)+1)

cat("Prior: Beta(14,6), 70% win rate, 20 session weight", "\n",
    "Posterior mean:     ", MeanX, "\n",
    "Posterior mode:     ", ModeX, "\n",
    "Posterior variance: ", VarX, "\n")

# Same belifs but the effect of changing weights

# following the notes I beleive that theta | y ~ Beta(64, 42)

par(mfrow = c(1,1))
dfd <- seq(0, 1, by = 0.01)
plot(dfd, 
     dbeta(dfd, 64, 42),
     xlab = "X",
     ylab = "Beta Density",
     type = "l",
     col = "red")

# Same three win rates with prior weights of 20, 100, 500 and 1000 sessions
rates <- c(0.3, 0.5, 0.7)
weights <- c(20, 100, 500, 1000)

results <- expand.grid(rate = rates, weight = weights)
results$a <- results$weight * results$rate
results$b <- results$weight * (1 - results$rate)
results$a_post <- results$a + ObsSessWoL$won
results$b_post <- results$b + ObsSessWoL$loss

n_post <- results$a_post + results$b_post
results$mean <- results$a_post / n_post
results$mode <- (results$a_post - 1) / (n_post - 2)
results$var <- results$mean * (1 - results$mean) / (n_post + 1)

# Table of posterior summaries
summary_table <- data.frame(
  WinRate = paste0(results$rate * 100, "%"),
  Weight = results$weight,
  Prior = sprintf("Beta(%.0f,%.0f)", results$a, results$b),
  Mean = sprintf("%.4f", results$mean),
  Mode = sprintf("%.4f", results$mode),
  Variance = sprintf("%.6f", results$var)
)
print(summary_table, row.names = FALSE)

# One panel per weight. Solid = posterior, dashed = prior
# Black is Beta(64,42): the data with a uniform Beta(1,1) prior
grid <- seq(0, 1, by = 0.001)
data_label <- "Data only: Beta(64,42)"

curves <- do.call(rbind, lapply(1:nrow(results), function(i){
  r <- results[i, ]
  pct <- paste0(r$rate * 100, "%")
  rbind(
    data.frame(theta = grid, density = dbeta(grid, r$a_post, r$b_post),
               curve = paste("Posterior", pct), weight = r$weight),
    data.frame(theta = grid, density = dbeta(grid, r$a, r$b),
               curve = paste("Prior", pct), weight = r$weight)
  )
}))

data_only <- expand.grid(theta = grid, weight = weights)
data_only$density <- dbeta(data_only$theta, 1 + ObsSessWoL$won, 1 + ObsSessWoL$loss)
data_only$curve <- data_label
curves <- rbind(curves, data_only)

curve_levels <- c(paste0("Posterior ", rates * 100, "%"),
                  paste0("Prior ", rates * 100, "%"),
                  data_label)
curves$curve <- factor(curves$curve, levels = curve_levels)
curves$panel <- factor(paste("Prior weight:", curves$weight, "sessions"),
                       levels = paste("Prior weight:", weights, "sessions"))

cols <- setNames(c(rep(c("red", "blue", "darkgreen"), 2), "black"), curve_levels)
line_types <- setNames(c(rep("solid", 3), rep("dashed", 3), "solid"), curve_levels)

prior_post_plot <- ggplot(curves, aes(x = theta, y = density,
                                      colour = curve, linetype = curve)) +
  geom_line(aes(linewidth = curve == data_label)) +
  facet_wrap(~ panel, ncol = 2, scales = "free_y") +
  scale_colour_manual(name = NULL, values = cols) +
  scale_linetype_manual(name = NULL, values = line_types) +
  scale_linewidth_manual(values = c(0.5, 1), guide = "none") +
  labs(x = "theta", y = "Beta Density") +
  theme_bw() +
  theme(legend.position = "bottom") +
  guides(colour = guide_legend(nrow = 3), linetype = guide_legend(nrow = 3))

print(prior_post_plot)

# d session by session updating
# assume a beta(1,1) prior

times_won <- 0
times_lost <- 0
n_sessions <- length(won)
grid <- seq(0, 1, by = 0.001)

updates <- vector("list", n_sessions)
densities <- vector("list", n_sessions)

for (i in 1:n_sessions){
  if (won[i] == 1){
    times_won <- times_won + 1
  } else {
    times_lost <- times_lost + 1
  }

  a <- 1 + times_won
  b <- 1 + times_lost

  updates[[i]] <- data.frame(
    Session = i,
    Result = ifelse(won[i] == 1, "Won", "Lost"),
    Posterior = sprintf("Beta(%d,%d)", a, b),
    Mean = a / (a + b),
    Mode = (a - 1) / (a + b - 2),
    Variance = a * b / ((a + b)^2 * (a + b + 1))
  )
  densities[[i]] <- data.frame(session = i, theta = grid, density = dbeta(grid, a, b))
}

# Table of the posterior after every session
update_table <- do.call(rbind, updates)
print(format(update_table, digits = 4, scientific = FALSE), row.names = FALSE)

# Every fifth posterior as a colour gradient, the final one in black
densities <- do.call(rbind, densities)
every_fifth <- densities[densities$session %% 5 == 0 & densities$session < n_sessions, ]
final <- densities[densities$session == n_sessions, ]

update_plot <- ggplot(every_fifth, aes(x = theta, y = density, group = session)) +
  geom_line(aes(colour = session)) +
  geom_line(data = final, colour = "black", linewidth = 1) +
  scale_colour_gradient(name = "Session", low = "gold", high = "darkred") +
  labs(title = "Session by session updating from a Beta(1,1) prior",
       subtitle = paste("Every fifth posterior; black is the final one, after session", n_sessions),
       x = "theta",
       y = "Beta Density") +
  theme_bw()

print(update_plot)

# Shuffle the order of the sessions: the final posterior must not change
set.seed(1)   # the same three shuffles every run
orders <- list("Original" = won,
               "Shuffle 1" = sample(won),
               "Shuffle 2" = sample(won),
               "Shuffle 3" = sample(won))

shuffle_tables <- list()
shuffle_densities <- list()

for (name in names(orders)){
  x <- orders[[name]]
  times_won <- 0
  times_lost <- 0
  rows <- vector("list", length(x))

  for (i in 1:length(x)){
    if (x[i] == 1){
      times_won <- times_won + 1
    } else {
      times_lost <- times_lost + 1
    }

    a <- 1 + times_won
    b <- 1 + times_lost

    rows[[i]] <- data.frame(
      Session = i,
      Result = ifelse(x[i] == 1, "Won", "Lost"),
      Posterior = sprintf("Beta(%d,%d)", a, b),
      Mean = a / (a + b),
      Mode = (a - 1) / (a + b - 2),
      Variance = a * b / ((a + b)^2 * (a + b + 1))
    )

    # keep every fifth posterior and the final one for the plot
    if (i %% 5 == 0 | i == length(x)){
      shuffle_densities[[paste(name, i)]] <- data.frame(
        order = name, session = i, theta = grid, density = dbeta(grid, a, b))
    }
  }
  shuffle_tables[[name]] <- do.call(rbind, rows)
}

# One table for each shuffle (the original is update_table above)
for (name in names(orders)[-1]){
  cat("\n", name, "\n")
  print(format(shuffle_tables[[name]], digits = 4, scientific = FALSE), row.names = FALSE)
}

# Each order has its own colour, fading from light (early) to solid (late)
shuffle_densities <- do.call(rbind, shuffle_densities)
shuffle_densities$order <- factor(shuffle_densities$order, levels = names(orders))
earlier <- shuffle_densities[shuffle_densities$session < n_sessions, ]
final <- shuffle_densities[shuffle_densities$session == n_sessions &
                             shuffle_densities$order == "Original", ]

shuffle_plot <- ggplot(earlier, aes(x = theta, y = density,
                                    group = interaction(order, session))) +
  geom_line(aes(colour = order, alpha = session)) +
  geom_line(data = final, aes(group = session), colour = "black", linewidth = 1) +
  scale_colour_manual(name = "Order",
                      values = c("darkorange", "blue", "darkgreen", "purple")) +
  scale_alpha_continuous(name = "Session", range = c(0.2, 1)) +
  labs(title = "Updating in the original order and three shuffled orders",
       subtitle = "Every fifth posterior; black is the final one, shared by all four orders",
       x = "theta",
       y = "Beta Density") +
  theme_bw()

print(shuffle_plot)

# Sufficiency check: all four orders must end on the same Beta(a, b)
final_params <- sapply(shuffle_tables, function(tab){
  as.numeric(regmatches(tail(tab$Posterior, 1),
                        gregexpr("[0-9]+", tail(tab$Posterior, 1)))[[1]])
})
rownames(final_params) <- c("a", "b")

if (all(final_params == final_params[, 1])){
  message("Sufficiency verified: all 4 orders give the final posterior Beta(",
          final_params["a", 1], ",", final_params["b", 1], ")")
} else {
  warning("Sufficiency check failed: final posteriors differ: ",
          paste0(colnames(final_params), " Beta(", final_params["a", ], ",",
                 final_params["b", ], ")", collapse = ", "))
}

# CI for theta
# (theta0.025, theta 0.975)
n <- length(won)
xbar <- mean(won)
s <- sd(won)
margin <- qt(0.975, df =n-1) * s/sqrt(n)
low <- xbar - margin
high <- xbar + margin


cat("Frequentest 95% CI for the mean (win %): (",low," ,", high,")")
cat("95% Posterior Interval: (", thing <- qbeta(p =0.025, 1+ ObsSessWoL$won, 1+ ObsSessWoL$loss),",",thing <- qbeta(p =0.975, 1+ ObsSessWoL$won, 1+ ObsSessWoL$loss),")")

# ---- B2: Sessions per month ----
# Bayesian notes, Chapter 5. Uses: CashData, month (made in (a))
# (a) Make a month column from the start date. Data setup drops the dates and some rows, so take the dates from raw_data and match them to the rows in CashData.
# (b) Count the sessions in each month, including the months with zero sessions.
# (c) On paper, derive the posterior for the rate with a Gamma(a, b) prior. Then find the predictive distribution for next month's count.
# (d) Compare the interval for the rate with the predictive interval for next month.
# (e) Compare the mean and the variance of the counts. If the variance is much larger, the Poisson model is a bad fit.


# ---- B3: Days between visits ----
# Bayesian notes, Chapter 6. Uses: Location, gap and censored (made in (a))
# (a) Make a gap column: the days from one visit to the next visit at the same location. Make a censored column for the gap from each location's last visit to the end of the data. Use the dates from raw_data, as in B2.
# (b) On paper, write the likelihood for an exponential rate when some gaps are censored.
# (c) Fit the rate with the censored gaps included, then with them left out. Compare the two.
# (d) Ask if a constant rate is reasonable, with term breaks in mind.


# ---- B4: Profit per session in big blinds ----
# Bayesian notes, Chapter 7. Uses: Profit.BB
# (a) On paper, write the conjugate prior and the posterior for the mean and variance of Profit.BB.
# (b) Check that Profit.BB looks normal. Use a QQ plot and a histogram.
# (c) Find the posterior probability that the mean profit per session is positive.
# (d) Compare the interval for the mean with the predictive interval for the next session.


# ---- B5: Simulation ----
# Bayesian notes, Chapters 8 and 9. Uses: Won, Profit.BB
# (a) Repeat B1 with direct Monte Carlo draws. You can name rbeta.
# (b) Repeat B1 with a Metropolis-Hastings sampler that you write.
# (c) Compare small, medium and large proposal scales. What do you notice?
# (d) Repeat B4 with a Gibbs sampler for the semi-conjugate prior (Exercise 9.2 in the notes).


# ---- B6: Prior sensitivity ----
# Bayesian notes, Chapter 10. Uses: Won, Location
# (a) Find the location with the fewest sessions. Use that location for the rest of this exercise.
# (b) Compare the posteriors for the win probability with the uniform, Jeffreys and Haldane priors. Plot them together.
# (c) Ask: when does the Haldane prior give an improper posterior?


# ---- B7: Hierarchical model ----
# Bayesian notes, Chapter 11. Uses: Won, Location, stake group (made in (a))
# (a) Make a stake group column from Blinds. Decide how many groups to use.
# (b) Start with empirical Bayes. Plot the raw win rates against the posterior means for each location and stake group.
# (c) Write the full sampler for the hierarchical model.
# (d) Try two priors on (a, b).
# (e) Compare the shrinkage with the lmer model in session_modeling.R.



# Part 2: Decision theory

# ---- D1: Subjective probability ----
# Decision theory notes, Chapter 1. Uses: the posterior from B1
# (a) Before the next session, write down your price for a £1 bet that you win and for a £1 bet that you do not win.
# (b) Check your two prices for a Dutch book.
# (c) Compare your price with the posterior from B1.
# (d) Reproduce Example 1.10 from the notes. You can name optim.


# ---- D2: Expected utility ----
# Decision theory notes, Chapter 2. Uses: Profit (in pounds)
# (a) Use your past session profits in pounds as the prospect.
# (b) Find the certainty equivalent with log utility for several bankrolls.
# (c) Find the risk premium for each bankroll.
# (d) Ask: what restriction does the worst loss put on the bankroll?
# (e) Do Exercise 2.7 from the notes. You can name lm.


# ---- D3: Axioms ----
# Decision theory notes, Chapter 3. Paper exercise only.
# (a) On paper, work through the Allais paradox (Exercise 3.9 in the notes).
# (b) Ask: which axiom is broken by the common choices?
# Your answer:
#
#
#
#


# ---- D4: Subjective expected utility ----
# Decision theory notes, Chapter 4. Uses: the posterior from B4, a travel cost in big blinds
# (a) Write down the payoff of each act, "play" and "stay at home", with a travel cost per session in big blinds.
# (b) Solve the decision with risk-neutral utility.
# (c) Solve it again with CARA utility.
# (d) Ask: how does the decision change with the travel cost, and with the risk aversion?


# ---- D5: Statistical decision theory ----
# Decision theory notes, Chapter 5. Uses: Won, Location
# (a) Use optimize on posterior draws to find the best estimate of theta under quadratic loss.
# (b) Do the same for absolute loss. Compare the two estimates.
# (c) Test theta = 0.5 against theta = 0.6 for the win probability, with different Type I and Type II penalties.
# (d) Find the credibility factor for one location, with the other locations as the prior.




