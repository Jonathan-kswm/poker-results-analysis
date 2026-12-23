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

