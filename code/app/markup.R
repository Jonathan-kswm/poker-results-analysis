library(ggplot2)

# winrate and sd are in BB/100, total_stake is in BB
markupBB <- function(winrate, hands_in_deal, total_stake, sd = NA, sample_hands = NA){
  # winrate is per 100 hands, so divide the hands in the deal by 100
  markup <- 1 + ((winrate * hands_in_deal / 100) / total_stake)
  # standard error of the winrate (BB/100), only if both optional values are given
  SE <- NA
  if (!is.na(sd) && !is.na(sample_hands)){
    SE <- sd / sqrt(sample_hands / 100)
  }
  list(markup = markup, SE = SE)
}

# Bar chart of the price for buying each share of the total stake.
# unit is "BB" or "\u00a3" and must match the unit of total_stake.
# Main bar plus a second colour on top: the markup, or the discount if markup < 1.
plotMarkup <- function(markup, total_stake, unit = "BB",
                       shares = c(0.10, 0.25, 0.50, 0.75, 1)){
  face <- shares * total_stake
  price <- face * markup
  share_labels <- paste0(shares * 100, "%")

  discounted <- markup < 1
  main_label <- if (discounted) "Price paid" else "Share of stake"
  top_label <- if (discounted) "Discount" else "Markup"

  # ggplot stacks the first level on top
  parts <- c(top_label, main_label)
  plot_data <- data.frame(
    share = factor(rep(share_labels, 2), levels = share_labels),
    part = factor(rep(c(main_label, top_label), each = length(shares)), levels = parts),
    amount = c(pmin(face, price), abs(price - face))
  )
  if (markup == 1) plot_data <- plot_data[plot_data$part == main_label, ]

  # The axis is marked at the exact price of each bar
  price_labels <- vapply(price, function(x) {
    x <- round(x, 2)
    pence <- unit == "\u00a3" && x != round(x)   # \u00a327.50, not \u00a327.5
    format(x, big.mark = ",", nsmall = if (pence) 2 else 0, scientific = FALSE)
  }, character(1))
  if (unit == "\u00a3") price_labels <- paste0(unit, price_labels)

  ggplot(plot_data, aes(x = share, y = amount, fill = part)) +
    geom_col(width = 0.7) +
    scale_fill_manual(values = c("Share of stake" = "#337ab7", "Price paid" = "#337ab7",
                                 "Markup" = "#f0862e", "Discount" = "grey75"),
                      breaks = rev(parts), name = NULL) +
    scale_y_continuous(breaks = price, labels = price_labels, minor_breaks = NULL,
                       expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Share of total stake bought", y = paste0("Price paid (", unit, ")")) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom", panel.grid.major.x = element_blank())
}

# ---- Cash (pounds and hours) ----
# All money is in pounds and all time is in hours. Base R only.

# Stops unless x is a single finite number within the limits
checkNumber <- function(x, name, lower = -Inf, upper = Inf, above_lower = FALSE){
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x)) {
    stop(name, " must be a single number (not NA or infinite).", call. = FALSE)
  }
  if (above_lower && x <= lower) {
    stop(name, " must be more than ", lower, ".", call. = FALSE)
  }
  if (x < lower || x > upper) {
    if (is.finite(upper)) stop(name, " must be from ", lower, " to ", upper, ".", call. = FALSE)
    stop(name, " must be at least ", lower, ".", call. = FALSE)
  }
}

# Markup from summary figures.
#   mu             winrate (pounds per hour)
#   sigma          standard deviation for one hour of play (pounds)
#   total_hours    hours of play that mu and sigma were estimated from
#   deal_hours     hours in the deal
#   total_stake    all money that plays: player's plus investor's (pounds)
#   investor_share fraction sold, 0 to 1
#   edge_split     fraction of the expected edge the player keeps in the price, 0 to 1
# mu, sigma and total_hours must come from one game type only (see markupCash).
# Returns a named list; investor_price holds the price at each of the three markups.
markupCashFromStats <- function(mu, sigma, total_hours, deal_hours, total_stake,
                                investor_share = 0.5, edge_split = 0.5){
  checkNumber(mu, "mu")
  checkNumber(sigma, "sigma", lower = 0)
  checkNumber(total_hours, "total_hours", lower = 0, above_lower = TRUE)
  checkNumber(deal_hours, "deal_hours", lower = 0, above_lower = TRUE)
  checkNumber(total_stake, "total_stake", lower = 0, above_lower = TRUE)
  checkNumber(investor_share, "investor_share", lower = 0, upper = 1)
  checkNumber(edge_split, "edge_split", lower = 0, upper = 1)

  se <- sigma / sqrt(total_hours)
  breakeven_markup <- 1 + mu * deal_hours / total_stake
  shared_markup <- 1 + edge_split * (breakeven_markup - 1)
  careful_markup <- 1 + (mu - se) * deal_hours / total_stake

  # mu <= 0 nearly always puts careful_markup below 1 too, so only warn once
  if (mu <= 0) {
    warning("mu is 0 or less: these results show no edge to charge markup for.", call. = FALSE)
  } else if (careful_markup < 1) {
    warning("careful_markup is below 1: the edge is smaller than its standard error.", call. = FALSE)
  }

  markups <- c(breakeven = breakeven_markup, shared = shared_markup, careful = careful_markup)
  list(mu = mu,
       sigma = sigma,
       se = se,
       breakeven_markup = breakeven_markup,
       shared_markup = shared_markup,
       careful_markup = careful_markup,
       investor_price = investor_share * total_stake * markups,
       total_hours = total_hours)
}

# Markup from session results.
#   sessions  data frame with columns profit (pounds) and hours (more than 0)
# The other arguments are described above markupCashFromStats().
#
# IMPORTANT: each call must use sessions from ONE game type only. Do not mix
# blind structures (e.g. 1/2 and 2/5): winrate and swings in pounds differ
# between them, so a pooled mu and sigma would describe neither game.
# Filter the sessions first and call this once per game type.
markupCash <- function(sessions, deal_hours, total_stake,
                       investor_share = 0.5, edge_split = 0.5){
  if (!is.data.frame(sessions)) stop("sessions must be a data frame.", call. = FALSE)
  missing_cols <- setdiff(c("profit", "hours"), names(sessions))
  if (length(missing_cols) > 0) {
    stop("sessions is missing column(s): ", paste(missing_cols, collapse = ", "), ".", call. = FALSE)
  }
  if (nrow(sessions) == 0) stop("sessions has no rows.", call. = FALSE)

  profit <- sessions$profit
  hours <- sessions$hours
  if (anyNA(profit) || anyNA(hours)) {
    stop("sessions has NA values in profit or hours.", call. = FALSE)
  }
  if (!is.numeric(profit) || !is.numeric(hours) || !all(is.finite(c(profit, hours)))) {
    stop("profit and hours must be finite numbers.", call. = FALSE)
  }
  if (any(hours <= 0)) stop("All session hours must be more than 0.", call. = FALSE)

  mu <- sum(profit) / sum(hours)
  sigma <- sqrt(mean((profit - mu * hours)^2 / hours))

  result <- markupCashFromStats(mu, sigma, sum(hours), deal_hours, total_stake,
                                investor_share, edge_split)
  c(result, list(n_sessions = nrow(sessions)))
}
