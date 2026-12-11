library(ggplot2)

MEANHANDS <- 1000

randomSessionLengths <- function(n, mean_len = MEANHANDS, sd_len = mean_len / 3) {
  if (n < 1) stop("n must be at least 1")

  lengths <- c()
  remaining <- n
  repeat {
    x <- round(rnorm(1, mean = mean_len, sd = sd_len))
    if (x < 1) next                       
    if (x >= remaining) {                 
      lengths <- c(lengths, remaining)
      break
    }
    lengths <- c(lengths, x)
    remaining <- remaining - x
  }

  lengths[sample.int(length(lengths))]
}

# winrate in bb/100 is then the mean 
# /var = sd 

simulateVar <- function(winrate, obs_winrate = NA, standard_deviation, n) {
  # if I use Gibbs sampling what I can do is draw data from the multivariate normal dist
  # on given hands the mean of the cash outs should be drawn towards it true win rate
  NUMSIMS <- 100
  
  session_lengths <- replicate(NUMSIMS, randomSessionLengths(n), simplify = FALSE)
  
  # Per-session bivariate normal for (hands H, profit P), with winrate and
  # standard_deviation in bb/100. Given H: E[P|H] = winrate*H/100, Var(P|H) = sd^2*H/100.

  # hands section
  mean_hands <- MEANHANDS
  sd_hands <- MEANHANDS/3
  var_hands <- sd_hands^2

  # profit section (law of total variance)
  mean_win <- winrate * mean_hands / 100
  var_win <- standard_deviation^2 * mean_hands / 100 + (winrate / 100)^2 * var_hands
  sd_win <- sqrt(var_win)

  # Cov(H, P) = Cov(H, E[P|H]) = (winrate/100) * Var(H)
  cov_hands_win <- (winrate / 100) * var_hands

  mean_vect <- c(mean_hands, mean_win)
  cov_mat <- matrix(c(var_hands,     cov_hands_win,
                      cov_hands_win, var_win),
                    nrow = 2, byrow = TRUE,
                    dimnames = list(c("hands", "win"), c("hands", "win")))

  # Conditional distribution of profit given hands under the bivariate normal:
  #   P | H = h  ~  N(mean_win + cov/var_hands * (h - mean_hands),  var_win - cov^2/var_hands)
  cond_slope <- cov_hands_win / var_hands
  cond_sd <- sqrt(var_win - cov_hands_win^2 / var_hands)

  # For each run, draw a profit for every simulated session, then accumulate.
  # Each run starts with a (0, 0) row so the lines begin at the origin.
  runs <- lapply(seq_len(NUMSIMS), function(i) {
    hands <- session_lengths[[i]]
    profit <- rnorm(length(hands),
                    mean = mean_win + cond_slope * (hands - mean_hands),
                    sd = cond_sd)
    data.frame(run = i,
               session = 0:length(hands),
               hands = c(0, hands),
               profit = c(0, profit),
               cum_hands = c(0, cumsum(hands)),
               cum_profit = c(0, cumsum(profit)))
  })
  plot_data <- do.call(rbind, runs)

  # Every run ends at n hands, so the best/worst winrate is the highest/lowest final profit
  final_profit <- sapply(runs, function(r) r$cum_profit[nrow(r)])
  best_run <- which.max(final_profit)
  worst_run <- which.min(final_profit)

  # Random colour for every run; best and worst are overridden
  run_colours <- hcl(h = runif(NUMSIMS, 0, 360), c = 50, l = 70)
  run_colours[best_run] <- "green4"
  run_colours[worst_run] <- "red"
  names(run_colours) <- seq_len(NUMSIMS)

  plot_data$run <- factor(plot_data$run, levels = seq_len(NUMSIMS))
  highlight <- plot_data$run %in% c(best_run, worst_run)

  p <- ggplot(plot_data, aes(x = cum_hands, y = cum_profit, group = run, colour = run)) +
    geom_line(data = plot_data[!highlight, ], linewidth = 0.4, alpha = 0.7) +
    # best and worst drawn last so they sit on top
    geom_line(data = plot_data[highlight, ], linewidth = 1.4) +
    scale_colour_manual(values = run_colours, guide = "none") +
    geom_hline(yintercept = 0, colour = "grey40") +
    labs(x = "Hands", y = "Profit (bb)",
         title = paste0(NUMSIMS, " simulated runs of ", n, " hands at ", winrate, " bb/100")) +
    theme_minimal()

  # Observed winrate line. obs_winrate is in bb/100, so profit = obs_winrate * hands / 100
  if (!is.null(obs_winrate) && !is.na(obs_winrate)) {
    p <- p + geom_abline(slope = obs_winrate / 100, intercept = 0,
                         linetype = "dashed", linewidth = 0.8)
  }

  p
}