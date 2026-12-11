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
  # Hues spread evenly round the wheel (not random, so no near-duplicates),
  # saturated and darker so they stand out from the blue CI bands, with
  # alternating lightness, then shuffled so neighbouring runs differ
  hues <- seq(0, 360, length.out = NUMSIMS + 1)[-1]
  light <- rep(c(35, 55, 45), length.out = NUMSIMS)
  run_colours <- hcl(h = hues, c = 85, l = light)[sample.int(NUMSIMS)]
  run_colours[best_run] <- "green4"
  run_colours[worst_run] <- "red"
  names(run_colours) <- seq_len(NUMSIMS)

  plot_data$run <- factor(plot_data$run, levels = seq_len(NUMSIMS))

  # Return the simulation only; plotVarSim() draws it, so view options can
  # change without re-simulating
  list(plot_data   = plot_data,
       run_colours = run_colours,
       best_run    = best_run,
       worst_run   = worst_run,
       mean_vect   = mean_vect,
       cov_mat     = cov_mat,
       winrate     = winrate,
       obs_winrate = obs_winrate,
       n           = n,
       NUMSIMS     = NUMSIMS)
}

# Confidence bands from the bivariate normal, using Mahalanobis distance.
# After k sessions the cumulative (hands, profit) ~ N(k*mu, k*Sigma), so the
# level-a region is the ellipse (x - k*mu)' (k*Sigma)^-1 (x - k*mu) <= qchisq(a, 2).
# At a fixed hands value h, that ellipse spans
#   k*mu_P + beta*(h - k*mu_H) +/- sqrt(k * var_{P|H} * (r^2 - (h - k*mu_H)^2 / (k*var_H)))
# The band is the envelope (max/min over k) of all these ellipses.
ciBands <- function(mean_vect, cov_mat, n, levels = c(0.25, 0.50, 0.75, 0.95),
                    n_hands = 300, n_k = 400) {
  mu_h <- mean_vect[1]
  mu_p <- mean_vect[2]
  var_h <- cov_mat[1, 1]
  beta <- cov_mat[1, 2] / var_h
  cond_var <- cov_mat[2, 2] - cov_mat[1, 2]^2 / var_h

  h <- seq(0, n, length.out = n_hands)
  k <- seq(1e-3, n / mu_h * 1.5 + 3, length.out = n_k)
  H <- matrix(h, nrow = n_hands, ncol = n_k)
  K <- matrix(k, nrow = n_hands, ncol = n_k, byrow = TRUE)
  dH <- H - K * mu_h
  centre <- K * mu_p + beta * dH
  dist_h <- dH^2 / (K * var_h)   # hands part of the Mahalanobis distance

  bands <- lapply(levels, function(a) {
    r2 <- qchisq(a, df = 2)
    arg <- r2 - dist_h
    half <- sqrt(K * cond_var * pmax(arg, 0))
    upper <- ifelse(arg >= 0, centre + half, -Inf)
    lower <- ifelse(arg >= 0, centre - half,  Inf)
    data.frame(hands = h,
               ymin = apply(lower, 1, min),
               ymax = apply(upper, 1, max),
               level = a)
  })
  bands <- do.call(rbind, bands)
  bands[is.finite(bands$ymin) & is.finite(bands$ymax), ]
}

plotVarSim <- function(sim, show_lines = TRUE, show_ci = TRUE, show_obs = TRUE) {
  plot_data <- sim$plot_data
  highlight <- plot_data$run %in% c(sim$best_run, sim$worst_run)

  p <- ggplot(plot_data, aes(x = cum_hands, y = cum_profit))

  # CI bands sit underneath everything; widest level drawn first
  if (show_ci) {
    bands <- ciBands(sim$mean_vect, sim$cov_mat, sim$n)
    lvls <- sort(unique(bands$level), decreasing = TRUE)
    bands$level <- factor(paste0(round(bands$level * 100), "%"),
                          levels = paste0(round(lvls * 100), "%"))
    fills <- colorRampPalette(c("#e6eef8", "#7fa3d1"))(length(lvls))
    names(fills) <- levels(bands$level)
    p <- p +
      geom_ribbon(data = bands,
                  aes(x = hands, ymin = ymin, ymax = ymax, fill = level),
                  inherit.aes = FALSE) +
      scale_fill_manual(values = fills, name = "Confidence level")
  }

  p <- p + geom_hline(yintercept = 0, colour = "grey40")

  if (show_lines) {
    p <- p +
      geom_line(data = plot_data[!highlight, ],
                aes(group = run, colour = run), linewidth = 0.5, alpha = 0.75) +
      # best and worst drawn last so they sit on top, with a white outline
      # to lift them off the other runs
      geom_line(data = plot_data[highlight, ], aes(group = run),
                colour = "white", linewidth = 3.2) +
      geom_line(data = plot_data[highlight, ],
                aes(group = run, colour = run), linewidth = 1.9) +
      scale_colour_manual(values = sim$run_colours, guide = "none")
  }

  # Observed winrate line. obs_winrate is in bb/100, so profit = obs_winrate * hands / 100
  obs <- sim$obs_winrate
  if (show_obs && !is.null(obs) && !is.na(obs)) {
    p <- p + geom_abline(slope = obs / 100, intercept = 0,
                         linetype = "dashed", linewidth = 1, colour = "black")
  }

  p +
    labs(x = "Hands", y = "Profit (bb)",
         title = paste0(sim$NUMSIMS, " simulated runs of ", sim$n,
                        " hands at ", sim$winrate, " bb/100")) +
    theme_minimal() +
    theme(legend.position = "bottom")
}
