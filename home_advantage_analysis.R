###############################################################################
# Was home scoring lower in the Premier League season without fans?
# Bayesian Poisson-Gamma comparison of home goals per match:
#   2020-21 (matches behind closed doors, "NC" = no crowd)
#   2021-22 (full stadiums again,        "C"  = crowd)
# The 2018-19 season (last full pre-COVID season) is used only to centre the prior.
#
# Group project, SDS 207 Bayesian Statistics (Group 01).
# Requirements: base R only (R >= 4.0). No add-on packages.
# Run from this project folder:   Rscript home_advantage_analysis.R
# Output: printed tables and figures/fig1_eda.png ... figures/fig4_ppc.png
###############################################################################

set.seed(2026)
data_file <- "data/premier_league_2018-2022.csv"
dir.create("figures", showWarnings = FALSE)

## ---------------------------------------------------------------------------
## 0. Build the analysis file (only needed once)
##    Raw season files come from football-data.co.uk:
##    mmz4281/1819/E0.csv, mmz4281/2021/E0.csv, mmz4281/2122/E0.csv,
##    saved as data/E0_1819.csv, data/E0_2021.csv, data/E0_2122.csv.
##    The ready-made analysis file is already in data/, so this step is skipped.
## ---------------------------------------------------------------------------
if (!file.exists(data_file)) {
  raw_files <- c("2018-19" = "data/E0_1819.csv",
                 "2020-21" = "data/E0_2021.csv",
                 "2021-22" = "data/E0_2122.csv")
  dat <- do.call(rbind, lapply(names(raw_files), function(season) {
    d <- read.csv(raw_files[season], stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    d <- d[!is.na(d$FTHG) & d$HomeTeam != "", ]          # drop empty rows
    # Dates are dd/mm/yyyy in newer files and dd/mm/yy in older ones
    match_date <- as.Date(d$Date, format = "%d/%m/%Y")
    if (anyNA(match_date) || any(as.numeric(format(match_date, "%Y")) < 1000, na.rm = TRUE))
      match_date <- as.Date(d$Date, format = "%d/%m/%y")
    data.frame(Season = season, Date = as.character(match_date),
               HomeTeam = d$HomeTeam, AwayTeam = d$AwayTeam,
               FTHG = d$FTHG, FTAG = d$FTAG, FTR = d$FTR)
  }))

  # 2020-21 home matches that were allowed 2,000-10,000 fans (Dec 2020 - Jan 2021
  # and the last two rounds in May 2021), written as "date|home team"
  limited_crowd <- c(
    "2020-12-05|West Ham", "2020-12-05|Chelsea", "2020-12-06|Tottenham", "2020-12-06|Liverpool",
    "2020-12-07|Brighton", "2020-12-12|Everton", "2020-12-13|Southampton", "2020-12-13|Crystal Palace",
    "2020-12-13|Fulham", "2020-12-13|Arsenal", "2020-12-16|Arsenal", "2020-12-16|Fulham",
    "2020-12-16|Liverpool", "2020-12-16|West Ham", "2020-12-19|Crystal Palace", "2020-12-19|Southampton",
    "2020-12-19|Everton", "2020-12-20|Brighton", "2020-12-20|Tottenham", "2020-12-21|Chelsea",
    "2020-12-26|Fulham", "2020-12-26|Arsenal", "2020-12-27|West Ham", "2020-12-27|Liverpool",
    "2020-12-28|Crystal Palace", "2020-12-28|Chelsea", "2020-12-29|Brighton", "2020-12-29|Southampton",
    "2021-01-01|Everton", "2021-01-02|Tottenham", "2021-01-02|Crystal Palace", "2021-01-02|Brighton",
    "2021-01-03|Chelsea", "2021-01-04|Southampton", "2021-05-18|Man United", "2021-05-18|Southampton",
    "2021-05-18|Brighton", "2021-05-18|Chelsea", "2021-05-19|Everton", "2021-05-19|Newcastle",
    "2021-05-19|Tottenham", "2021-05-19|Crystal Palace", "2021-05-19|Burnley", "2021-05-19|West Brom",
    "2021-05-23|Arsenal", "2021-05-23|Aston Villa", "2021-05-23|Fulham", "2021-05-23|Leeds",
    "2021-05-23|Leicester", "2021-05-23|Liverpool", "2021-05-23|Man City", "2021-05-23|Sheffield United",
    "2021-05-23|West Ham", "2021-05-23|Wolves")
  dat$Crowd <- ifelse(dat$Season == "2020-21",
                      ifelse(paste(dat$Date, dat$HomeTeam, sep = "|") %in% limited_crowd,
                             "Limited", "Empty"),
                      "Full")
  dat$Role <- c("2018-19" = "Prior", "2020-21" = "NC", "2021-22" = "C")[dat$Season]
  # Clubs that played in the Premier League in both compared seasons
  clubs_both <- intersect(unique(dat$HomeTeam[dat$Role == "NC"]),
                          unique(dat$HomeTeam[dat$Role == "C"]))
  dat$BothSeasons <- dat$HomeTeam %in% clubs_both & dat$AwayTeam %in% clubs_both
  write.csv(dat, data_file, row.names = FALSE)
}

## ---------------------------------------------------------------------------
## 1. Load and check the data
##    One row = one league match. FTHG = full-time home goals (the outcome).
## ---------------------------------------------------------------------------
dat <- read.csv(data_file, stringsAsFactors = FALSE)
clubs_both <- intersect(unique(dat$HomeTeam[dat$Role == "NC"]),
                        unique(dat$HomeTeam[dat$Role == "C"]))
stopifnot(sum(dat$Crowd == "Limited") == 54,       # 54 limited-crowd games
          all(table(dat$Role) == 380),             # 380 matches per season
          !anyNA(dat$FTHG),                        # no missing goals
          all(dat$FTHG >= 0),
          all(dat$FTHG == round(dat$FTHG)))        # whole numbers
print(table(dat$Season, dat$Crowd))
cat("Clubs in both NC and C seasons:", length(clubs_both), "\n")

## ---------------------------------------------------------------------------
## 2. Exploratory summary per season
##    VMR = variance / mean (Poisson assumes VMR = 1); P0 = share of 0 home goals
## ---------------------------------------------------------------------------
roles <- c("NC", "C")
season_summary <- do.call(rbind, lapply(c("Prior", roles), function(r) {
  goals <- dat$FTHG[dat$Role == r]
  data.frame(Role = r, Season = dat$Season[dat$Role == r][1], n = length(goals),
             S = sum(goals), Mean = mean(goals), Var = var(goals),
             VMR = var(goals) / mean(goals), P0 = mean(goals == 0),
             HomeWin = mean(dat$FTR[dat$Role == r] == "H"))
}))
print(season_summary, digits = 3)

## ---------------------------------------------------------------------------
## 3. Model and priors
##    Y_i | lambda ~ Poisson(lambda)  (home goals in match i)
##    lambda ~ Gamma(alpha, beta)     (beta is a RATE: mean = alpha / beta)
##    Posterior: lambda | y ~ Gamma(alpha + S, beta + n), S = total home goals
##    Both priors are centred on the 2018-19 mean; the same prior is used for
##    both seasons, so the prior is neutral about the crowd effect.
## ---------------------------------------------------------------------------
n_matches  <- c(NC = sum(dat$Role == "NC"), C = sum(dat$Role == "C"))
home_goals <- c(NC = sum(dat$FTHG[dat$Role == "NC"]), C = sum(dat$FTHG[dat$Role == "C"]))
prior_mean <- mean(dat$FTHG[dat$Role == "Prior"])
priors <- list(Main = c(a = prior_mean * 38, b = 38),   # worth 38 matches
               Weak = c(a = prior_mean * 1,  b = 1))    # worth 1 match

prior_table <- t(sapply(priors, function(p) c(
  alpha = p[["a"]], beta = p[["b"]], mean = p[["a"]] / p[["b"]],
  sd = sqrt(p[["a"]]) / p[["b"]],
  lo = qgamma(0.025, p[["a"]], rate = p[["b"]]),
  hi = qgamma(0.975, p[["a"]], rate = p[["b"]]))))
print(round(prior_table, 3))

# Prior predictive check: is a match with 8+ home goals plausible but rare?
lambda_prior <- rgamma(1e5, priors$Weak[["a"]], rate = priors$Weak[["b"]])
cat("Weak prior predictive P(Y >= 8) =", round(mean(rpois(1e5, lambda_prior) >= 8), 3), "\n")

# What each prior says about the difference delta = lambda_C - lambda_NC
for (k in names(priors)) {
  prior_NC <- rgamma(1e5, priors[[k]][["a"]], rate = priors[[k]][["b"]])
  prior_C  <- rgamma(1e5, priors[[k]][["a"]], rate = priors[[k]][["b"]])
  prior_delta <- prior_C - prior_NC
  cat("Prior", k, ": P(lambda_NC < lambda_C) =", round(mean(prior_NC < prior_C), 3),
      " prior delta mean =", round(mean(prior_delta), 3), " SD =", round(sd(prior_delta), 3),
      " 95% =", round(quantile(prior_delta, c(.025, .975)), 3), "\n")
}

## ---------------------------------------------------------------------------
## 4. Posterior: exact Gamma posteriors + Monte Carlo draws for delta
##    phi > 1 inflates uncertainty for overdispersion (used in Section 5)
## ---------------------------------------------------------------------------
n_draws <- 1e5
fit_posterior <- function(prior, n, S, phi = c(NC = 1, C = 1)) {
  alpha_post <- prior[["a"]] + S / phi
  beta_post  <- prior[["b"]] + n / phi
  draws_NC <- rgamma(n_draws, alpha_post["NC"], rate = beta_post["NC"])
  draws_C  <- rgamma(n_draws, alpha_post["C"],  rate = beta_post["C"])
  delta <- draws_C - draws_NC
  summary_table <- rbind(
    lambda_NC = c(alpha_post["NC"] / beta_post["NC"],
                  qgamma(c(.025, .975), alpha_post["NC"], rate = beta_post["NC"])),
    lambda_C  = c(alpha_post["C"] / beta_post["C"],
                  qgamma(c(.025, .975), alpha_post["C"], rate = beta_post["C"])),
    delta     = c(mean(delta), quantile(delta, c(.025, .975))))
  colnames(summary_table) <- c("mean", "lo", "hi")
  p_lower <- mean(draws_NC < draws_C)              # P(lambda_NC < lambda_C | y)
  list(a = alpha_post, b = beta_post, tab = summary_table, P = p_lower,
       se = sqrt(p_lower * (1 - p_lower) / n_draws),  # Monte Carlo standard error
       lNC = draws_NC, lC = draws_C, d = delta)
}

results <- lapply(priors, fit_posterior, n = n_matches, S = home_goals)
for (k in names(results)) {
  cat("\nPrior:", k, "\n")
  print(rbind(alpha_post = results[[k]]$a, beta_post = results[[k]]$b))
  print(round(results[[k]]$tab, 4))
  cat("P(lambda_NC < lambda_C | y) =", round(results[[k]]$P, 4),
      " MC s.e. =", round(results[[k]]$se, 4), "\n")
  cat("P(delta > 0.1 | y) =", round(mean(results[[k]]$d > 0.1), 4), "\n")
}

# Check the Monte Carlo answers against exact formulas, and report the ratio
for (k in names(results)) {
  r <- results[[k]]
  var_NC <- r$a["NC"] / r$b["NC"]^2
  var_C  <- r$a["C"]  / r$b["C"]^2
  ratio  <- r$lC / r$lNC
  cat("\nPrior:", k, "\n")
  cat("Exact E(delta) =", round(r$a["C"] / r$b["C"] - r$a["NC"] / r$b["NC"], 4),
      " MC =", round(mean(r$d), 4), "\n")
  cat("Exact SD(delta) =", round(sqrt(var_NC + var_C), 4), " MC =", round(sd(r$d), 4), "\n")
  cat("Ratio lambda_C/lambda_NC: mean =", round(mean(ratio), 4),
      " 95% CrI =", round(quantile(ratio, c(.025, .975)), 4), "\n")
  cat("Ratio of posterior means =",
      round((r$a["C"] / r$b["C"]) / (r$a["NC"] / r$b["NC"]), 4), "\n")
  cat("P(ratio > 1.05 | y) =", round(mean(ratio > 1.05), 4), "\n")
}

## ---------------------------------------------------------------------------
## 5. Sensitivity analysis
## ---------------------------------------------------------------------------
subset_totals <- function(rows) {
  g <- dat[rows, ]
  list(n = c(NC = sum(g$Role == "NC"), C = sum(g$Role == "C")),
       S = c(NC = sum(g$FTHG[g$Role == "NC"]), C = sum(g$FTHG[g$Role == "C"])))
}
no_limited <- subset_totals(dat$Role %in% roles & dat$Crowd != "Limited")
same_clubs <- subset_totals(dat$Role %in% roles & dat$BothSeasons)
phi <- pmax(1, season_summary$VMR[match(roles, season_summary$Role)])  # overdispersion factor
names(phi) <- roles

sensitivity <- list(
  `Main prior`                = results$Main,
  `Weak prior`                = results$Weak,
  `Excl. limited-crowd games` = fit_posterior(priors$Main, no_limited$n, no_limited$S),
  `Teams in both seasons`     = fit_posterior(priors$Main, same_clubs$n, same_clubs$S),
  `Overdispersion adj.`       = fit_posterior(priors$Main, n_matches, home_goals, phi))

sensitivity_table <- do.call(rbind, lapply(names(sensitivity), function(k) {
  r <- sensitivity[[k]]
  data.frame(Analysis  = k,
             lambda_NC = sprintf("%.3f (%.3f, %.3f)", r$tab[1, 1], r$tab[1, 2], r$tab[1, 3]),
             lambda_C  = sprintf("%.3f (%.3f, %.3f)", r$tab[2, 1], r$tab[2, 2], r$tab[2, 3]),
             delta     = sprintf("%.3f (%.3f, %.3f)", r$tab[3, 1], r$tab[3, 2], r$tab[3, 3]),
             P = round(r$P, 4))
}))
print(sensitivity_table, row.names = FALSE)
cat("phi used:", round(phi, 3), "\n")

## ---------------------------------------------------------------------------
## 6. Posterior predictive check: simulate 4,000 replicate seasons and compare
##    the counts of 0, 1, 2, 3+ home goals and the variance/mean ratio
## ---------------------------------------------------------------------------
n_reps <- 4000
ppc <- lapply(c(NC = "NC", C = "C"), function(s) {
  lambda <- if (s == "NC") results$Main$lNC[1:n_reps] else results$Main$lC[1:n_reps]
  observed <- dat$FTHG[dat$Role == s]
  replicated <- matrix(rpois(n_reps * n_matches[s], rep(lambda, each = n_matches[s])),
                       nrow = n_reps, byrow = TRUE)
  count_0_to_3 <- function(z) tabulate(pmin(z, 3) + 1, 4)   # counts of 0, 1, 2, 3+
  rep_counts <- t(apply(replicated, 1, count_0_to_3))
  vmr_rep <- apply(replicated, 1, var) / rowMeans(replicated)
  vmr_obs <- var(observed) / mean(observed)
  list(obs = count_0_to_3(observed), mean = colMeans(rep_counts),
       lo = apply(rep_counts, 2, quantile, .025), hi = apply(rep_counts, 2, quantile, .975),
       vmr_rep = vmr_rep, vmr_obs = vmr_obs, vmr_p = mean(vmr_rep >= vmr_obs))
})
for (s in names(ppc)) {
  cat("\nPPC", s, "\n")
  ppc_table <- with(ppc[[s]], rbind(observed = obs, predicted = mean, lo = lo, hi = hi))
  colnames(ppc_table) <- c("0", "1", "2", "3+")
  print(round(ppc_table, 1))
  cat("Variance/mean: observed", round(ppc[[s]]$vmr_obs, 3),
      " posterior predictive p =", ppc[[s]]$vmr_p, "\n")
}

## ---------------------------------------------------------------------------
## 7. Figures
## ---------------------------------------------------------------------------
col_NC <- "#d1495b"
col_C  <- "#2a6f97"
labels <- c(NC = "2020-21 (no crowd)", C = "2021-22 (crowd)")

# Figure 1: distribution of home goals, and the same clubs in both seasons
png("figures/fig1_eda.png", width = 2200, height = 800, res = 220)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2, 1))
goal_shares <- sapply(roles, function(s) tabulate(pmin(dat$FTHG[dat$Role == s], 6) + 1, 7) / 380)
prior_shares <- tabulate(pmin(dat$FTHG[dat$Role == "Prior"], 6) + 1, 7) / 380
bar_x <- barplot(t(goal_shares), beside = TRUE, col = c(col_NC, col_C), names.arg = c(0:5, "6+"),
                 ylim = c(0, .42), xlab = "Home goals in a match", ylab = "Proportion of matches",
                 main = "(a) Home goals per match", cex.main = .9)
points(colMeans(bar_x), prior_shares, pch = 21, bg = "white", type = "b", lty = 2)
legend("topright", c(labels, "2018-19 (prior season)"), fill = c(col_NC, col_C, NA),
       border = c(1, 1, NA), pch = c(NA, NA, 21), lty = c(NA, NA, 2), bty = "n", cex = .8)
club_means <- sapply(roles, function(s) sapply(sort(clubs_both), function(t)
  mean(dat$FTHG[dat$Role == s & dat$HomeTeam == t])))
matplot(t(club_means), type = "l", lty = 1, col = "grey60", xaxt = "n", xlim = c(.8, 2.2),
        ylab = "Home goals per home match", xlab = "",
        main = sprintf("(b) %d teams in both seasons", length(clubs_both)), cex.main = .9)
points(rep(1, nrow(club_means)), club_means[, 1], pch = 19, col = col_NC)
points(rep(2, nrow(club_means)), club_means[, 2], pch = 19, col = col_C)
lines(1:2, colMeans(club_means), lwd = 3)
axis(1, 1:2, labels)
dev.off()
cat("\nTeams scoring more home goals per match in C than NC:",
    sum(club_means[, 2] > club_means[, 1]), "of", nrow(club_means), "\n")

# Figure 2: posterior distributions and the posterior of delta
png("figures/fig2_posterior.png", width = 2400, height = 800, res = 220)
par(mfrow = c(1, 3), mar = c(4.2, 4.2, 2, 1))
grid <- seq(1, 2, length.out = 600)
main_fit <- results$Main
weak_fit <- results$Weak
plot(grid, dgamma(grid, main_fit$a["NC"], rate = main_fit$b["NC"]), type = "l", col = col_NC, lwd = 2,
     ylim = c(0, 7.5), xlab = expression(lambda ~ "(home goals per match)"), ylab = "Density",
     main = "(a) Posteriors, main prior", cex.main = .95)
lines(grid, dgamma(grid, main_fit$a["C"], rate = main_fit$b["C"]), col = col_C, lwd = 2)
lines(grid, dgamma(grid, priors$Main[["a"]], rate = priors$Main[["b"]]), lty = 3)
legend("topright", c(labels, "Prior"), col = c(col_NC, col_C, 1), lty = c(1, 1, 3),
       lwd = c(2, 2, 1), bty = "n", cex = .8)
plot(grid, dgamma(grid, main_fit$a["NC"], rate = main_fit$b["NC"]), type = "l", col = col_NC, lwd = 2,
     ylim = c(0, 7.5), xlab = expression(lambda ~ "(home goals per match)"), ylab = "Density",
     main = "(b) Main (solid) vs weak (dashed)", cex.main = .95)
lines(grid, dgamma(grid, main_fit$a["C"], rate = main_fit$b["C"]), col = col_C, lwd = 2)
lines(grid, dgamma(grid, weak_fit$a["NC"], rate = weak_fit$b["NC"]), col = col_NC, lwd = 2, lty = 2)
lines(grid, dgamma(grid, weak_fit$a["C"], rate = weak_fit$b["C"]), col = col_C, lwd = 2, lty = 2)
hist(main_fit$d, breaks = 100, freq = FALSE, col = "grey70", border = NA,
     xlab = expression(delta == lambda[C] - lambda[NC] ~ "(home goals per match)"),
     main = sprintf("(c) P(lambda_NC < lambda_C | y) = %.3f", main_fit$P), cex.main = .95)
abline(v = main_fit$tab["delta", c("lo", "hi")], lwd = 1.5)   # 95% credible interval
abline(v = 0, lty = 3)
dev.off()

# Figure 3: sensitivity of delta to prior and data choices
png("figures/fig3_sensitivity.png", width = 1800, height = 850, res = 220)
par(mar = c(4.2, 13, 2, 1))
analysis_names <- names(sensitivity)
y_pos <- rev(seq_along(analysis_names))
plot(NA, xlim = c(-.25, .6), ylim = c(.5, length(analysis_names) + .5), yaxt = "n", ylab = "",
     xlab = expression(delta ~ "(home goals per match; mean and 95% CrI)"),
     main = "Sensitivity of the difference in home scoring rate", cex.main = .95)
axis(2, y_pos, analysis_names, las = 1, cex.axis = .85)
abline(v = 0, lty = 3)
for (i in seq_along(analysis_names)) {
  v <- sensitivity[[i]]$tab["delta", ]
  segments(v["lo"], y_pos[i], v["hi"], y_pos[i], lwd = 2)
  points(v["mean"], y_pos[i], pch = 19)
  text(.5, y_pos[i], sprintf("P=%.3f", sensitivity[[i]]$P), cex = .75)
}
dev.off()

# Figure 4: posterior predictive check
png("figures/fig4_ppc.png", width = 2400, height = 800, res = 220)
par(mfrow = c(1, 3), mar = c(4.2, 4.2, 2, 1))
for (j in 1:2) {
  s <- roles[j]
  pp <- ppc[[s]]
  bar_x <- barplot(pp$obs, names.arg = c(0:2, "3+"), col = adjustcolor(c(col_NC, col_C)[j], .6),
                   ylim = c(0, 170), xlab = "Home goals in a match", ylab = "Number of matches",
                   main = paste0("(", letters[j], ") ", labels[s], ": observed vs predicted"),
                   cex.main = .95)
  arrows(bar_x, pp$lo, bar_x, pp$hi, angle = 90, code = 3, length = .03)   # 95% predictive range
  points(bar_x, pp$mean, pch = 19)                                         # predicted mean
}
plot(density(ppc$NC$vmr_rep), col = col_NC, lwd = 2, xlim = c(.75, 1.4),
     xlab = "Variance / mean of home goals", main = "(c) Overdispersion check", cex.main = .95)
lines(density(ppc$C$vmr_rep), col = col_C, lwd = 2)
abline(v = ppc$NC$vmr_obs, col = col_NC, lty = 2, lwd = 2)
abline(v = ppc$C$vmr_obs,  col = col_C,  lty = 2, lwd = 2)
legend("topright", c("Replicated", "Observed"), lty = c(1, 2), lwd = 2, bty = "n", cex = .8)
dev.off()

sessionInfo()
