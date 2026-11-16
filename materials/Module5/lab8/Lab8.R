############################################################
# MA 213 - Lab 8 (Bonus) Starter Code
# Small Samples, Big Swings: Bayes vs. Maximum Likelihood
#
# This file is intentionally a starter, not a solution key. Lines with
# ____ are commented out because you need to fill in the missing pieces
# first. Fill in the blank, uncomment the line, then run it.
############################################################


############################################################
# Question 1. The hitless rookie (frequentist)
############################################################

# A rookie gets 0 hits in his first 12 at-bats.
hits <- 0
n <- 12

# Maximum likelihood estimate of his batting average.
p_hat <- hits / n
p_hat

# 95% Wald confidence interval (the one from Lab 6).
# Fill in the blanks: what goes into the standard error formula?
# SE <- sqrt(____ * (1 - ____) / n)
# CI <- p_hat + c(-1, 1) * qnorm(0.975) * SE
# SE
# CI

# Check the success-failure condition from Lecture 16.
# expected_successes <- n * ____
# expected_successes

# Interpretation:
# - Would you bet that this player will never get a hit?
# - Which condition for this confidence interval is violated?


############################################################
# Question 2. The hitless rookie (Bayesian)
############################################################

# Recall the Beta-Binomial update rule from Lecture 34:
#   prior Beta(a, b) + (x successes in n trials)
#   -> posterior Beta(a + x, b + n - x)

# Part (a): a flat prior, Beta(1, 1).
a <- 1
b <- 1

# Fill in the blanks using the update rule.
# a_post <- a + ____
# b_post <- b + ____

# posterior_mean <- a_post / (a_post + b_post)
# Fill in the probabilities for a central 95% credible interval.
# credible_95 <- qbeta(c(____, ____), a_post, b_post)

# posterior_mean
# credible_95

# Part (b): a prior built from what we know about MLB hitters.
# A typical everyday MLB hitter bats about 0.265.
# We give the prior the same weight as k = 100 at-bats of data.
league_avg <- 0.265
k <- 100

a <- k * league_avg
b <- k * (1 - league_avg)

# Before using a prior, check that it makes sense:
# where does the prior put the middle 95% of batting averages?
qbeta(c(0.025, 0.975), a, b)

# Now update this prior with the rookie's 0 for 12.
# a_post <- a + ____
# b_post <- b + ____
# posterior_mean <- a_post / (a_post + b_post)
# credible_95 <- qbeta(c(0.025, 0.975), a_post, b_post)

# posterior_mean
# credible_95

# Interpretation:
# - Which of the three estimates (MLE, flat prior, league prior) would
#   you bet on? What information does each one use?


############################################################
# Question 3. The 1970 season: first 45 at-bats
############################################################

# Efron & Morris (1975): 18 MLB players, their hits in their first
# 45 at-bats of 1970, and their batting average for the rest of the season.
baseball <- read.csv("baseball_1970.csv")

# For now, only look at these columns. The rest-of-season columns
# are the "sealed envelope" -- don't peek until Question 5!
baseball[, c("player", "team", "hits", "at_bats")]

# The MLE of each player's batting average.
# baseball$mle <- baseball$____ / baseball$____
# baseball[, c("player", "hits", "mle")]

# Interpretation:
# - Who looks like the best hitter? The worst?
# - Make your predictions on the worksheet before moving on.


############################################################
# Question 4. Shrink toward the league average
############################################################

# Use the 18 players' average as the center of the prior.
# league_avg <- mean(baseball$mle)
# league_avg

k <- 100

# a <- k * league_avg
# b <- k * (1 - league_avg)

# Posterior mean for every player at once.
# Fill in the blanks using the update rule. (Hint: this is
# a_post / (a_post + b_post), written out for every player.)
# baseball$bayes <- (a + baseball$____) / (a + b + baseball$____)

# baseball[, c("player", "mle", "bayes")]

# The posterior mean is a weighted average of the player's own data
# and the league average. Fill in the weight on the player's data.
# w <- ____ / (____ + k)
# w

# Check: this should match baseball$bayes exactly.
# w * baseball$mle + (1 - w) * league_avg

# Interpretation:
# - Which way did Clemente's estimate move? Munson's? Why?
# - What does w tell you about how much the data is trusted?


############################################################
# Question 5. Open the envelope
############################################################

# rest_avg is each player's batting average for the REST of 1970
# (hundreds of at-bats). Treat it as the target we were trying to predict.

# How far off was each estimate? Fill in the blanks.
# baseball$mle_error <- abs(baseball$mle - baseball$____)
# baseball$bayes_error <- abs(baseball$bayes - baseball$____)

# Average size of the miss for each method.
# mean(baseball$mle_error)
# mean(baseball$bayes_error)

# For how many players was Bayes closer than the MLE?
# sum(baseball$bayes_error ____ baseball$mle_error)

# Bonus comparison: ignore every player's data and predict the
# league average for everyone.
# mean(abs(league_avg - baseball$rest_avg))

# Run this to draw the "shrinkage plot". Each gray line follows one
# player from his MLE, to his Bayes estimate, to his rest-of-season average.
# plot_shrinkage <- function(baseball) {
#   highlight <- c("Roberto Clemente", "Thurman Munson")
#   hl_col <- c("#2a78d6", "#eb6834")
#   old_par <- par(mar = c(4.5, 10, 1, 1))
#   plot(NULL, xlim = c(0.14, 0.41), ylim = c(0.7, 3.3), yaxt = "n",
#        xlab = "Batting average", ylab = "", bty = "n")
#   axis(2, at = 3:1, las = 1, tick = FALSE,
#        labels = c("First 45 (MLE)", "Bayes (k = 100)", "Rest of season"))
#   abline(v = mean(baseball$mle), lty = 3, col = "gray60")
#   segments(baseball$mle, 3, baseball$bayes, 2, col = "gray75", lwd = 1.5)
#   segments(baseball$bayes, 2, baseball$rest_avg, 1, col = "gray75", lwd = 1.5)
#   points(c(baseball$mle, baseball$bayes, baseball$rest_avg),
#          rep(3:1, each = nrow(baseball)), pch = 19, col = "gray45")
#   for (i in 1:2) {
#     row <- baseball[baseball$player == highlight[i], ]
#     x <- c(row$mle, row$bayes, row$rest_avg)
#     lines(x, 3:1, col = hl_col[i], lwd = 2.5)
#     points(x, 3:1, pch = c(19, 17)[i], col = hl_col[i], cex = 1.4)
#     text(row$mle, 3.25, highlight[i], adj = c(1, 0.5)[i],
#          col = "gray20", cex = 0.85)
#   }
#   par(old_par)
# }
# plot_shrinkage(baseball)

# Interpretation:
# - Did shrinking help on average? Did it help every player?
# - Look at Munson. Did the MLE or Bayes rank him correctly?


############################################################
# Question 6. How strong should the prior be?
############################################################

# This function computes the average miss for a prior worth k at-bats.
# avg_miss <- function(k) {
#   a <- k * league_avg
#   b <- k * (1 - league_avg)
#   bayes <- (a + baseball$hits) / (a + b + baseball$at_bats)
#   mean(abs(bayes - baseball$rest_avg))
# }

# Fill in the blank: which value of k gives back the MLE?
# avg_miss(____)
# mean(baseball$mle_error)

# Try a range of prior strengths.
# k_values <- c(10, 25, 50, 100, 150, 200, 300, 500, 1000, 5000)
# misses <- sapply(k_values, avg_miss)
# data.frame(k = k_values, avg_miss = misses)

# The dashed line is the MLE (k = 0). The dotted line is "predict the
# league average for everyone" (k so large the data is ignored).
# plot(k_values, misses, type = "b", log = "x", pch = 19,
#      ylim = c(0.02, 0.06),
#      xlab = "Prior strength k (at-bats, log scale)",
#      ylab = "Average miss")
# abline(h = avg_miss(0), lty = 2, col = "gray40")
# abline(h = mean(abs(league_avg - baseball$rest_avg)), lty = 3, col = "gray40")

# Interpretation:
# - What happens to the estimates as k gets very large?
# - Why is a very small k bad? Why is a very large k bad?


############################################################
# Optional Challenge. Intervals for every player
############################################################

# For each player, compute a 95% Wald CI and a 95% credible interval
# (k = 100). How many of each contain rest_avg? Which intervals are narrower?

# se <- sqrt(baseball$mle * (1 - baseball$mle) / baseball$at_bats)
# wald_lo <- baseball$mle - qnorm(0.975) * se
# wald_hi <- baseball$mle + qnorm(0.975) * se
#
# a <- k * league_avg
# b <- k * (1 - league_avg)
# cred_lo <- qbeta(0.025, a + baseball$hits, b + baseball$at_bats - baseball$hits)
# cred_hi <- qbeta(0.975, a + baseball$hits, b + baseball$at_bats - baseball$hits)
#
# sum(wald_lo <= baseball$rest_avg & baseball$rest_avg <= wald_hi)
# sum(cred_lo <= baseball$rest_avg & baseball$rest_avg <= cred_hi)
# mean(wald_hi - wald_lo)
# mean(cred_hi - cred_lo)
