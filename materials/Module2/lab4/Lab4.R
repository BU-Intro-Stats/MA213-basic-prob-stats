############################################################
# MA 213 - Lab 4 Starter Code
# Dice Games, Expected Value, and Simulation
#
# This file is a starter, not a solution key.
#
# How to read this file:
#   - Code that is NOT commented out is ready to run. Run it.
#   - Code that IS commented out contains blanks marked ____ .
#     Fill in the blanks, remove the # marks, then run it.
#     (In RStudio, select the block and press Cmd/Ctrl + Shift + C.)
#
# The order here matches the worksheet: we simulate first and
# bring in the formulas afterwards.
############################################################

library(dplyr)
library(ggplot2)


############################################################
# Getting Started. Randomness in R
############################################################

# Roll one fair die once.
sample(1:6, size = 1)

# Roll one fair die 20 times.
sample(1:6, size = 20, replace = TRUE)

# Roll a weighted die where 6 is twice as likely as the other values.
# True probabilities: 1/7 for each of 1-5, and 2/7 for 6.
sample(1:6, size = 20, replace = TRUE,
       prob = c(1, 1, 1, 1, 1, 2))

# PREDICT FIRST: with many rolls, will you see exactly twice as many
# 6s as 1s? Write your prediction down, then run the code below.

rolls_small <- sample(1:6, size = 20, replace = TRUE,
                      prob = c(1, 1, 1, 1, 1, 2))
table(rolls_small) / 20

rolls_big <- sample(1:6, size = 10000, replace = TRUE,
                    prob = c(1, 1, 1, 1, 1, 2))
table(rolls_big) / 10000

# True probabilities for comparison.
c(1, 1, 1, 1, 1, 2) / 7

# Do the observed proportions add up to something familiar?
sum(table(rolls_small) / 20)
sum(table(rolls_big) / 10000)

# Interpretation:
# - Which set of proportions is closer to the true probabilities?
# - What is the sum in each case, and why does that happen at any
#   number of rolls?


############################################################
# Question 1. Play the game before you analyze it
############################################################

# Game A:
# Roll one die.
# If the roll is 1, win $6.
# If the roll is 2, 3, 4, 5, or 6, lose $1.

# PREDICT FIRST: would you play this game?

# Fill in the blanks, then uncomment.

# play_game_a <- function() {
#   roll <- sample(1:6, size = 1)
#
#   if (roll == ____) {
#     winnings <- ____
#   } else {
#     winnings <- ____
#   }
#
#   return(winnings)
# }

# Play ten rounds by hand and record them on the worksheet.
# Run this line ten times.

# play_game_a()

# NOTE: do NOT set a seed in this question. Your numbers should differ
# from your partner's -- that difference is the point.

# Now let a for loop do the repeating: play 10000 games, store each
# game's winnings, then average the first 10, 100, 1000, and 10000.

# results <- rep(0, 10000)
# for (i in 1:10000) {
#   results[i] <- play_game_a()
# }
#
# mean(results[1:10])
# mean(results[1:100])
# mean(results[1:1000])
# mean(results[1:10000])

# Interpretation:
# - Compare your table with your partner's. At which row do you agree?
# - What single number does the average seem to settle toward?


############################################################
# Question 2. Where did that number come from?
############################################################

# The number you found has a name: the expected value, E(X).
# The formula is a shortcut for the long-run average:
#   E(X) = sum of x_i * P(x_i)
# Game A has two outcomes, so the sum has two terms:
#   E(X) = x_1 * P(x_1) + x_2 * P(x_2) = 6 * P(X = 6) + (-1) * P(X = -1)

# outcomes <- c(____, ____)
# probs <- c(____, ____)
#
# # Check that this is a valid distribution before using it.
# sum(probs)
#
# E_X <- sum(outcomes * probs)
# E_X

# Interpretation:
# - How close is E_X to what your 10000-game simulation produced?


############################################################
# Question 3. What does the law of large numbers look like?
############################################################

# From here on we use set.seed(). A seed fixes which random results
# you get, so your submitted work is reproducible. It does not make
# the results any less random.

## ---- 3a. One long run ------------------------------------

# set.seed(213)
# n_games <- 10000
# results_a <- rep(0, n_games)
# for (i in 1:n_games) {
#   results_a[i] <- play_game_a()
# }
#
# cumulative_data_a <- data.frame(
#   game = 1:n_games,
#   average_profit = cumsum(results_a) / (1:n_games)
# )
#
# ggplot(cumulative_data_a, aes(x = game, y = average_profit)) +
#   geom_line(color = "steelblue") +
#   geom_hline(yintercept = E_X, color = "red", linetype = "dashed") +
#   labs(
#     x = "Number of games played",
#     y = "Cumulative average profit",
#     title = "Game A: cumulative average profit",
#     subtitle = "Red dashed line shows the theoretical expected value"
#   )

# Interpretation:
# - What happens early in the graph? What happens later?


## ---- 3b. A simulated average is itself random -------------

# You and your partner got different answers from 100 games, so the
# average of 100 games is a random quantity. Look at its distribution
# by running the whole 100-game experiment 500 separate times.

# set.seed(2024)
# means_100 <- rep(0, 500)
# for (k in 1:500) {
#   games <- rep(0, 100)
#   for (i in 1:100) {
#     games[i] <- play_game_a()
#   }
#   means_100[k] <- mean(games)
# }
#
# mean(means_100)
# sd(means_100)
#
# ggplot(data.frame(m = means_100), aes(x = m)) +
#   geom_histogram(bins = 30, fill = "steelblue", color = "white") +
#   geom_vline(xintercept = E_X, color = "red", linetype = "dashed") +
#   labs(
#     x = "Average winnings from 100 games",
#     y = "Count",
#     title = "500 repetitions of a 100-game experiment"
#   )

# Now use 1000 games per repetition instead of 100.

# set.seed(2025)
# means_1000 <- rep(0, 500)
# for (k in 1:500) {
#   games <- rep(0, 1000)
#   for (i in 1:1000) {
#     games[i] <- play_game_a()
#   }
#   means_1000[k] <- mean(games)
# }
#
# mean(means_1000)
# sd(means_1000)

# Interpretation:
# - Which number changed a lot: the mean of the averages, or their SD?
# - What does that say about WHERE the average lands versus HOW MUCH
#   it bounces around?


############################################################
# Question 4. How risky is Game A?
############################################################

# Look at the spread in the results you already have.

# table(results_a)
# var(results_a)
# sd(results_a)

# That spread has a formula too:
#   Var(X) = sum of (x_i - mu)^2 * P(x_i) = E(X^2) - [E(X)]^2

# variance_X <- sum((outcomes - E_X)^2 * probs)
# sd_X <- sqrt(variance_X)
#
# variance_X
# sd_X

# Check variance using E(X^2) - [E(X)]^2.

# E_X_squared <- sum(outcomes^2 * probs)
# variance_X_check <- E_X_squared - E_X^2
# variance_X_check

# Interpretation:
# - What does the standard deviation say about the size of the swings?
# - Is the expected value alone enough to decide whether to play?


############################################################
# Optional Challenge. Design your own game
############################################################

# Your game must have at least two possible outcomes and at least two
# different payoffs.

# my_game <- function() {
#   # Your code here.
# }

# 1. Define the game rules as a function.
# 2. Simulate 10000 games and record the mean and variance.
# 3. Calculate theoretical E(X) and Var(X) from outcomes and probabilities.
# 4. Compare theoretical and simulated values in the worksheet table.
# 5. Decide whether you would play your own game.
