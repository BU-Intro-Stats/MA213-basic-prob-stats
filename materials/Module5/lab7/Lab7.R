############################################################
# MA 213 - Lab 7 Starter Code
# Bayesian Updating and Statistical Evidence
#
# This file is intentionally a starter, not a solution key. Lines with
# ____ are commented out because you need to fill in the missing pieces
# first. Fill in the blank, uncomment the line, then run it.
############################################################


############################################################
# Question 1. A diagnostic test
############################################################

# Fill in the blanks using the numbers from the worksheet (as decimals).
# prior_condition <- ____
# sensitivity <- ____
# specificity <- ____

p_positive_given_condition <- sensitivity
p_positive_given_no_condition <- 1 - specificity

p_positive <- p_positive_given_condition * prior_condition +
  p_positive_given_no_condition * (1 - prior_condition)

posterior_condition <- p_positive_given_condition * prior_condition /
  p_positive

posterior_condition

# Interpretation:
# - What is the probability that a person has the condition after a
#   positive test?
# - Why is this not simply equal to the sensitivity?


############################################################
# Question 2. Build the same result with counts
############################################################

N <- 10000

has_condition <- N * prior_condition
# Fill in the blank: how many people do not have the condition?
# no_condition <- __________

true_positive <- has_condition * sensitivity
# Fill in the blank: how many people without the condition test positive?
# false_positive <- __________

# Fill in the blank: how many people test positive in total?
# positive_total <- __________
# true_positive / positive_total

# Interpretation:
# - Use the counts to explain the posterior probability.


############################################################
# Question 3. Update a prior about a coin
############################################################

p_grid <- seq(0, 1, by = 0.01)

# Flat prior: every value is equally plausible.
prior <- rep(1, length(p_grid))
prior <- prior / sum(prior)

heads <- 8
flips <- 10

likelihood <- dbinom(heads, size = flips, prob = p_grid)
posterior <- likelihood * prior
posterior <- posterior / sum(posterior)

bayes_table <- data.frame(
  p = p_grid,
  prior = prior,
  likelihood = likelihood,
  posterior = posterior
)

head(bayes_table)
bayes_table$p[which.max(bayes_table$posterior)]

# Interpretation:
# - What value of p is most plausible after seeing 8 heads in 10 flips?


############################################################
# Question 4. Summarize posterior belief
############################################################

posterior_mean <- sum(bayes_table$p * bayes_table$posterior)
posterior_mean

posterior_cdf <- cumsum(bayes_table$posterior)

lower_90 <- bayes_table$p[min(which(posterior_cdf >= 0.05))]
upper_90 <- bayes_table$p[min(which(posterior_cdf >= 0.95))]

c(lower_90, upper_90)

# Interpretation:
# - Interpret the posterior mean.
# - Interpret the 90% credible interval.


############################################################
# Question 5. Change the prior
############################################################

skeptical_prior <- dbeta(p_grid, shape1 = 20, shape2 = 20)
skeptical_prior <- skeptical_prior / sum(skeptical_prior)

skeptical_posterior <- likelihood * skeptical_prior
skeptical_posterior <- skeptical_posterior / sum(skeptical_posterior)

skeptical_table <- data.frame(
  p = p_grid,
  prior = skeptical_prior,
  posterior = skeptical_posterior
)

skeptical_mean <- sum(skeptical_table$p * skeptical_table$posterior)
skeptical_mode <- skeptical_table$p[which.max(skeptical_table$posterior)]

c(skeptical_mean = skeptical_mean, skeptical_mode = skeptical_mode)

# Interpretation:
# - How did the skeptical prior change the posterior?


############################################################
# Question 6. More data, less prior influence
############################################################

heads_big <- 80
flips_big <- 100

likelihood_big <- dbinom(heads_big, size = flips_big, prob = p_grid)

posterior_flat_big <- likelihood_big * prior
posterior_flat_big <- posterior_flat_big / sum(posterior_flat_big)

posterior_skeptical_big <- likelihood_big * skeptical_prior
posterior_skeptical_big <- posterior_skeptical_big / sum(posterior_skeptical_big)

mean_flat_big <- sum(p_grid * posterior_flat_big)
mean_skeptical_big <- sum(p_grid * posterior_skeptical_big)

c(flat_prior = mean_flat_big, skeptical_prior = mean_skeptical_big)

# Interpretation:
# - What happens to the influence of the prior when the amount of data grows?


############################################################
# Question 7. Same data, two approaches
############################################################

# Revisit 80 heads in 100 flips both ways.

# Frequentist: p_hat and 90% confidence interval
p_hat <- heads_big / flips_big
se <- sqrt(p_hat * (1 - p_hat) / flips_big)
conf_90 <- p_hat + c(-1, 1) * qnorm(0.95) * se

# Bayesian: 90% credible intervals for both priors
cdf_flat <- cumsum(posterior_flat_big)
cred_flat_90 <- c(p_grid[min(which(cdf_flat >= 0.05))],
                  p_grid[min(which(cdf_flat >= 0.95))])

cdf_skeptical <- cumsum(posterior_skeptical_big)
cred_skeptical_90 <- c(p_grid[min(which(cdf_skeptical >= 0.05))],
                       p_grid[min(which(cdf_skeptical >= 0.95))])

p_hat; conf_90
mean_flat_big; cred_flat_90
mean_skeptical_big; cred_skeptical_90

# Interpretation:
# - Is p treated as fixed or random in each approach?
# - Which interval changed when the prior changed? Why?
