# ============================================================
# Practical 2: Continuous Bayesian Inference
# Introduction to Bayesian Demography
# London School of Hygiene & Tropical Medicine
# ============================================================
# STUDENT VERSION
# Time: about 45 minutes. Run section by section (Ctrl/Cmd + Enter).
# Replace each NA placeholder marked TODO with your own code; write answers
# in the comment lines. Other code is ready to run. Base R only.

col_prior      <- "#377EB8"   # blue:   prior
col_likelihood <- "#E67828"   # orange: likelihood (data)
col_posterior  <- "#7846A0"   # purple: posterior
theta_grid     <- seq(0, 1, by = 0.001)   # values of theta used for plots

# ---- Exercise 1: Understanding and simulating birth data (5 min) ----

# theta is the probability that a birth is female. With a sex ratio at
# birth of 106 male per 100 female births, theta = 100 / 206 = 0.485.
# We simulate 1,000 births in a hypothetical hospital (1 = female,
# 0 = male). set.seed() makes everyone get the same births.

set.seed(202)
theta_true <- 100 / 206
births <- rbinom(n = 1000, size = 1, prob = theta_true)
head(births, 20)

proportion_20 <- mean(births[1:20])   # proportion female, first 20 births
proportion_20

# Question 1.1:
# Calculate the proportion of female births among the first 100 and the
# first 1,000 births.

proportion_100  <- NA   # TODO
proportion_1000 <- NA   # TODO
c(n_20 = proportion_20, n_100 = proportion_100, n_1000 = proportion_1000)

# Question 1.2:
# Every simulated birth has the same probability of being female (0.485).
# Why is the proportion among the first 20 births so different? What does
# this imply for estimating theta in a small hospital?
# Write your answer here:
#

# ---- Exercise 2: Exploring Beta priors (8 min) ----

# A Beta(a, b) prior describes uncertainty about a probability. Its mean
# is a / (a + b). Its concentration, a + b, controls how narrow it is.

plot(theta_grid, dbeta(theta_grid, 50, 50), type = "l", lwd = 2,
     col = "#1F4E79", ylim = c(0, 9),
     xlab = "Probability of a female birth (theta)", ylab = "Density",
     main = "Three Beta priors")
lines(theta_grid, dbeta(theta_grid, 5, 5), lwd = 2, col = col_prior)
lines(theta_grid, dbeta(theta_grid, 1, 1), lwd = 2, col = "#A6C8E8")
legend("topright", bty = "n", lwd = 2,
       col = c("#A6C8E8", col_prior, "#1F4E79"),
       legend = c("Beta(1, 1)", "Beta(5, 5)", "Beta(50, 50)"))

prior_a <- c(1, 5, 50)
prior_b <- c(1, 5, 50)

# Question 2.1:
# Calculate the mean and the concentration of each prior.
# R tip: arithmetic on vectors works element by element.

prior_mean          <- NA   # TODO: use prior_a and prior_b
prior_concentration <- NA   # TODO
data.frame(prior = c("Beta(1, 1)", "Beta(5, 5)", "Beta(50, 50)"),
           mean = prior_mean, concentration = prior_concentration)

# Question 2.2:
# Describe in words what each prior says about the probability of a
# female birth. The sex ratio at birth is usually close to 105-106: which
# prior is closest to demographic knowledge, and how could it be improved?
# Write your answer here:
#

# ---- Exercise 3: Bayesian updating (12 min) ----

# We use the first 20 births and a Beta(5, 5) prior. With y female births
# out of n, the posterior is Beta(a + y, b + n - y): add the female births
# to a and the male births to b. The posterior mean is
# a_post / (a_post + b_post).

n <- 20
y <- sum(births[1:20])   # female births among the first 20
a <- 5
b <- 5
y

# Question 3.1:
# Calculate the posterior parameters and the posterior mean.

a_post         <- NA   # TODO
b_post         <- NA   # TODO
posterior_mean <- NA   # TODO
c(a_post = a_post, b_post = b_post, posterior_mean = posterior_mean)

# The plot shows the prior, the posterior and the likelihood. dbinom()
# gives the likelihood of the data for every theta; we rescale it to area
# one ("scaled likelihood") to draw it with the densities. It is not a
# probability distribution for theta.

prior_density     <- dbeta(theta_grid, a, b)
likelihood        <- dbinom(y, size = n, prob = theta_grid)
scaled_likelihood <- likelihood / sum(likelihood * 0.001)
posterior_density <- dbeta(theta_grid, a_post, b_post)
y_max <- max(c(prior_density, scaled_likelihood, posterior_density), na.rm = TRUE)

plot(theta_grid, prior_density, type = "l", lwd = 2, col = col_prior,
     ylim = c(0, 1.3 * y_max),
     xlab = "Probability of a female birth (theta)", ylab = "Density",
     main = "Bayesian updating: first 20 births, Beta(5, 5) prior")
lines(theta_grid, scaled_likelihood, lwd = 2, lty = 2, col = col_likelihood)
lines(theta_grid, posterior_density, lwd = 3, col = col_posterior)
legend("topright", bty = "n", lwd = c(2, 2, 3), lty = c(1, 2, 1),
       col = c(col_prior, col_likelihood, col_posterior),
       legend = c("Prior", "Scaled likelihood", "Posterior"))

# Question 3.2:
# Compare the posterior mean with the prior mean (0.5) and the sample
# proportion (y / n). Where does the posterior lie, and why is it
# narrower than both the prior and the likelihood?
# Write your answer here:
#

# ---- Exercise 4: Sample size and prior sensitivity (10 min) ----

# Part A: more births, same Beta(5, 5) prior. Run the code.

sample_sizes  <- c(20, 100, 1000)
female_births <- c(sum(births[1:20]), sum(births[1:100]), sum(births[1:1000]))
a_post_n <- a + female_births
b_post_n <- b + sample_sizes - female_births
data.frame(births = sample_sizes, female = female_births,
           sample_proportion = round(female_births / sample_sizes, 3),
           posterior_mean = round(a_post_n / (a_post_n + b_post_n), 3))

plot(theta_grid, dbeta(theta_grid, a_post_n[3], b_post_n[3]), type = "l",
     lwd = 2, col = "#3E1F66", xlim = c(0.2, 0.8),
     xlab = "Probability of a female birth (theta)",
     ylab = "Posterior density", main = "Posteriors for 20, 100 and 1,000 births")
lines(theta_grid, dbeta(theta_grid, a_post_n[2], b_post_n[2]), lwd = 2, col = col_posterior)
lines(theta_grid, dbeta(theta_grid, a_post_n[1], b_post_n[1]), lwd = 2, col = "#C9B6E4")
abline(v = theta_true, lty = 2, col = "grey40")
legend("topright", bty = "n", lwd = 2, col = c("#C9B6E4", col_posterior, "#3E1F66"),
       legend = c("20 births", "100 births", "1,000 births"))

# Part B: the three priors from Exercise 2, first 20 and all 1,000 births.

posterior_mean_20   <- (prior_a + y) / (prior_a + prior_b + n)
posterior_mean_1000 <- (prior_a + female_births[3]) / (prior_a + prior_b + 1000)
data.frame(prior = c("Beta(1, 1)", "Beta(5, 5)", "Beta(50, 50)"),
           posterior_mean_20 = round(posterior_mean_20, 3),
           posterior_mean_1000 = round(posterior_mean_1000, 3))

# Question 4.1:
# How does the posterior change as the number of births increases (Part A)?
# The births are nested (the first 100 include the first 20): why does the
# posterior mean not move steadily in one direction?
# Write your answer here:
#

# Question 4.2:
# When does the choice of prior matter most (Part B)? If reasonable priors
# gave different conclusions, what should you report?
# Write your answer here:
#

# ---- Exercise 5: Credible intervals (10 min) ----

# A 95% credible interval contains the central 95% of the posterior.
# R tip: qbeta(c(0.025, 0.975), shape1, shape2) gives its limits.

# Question 5.1:
# Calculate the 95% credible interval for 20 births (a_post, b_post from
# Exercise 3) and for 1,000 births (a_post_n[3], b_post_n[3]).

credible_interval_20   <- c(NA, NA)   # TODO
credible_interval_1000 <- c(NA, NA)   # TODO
round(rbind(n_20 = credible_interval_20, n_1000 = credible_interval_1000), 3)

plot(theta_grid, posterior_density, type = "l", lwd = 3, col = col_posterior,
     ylim = c(0, 5), xlab = "Probability of a female birth (theta)",
     ylab = "Posterior density", main = "95% credible interval: first 20 births")
abline(v = credible_interval_20, lty = 2, lwd = 2, col = col_posterior)
abline(v = theta_true, lty = 3, lwd = 2, col = "grey40")

# Question 5.2:
# Interpret the interval for 20 births in one sentence starting "Given...".
# Why is the interval for 1,000 births so much narrower? Do the data
# suggest that this hospital has an unusual sex ratio at birth?
# Write your answer here:
#

# ---- Optional homework: under-5 mortality with a Beta prior ----

# The same logic applies to any probability. Previous studies suggest
# under-5 mortality of about 6-8%, expressed as a Beta(4, 50) prior. A
# survey followed 320 children from birth and recorded 18 deaths before
# age five. We assume that every child was observed until age five or
# until death (nobody lost to follow-up or still under five) and that all
# deaths were reported, so each child either died before five or did not:
# a Binomial model applies.

a_u5     <- 4
b_u5     <- 50
deaths   <- 18
children <- 320

# Question H.1:
# Calculate the posterior parameters, the posterior mean and a 95%
# credible interval, per 1,000. How does the posterior compare with the
# prior and the observed rate? What would be wrong with this analysis if
# some children had been observed for less than five years?

a_post_u5            <- NA         # TODO
b_post_u5            <- NA         # TODO
posterior_mean_u5    <- NA         # TODO
credible_interval_u5 <- c(NA, NA)  # TODO
round(1000 * c(prior_mean = a_u5 / (a_u5 + b_u5), observed = deaths / children,
               posterior_mean = posterior_mean_u5), 1)
round(1000 * credible_interval_u5, 1)

# Write your answer here:
#

# ==================== End of Practical 2 ====================
