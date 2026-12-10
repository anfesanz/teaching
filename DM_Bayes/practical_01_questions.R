# ============================================================
# Practical 1: Discrete Bayesian Inference
# Introduction to Bayesian Demography
# London School of Hygiene & Tropical Medicine
# ============================================================
# STUDENT VERSION
# Time: about 30-35 minutes. Run section by section (Ctrl/Cmd + Enter).
# Replace each NA placeholder marked TODO with your own code; write answers
# in the comment lines. Other code is ready to run. Base R only.
# The example is HYPOTHETICAL: the one used in the lecture.

col_prior      <- "#377EB8"   # blue:   prior
col_likelihood <- "#E67828"   # orange: likelihood (data)
col_posterior  <- "#7846A0"   # purple: posterior

# ---- Exercise 1: The demographic problem (4 min) ----

# theta = the probability that a child in this population dies before age
# five (under-5 mortality). Previous research suggests about 40 per
# 1,000. A new study followed 100 children from birth to age five: 6 died.

n <- 100
y <- 6
observed_proportion <- y / n
observed_proportion * 1000   # deaths per 1,000 in the study

# Ten imaginary studies of 100 children in a population where theta is
# exactly 0.04. set.seed() makes everyone get the same numbers.
set.seed(2026)
simulated_deaths <- rbinom(10, size = 100, prob = 0.04)
simulated_deaths

# Question 1.1:
# (a) What is the difference between the observed proportion (0.06) and
#     theta? (b) Looking at the ten imaginary studies, could 6 deaths
#     plausibly come from a population with theta = 0.04?
# Write your answer here:
#

# ---- Exercise 2: The prior (3 min) ----

# We allow only three values of theta (20, 40 and 60 per 1,000) and
# assign each a probability BEFORE seeing the new data.
theta <- c(0.02, 0.04, 0.06)
prior <- c(0.25, 0.50, 0.25)

barplot(prior, names.arg = theta, col = col_prior, ylim = c(0, 1),
        xlab = "Under-5 mortality (theta)", ylab = "Probability",
        main = "Prior distribution")

# Question 2.1:
# Describe the prior in words. What demographic information could justify
# it, and what would make you trust a value of 40 per 1,000 less?
# Write your answer here:
#

# ---- Exercise 3: The likelihood (5 min) ----

# The likelihood is the probability of the observed data (6 deaths among
# 100 children) IF theta took each value. Binomial model: each child has
# the same probability theta of dying, independently of the others.
# R tip: dbinom(y, size = n, prob = theta) gives one value per theta.

# Question 3.1:
# Calculate the likelihood for the three values of theta.
likelihood <- c(NA, NA, NA)   # TODO: use dbinom(), y, n and theta
likelihood
sum(likelihood)

barplot(likelihood, names.arg = theta, col = col_likelihood, ylim = c(0, 0.2),
        xlab = "Under-5 mortality (theta)", ylab = "P(6 deaths | theta)",
        main = "Likelihood")

# Question 3.2:
# Interpret the likelihood for theta = 0.04 by completing: "If ..., the
# probability of ... is about ...". Why is this not the probability that
# theta = 0.04, and why do the three values not sum to one?
# Write your answer here:
#

# ---- Exercise 4: The posterior (7 min) ----

# Bayes' theorem: multiply the prior by the likelihood, then divide by the
# total of these products so that the posterior sums to one.

# Question 4.1:
# Calculate the unnormalised posterior, the normalising constant and the
# posterior probabilities.
unnormalised_posterior <- c(NA, NA, NA)   # TODO
normalising_constant   <- NA              # TODO
posterior              <- c(NA, NA, NA)   # TODO
sum(posterior)

results_table <- data.frame(theta, prior, likelihood, posterior,
                            change = posterior - prior)
round(results_table, 3)

barplot(rbind(prior, posterior), beside = TRUE, names.arg = theta,
        col = c(col_prior, col_posterior), ylim = c(0, 1),
        legend.text = c("Prior", "Posterior"),
        xlab = "Under-5 mortality (theta)", ylab = "Probability",
        main = "Prior and posterior: 6 deaths among 100 children")

# Prior and posterior means, per 1,000:
prior_expected_per_1000     <- sum(theta * prior) * 1000
posterior_expected_per_1000 <- sum(theta * posterior) * 1000
c(prior_mean = prior_expected_per_1000, observed = observed_proportion * 1000,
  posterior_mean = posterior_expected_per_1000)

# Question 4.2:
# Which mortality levels gain and which lose probability, and why? Compare
# the prior mean, the observed rate and the posterior mean: why is the
# posterior mean closer to the prior mean?
# Write your answer here:
#

# ---- Exercise 5: Sample size and prior sensitivity (8 min) ----

# Question 5.1:
# Larger studies find the SAME proportion: 30 deaths among 500 children
# and 60 among 1,000. BEFORE running the code below, predict how the
# posterior will change. Then run it: was your prediction right? Why does
# the posterior change although the proportion is the same?
# Write your prediction here:
#

likelihood_500  <- dbinom(30, size = 500, prob = theta)
posterior_500   <- prior * likelihood_500 / sum(prior * likelihood_500)
likelihood_1000 <- dbinom(60, size = 1000, prob = theta)
posterior_1000  <- prior * likelihood_1000 / sum(prior * likelihood_1000)

posterior_by_sample_size <- rbind("Prior" = prior, "n = 100" = posterior,
                                  "n = 500" = posterior_500, "n = 1000" = posterior_1000)
colnames(posterior_by_sample_size) <- theta
round(posterior_by_sample_size, 3)

# Write your answer here:
#

# Question 5.2:
# Three researchers hold different priors with the same mean (40 per
# 1,000) but different uncertainty. Run the code. (a) Why do the same data
# (6 deaths among 100) lead to different conclusions? (b) Suppose the
# strong prior comes from a survey 15 years ago and mortality has since
# risen: what could go wrong, and how does a prior sensitivity analysis
# help?

prior_uniform  <- c(1/3, 1/3, 1/3)
prior_moderate <- c(0.25, 0.50, 0.25)
prior_strong   <- c(0.05, 0.90, 0.05)
posterior_uniform  <- prior_uniform  * likelihood / sum(prior_uniform  * likelihood)
posterior_moderate <- prior_moderate * likelihood / sum(prior_moderate * likelihood)
posterior_strong   <- prior_strong   * likelihood / sum(prior_strong   * likelihood)

posterior_by_prior <- rbind("Uniform" = posterior_uniform,
                            "Moderate" = posterior_moderate, "Strong" = posterior_strong)
colnames(posterior_by_prior) <- theta
round(posterior_by_prior, 3)

barplot(posterior_by_prior, beside = TRUE,
        col = c("#CDB7E2", "#A07CC5", col_posterior), ylim = c(0, 1.1),
        legend.text = rownames(posterior_by_prior),
        args.legend = list(x = "topleft", bty = "n"),
        xlab = "Under-5 mortality (theta)", ylab = "Posterior probability",
        main = "Same data, three priors")

# Write your answer here:
#

# ---- Exercise 6: Bringing it together (5 min) ----

# Question 6.1:
# A Ministry of Health asks: "Has under-5 mortality risen above 40 per
# 1,000?" Using the moderate prior and the study of 100 children, write a
# 3-5 sentence answer covering the prior information, the data, your
# estimate, the remaining uncertainty and the model's assumptions.
# Write your answer here:
#

# Question 6.2:
# Restricting theta to three values is artificial. What would need to
# change to allow any value between 0 and 1? (See Practical 2.)
# Write your answer here:
#

# ---- Optional extension: Why is 0.04 still most probable? ----

prior_ratio      <- prior[3] / prior[2]             # 0.06 versus 0.04
likelihood_ratio <- likelihood[3] / likelihood[2]
posterior_ratio  <- posterior[3] / posterior[2]
c(prior_ratio = prior_ratio, likelihood_ratio = likelihood_ratio,
  posterior_ratio = posterior_ratio)

# Question E.1:
# Check that posterior ratio = prior ratio x likelihood ratio. Use this to
# explain why 0.04 remains (slightly) more probable than 0.06.
# Write your answer here:
#

# ==================== End of Practical 1 ====================
