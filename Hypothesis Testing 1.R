
salary <- read.csv("ztest-a.csv", header = TRUE)
salary
summary(salary)

# According to Glassdoor salary of a data scientist:
# μ = 113,000 and σ = 15,000
# using sample for various data scientists
# want to test whether it's correct

# Start by making a 2-sided test in order to find out if it significantly more or significantly less
# H₀ : μ₀ = 113,000 -> null hypothesis is that mean salary is 113,000
# H₀ : μ₀ ≠ 113,000 -> alternative hypothesis

# We need to standardise

z.test <- function(x, mu, sd){
  zeta = (mean(x) - mu) / (sd/sqrt(length(x)))
  return(zeta)
}

z.test(x = salary$salary, mu = 113000, sd = 15000)

# z-test = -4.674
# this means that |Z| = 4.674
# Therefore: |Z| > |z|
# Alpha is assumed as 0.05
# Since it is two sided it is equal 0.025
# Therefore: 1 - 0.025 = 0.975
# z becomes 1.96
# Is 4.674 > 1.96? Yes and by far
# Therefore we reject H₀ at the 5% significance level
# The null hypothesis at 5% significance level there is no statisitical evidence that mean salary of data scientist is 113,000$ as claimed.
