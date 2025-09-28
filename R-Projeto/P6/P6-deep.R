n <- 11
x <- 5.8
k <- 0:floor(x)
exact_prob <- (1/factorial(n)) * sum((-1)^k * choose(n, k) * (x - k)^n)
exact_prob

mu <- 0.5 * n
sigma <- sqrt(n / 12)
tlc_prob <- pnorm(5.8, mean = mu, sd = sigma)
tlc_prob

set.seed(3246)
m <- 120
n <- 11
samples <- replicate(m, sum(runif(n, 0, 1)))
sim_prob <- mean(samples <= 5.8)
sim_prob

dev_tlc <- abs(exact_prob - tlc_prob)
dev_tlc

dev_sim <- abs(exact_prob - sim_prob)
dev_sim

ratio <- dev_tlc / dev_sim
round(ratio, 4)