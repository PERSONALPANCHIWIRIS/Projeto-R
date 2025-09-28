lambda <- 19
k <- 6

# 1. Expected value using gamma
E_gamma <- lambda * gamma(1 + 1/k)
cat("Valor esperado usando o gamma:\n")
cat("E(X)=", E_gamma, "\n\n")

set.seed(2479)
amostra <- rweibull(9500, shape = k, scale = lambda)
E_monte_carlo <- mean(amostra)
cat("Valor esperado usando Monte-Carlo (9500 observações):\n")
cat("E(X)=", E_monte_carlo, "\n\n")

abs_difference <- abs(E_gamma - E_monte_carlo)
round(abs_difference, 4)
cat("Diferença=", abs_difference, "\n")

cat("Valor gamma:", round(E_gamma, 6), "\n")
cat("Valor Monte-Carlo:", round(E_monte_carlo, 6), "\n")
cat("Diferença absoluta final:", round(abs_difference, 4), "\n")