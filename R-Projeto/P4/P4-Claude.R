lambda <- 19
k <- 6      

# E(X) = lambda * gamma(1 + 1/k)
valor_esperado_teorico <- lambda * gamma(1 + 1/k)
cat("Valor esperado usando o gamma:\n")
cat("E(X)=", valor_esperado_teorico, "\n\n")

set.seed(2479)

n <- 9500
amostra_weibull <- rweibull(n, shape = k, scale = lambda)

valor_esperado_monte_carlo <- mean(amostra_weibull)
cat("Valor esperado usando Monte-Carlo (9500 observações):\n")
cat("E(X)=", valor_esperado_monte_carlo, "\n\n")

diferenca_absoluta <- abs(valor_esperado_teorico - valor_esperado_monte_carlo)
cat("Diferença absoluta entre os valores:\n")
cat("Diferença=", diferenca_absoluta, "\n")
cat("Diferença arredondada a 4 casas decimais=", round(diferenca_absoluta, 4), "\n\n")

cat("\n\n")
cat("Valor gamma:", round(valor_esperado_teorico, 6), "\n")
cat("Valor Monte-Carlo:", round(valor_esperado_monte_carlo, 6), "\n")
cat("Diferença absoluta final:", round(diferenca_absoluta, 4), "\n")
