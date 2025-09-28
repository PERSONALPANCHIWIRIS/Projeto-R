# Dados
n <- 16
sum_x <- 120.68
sum_logx <- 32.2
x_media <- sum_x / n

#Função para descobrir alpha
f <- function(a) { log(a) - digamma(a) - (log(x_media) - sum_logx/n) }
#Função obtida da log-verosimilhança, substituindo lambda por alpha/x_media
sol <- uniroot(f, interval = c(62.2, 77.8))
alpha_hat <- sol$root

#Função tambem obtida a partir de log-verossimilhança e isolando lambda
lambda_hat <- alpha_hat / x_media

mode_hat <- (alpha_hat - 1) / lambda_hat

mode_final <- round(mode_hat, 2)
cat("Mod̂a =", mode_final, "\n")