set.seed(1429)

m <- 1100       
n <- 17         
true_u <- 0.4       
sigma <- 0.5    
gamma <- 0.93   

amostras <- matrix(rnorm(m * n, mean = mu, sd = sigma), ncol = n)

calc_IC <- function(amostra, sigma, gamma) {
  media <- mean(amostra)
  #Esta funçaõ vem da probabilidade de Z se encontrar entre os valores criticos
  erro <- qnorm((1 + gamma)/2) * sigma / sqrt(length(amostra))
  c(media - erro, media + erro)
}

ICs <- t(apply(amostras, 1, calc_IC, sigma = sigma, gamma = gamma))

contem_mu <- (ICs[,1] <= mu) & (mu <= ICs[,2])
proporcao <- mean(contem_mu)

quociente <- proporcao / gamma

proporcao_arred <- round(proporcao, 4)
quociente_arred <- round(quociente, 4)

cat("RESULTADO FINAL:\n")
cat("Quociente entre proporção e nivel:", quociente_arred, "\n")