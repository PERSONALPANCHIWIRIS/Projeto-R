n <- 11
x <- 5.8

irwin_hall_cdf <- function(x, n) {
  soma <- 0
  for (k in 0:floor(x)) {
    termo <- (-1)^k * choose(n, k) * (x - k)^n
    soma <- soma + termo
  }
  
  resultado <- soma / factorial(n)
  return(resultado)
}

p_exato <- irwin_hall_cdf(x, n)
cat("P_exato", p_exato, "\n")

#TLC
esperado_individual<- 0.5
variancia_individual <- 1/12

media_ei <- n * esperado_individual
variancia_sn <- n * variancia_individual
desvio_padrao<- sqrt(variancia_sn)

z <- (x - media_ei) / desvio_padrao
p_tlc <- pnorm(z)

cat("p_TLC =", round(p_tlc, 6), "\n\n")

#Simulação

set.seed(3246)
m <- 120  

amostras_sn <- numeric(m)

for (i in 1:m) {
  amostra_xi <- runif(n, 0, 1)
  amostras_sn[i] <- sum(amostra_xi)
}

proporcao_simulada <- mean(amostras_sn <= 5.8)
p_sim <- proporcao_simulada

cat("p_sim =", round(p_sim, 6), "\n\n")

#Desvio entre valor exato e TLC
desvio_exato_tlc <- abs(p_exato - p_tlc)
cat("Desvio absoluto entre TLC e exato", round(desvio_exato_tlc, 6), "\n\n")

#Desvio absoluto entre exato e simulado
desvio_exato_sim <- abs(p_exato - p_sim)
cat("Desvio absoluto entre sim e exato =", round(desvio_exato_sim, 6), "\n\n")

#Quociente entre os desvios
quociente <- desvio_exato_tlc / desvio_exato_sim
cat("Quociente=", round(quociente, 4), "\n\n")
