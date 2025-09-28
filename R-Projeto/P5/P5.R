set.seed(2141)
n <- 34000

soma_9 <- 0
soma_10 <- 0

for (i in 1:n) {
  dado1 <- sample(1:6, 1)
  dado2 <- sample(1:6, 1)
  dado3 <- sample(1:6, 1)
  
  soma_total <- dado1 + dado2 + dado3
  
  if (soma_total == 9) {
    soma_9 <- soma_9 + 1
  } else if (soma_total == 10) {
    soma_10 <- soma_10 + 1
  }
}

freq_relativa_9 <- soma_9 / n
freq_relativa_10 <- soma_10 / n

diferenca <- freq_relativa_10 - freq_relativa_9

cat("FREQUENCIAS\n")
cat("Frequencia de 9:", round(freq_relativa_9, 6), "\n")
cat("Frequencia de 10:", round(freq_relativa_10, 6), "\n\n")

cat("DIFERENÇA\n")
cat("Diferença:", round(diferenca, 6), "\n")
cat("Diferença arredondada:", round(diferenca, 4), "\n\n")
