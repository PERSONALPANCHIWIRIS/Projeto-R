set.seed(2141)  

n <- 34000  
contagem_9 <- 0
contagem_10 <- 0

for (i in 1:n) {
  dados <- sample(1:6, 3, replace = TRUE)
  soma <- sum(dados)
  
  if (soma == 9) {
    contagem_9 <- contagem_9 + 1
  } else if (soma == 10) {
    contagem_10 <- contagem_10 + 1
  }
}

freq_9 <- contagem_9 / n
freq_10 <- contagem_10 / n

diferenca <- round(freq_10 - freq_9, 4)
freq_9
freq_10
diferenca