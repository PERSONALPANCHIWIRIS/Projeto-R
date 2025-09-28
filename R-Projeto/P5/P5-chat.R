set.seed(2141)
n <- 34000

# Simular 3 dados por jogada
dados <- matrix(sample(1:6, 3 * n, replace = TRUE), ncol = 3)

# Somar os 3 dados por jogada
somas <- rowSums(dados)

# Calcular frequências relativas
freq_9 <- mean(somas == 9)
freq_10 <- mean(somas == 10)

# Diferença
dif <- freq_10 - freq_9
round(dif, 4)
cat("\n=== RESULTADOS DA SIMULAÇÃO ===\n")
cat("Número total de jogadas:", n, "\n")
cat("Jogadas com soma = 9 (A ganha):", somas == 9, "\n")
cat("Jogadas com soma = 10 (B ganha):", somas == 10, "\n\n")

cat("=== FREQUÊNCIAS RELATIVAS ===\n")
cat("Frequência relativa da soma 9:", round(freq_9, 6), "\n")
cat("Frequência relativa da soma 10:", round(freq_10, 6), "\n\n")

cat("Diferença entre frequências relativas (soma_10 - soma_9):", round(dif, 4), "\n")