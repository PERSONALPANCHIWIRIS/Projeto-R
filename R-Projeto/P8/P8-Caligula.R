# Análise de Intervalos de Confiança para Desvios de Peças Mecânicas
# Parâmetros do problema
set.seed(1429)  # Fixar semente
m <- 1100       # número de amostras
n <- 17         # dimensão de cada amostra
mu <- 0.4       # valor esperado verdadeiro
sigma <- 0.5    # desvio padrão (conhecido)
gamma <- 0.93   # nível de confiança

# Calcular o valor crítico para o nível de confiança
alpha <- 1 - gamma
z_alpha_2 <- qnorm(1 - alpha/2)

cat("Parâmetros do problema:\n")
cat("- Número de amostras (m):", m, "\n")
cat("- Tamanho de cada amostra (n):", n, "\n")
cat("- Valor esperado verdadeiro (μ):", mu, "\n")
cat("- Desvio padrão (σ):", sigma, "\n")
cat("- Nível de confiança (γ):", gamma, "\n")
cat("- Valor crítico (z_{α/2}):", round(z_alpha_2, 4), "\n\n")

# 1. Gerar m amostras e calcular intervalos de confiança
cat("1. Gerando", m, "amostras e calculando intervalos de confiança...\n")

# Matriz para armazenar todas as amostras
amostras <- matrix(rnorm(m * n, mean = mu, sd = sigma), nrow = m, ncol = n)

# Calcular médias amostrais
medias_amostrais <- rowMeans(amostras)

# Calcular erro padrão
erro_padrao <- sigma / sqrt(n)

# Calcular margem de erro
margem_erro <- z_alpha_2 * erro_padrao

# Calcular limites dos intervalos de confiança
limite_inferior <- medias_amostrais - margem_erro
limite_superior <- medias_amostrais + margem_erro

# Criar data frame com os resultados
intervalos <- data.frame(
  Amostra = 1:m,
  Media_Amostral = medias_amostrais,
  Limite_Inferior = limite_inferior,
  Limite_Superior = limite_superior,
  Largura = limite_superior - limite_inferior
)

cat("Primeiros 10 intervalos de confiança:\n")
print(head(intervalos, 10))

cat("\nEstatísticas dos intervalos:\n")
cat("- Erro padrão:", round(erro_padrao, 4), "\n")
cat("- Margem de erro:", round(margem_erro, 4), "\n")
cat("- Largura média dos intervalos:", round(mean(intervalos$Largura), 4), "\n")

# 2. Verificar quantos intervalos contêm o valor verdadeiro μ = 0.4
cat("\n2. Verificando cobertura dos intervalos de confiança...\n")

# Verificar se μ está dentro de cada intervalo
contem_mu <- (limite_inferior <= mu) & (limite_superior >= mu)

# Contar quantos intervalos contêm μ
num_intervalos_corretos <- sum(contem_mu)

# Calcular proporção
proporcao <- num_intervalos_corretos / m

cat("- Número de intervalos que contêm μ =", mu, ":", num_intervalos_corretos, "\n")
cat("- Proporção de intervalos corretos:", round(proporcao, 4), "\n")

# 3. Calcular o quociente entre a proporção obtida e o nível de confiança
quociente <- proporcao / gamma

cat("\n3. Análise final:\n")
cat("- Proporção observada:", round(proporcao, 4), "\n")
cat("- Nível de confiança teórico:", gamma, "\n")
cat("- Quociente (proporção/γ):", round(quociente, 4), "\n")

# Análise adicional
cat("\nAnálise estatística:\n")
cat("- Diferença entre proporção observada e teórica:", round(proporcao - gamma, 4), "\n")
cat("- Percentual de diferença:", round(100 * (proporcao - gamma) / gamma, 2), "%\n")


# Resultado final destacado
cat("RESULTADO FINAL:\n")
cat("Quociente entre proporção observada e nível de confiança:", round(quociente, 4), "\n")