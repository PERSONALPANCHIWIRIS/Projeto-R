# Teste de Hipóteses para Distribuição Exponencial
# H0: μ = μ0 = 3 vs H1: μ = μ1 = 4.8

# Parâmetros do problema
set.seed(4958)  # Fixar semente
m <- 800        # número de amostras
n <- 18         # dimensão de cada amostra
mu0 <- 3        # valor sob H0
mu1 <- 4.8      # valor sob H1
alpha <- 0.02   # nível de significância

cat("Parâmetros do problema:\n")
cat("- Número de amostras (m):", m, "\n")
cat("- Tamanho de cada amostra (n):", n, "\n")
cat("- H0: μ = μ0 =", mu0, "\n")
cat("- H1: μ = μ1 =", mu1, "\n")
cat("- Nível de significância (α):", alpha, "\n\n")

# Cálculo do valor crítico
# Para α = 0.02, queremos F^(-1)(1 - α) da distribuição qui-quadrado com 2n graus de liberdade
valor_critico <- qchisq(1 - alpha, df = 2*n)

cat("Valor crítico da distribuição χ²(", 2*n, ") para α =", alpha, ":", round(valor_critico, 4), "\n\n")

# 1. Gerar m amostras da distribuição exponencial com μ = μ1 = 4.8
cat("1. Gerando", m, "amostras da distribuição exponencial com μ =", mu1, "...\n")

# Para distribuição exponencial com média μ, o parâmetro rate = 1/μ
rate_mu1 <- 1/mu1
amostras <- matrix(rexp(m * n, rate = rate_mu1), nrow = m, ncol = n)

# Calcular as médias amostrais
medias_amostrais <- rowMeans(amostras)

cat("Estatísticas das médias amostrais:\n")
cat("- Média das médias amostrais:", round(mean(medias_amostrais), 4), "\n")
cat("- Desvio padrão das médias amostrais:", round(sd(medias_amostrais), 4), "\n")
cat("- Mínimo:", round(min(medias_amostrais), 4), "\n")
cat("- Máximo:", round(max(medias_amostrais), 4), "\n\n")

# 2. Calcular a estatística de teste T para cada amostra
# T = (2n * X̄) / μ0, onde μ0 = 3
cat("2. Calculando estatísticas de teste...\n")

T_valores <- (2 * n * medias_amostrais) / mu0

cat("Estatísticas dos valores T:\n")
cat("- Média dos valores T:", round(mean(T_valores), 4), "\n")
cat("- Desvio padrão dos valores T:", round(sd(T_valores), 4), "\n")
cat("- Mínimo:", round(min(T_valores), 4), "\n")
cat("- Máximo:", round(max(T_valores), 4), "\n\n")

# 3. Aplicar o teste de hipóteses
cat("3. Aplicando teste de hipóteses...\n")

# Rejeitar H0 se T > valor_crítico
rejeicoes <- T_valores > valor_critico
num_rejeicoes <- sum(rejeicoes)

cat("- Valor crítico:", round(valor_critico, 4), "\n")
cat("- Número de amostras que rejeitam H0:", num_rejeicoes, "\n")
cat("- Proporção de rejeições:", round(num_rejeicoes/m, 4), "\n\n")

# 4. Calcular estimativa da probabilidade teórica do erro de 2ª espécie (β)
cat("4. Cálculo da probabilidade teórica do erro de 2ª espécie...\n")

# Sob H1: μ = μ1 = 4.8, a estatística T = (2n * X̄) / μ0 segue χ²(2n, λ)
# onde λ = 2n * μ1 / μ0 é o parâmetro de não-centralidade
lambda <- (2 * n * mu1) / mu0

cat("- Parâmetro de não-centralidade (λ):", round(lambda, 4), "\n")

# β é a probabilidade de não rejeitar H0 quando H1 é verdadeira
# β = P(T ≤ valor_crítico | H1 verdadeira)
# Sob H1, T segue uma qui-quadrado não-central com 2n g.l. e parâmetro λ

# Usando a distribuição qui-quadrado não-central
if(require(stats, quietly = TRUE)) {
  beta_teorico <- pchisq(valor_critico, df = 2*n, ncp = lambda)
} else {
  # Aproximação usando distribuição normal para grandes amostras
  # E[T | H1] = 2n + λ, Var[T | H1] = 4n + 4λ
  media_T_H1 <- 2*n + lambda
  var_T_H1 <- 4*n + 4*lambda
  beta_teorico <- pnorm(valor_critico, mean = media_T_H1, sd = sqrt(var_T_H1))
}

cat("- Probabilidade teórica do erro de 2ª espécie (β):", round(beta_teorico, 4), "\n\n")

# 5. Calcular estimativa empírica de β
cat("5. Estimativa empírica da probabilidade do erro de 2ª espécie...\n")

# β empírico = proporção de amostras que NÃO rejeitaram H0
beta_empirico <- (m - num_rejeicoes) / m

cat("- Estimativa empírica de β:", round(beta_empirico, 4), "\n")

# 6. Calcular o quociente entre β empírico e β teórico
quociente <- beta_empirico / beta_teorico

cat("\n6. Análise final:\n")
cat("- β teórico:", round(beta_teorico, 4), "\n")
cat("- β empírico:", round(beta_empirico, 4), "\n")
cat("- Quociente (β empírico / β teórico):", round(quociente, 4), "\n")

# Análise adicional
cat("\nAnálise estatística adicional:\n")
cat("- Poder do teste teórico (1 - β):", round(1 - beta_teorico, 4), "\n")
cat("- Poder do teste empírico (1 - β empírico):", round(1 - beta_empirico, 4), "\n")
cat("- Diferença entre β empírico e teórico:", round(beta_empirico - beta_teorico, 4), "\n")

# Visualização dos resultados
if(require(ggplot2, quietly = TRUE)) {
  # Histograma das estatísticas T
  df_plot <- data.frame(
    T_valores = T_valores,
    Rejeita = rejeicoes
  )
  
  p1 <- ggplot(df_plot, aes(x = T_valores, fill = Rejeita)) +
    geom_histogram(bins = 50, alpha = 0.7, position = "identity") +
    geom_vline(xintercept = valor_critico, color = "red", linetype = "dashed", size = 1) +
    scale_fill_manual(values = c("FALSE" = "blue", "TRUE" = "red"),
                      labels = c("Não rejeita H0", "Rejeita H0")) +
    labs(title = "Distribuição das Estatísticas de Teste T",
         subtitle = paste("Valor crítico =", round(valor_critico, 2)),
         x = "Valor da Estatística T",
         y = "Frequência",
         fill = "Decisão") +
    theme_minimal()
  
  print(p1)
  
  # Comparação das médias amostrais
  p2 <- ggplot(data.frame(medias = medias_amostrais), aes(x = medias)) +
    geom_histogram(bins = 50, fill = "lightblue", alpha = 0.7) +
    geom_vline(xintercept = mu0, color = "red", linetype = "dashed", size = 1) +
    geom_vline(xintercept = mu1, color = "green", linetype = "dashed", size = 1) +
    labs(title = "Distribuição das Médias Amostrais",
         subtitle = paste("Linha vermelha: μ0 =", mu0, ", Linha verde: μ1 =", mu1),
         x = "Média Amostral",
         y = "Frequência") +
    theme_minimal()
  
  print(p2)
} else {
  cat("Nota: Para visualização, instale o pacote ggplot2\n")
}

# Resultado final destacado
cat("RESULTADO FINAL:\n")
cat("Quociente entre β empírico e β teórico:", round(quociente, 4), "\n")