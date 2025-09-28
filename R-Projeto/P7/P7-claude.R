# Estimação por Máxima Verosimilhança para Distribuição Gamma
# X ~ Gamma(α, λ) com f(x) = (λ^α / Γ(α)) * x^(α-1) * e^(-λx)

# Dados do problema
n <- 16  # tamanho da amostra
soma_xi <- 120.68  # Σxi
soma_log_xi <- 32.2  # Σlog(xi)

cat("=== DADOS DA AMOSTRA ===\n")
cat("Tamanho da amostra (n):", n, "\n")
cat("Soma dos valores (Σxi):", soma_xi, "\n")
cat("Soma dos logaritmos (Σlog(xi)):", soma_log_xi, "\n")
cat("Média amostral:", soma_xi/n, "\n")
cat("Média dos logaritmos:", soma_log_xi/n, "\n\n")

# Para a distribuição Gamma(α, λ), as equações de máxima verosimilhança são:
# 1) λ̂ = α̂ / x̄, onde x̄ é a média amostral
# 2) ψ(α̂) - log(α̂) = log(x̄) - (1/n)Σlog(xi)
# onde ψ(α) = Γ'(α)/Γ(α) é a função digamma

# Calcular estatísticas necessárias
x_barra <- soma_xi / n
log_x_barra <- log(x_barra)
media_log_xi <- soma_log_xi / n

# Lado direito da equação para α
lado_direito <- log_x_barra - media_log_xi

cat("=== CÁLCULOS INTERMEDIÁRIOS ===\n")
cat("Média amostral (x̄):", round(x_barra, 4), "\n")
cat("log(x̄):", round(log_x_barra, 4), "\n")
cat("(1/n)Σlog(xi):", round(media_log_xi, 4), "\n")
cat("log(x̄) - (1/n)Σlog(xi):", round(lado_direito, 4), "\n\n")

# Função para resolver numericamente: ψ(α) - log(α) = lado_direito
# onde ψ(α) é a função digamma
equacao_alpha <- function(alpha) {
  digamma(alpha) - log(alpha) - lado_direito
}

# Usar uniroot para encontrar α̂ no intervalo [0.1, 100]
cat("=== RESOLUÇÃO NUMÉRICA ===\n")
cat("Resolvendo: ψ(α) - log(α) =", round(lado_direito, 4), "\n")

# Encontrar α̂
resultado_alpha <- uniroot(equacao_alpha, interval = c(0.1, 100))
alpha_hat <- resultado_alpha$root

cat("α̂ =", round(alpha_hat, 6), "\n")

# Calcular λ̂
lambda_hat <- alpha_hat / x_barra
cat("λ̂ = α̂/x̄ =", round(alpha_hat, 6), "/", round(x_barra, 4), "=", round(lambda_hat, 6), "\n\n")

# Calcular o comprimento modal
# Para distribuição Gamma(α, λ), a moda é (α-1)/λ quando α > 1
if (alpha_hat > 1) {
  moda <- (alpha_hat - 1) / lambda_hat
  cat("=== COMPRIMENTO MODAL ===\n")
  cat("Moda = (α̂ - 1)/λ̂ = (", round(alpha_hat, 6), "- 1) /", round(lambda_hat, 6), "\n")
  cat("Moda =", round(alpha_hat - 1, 6), "/", round(lambda_hat, 6), "\n")
  cat("Moda =", round(moda, 6), "\n")
  cat("Comprimento modal (2 casas decimais):", round(moda, 2), "cm\n\n")
} else {
  cat("ATENÇÃO: α̂ ≤ 1, a distribuição não tem moda no interior do domínio.\n\n")
}

# Verificação das estimativas
cat("=== VERIFICAÇÃO ===\n")
cat("Verificando a equação: ψ(α̂) - log(α̂) = lado_direito\n")
lado_esquerdo <- digamma(alpha_hat) - log(alpha_hat)
cat("ψ(", round(alpha_hat, 4), ") - log(", round(alpha_hat, 4), ") =", round(lado_esquerdo, 6), "\n")
cat("Lado direito =", round(lado_direito, 6), "\n")
cat("Diferença =", round(abs(lado_esquerdo - lado_direito), 8), "\n\n")

# Resumo final
cat("=== RESULTADOS FINAIS ===\n")
cat("Estimativa de α:", round(alpha_hat, 6), "\n")
cat("Estimativa de λ:", round(lambda_hat, 6), "\n")
cat("Comprimento modal dos ovos:", round(moda, 2), "cm\n\n")

# Informações adicionais sobre a distribuição estimada
cat("=== PROPRIEDADES DA DISTRIBUIÇÃO ESTIMADA ===\n")
media_teorica <- alpha_hat / lambda_hat
variancia_teorica <- alpha_hat / (lambda_hat^2)
desvio_teorico <- sqrt(variancia_teorica)

cat("Média teórica E[X] = α/λ =", round(media_teorica, 4), "\n")
cat("Variância teórica Var(X) = α/λ² =", round(variancia_teorica, 4), "\n")
cat("Desvio padrão teórico =", round(desvio_teorico, 4), "\n")
cat("Coeficiente de variação = DP/Média =", round(desvio_teorico/media_teorica, 4), "\n")

# Comparação com dados amostrais
cat("\nComparação com dados amostrais:\n")
cat("Média amostral:", round(x_barra, 4), "\n")
cat("Média teórica:", round(media_teorica, 4), "\n")
cat("Diferença:", round(abs(x_barra - media_teorica), 6), "\n")