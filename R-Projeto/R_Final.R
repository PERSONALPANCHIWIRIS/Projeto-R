#_________________________________PERGUNTA 4____________________________________
lambda <- 19
k <- 6

# 1. Expected value using gamma
E_gamma <- lambda * gamma(1 + 1/k)
cat("Valor esperado usando o gamma:\n")
cat("E(X)=", E_gamma, "\n\n")

set.seed(2479)
amostra <- rweibull(9500, shape = k, scale = lambda)
E_monte_carlo <- mean(amostra)
cat("Valor esperado usando Monte-Carlo (9500 observações):\n")
cat("E(X)=", E_monte_carlo, "\n\n")

abs_difference <- abs(E_gamma - E_monte_carlo)
round(abs_difference, 4)
cat("Diferença=", abs_difference, "\n")

cat("Valor gamma:", round(E_gamma, 6), "\n")
cat("Valor Monte-Carlo:", round(E_monte_carlo, 6), "\n")
cat("Diferença absoluta final:", round(abs_difference, 4), "\n")

#_______________________________PERGUNTA 5______________________________________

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

#__________________________PERGUNTA 6___________________________________________
n <- 11
x <- 5.8
k <- 0:floor(x)
exact_prob <- (1/factorial(n)) * sum((-1)^k * choose(n, k) * (x - k)^n)
exact_prob

mu <- 0.5 * n
sigma <- sqrt(n / 12)
tlc_prob <- pnorm(5.8, mean = mu, sd = sigma)
tlc_prob

set.seed(3246)
m <- 120
n <- 11
samples <- replicate(m, sum(runif(n, 0, 1)))
sim_prob <- mean(samples <= 5.8)
sim_prob

dev_tlc <- abs(exact_prob - tlc_prob)
dev_tlc

dev_sim <- abs(exact_prob - sim_prob)
dev_sim

ratio <- dev_tlc / dev_sim
round(ratio, 4)

#___________________________________PERGUNTA 7_________________________________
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

#__________________________________PERGUNTA 8___________________________________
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

#__________________________PERGUNTA 9___________________________________________
set.seed(4958)  
m <- 800        
n <- 18         
mu0 <- 3        
mu1 <- 4.8      
alpha <- 0.02   

#Amostras para H1
amostras <- matrix(rexp(m * n, rate = 1/mu1), nrow = m, ncol = n)

realizar_teste <- function(amostra, mu0, alpha) {
  T0 <- (2 * n * mean(amostra)) / mu0
  valor_critico <- qchisq(1 - alpha, df = 2 * n)
  T0 > valor_critico  #TRUE rejeitaria o H0
}

#Filtramos aqueles que não correspondem
resultados <- apply(amostras, 1, realizar_teste, mu0 = mu0, alpha = alpha)

beta_hat <- mean(!resultados)  #Proporção de vezes que não rejeitamos H0
#proporção de erro onde estamos em H1, mas considera-se H0

valor_critico <- qchisq(1 - alpha, df = 2 * n)
#Estamos em H1, vemos os casos onde H0 é verdadeiro
beta_teorico <- pchisq(valor_critico * mu0 / mu1, df = 2 * n)

quociente <- beta_hat / beta_teorico

list(
  beta_hat = round(beta_hat, 4),
  beta_teorico = round(beta_teorico, 4),
  quociente = round(quociente, 4)
)

#___________________________PERGUNTA 10_________________________________________
set.seed(5266)
amostra_original <- c(4, 1.4, 0.5, 4.7, 4, 3.5, 6.2, 2.5, 5.1, 7.3, 4.8, 3,
                      4.3, 3.3, 5.8, 7.1, 1.2, 2.5, 8, 3.8, 6.6, 6.3, 3.7,
                      5.7, 5.5, 4.1, 7.1, 2.3, 5.8, 5.5, 5.6, 3.1, 5, 2.4,
                      3.6, 2.5, 3.4, 2.7, 5.4, 3.8, 3.4, 6, 2.7, 7.4, 5.1,
                      9.5, 3, 5.4, 1.1, 3.9, 8.4, 4.8, 6.8, 9.7, 5.2, 4.4,
                      2.4, 6.6, 2.2, 5.6, 3.7, 3.5, 1.1, 1.4, 3.1, 3.4, 0.3,
                      4, 5.5, 1.5, 6.6, 3.8, 4.8, 2.2, 5, 4.2, 6, 1.5, 6.4,
                      5.4, 2.6, 4.3, 3.6, 4.4, 3.1, 2, 4.7, 1.8, 2.7, 3.7,
                      2.8, 4, 4.3, 4.7, 3.8, 5.6, 2.7, 1.3, 3.9, 4.9, 1.2, 
                      1.5, 4.3, 2.6, 3.7, 5.4, 1.8, 4.8, 6.2, 4.3, 0.9, 4.4,
                      9.2, 5.5, 2.5, 2, 3.7, 7.1, 5, 6, 2, 6.3, 8.1, 2.4,
                      5.4, 1.7, 6.9, 2.9, 2, 4, 3.7, 6.4, 9.1, 5.1, 7.4, 2.3,
                      8.4, 2.3, 0.8, 2.8, 4.7, 3, 1.6, 2.7, 8.2, 8.3, 4.3,
                      0.7, 6.2, 0.8, 7.1, 2.2, 3.5, 3.7, 5.5, 5.8, 4.3, 5.1,
                      2.5, 3.4, 1.2, 3, 4.8, 5.5, 2.7, 4.2, 4.4, 2.9, 2.8,
                      5.4, 4.3, 1.4, 6.8, 4.7, 2.4, 5.5, 1, 5.7, 4.1, 2.9,
                      2.6, 7.9, 5.6, 3.4, 4.7, 2.5, 5.7, 7.3, 1.2, 1.7, 5,
                      0.7, 5.9, 2.8, 5.8, 4.4, 3.9, 8, 5, 3, 3.7, 2.9, 6.9,
                      3.9, 2.1, 1.6, 2.9, 3.8, 0.9, 9, 7.4, 6.4, 1.7, 4.1,
                      1.4, 4.3, 2.7, 3.2, 3.5, 1.2, 6.7, 1.8, 2.3, 3.6, 5.4,
                      1.8, 2.1, 3.4, 1.3, 6.3)
subamostra <- sample(amostra_original, 183, replace = FALSE)

sigma <- 3.1
prob_classes <- seq(0, 1, length.out = 7)  #Dividir tudo em 6 partes iguais
limites_classes <- sqrt(-2 * sigma^2 * log(1 - prob_classes))
limites_classes[1] <- 0  # Garantir que o primeiro limite é 0

freq_obs <- table(cut(subamostra, breaks = limites_classes, include.lowest = TRUE))

freq_esp <- rep(183 / 6, 6)
estatistica <- sum((freq_obs - freq_esp)^2 / freq_esp)
valor_p <- pchisq(estatistica, df = 5, lower.tail = FALSE)
cat("Resultado: ", valor_p)