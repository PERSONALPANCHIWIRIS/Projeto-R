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