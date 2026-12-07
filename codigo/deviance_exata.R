# Montar o IC de verossimilhança (Deviance exata) para uma tamanho de amostra n=500
# e analisar a taxa de cobertura

# Estimação Intervalar ----------------------------------------------------
# Exemplo: Bernoulli - seguindo exemplo na UFPR Virtual

library(rootSolve)
grid.p <- seq(0.001, 0.999, length = 200)
y <- rbinom(n = 500, size = 1, prob = 0.02)

# Função de Verossimilhança -----------------------------------------

lik <- function(p, y) {
  L <- prod(dbinom(y, size = 1, prob = p))
  return(L)
}
# Aplicando a função de log-verossimilhança a cada possível valor de p
L.p <- sapply(grid.p, lik, y = y)

# Função de verossimilhança relativa
p_pont <- mean(y)
LR.p <- L.p / lik(p = p_pont, y = y)

# Função de log-verossimilhança -------------------------------------------

llik <- function(p, y){
  ll = sum(dbinom(y, size = 1, prob = p, log = TRUE))
  return(ll)
}
# Aplicando a função de log-verossimilhança a cada possível valor de p
ll.p <- sapply(grid.p, llik, y = y)

# Função Deviance exata (provavelmente tirar essa parte) ---------------------------------------------------------

dev.p <- 2 * (llik(p = p_pont, y = y) - ll.p)

# Gráficos a função de verossimilhança relativa e as funções devia --------

op <- par(mfrow = c(1, 2))
plot(grid.p, LR.p, type = "l",
     ylab = expression(LR(p)), xlab = expression(p))
abline(h = 0.146)

plot(grid.p, dev.p, type = "l",
     ylab = expression(LR(p)), xlab = expression(p))
abline(h = qchisq(0.95, df = 1))
par(op)

# Equação da deviance -----------------------------------------------------

ICdev <- function(p, p_pont, y, conf = 0.95) {
  d <- 2 * (llik(p = p_pont, y = y) - llik(p = p, y =y))
  return(d - qchisq(conf, df = 1))
}

# Limites do IC para deviance exata ---------------------------------------

limites_dev_exata <- function(y, conf = 0.95) {
  n <- length(y)
  p_pont <- mean(y)
  q <- qchisq(conf, df = 1)
  
  # Essa parte foi estruturada pela IA
  # Casos extremos: solução fechada
  if (p_pont == 0) return(c(0, 1 - exp(-q / (2 * n))))
  if (p_pont == 1) return(c(exp(-q / (2 * n)), 1))
  
  f <- function(p) ICdev(p, p_pont = p_pont, y = y, conf = conf)
  
  # A deviance é mínima em p^, então há uma raiz de cada lado
  li <- uniroot(f, interval = c(1e-12, p_pont), tol = 1e-10)$root
  ls <- uniroot(f, interval = c(p_pont, 1 - 1e-12), tol = 1e-10)$root
  
  return(c(li, ls))
}

# Taxa de cobertura -------------------------------------------------------

taxa_cobertura_deviance <- function(tam_amostra, porcentagem, repeticoes = 500, conf = 0.95) {
  contem <- 0
  
  for(j in 1:repeticoes) {
    y <- rbinom(n = tam_amostra, size = 1, prob = porcentagem)
    lim <- limites_dev_exata(y, conf = conf)
    
    # Condição para inserir na taxa de cobertura
    if (porcentagem >= lim[1] & porcentagem <= lim[2]) {
      contem <- contem + 1
    }
  }
  
  # Cosntruindo a tabela
  data.frame(
    n = tam_amostra,
    p = porcentagem,
    total_contem = contem,
    taxa_cobertura = contem / repeticoes
  )
}

# Gerando os valores 
set.seed(123)

tamanho_n <- c(10, 30, 50, 100, 500, 1000, 5000)
valores_p <- c(0.02, 0.05, 0.10, 0.50, 0.70, 0.95, 0.98)

combinacoes <- expand.grid(n = tamanho_n, p = valores_p)

tabela_cobertura_dev_exata <- do.call(
  rbind,
  lapply(seq_len(nrow(combinacoes)), function(i) {
    taxa_cobertura_deviance(
      tam_amostra = combinacoes$n[i],
      porcentagem = combinacoes$p[i],
      repeticoes  = 500
    )
  })
)

View(tabela_cobertura_dev_exata)
