# TABELA 4 - TAXA DE COBERTURA: DEVIANCE EXATA ----------------------------

set.seed(123)

# Definindo os valores ----------------------------------------------------
tam_amostra <- 500
porcentagem <- 0.02
repeticoes  <- 500
contem      <- 0
q <- qchisq(0.95, df = 1)

# Criando a tabela --------------------------------------------------------

if (!exists("tabela_4_deviance")) {
  tabela_4_deviance <- data.frame(
    n = integer(),
    p = numeric(),
    total_contem = integer(),
    taxa_cobertura = numeric()
  )
}


# Criando laço de repetição -----------------------------------------------

for (j in 1:repeticoes) {
  
  # Bernoulli
  y <- rbinom(n = tam_amostra, size = 1, prob = porcentagem)
  p_pont <- mean(y)
  
  # Limites do IC por deviance exata
  if (p_pont == 0) {
    
    # solução fechada
    li <- 0
    ls <- 1 - exp(-q / (2 * tam_amostra))
  } else if (p_pont == 1) {
    li <- exp(-q / (2 * tam_amostra))
    ls <- 1
  } else {
    
    # equação da deviance exata menos o quantil qui-quadrado
    f <- function(p) {
      2 * tam_amostra * (p_pont * log(p_pont / p) +
                           (1 - p_pont) * log((1 - p_pont) / (1 - p))) - q
    }
    # uma raiz de cada lado de p_pont
    li <- uniroot(f, interval = c(1e-12, p_pont), tol = 1e-10)$root
    ls <- uniroot(f, interval = c(p_pont, 1 - 1e-12), tol = 1e-10)$root
  }
  
  # Verificando se o intervalo contém p
  if (porcentagem >= li && porcentagem <= ls) {
    contem <- contem + 1
  }
}

# Adicionando na tabela
tabela_4_deviance <- rbind(tabela_4_deviance, data.frame(
  n = tam_amostra,
  p = porcentagem,
  total_contem = contem,
  taxa_cobertura = contem / repeticoes
))

View(tabela_4_deviance)
