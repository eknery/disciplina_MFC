library(emdbook) 
library(stats4)
library(ape)

############################### FUNÇÃO ML PARA OU ##############################

lnlOU = function(sigma_sq, alpha, theta, yA, yB, t, s) {
  # Vetor com fenótipos observados
  traits = c(yA, yB)
  # Média esperada nas pontas sob ótimo evolutivo theta
  mean_vector = c(theta, theta)
  # Variância nas pontas (tempo total t) e covariância (tempo compartilhado s)
  var = (sigma_sq / (2 * alpha)) * (1 - exp(-2 * alpha * t))
  covar  = (sigma_sq / (2 * alpha)) * exp(-2 * alpha * (t - s)) * (1 - exp(-2 * alpha * s))
  # Matriz de covariância e covariância
  vcv = matrix(c(var, covar, 
                 covar,  var), 
               nrow = 2, ncol = 2)
  
  # Cálculo da log-verossimilhança
  lnl = -dmvnorm(x = traits, 
                 mu = mean_vector, 
                 Sigma = vcv, 
                 log = TRUE)
  
  # Retorna a log-verossimilhança
  return(lnl)
}

###################################### MLE ###################################

### valores observados
t  = 1   # tempo total da árvore
s  = 0.5 # tempo compartilhado entre as espécies
yA = 1.5 # valor da característica para espécie A
yB = 0.5 # valor da característica para espécie B

### montando uma árvore filogenética
text.string = paste0("((A:", t - s, ",B:", t - s, "):", s, ");")
tree = read.tree(text = text.string)

## visualizando árvore filogenética
plot(tree)
axisPhylo()

### achar MLE
mle(minuslogl = lnlOU, 
    start = list(sigma_sq = 1,
                 alpha = 1, 
                 theta = mean(c(yA, yB)), 
                 yA = yA, 
                 yB = yB, 
                 t = t, 
                 s = s), 
    fixed = list(yA = yA, 
                 yB = yB, 
                 t = t, 
                 s = s),
    lower = c(sigma_sq = 1e-6, alpha = 1e-6, theta = -1e6,
              yA = -Inf, yB = -Inf, t = -Inf, s = -Inf),
    upper = c(sigma_sq = Inf, alpha = Inf, theta = 1e6,
              yA = Inf, yB = Inf, t = Inf, s = Inf),
    method = "L-BFGS-B"
)
