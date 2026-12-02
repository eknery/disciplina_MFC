library(emdbook) 
library(stats4)
library(ape)

############################### FUNÇÃO ML PARA BM ##############################

lnlBM = function(sigma_sq, yA, yB, t, s) {
  # Vetor com fenótipo observados
  traits = c(yA, yB)
  # Fenótipo ancestral igual à média
  mu = mean(c(yA, yB))
  mean_vector = c(mu, mu)
  # Matriz de variância e covariância
  vcv = sigma_sq * matrix(c(t, s, 
                            s, t), 
                           nrow = 2, ncol = 2)
  # Calculo da log-verossimilhança
  lnl = -dmvnorm(x = traits, 
                  mu = mean_vector, 
                  Sigma = vcv, 
                  log = TRUE
                )
  # Retorna a log-verossimilhança
  return(lnl)
}

###################################### MLE ###################################

### valores observados
t = 1 # tempo total da árvore
s = 0.5 # tempo compartilhado entre as espécies
yA =  1.5 # valor da característica para espécie A
yB = 0.5 # valor da característica para espécie B

### montando uma árvore filogenética
text.string = paste0("((A:",t-s,",B:",t-s,"):",s,");")
tree = read.tree(text = text.string)
## visualizando árvore filogenética
plot(tree)
axisPhylo()

### achar MLE
mle(minuslogl = lnlBM, 
    start = list(sigma_sq = 1,
                 yA = yA, 
                 yB = yB, 
                 t = t, 
                 s = s), 
    fixed = list(yA = yA, 
                 yB = yB, 
                 t = t, 
                 s = s),
    method = "L-BFGS-B"
    )
