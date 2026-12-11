library(stats4)
library(ape)
library(expm) 

############################## FUNÇÃO ML PARA MK ###############################

### função de verossimilhança para Mk
lnlMK = function(q12, q21, yA, yB, tsp) {
  # 1. Matriz de taxas instantâneas Q
  Q = matrix(c(-q12,  q12, 
               q21, -q21), nrow = 2, byrow = TRUE)
  # 2. Matriz de probabilidades de transição P(t) = exp(Q * t)
  Pt = expm(Q * tsp)
  # 3. Frequências estacionárias na raiz (equilíbrio do modelo Mk)
  pi_anc = c(q21, q12) / (q12 + q21)
  # 4. Verossimilhança marginalizando o estado ancestral desconhecido (1 ou 2)
  lik = sum(pi_anc * Pt[, yA] * Pt[, yB])
  # 5. Retorna a log-verossimilhança NEGATIVA para minimização
  return(-log(lik))
}

###################################### MLE #####################################

### Cenário temporal
t = 10 # tempo total da árvore
s = 2 # tempo compartilhado
tsp = t - s # tempo de evolução independente de cada espécie
### montando uma árvore filogenética
text.string = paste0("((A:", tsp, ",B:", tsp, "):", s, ");")
tree = read.tree(text = text.string)
### visualizando árvore filogenética
plot(tree)
axisPhylo()

### Valores observados
yA = 1
yB = 2

### Achar MLE (usando L-BFGS-B para impedir taxas negativas)
fit = mle(
  minuslogl = lnlMK, 
  start = list(q12 = 0.1, q21 = 0.1), 
  fixed = list(yA = yA, yB = yB, tsp = tsp),
  method = "L-BFGS-B",
  lower = list(q12 = 1e-6, q21 = 1e-6)
)

### verificar resultado
summary(fit)
