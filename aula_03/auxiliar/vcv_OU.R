####################### EFEITOS DO SIGMA E ALPHA NA VCV ########################

### tempo total das linhagens
t = 1
### tempo compartilhado
s = 0.5
### diferentes taxas evolutivas 
sigma2_vals = c(0.1, 0.2, 0.3, 0.4, 0.5)
### diferentes taxas de arraste 
alpha_vals  = c(0.1, 0.2, 0.3, 0.4, 0.5)

############################## EFEITO NA VARIÂNCIA #############################

### função de variância no modelo OU
calc_var = function(sigma2, alpha) {
  (sigma2 / (2 * alpha)) * (1 - exp(-2 * alpha * t))
}
### matriz de variâncias
var_mat = outer(sigma2_vals, alpha_vals, calc_var)

### plot variância
par(mfrow = c(1,1))
## mapa de calor
image(x = sigma2_vals,
      y = alpha_vals,
      z = var_mat,
      col = hcl.colors(20, "YlOrRd", rev = TRUE),
      xlab = "sigma2",
      ylab = "alpha",
      main = "Variância esperada no modelo OU")
## grade valores
grade = expand.grid(sigma2 = sigma2_vals, alpha = alpha_vals)
grade$variancia = as.vector(var_mat)
text(grade$sigma2, grade$alpha, labels = round(grade$variancia, 2), cex = 0.85)

############################ EFEITO NA COVARIÂNCIA #############################

### função de covariância no modelo OU
calc_covar = function(sigma2, alpha) {
  (sigma2 / (2 * alpha)) * (1 - exp(-2 * alpha * s) ) * ( exp(-2 * alpha * (t-s) ))
} 
### matriz de covariâncias 
covar_mat = outer(sigma2_vals, alpha_vals, calc_covar)

### plot covariância
par(mfrow = c(1,1))
## mapa de calor
image(x = sigma2_vals,
      y = alpha_vals,
      z = covar_mat,
      col = hcl.colors(20, "YlOrRd", rev = TRUE),
      xlab = "sigma2",
      ylab = "alpha",
      main = "Covariância esperada no modelo OU")
## grade de valores
grade = expand.grid(sigma2 = sigma2_vals, alpha = alpha_vals)
grade$covariancia = as.vector(covar_mat)
text(grade$sigma2, grade$alpha, labels = round(grade$covariancia, 2), cex = 0.7)
