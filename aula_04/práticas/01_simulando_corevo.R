# Nesta prática vamos simular a evolução correlacionada de duas características
# hipotéticas, Y e Z, em uma mesma linhagem. Faremos simulações considerando
# diferentes cenários de taxas evolutivas e tempo de divergência. Em cada cenário,
# vamos quantificar a correlação padrão das características no presente e
# avaliar se existe uma relação com a correlação evolutiva no passado. 

######################## SIMULANDO EVOLUÇÃO CORRELACIONADA  ####################

## Cenário temporal 
# tempo total (em milhões de anos)
tf = 1.0 
# tempo entre geração (em milhões de anos)
dt = 0.0001  
# vetor com o tempo de todas as gerações
ts = seq(0, tf, by = dt) 

## modelo BM multivariado:
# Matriz R
R = matrix(c(0.5, 0.4, 
             0.4, 0.5), 
            nrow = 2)

# Taxas evolutivas
sigmaY = R[1, 1]
sigmaZ = R[2, 2]
covYZ = R[1, 2]

# Correlação evolutiva
corevo = covYZ/ sqrt(sigmaY*sigmaZ)

## vetores para armazenar os valores das características
Y = c() 
Z = c() 
## valores iniciais das características
Y = 5 
Z = 1

## Simulação 
for (i in 2:length(ts)) {
  dS = MASS::mvrnorm(n = 1, mu = c(0, 0), Sigma = R)
  Y[i] = Y[i-1] + dS[1]
  Z[i] = Z[i-1] + dS[2] 
}

## Plot da simulação
par(mfrow = c(1,2))
plot(x = ts, 
     y = Y, 
     type = "l", 
     col = "black", 
     xlab = "Tempo (milhões de anos)", 
     ylab = "Características Y",
     main = paste0(
                   "sigma_sq Y: ", sigmaY,
                   "; Cor Evo: ", corevo
     )
)
plot(x = ts, 
     y = Z, 
     type = "l", 
     col = "darkgray", 
     xlab = "Tempo (milhões de anos)", 
     ylab = "Características Z",
     main = paste0(
                   "sigma_sq Z: ", sigmaZ,
                   "; Cor Evo: ", corevo
     )
)

### EM GRUPO:

## Vamos verificar os valores finais das características
Y[length(ts)]
Z[length(ts)]

## Vamos armazenar os valores finais de Y e Z das nossas simulações:
Ys = c()
Zs = c()

## Vamos calcular a correlação padrão entre as características
cor(Ys,Zs)

# Agora vamos comparar a correlação padrão e a correlação evolutiva.
c("Padrão" = cor(Ys,Zs), "Evolutiva" = corevo )

# simulação 1 cor padrão = ; cor evol = 0.8
# simulação 2 cor padrão = ; cor evol = 0.08
# simulação 3 cor padrão = ; cor evol = 0

## NOVOS EXPERIMENTOS:
# 2) Produza uma simulação com uma correlação evolutiva 10X menor que a original.
# 3) Produza uma simulação sem correlação evolutiva e com duração 10 X menor.
