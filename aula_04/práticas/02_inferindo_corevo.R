# Nesta prática vamos investigar se o hábitos alimentar influenciou a evolução 
# do aparato bucal dos peixes. Para isso, vamos analisar dados sobre a largura e
# o comprimento da cavidade bucal das espécies da família Centrarchidae. 
# Nós hipotetizamos que espécies piscívoras teriam uma maior dificuldade de 
# capturar presas caso sua cavidade bucal fosse desproporcional, enquanto que 
# espécies com outros hábitos não sofreriam essa dificuldade. Assim, esperamos
# que as espécies piscívoras tenham uma maior correlação evolutiva entre 
# a largura e o comprimento da boca do que as espécies com outros hábitos. 

####################### CARREGANDO BIBLIOTECAS E DADOS #########################

### bibliotecas
if (!require("phytools")) install.packages("phytools"); library("phytools")
if (!require("geiger")) install.packages("geiger"); library("geiger")
if (!require("nlme")) install.packages("nlme"); library("nlme")
if (!require("mvtnorm")) install.packages("mvtnorm"); library("mvtnorm")

### carregando filogenia
phy = readRDS("dados/centrarchidae_phy.RDS")
phy

### carregando dados fenotípicos
data = read.csv("dados/centrarchidae_data.csv",  h= T,  row.names=1)
head(data)

############################## PROCESSANDO DADOS ###############################

### verificando correspondência entre dados e árvore
chk = name.check(phy,data)
chk

### nome das espécies
spp = row.names(data)
### nomes das variáveis preditora e resposta
xname = "gape.width"
yname = "buccal.length"
### extraíndo variáveis
xvar = data[,xname]
yvar = data[,yname]
### nomeando valores por espécie
names(xvar) = names(yvar) = spp
### verificando vetores
xvar
yvar 

### extraíndo hábitos ancestrais
nodestates = phy$node.label

############################## VISUALIZANDO DADOS ##############################

### mapeando cores para hábito
color_map = c(
  "pisc" = "darkred",
  "non" = "turquoise"
)

### dividir visualização
par(mfrow=c(1,2))
### visualizando a árvores filogenética
plotSimmap(
  phy,
  colors = color_map,
  mar = c(2, 1, 1, 1)
  )
legend(
  "topleft",
  unique(data[,"feeding.mode"]),
  pch = 22,
  pt.bg = color_map,
  pt.cex = 1,
  cex=0.5
  )
axisPhylo()
### visualizando a distribuição dos dados 
plot(
  buccal.length~gape.width, 
  data = data,
  pch = 19,
  col = color_map[data$feeding.mode],
  xlab= "log largura bucal (mm)",
  ylab= "log comprimento bucal (mm)"
)
### retornar visualização única
par(mfrow=c(1,1))

# PARA PENSAR:
# Qual o hábito alimentar ancestral desse grupo de peixes?
# Visualmente, existe uma relação entre a largura e o comprimento bucal?
# Essa relação parece ser influenciada pelo hábito alimentar?

################# CONTRASTES FILOGENÉTICOS INDEPENDENTES ########################

# Os contrastes filogenéticos independentes (PICs) são as diferenças 
# das características entre pares de linhagens-irmãs padronizadas pelos 
# respectivos tempos de divergência entre essas linhagens. Esse método assume que 
# as características evoluíram por movimento browniano. Uma vez calculados, 
# os PICs permitem testar correlações evolutivas entre características sem inflar 
# o número de amostras independentes (graus de liberdade) nos modelos.
# Foi o primeiro método para inferir correlação evolutiva!

### calculando os contrastes para cada característica
xpic = pic(xvar, phy)
ypic = pic(yvar, phy)
### verificar valores dos contrastes
xpic
ypic

### ajustando regressão simples (sem efeito do modo de alimentação)
fit.pic1 = lm(ypic~xpic+0)
### verificando Normalidade dos resíduos
shapiro.test(resid(fit.pic1))
### calculando sustentação do modelo
sum.fit.pic1 = summary(fit.pic1)
### verificando parâmetros e sustentação
sum.fit.pic1

### ajustando regressão aninhada (com efeito do modo de alimentação)
fit.pic2 = lm(ypic~xpic:nodestates+0)
### verificando Normalidade dos resíduos
shapiro.test(resid(fit.pic2))
### calculando sustentação do modelo
sum.fit.pic2 = summary(fit.pic2)
### verificando parâmetros e sustentação
sum.fit.pic2

### visualizando modelos PGLS 
## dividir visualização
par(mfrow=c(1,2))
## primeiro modelo 
plot(
  ypic~xpic,
  pch = 19,
  col = "darkgray",
  cex = 1.2,
  las = 1,
  cex.axis = 0.7,
  cex.lab = 0.9,
  main = "Sem efeito do hábito",
  xlab = "PIC largura bucal",
  ylab = "PIC comprimento bucal"
)
abline(fit.pic1,lwd=2,col="darkgray")
## segundo modelo 
plot(
  ypic~xpic,
  pch = 19,
  col = color_map[nodestates],
  cex = 1.2,
  las =1,
  cex.axis = 0.7,
  cex.lab = 0.9,
  main = "Com efeito do hábito",
  xlab = "PIC largura bucal",
  ylab = "PIC comprimento bucal"
)
abline(
  a = 0, 
  b = fit.pic2$coefficients[1],
  lty = 3,
  lwd = 2,
  col = "turquoise"
)
abline(
  a = 0, 
  b = fit.pic2$coefficients[2],
  lty = 1,
  lwd = 2,
  col = "darkred"
)
## retornar visualização única
par(mfrow=c(1,1))

### extraindo valores de R2
r2 = setNames(
  c(sum.fit.pic1$r.squared , sum.fit.pic2$r.squared), 
  c("Sem hábito", "Com hábito")
)
### comparando modelos PIC
r2

# PARA PENSAR:
# Comparando os modelos PIC, qual possui o melhor ajuste?
# Baseado no melhor modelo, como é a correlação evolutiva das características?
# As estimativas do melhor modelo corroboram ou refutam nossa hipótese?

############# MÍNIMOS QUADRADOS GENERALIZADOS FILOGENÉTICOS ####################

# Os mínimos quadrados generalizados filogenéticos (PGLS) modelam a covariância 
# esperada dos resíduos de uma regressão linear a partir da árvore filogenética 
# (matriz de variância-covariância, VCV), ao invés de assumir resíduos 
# independentes e identicamente distribuídos. Esse método permite 
# diferentes modelos evolutivos para calcular a VCV dos erros (e.g. BM ou OU). 
# É matematicamente equivalente aos PICs sob movimento browniano puro, mas mais 
# flexível para incorporar parâmetros evolutivos e preditores categóricos.

### ajustando modelo BM
fitBM = fitContinuous(
  phy = phy, 
  dat = yvar,  
  model = "BM"
  )
### ajustando modelo OU
fitOU = fitContinuous(
  phy = phy, 
  dat = yvar,  
  model = "OU",
  )
### extraindo valores de AIC
aic = setNames(c(AIC(fitBM) , AIC(fitOU)), c("BM", "OU"))
### comparando modelos
aic

# PARA PENSAR:
#   Qual modelo melhor representa a evolução do comprimento da boca?
#   Esse modelo difere do modelo que é assumido no método dos contrastes?

### calculando VCV: 
## Se BM for o melhor modelo:
sigma_sq = fitBM$opt$sigsq
vcv_mtx = corBrownian(value = sigma_sq, phy = phy, form=~spp)
## Se OU for o melhor modelo:
alpha = fitOU$opt$alpha
vcv_mtx = corMartins(value = alpha, phy = phy, form=~spp, fixed = T)

# IPORTANTE:
#   Note que a VCV é calculada com base em diferentes parâmetros
#   dependendo do modelo evolutivo selecionado para a característica. 

### ajustando PGLS simples (sem efeito do modo de alimentação)
fit.pgls1 = gls(
  buccal.length~gape.width,
  data = data,
  correlation = vcv_mtx
  )
### verificando normalidade dos resíduos
shapiro.test(resid(fit.pgls1))
### calculando sustentação do modelo
sum.fit.pgls1 = summary(fit.pgls1)
### verificando parâmetros e sustentação
sum.fit.pgls1

### ajustando PGLS aninhado (com efeito do modo de alimentação)
fit.pgls2 = gls(
  buccal.length~gape.width:feeding.mode,
  data = data,
  correlation = vcv_mtx
)
### verificando normalidade dos resíduos
shapiro.test(resid(fit.pgls2))
### calculando sustentação do modelo
sum.fit.pgls2 = summary(fit.pgls2)
### verificando parâmetros e sustentação
sum.fit.pgls2

### visualizando modelos PGLS 
## dividir visualização
par(mfrow=c(1,2))
## primeiro modelo 
plot(
  buccal.length~gape.width, 
  data = data,
  pch = 19,
  col = "darkgray",
  cex = 1.2,
  las = 1,
  cex.axis = 0.7,
  cex.lab = 0.9,
  main = "Sem efeito do hábito",
  xlab = "log largura bucal (mm)",
  ylab = "log comprimento bucal (mm)"
)
abline(fit.pgls1, lwd=2,col="darkgray")
## segundo modelo 
plot(
  buccal.length~gape.width, 
  data = data,
  col = color_map[data$feeding.mode],
  pch = 19,
  cex = 1.2,
  las = 1,
  cex.axis = 0.7,
  cex.lab = 0.9,
  main = "Com efeito do hábito",
  xlab = "log largura bucal (mm)",
  ylab = "log comprimento bucal (mm)"
)
abline(
  a = fit.pgls2$coefficients[1], 
  b = fit.pgls2$coefficients[2],
  lty = 3,
  lwd = 2,
  col = "turquoise"
  )
abline(
  a = fit.pgls2$coefficients[1], 
  b = fit.pgls2$coefficients[3],
  lty = 1,
  lwd = 2,
  col = "darkred"
  )
## retornar visualização única
par(mfrow=c(1,1))

### extraíndo valores de AIC
aic = setNames(
  c(sum.fit.pgls1$AIC, sum.fit.pgls2$AIC), 
  c("Sem hábito", "Com hábito")
)
### comparando modelos de PGLS
aic

# PARA PENSAR:
# Comparando os modelos PIC, qual possui o melhor ajuste?
# Baseado no melhor modelo, como é a correlação evolutiva das características?
# As estimativas do melhor modelo corroboram ou refutam nossa hipótese?

############################# INFERÊNCIA POR MATRIZ R ##########################

### ajustando matriz com taxas e correlação fixas (sem efeito do modo de alimentação)
fit.r1 = evolvcv.lite(
  tree = phy, 
  X = data[,c(xname,yname)],
  models = "1"
)
### verificando ajuste
fit.r1
### extraíndo correlação evolutiva
r1.corevo =  setNames(
  c(cov2cor(fit.r1$model$R)[1,2], cov2cor(fit.r1$model$R)[1,2]),
  c("non", "pisc")
)
### verificando correlação evolutiva
r1.corevo 

### ajustando matriz matriz com taxas e correlação variáveis (com efeito do modo de alimentação)
fit.r2 = evolvcv.lite(
  tree = phy, 
  X = data[,c(xname,yname)],
  models = "3"
)
### verificando ajuste
fit.r2
### extraíndo correlação evolutiva
r2.corevo =  setNames(
  c(cov2cor(fit.r2$model$R[[1]])[1,2], cov2cor(fit.r2$model$R[[2]])[1,2]),
  c("non", "pisc")
)
### verificando correlação evolutiva
r2.corevo 

### visualizando modelos de correlação evolutiva 
## limites
x = y = seq(-0.05, 0.05, length.out = 100)
## dividir visualização
par(mfrow=c(1,2))
## primeiro modelo 
plot(
  NA, 
  xlim = range(x), 
  ylim = range(y), 
  main = "Sem efeito do hábito"
  )
contour(
  x, 
  y, 
  z = outer(x, y, function(x, y)
    {dmvnorm(cbind(x, y), mean = c(0,0), sigma = fit.r1$model$R)}), 
  add = TRUE,          
  col = "darkgray",    
  lwd = 2,           
  nlevels = 5
  ) 
## segundo modelo
plot(
  NA, 
  xlim = range(x), 
  ylim = range(y), 
  main = "Com efeito do hábito"
)
contour(
  x, 
  y, 
  z = outer(x, y, function(x, y)
    {dmvnorm(cbind(x, y), mean = c(0,0), sigma = fit.r2$model3$R$non)}), 
  add = TRUE,          
  col = "turquoise",     
  lwd = 2,           
  nlevels = 5
) 
contour(
  x, 
  y, 
  z = outer(x, y, function(x, y)
    {dmvnorm(cbind(x, y), mean = c(0,0), sigma = fit.r2$model3$R$pisc)}), 
  add = TRUE,          
  col = "darkred",    
  lwd = 2,           
  nlevels = 5
) 
## retornar visualização única
par(mfrow=c(1,1))

### extraíndo valores de AIC
aic = setNames(
  c(fit.r1$model$AIC, fit.r2$model$AIC), 
  c("Sem hábito", "Com hábito")
)
### comparando modelos de correlação evolutiva
aic

# PARA PENSAR:
# Comparando os modelos PIC, qual possui o melhor ajuste?
# Baseado no melhor modelo, como é a correlação evolutiva das características?
# As estimativas do melhor modelo corroboram ou refutam nossa hipótese?

################################### TAREFA #####################################

# Compare as estimativas de correlação evolutiva entre os diferentes métodos. 
# Existe similaridade entre os métodos? Eles corroboram ou refutam a hipótese? 

