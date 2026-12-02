# Nesta prática vamos investigar se a evolução de defesas mecânicas é uma grande 
# vantagem para as plantas. Para isso, vamos analisar dados sobre a presença 
# de espinhos foliares em espécies da família Arecaceae. Nós hipotetizamos 
# que espécies que evoluíram espinhos diminuiram a herbivoria e conseguiram 
# uma maior persistência, transmitindo os espinhos para as próximas gerações. 
# Assim, esperamos que as taxas de ganho de espinhos sejam maiores do que a 
# taxas de perda de espinhos. 

######################## CARREGANDO DADOS E BIBLIOTECAS ########################

### bibliotecas
if (!require("phytools")) install.packages("phytools"); library("phytools")
if (!require("geiger")) install.packages("geiger"); library("geiger")
if (!require("corHMM")) install.packages("corHMM");library("corHMM")

### carregando árvore filogenética
phy = read.tree("dados/arecaceae_phy.tre")
phy

### carregando dados fenotípicos
data = read.csv("dados/arecaceae_data.csv",  h= T,  row.names=1)
head(data)

############################## FUNÇÕES ÚTEIS ##################################

### função para extrair estado mais provável
get_state = function(prob_data) {
  if (is.null(colnames(prob_data))) {
    stop("Input data must have column names representing the states.")
  }
  apply(prob_data, 1, function(row) {
    max_prob = max(row, na.rm = TRUE)
    best_states = names(row)[which(row == max_prob)]
    paste(best_states, collapse = "&")
  })
}

############################# PROCESSANDO DADOS ###############################

### verificando correspondência entre dados e árvore
chk = name.check(phy,data)
summary(chk)

### retirando terminais ausentes nos dados fenotípicos
phy_fix = drop.tip(phy,chk$tree_not_data)
### verificando correspondência após ajuste
chk = name.check(phy_fix ,data)
chk

### vetor com o estado mais provável
trait = colnames(data)[max.col(data)]
### nomeando vetor
names(trait) = row.names(data)
### verificando vetor de estados
trait

### vector with name of states
state_names = colnames(data)
### numbers of states
state_n = length(state_names)
  
############################# VISUALIZANDO DADOS ##############################

### cores para cada estado
color_map =c(
  "armless" = "goldenrod",
  "spiny" = "darkblue"
  )

### plotando árvore com estados
plotTree(
  tree = phy_fix,
  fsize = 0.4,
  mar = c(2, 1, 1, 1)
  )
tiplabels(
  pie = data,
  piecol = color_map,
  cex = 0.2
  )
legend(
  "bottomleft",
   legend = colnames(data),
   pch = 22,
   pt.cex = 1.5,
   pt.bg = color_map,
   bty= "n",
   cex=1
  )
axisPhylo()

####################### AJUSTANDO MATRIZES DE TRANSIÇÃO ########################

### matriz com taxa única (equal rates, ER)
er.mtx = matrix(c(
  0,1,
  1,0
),state_n,state_n,byrow=TRUE,
dimnames = list(state_names,state_names))
### ajustando matriz com taxa única
fitER = fitDiscrete(
  phy = phy_fix,
  dat = trait,
  model = er.mtx
  )
### visualizando matriz
plot(fitER, show.zeros=FALSE)

### matriz com taxa diferentes (all rates different, ARD)
ard.mtx = matrix(c(
  0,1,
  2,0
),state_n,state_n,byrow=TRUE,
dimnames = list(state_names,state_names))
### ajustando matriz com todas as taxas diferentes
fitARD = fitDiscrete(
  phy = phy_fix,
  dat = trait,
  model = ard.mtx
  )
### visualizando matriz
plot(fitARD, show.zeros=FALSE)

### matriz com 'ganhos' apenas
gain.mtx = matrix(c(
  0,1,
  0,0
  ),state_n,state_n,byrow=TRUE,
  dimnames = list(state_names,state_names))
### ajustando matriz de 'ganhos' apenas
fitGain = fitDiscrete(
  phy = phy_fix,
  dat = trait,
  model = gain.mtx
)
### visualizando matriz
plot(fitGain, show.zeros=FALSE)

### matriz com 'perdas' apenas
loss.mtx = matrix(c(
  0,0,
  1,0
),state_n,state_n,byrow=TRUE,
dimnames = list(state_names,state_names))
### ajustando matriz de 'ganhos' apenas
fitLoss = fitDiscrete(
  phy = phy_fix,
  dat = trait,
  model = loss.mtx
)
### visualizando matriz
plot(fitLoss, show.zeros=FALSE)

### extraíndo valores de AIC
aic = setNames(
  c(fitER$opt$aic,fitARD$opt$aic,fitGain$opt$aic, fitLoss$opt$aic),
  c("ER","ARD","just Gain","just Loss")
)
### verificar valores de AIC
aic

# PARA PENSAR: 
# Qual modelo teve o melhor ajuste aos dados? 
# Que processo evolutivo esse modelo representa? 
# O que indicam as estimativas dos parâmetros desse modelo?
# Essas estimativas corroboram ou refutam a nossa hipótese inicial?

########## RECONSTRUÇÃO CORHMM - INCORPORAÇÃO DE HETEROGENEIDADE ###############

# No CorHMM (Correlated Hidden Markov Models), a reconstrução pode considerar
# a existência de estados ocultos que representam fatores desconhecidos que 
# teriam permitido mudanças na velocidade com que a característica evoluiu. 
# Assim, o método consegue capturar quando uma característica teria evoluído
# mais rápido ou mais devagar em certos clados, evitando assumir um taxas de
# transição constantes ao longo de toda a árvore filogenética.

### tabela de entrada no CorHMM
corhmm_table = data.frame( rownames(data), get_state(data) )
names(corhmm_table) = c("species", "state")
### verificar tabela
corhmm_table

### reconstrução com estados observados, apenas
rec.obs = corHMM(
  phy = phy_fix,
  data = corhmm_table,
  node.states = "marginal",
  rate.cat = 1,
  rate.mat = er.mtx
)
### verificar recosntrução
rec.obs

### matriz com estados ocultos
hid.mtx = matrix(c(
  0,0,1,0,
  0,0,0,1,
  1,0,0,1,
  0,1,1,0
),4,4,byrow=TRUE)

### reconstrução com estados ocultos
rec.hid = corHMM(
  phy = phy_fix,
  data = corhmm_table,
  node.states = "marginal",
  rate.cat = 2,
  rate.mat = hid.mtx
)
### verificar recosntrução marginal
rec.hid

### extraíndo valores de AIC
aic = setNames(
  c(rec.obs$AIC, rec.hid$AIC),
  c("ER obs","ER hid")
)
### verificar valores de AIC
aic

# PARA PENSAR: 
# Qual tipo de recontrução teve o melhor ajuste aos dados? 
# Que processo evolutivo essa reconstrução representa? 

### dividir visualização
par(mfrow=c(1,2))
### plotando reconstrução marginal
plotTree(
  tree = phy_fix,
  fsize = 0.4,
  mar = c(2, 1, 1, 1)
)
tiplabels(
  pie = data,
  piecol = color_map,
  cex = 0.4
)
nodelabels(
  pie = as.data.frame(rec.obs$states, col.names = state_names),
  piecol = color_map,
  cex=0.6
)
legend(
  "bottomleft",
  legend = colnames(data),
  pch = 22,
  pt.cex = 1.5,
  pt.bg = color_map,
  bty= "n",
  cex=1
)
axisPhylo()
title("Sem estados ocultos")
### plotando reconstrução com estados ocultos
plotTree(
  tree = phy_fix,
  fsize = 0.4,
  mar = c(2, 1, 1, 1)
)
tiplabels(
  pie = data,
  piecol = color_map,
  cex = 0.4
)
nodelabels(
  pie = as.data.frame(rec.hid$states[,c(1,2)], col.names = state_names),
  piecol = color_map,
  cex=0.6
)
legend(
  "bottomleft",
  legend = colnames(data),
  pch = 22,
  pt.cex = 1.5,
  pt.bg = color_map,
  bty= "n",
  cex=1
)
axisPhylo()
title("Com estados ocultos")
### retornar visualização única
par(mfrow=c(1,1))

# PARA PENSAR: 
# Qual o estado do último ancestral comum nas duas reconstruções? 
# Quantas vezes a defesa por espinhos evoluiu em cada reconstrução?

############### RECONSRUÇÃO SIMMAP - INCORPORAÇÃO DE INCERTEZAS #################

# No SIMMAP (Stochastic Character Mapping), o mapeamento estocástico simula
# histórias evolutivas diretamente ao longo dos ramos da filogenia. O  método
# gera múltiplos cenários possíveis de onde e quando a característica pode ter 
# mudado durante a existência das linhagens ancestrais (ramos internos), ao invés
# de apenas inferir o estado mais provável dos últimos ancestrais (nós internos). 
# Isso permite estimar o tempo de permanência em cada estado e permite incorporar
# incertezas sobre estados ancestrais na reconstrução.

### mapeamento com prior "sem defesa"
map_arm = phytools::make.simmap(
  tree = phy_fix, 
  x = as.matrix(data), 
  model = er.mtx,
  nsim = 100,
  pi = c("armless"= 1, "spiny" = 0)
) 
### resumindo mapeamento
sum_arm = describe.simmap(map_arm, plot = F)
### verificando resumo
sum_arm

### mapeamento com prior "espinhoso"
map_spi = phytools::make.simmap(
  tree = phy_fix, 
  x = as.matrix(data), 
  model = er.mtx,
  nsim = 100,
  pi = c("armless"= 0, "spiny" = 1)
) 
### resumindo mapeamento
sum_spi = describe.simmap(map_spi, plot = F)
### verificando resumo
sum_spi

# PARA PENSAR: 
# Os mapeamentos diferem quanto ao número médio de transições? 
# Os números médios de transição corroboram ou refutam nossa hipótese inicial?

### sorteando um número de um mapeamento
rand_n = round(runif(1, min = 0, max= 100))
### verificando número sorteado
rand_n

### dividir visualização
par(mfrow=c(1,2))
### visualizando um mapa - simulação 'sem defesa'
plotSimmap(
  map_arm[[rand_n]],
  colors = color_map,
  fsize = 0.4,
  mar = c(2, 1, 1, 1)
)
legend(
  "bottomleft",
  state_names,
  pch = 22,
  pt.bg = color_map,
  pt.cex = 1,
  cex=0.5
)
axisPhylo()
title("Prior 'sem defesa'")
### visualizando um mapa - simulação 'espinhoso'
plotSimmap(
  map_spi[[rand_n]],
  colors = color_map,
  fsize = 0.4,
  mar = c(2, 1, 1, 1)
)
legend(
  "bottomleft",
  state_names,
  pch = 22,
  pt.bg = color_map,
  pt.cex = 1,
  cex=0.5
)
axisPhylo()
title("Prior 'espinhoso'")
### retornar visualização única
par(mfrow=c(1,1))

# PARA PENSAR: 
# Qual o estado do último ancestral comum nas duas reconstruções? 
# Quantas vezes a defesa por espinhos evoluiu em cada reconstrução?

