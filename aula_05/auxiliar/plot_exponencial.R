
### definindo parâmetos
x_range <- seq(0, 10, by=0.1)

q1 = 0.10
q2 = 0.20

### dividir visualização
par(mfrow=c(1,2))
### Gráfico pra q1
plot(x = x_range, 
     y= dexp(x = x_range, rate = q1, log = FALSE) , 
     type="l", col="darkred",lwd= 6,
     ylim= c(0, 0.20),
     main = paste0("q = ", q1),
     xlab="tempo até a transição", ylab="p(x)",
     cex.axis=1,cex.lab=1.2
)
### Gráfico pra q2
plot(x = x_range, 
     y= dexp(x = x_range, rate = q2, log = FALSE) , 
     type="l", col="purple",lwd= 6,
     ylim= c(0, 0.20),
     main = paste0("q = ", q2),
     xlab="tempo até a transição", ylab="p(x)",
     cex.axis=1,cex.lab=1.2
)
### retornar visualização única
par(mfrow=c(1,1))



