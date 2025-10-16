#cantidad de cuartos de hoteles cinco estrellas ocupados mensualmente
#por turistas nacionales en la ciudad de Guanajuato, desde julio de 2003 hasta octubre 
#de 2016 

#instalar el paquete
install.packages("strucchange")
#Llamar el paquete al entorno
library(strucchange)
library(forecast)
library(ggplot2)

#Llamar el archivo al entorno
Gto_Res<-read.csv("bd.hoteles.csv")

Gto_Res_ts <-ts(Gto_Res, start=c(2003,7), end= c(2016,10), frequency=12)

##A generic function for computing the breakdates corresponding 
##to breakpoints (and their confidence
##intervals).

bp.Gto_Res<-breakpoints(Gto_Res_ts ~ 1)
summary(bp.Gto_Res)
plot(bp.Gto_Res)

#Si seleccionamos el modelo m=3 las fechas indicadas son
#Septiembre 2007; Noviembre, 2010 y Junio 2013


##Hence, we firs extract the segmentation with three breaks

bp3<- breakpoints(bp.Gto_Res,brakes=3)
summary(bp3)
#Los puntos de quiebre corresponden a Septiembre 2007 y Junio 2014

##and then we use the OLS-based CUSUM for checking 
##for additional breaks in the mean.

ocus.gto <- efp(Gto_Res_ts ~ breakfactor(bp3),type ="OLS-CUSUM")

plot(ocus.gto)

#Descomponer la serie en los patrones posibles observables
estacionalidad <-decompose(Gto_Res_ts)
plot(estacionalidad,xlab="Tiempo en años",ylab=c("Aleatorio,Estacional,Tendencia,Observada"),cex.lab=1)
estacionalidad


#Para eliminar la tendencia en una serie temporal usamos la función diff
#En series temporales mensuales la diferenciación con desfase k=12 suele recibir el nombre de diferenciación estacional.
sinEstacionalidad<-diff(Gto_Res_ts,lag=12)
acf(sinEstacionalidad)
  


autoplot(Gto_Res_ts) +
  ggtitle("Ocupación de cuartos de lujo") +
  xlab("Año") +
  ylab("Miles")

ggseasonplot(Gto_Res_ts, year.labels=TRUE, year.labels.left=TRUE) +
  ylab("número de cuartos") +
  ggtitle("Gráfica estacional: alojamiento de lujo")

#Graficar el cambio estructural
plot(Gto_Res_ts) # Grafico
# a continuación pongo las líneas verticales
abline(v = c(2007.75,2010.92,2014.5), col = c("darkred","darkblue","darkgreen"), lty= 2)
# Ahora unas etiquetas en cada periodo
legend(2007.2, 12000, "Inversión
21 MDP", bty= "n")
legend(2003, 10000, "Programa
Nacional
de Turismo", bty= "n")
legend(2010.3, 11000, "Inseguridad", bty= "n")
legend(2013.8, 5000, "Destino
confiable", bty= "n")

