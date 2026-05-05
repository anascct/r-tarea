# 04 de Marzo de 2026
# Autor: Ana Paola Sánchez Cortés
# Aprendiendo sobre Distribuciones

rm(list=ls()) # Limpiar directorio de R

setwd("~/UNIVERSIDAD/Probabilidad y Estadística") # Establecer directorio

cars <- cars
str(cars)

summary(cars)

# A medida que la mediana y la media se parezcan, la distribución es más simétrica

hist(cars$speed) # Creación de histograma - Velocidad (más simétrico)
hist(cars$dist) # Creación de histograma - Distancia

?cars # Ver naturaleza del dato 

Media <- mean(cars$speed) # Valor de la media 
Desu.Est <- sd(cars$speed) # Valor de 

?dnorm

dnorm(1:30, mean=Media, sd=Desu.Est)

plot(dnorm(1:30, mean=Media, sd=Desu.Est),type = "l")

library(visualize) # Cargar librerías - descargarlas en el apartado de packages 
                   # disponible en la ventana del plot

?visualize.norm

visualize.norm(stat = 26, mu=Media, sd=Desu.Est, section="upper") # Probabilidad 
# de que un coche vaya a una velocidad mayor a 26 km/h

visualize.norm(stat = 26, mu=Media, sd=Desu.Est, section="lower") # Probabilidad 
# de que un coche vaya a una velocidad menor a 26 km/h

visualize.norm(stat = c(10,26), mu=Media, sd=Desu.Est, section="bounded") # Probabilidad 
# de que un coche vaya a una velocidad entre 10 y 26 km/h - para intervalos 

visualize.norm()

# OZONO: Distribución normal para determinar que porcentaje de los días del año 
# tendrán una contaminación por ozono en la troposfera mayor a 80 ppb. 


Ozono <- read.csv("oz2.csv") 

str(Ozono)
summary(Ozono) # Un dataframe con 91 líneas y 2 variables. 'X' indica el
               # número de observación (int) y 'oz2' concentración de ozono

media_oz2 <- mean(Ozono$oz2)
desv.est_oz2 <- sd(Ozono$oz2)

visualize.norm(stat = 80, mu=media_oz2, sd=desv.est_oz2, section="upper")

hist()

# DIÓXIDO DE AZUFRE: Distribución normal para determinar que porcentaje de los días del año 
# tendrán una contaminación por ozono en la troposfera mayor a 80 ppb. 

dioxido_azufre <- read.csv("so2.csv")

str(dioxido_azufre)
summary(dioxido_azufre) # Un dataframe con 100 líneas y 2 variables. 'X' indica
                        # el número de observación (int) y 'so2' concentración de SO2


media_so2 <- mean(dioxido_azufre$x)
desv.est_so2 <- sd(dioxido_azufre$x)

visualize.norm(stat = 40, mu=media_so2, sd=desv.est_so2, section="upper")

hist()
