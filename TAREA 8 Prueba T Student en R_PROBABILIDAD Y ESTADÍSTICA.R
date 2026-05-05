# 23 / 03 / 2026
# Ana Paola Sánchez Cortés 
# Distribuciones

# Limpiar ambiente
rm(list = ls())

# Datos de estaturas 
estaturas <- c(1.57, 1.55, 1.60, 1.49, 1.69, 1.73, 1.76)

# Visualización
hist(estaturas)
boxplot(estaturas, horizontal=T)
summary(estaturas)

# Generar modelo para una misma población
library(MASS)
??MASS

fitdistr(estaturas, "normal") # Distribución Normal
fitdistr(estaturas, "gamma") # Distribución Gamma

x <- seq(from=1.35, to=1.90, by=0.01) # Salón teórico 

# Plot distribución Normal
plot(x, dnorm(x,mean = 1.62714286, sd=0.09330660),
     main="Distribución Normal", type="l")

# Plot distribución Gamma
fitdistr(estaturas, "gamma")
plot(x, dgamma(x, shape = 260.6633, rate = 160.1977),
     main="Distribución Gamma", type="l")

# Test de Kolmogorov-Smirnov
   # Función de distribución acumulada empírica
plot(ecdf(estaturas),
     main= "Función de Distribución acumuladad empírica")
ks.test(estaturas, "normal")

# Hipótesis: las estaturas de las mujeres son menores que las de los hombres
genero <- c("M", "M", "M", "M", "H", "H", "H")
boxplot(estaturas~genero, main= "Distribución y varianza de estaturas por género")

# Prueba T Student 
t.test(estaturas~genero)

# -------------------------------------------------------------------------------------

### EJERCICIO: Prueba T con datos de concentraciones de PM25 por zona (urbana vs rural)
   
    # PARTE 1: sin uso de .csv, con datos ficticios de PM25 por zonas

# Establecer y confirmar ruta 
setwd("C:/Users/Ana Sánchez/Documents/UNIVERSIDAD/Probabilidad y Estadística")

# Limpiar ambiente 
rm(list = ls())

# Datos de pm25 por zona
pm25 <- c(42,38,45,40,49,39,41,25,28,22,30,27,24,26)
zona <- c("urbana","urbana","urbana","urbana","urbana","urbana","urbana",
          "rural","rural","rural","rural","rural","rural","rural")

# Hipótesis: las concentraciones de pm25 son mayores en la zona urbana que en la rural
boxplot(pm25~zona, main= "Concentración de PM25 en zona rural vs urbana")

# Prueba T Student 
t.test(pm25~zona)

# ----------------------------------------------------------------------------------

# PARTE 2: utilizando datasets de proyecto final

# Importación de Datos
pm25_urbana <- read.csv("pm25_urbana.csv")
pm25_rural <- read.csv2("pm25_rural.csv")

# Revisar estructura
str(pm25_urbana)
str(pm25_rural)

# Arreglar variable
as.numeric(pm25_urbana)
as.numeric(pm25_rural)

# Resumen de los datos
summary(pm25_urbana)
summary(pm25_rural)

# Ploteo de Histograma
hist(pm25_urbana, pm25_rural)

# Ploteo de Boxplot
boxplot(PM25~zona, main= "Concentración de PM25 en zona rural vs urbana")


