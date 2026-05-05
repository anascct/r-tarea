# 17 / 03 / 2026
# Ana Paola Sánchez Cortés 
# TAREA 6: Función Distribución Exponencial en R

rm(list = ls()) # Limpiar ambiente

setwd("C:/Users/Ana Sánchez/Documents/UNIVERSIDAD/Probabilidad y Estadística")
# Establecer y confirmar ruta 

trigo <- read.csv("trigo_ana.csv") # Leer cscv

mean(trigo$Tamano2)
var(trigo$Tamano2)

Fcalc <- var(trigo$Tamano2)/var(trigo$Tamano1)
var.test(trigo$Tamano2,trigo$Tamano1)

# Gráfica de Función exponencial 
pdf_exponencial <- function(x, lambda) {
  ifelse(x >= 0, lambda * exp(-lambda * x), 0)
}

x <- seq(0, 5, length.out = 100)
lambdas <- c(0.6, 1.2, 2, 2.5)

y <- sapply(lambdas, function(l) pdf_exponencial(x, l))

matplot(x, y, type = "l", lty = 1, lwd = 2, col = 1:4,
        main = "Función de Densidad Exponencial", xlab = "x", ylab = "f(x)")

legend("topright", legend = paste("λ =", lambdas), col = 1:4, lty = 1, lwd = 2)
