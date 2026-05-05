# 29 / 04 / 2026 
# Ana Paola Sánchez Cortés 
# EJERCICIO EN CLASE - Covarianza y Correlación (Publicidad y Ventas)

# Limpiar ambiente 
rm(list = ls())

# Establecer directorio
setwd("C:/Users/Ana Sánchez/Documents/UNIVERSIDAD/Probabilidad y Estadística")

# -----------------------------------------------------------------------------

# Datos - Medios Publicitarios y Ventas  
datos <- read.csv("advertising.csv")

# Filtrado de datos  
tv <- datos$TV
radio <- datos$Radio
newspaper <- datos$Newspaper
ventas <- datos$Sales

# ---------------------------------------------------------

# COVARIANZA 

# Cálculo de Covarianza - Con comando R

cov_tv <- cov(tv, ventas)
cov_radio <- cov(radio, ventas)
cov_newspaper <- cov(newspaper, ventas)

# ----------------------------------------------------------

# CORRELACIÓN

desv_est_tv <- sd(tv)
desv_est_radio <- sd(radio)
desv_est_newspaper <- sd(newspaper)
desv_est_ventas <- sd(ventas)

# Cálculo - Coeficiente de correlación de Pearson paso a paso
r_tv <- cov_tv / (desv_est_tv * desv_est_ventas) 
r_radio <- cov_radio / (desv_est_radio * desv_est_ventas) 
r_newspaper <- cov_newspaper / (desv_est_newspaper * desv_est_ventas)

# Cálculo - Coeficiente de determinación
r2_tv <- r_tv^2
r2_radio <- r_radio^2
r2_newspaper <- r_newspaper^2

# Plot
par(mfrow = c(1,3), oma = c(0, 0, 3, 0))  # 1 fila, 3 columnas

# TV
plot(tv, ventas,
     main = "TV",
     xlab = "Publicidad por TV",
     ylab = "Ventas",
     pch = 21,        # círculo con relleno
     bg = "#00F5FF",  # color de relleno
     col = "black",   # color del borde
     cex = 1.5)       # tamaño del punto

# Radio
plot(radio, ventas,
     main = "Radio",
     xlab = "Publicidad por Radio",
     ylab = "Ventas",
     pch = 21,        # círculo con relleno
     bg = "#FFA500",  # color de relleno
     col = "black",   # color del borde
     cex = 1.5)       # tamaño del punto



# Newspaper
plot(newspaper, ventas,
     main = "Newspaper",
     xlab = "Publicidad por Newspaper",
     ylab = "Ventas",
     pch = 21,        # círculo con relleno
     bg = "#C0FF3E",  # color de relleno
     col = "black",   # color del borde
     cex = 1.5)       # tamaño del punto

# Título general de la figura
mtext("Correlación entre Medios Publicitarios y Ventas",
      outer = TRUE,
      cex = 1.3,
      font = 2)


# --------------------------------------------------------------------------






