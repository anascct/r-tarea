# 27 / 04 / 2026 
# Ana Paola Sánchez Cortés 
# EJERCICIO EN CLASE - Covarianza y Correlación (Medidas Palma y Antebrazo)

# Limpiar ambiente 
rm(list = ls())

# Datos - Medidas Palma y Antebrazo 

palma <- c(16.5, 19.5, 16.5, 17, 18.5, 18.3, 18.5)
antebrazo <- c(24, 29.5, 22, 23.5, 24, 25.5, 28)

# ---------------------------------------------------------
# COVARIANZA 

# Cálculo de medias 

media_palma <- mean(palma)
media_antebrazo <- mean(antebrazo)

# Crear vector de Errores (Desviaciones)

desv_x <- (palma - media_palma)
desv_y <- (antebrazo - media_antebrazo)
error <- (desv_x * desv_y)

# Cálculo de la Covarianza - Paso a paso

suma <- sum(error)
cov_a_mano <- suma / 6 # suma de desvs entre N - 1

# Cálculo de Covarianza - Con comando R

covarianza <- cov(palma, antebrazo)

# -------------------------------------------------------

# CORRELACIÓN

desv_est_p <- sd(palma)
desv_est_a <- sd(antebrazo)

# Cálculo - Coeficiente de correlación de Pearson paso a paso
r <- covarianza / (desv_est_a * desv_est_p) 

# Cálculo - Coeficiente de determinación
r2 <- r^2

# Cálculo de Correlación - Con 
cor_spearman <- cor(palma, antebrazo, method = "spearman")

# Plot

colores <- c("#CD2626","#FF8C00","#FFD700","#C0FF3E","#00BFFF","#104E8B","#BF3EFF")

plot(palma, antebrazo,
     main = "Correlación entre medidas de palma y antebrazo",
     xlab = "Palma (cm)",
     ylab = "Antebrazo (cm)",
     pch = 21,        # círculo con relleno
     bg = colores,  # color de relleno
     col = "black",   # color del borde
     cex = 1.5)       # tamaño del punto

# r = 0.8427
# r2 = 0.7103

# correlación = 0.8427
# covarianza = 2.6095






