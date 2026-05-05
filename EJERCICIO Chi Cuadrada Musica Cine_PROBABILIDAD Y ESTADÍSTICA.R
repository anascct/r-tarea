# 15 / 04 / 2026
# Ana Paola Sánchez Cortés 
# Chi Cuadrada - Encuestas Cine y Música

# Limpiar ambiente
rm(list = ls())

# Establecer directorio
setwd("~/UNIVERSIDAD/Probabilidad y Estadística") 

# Hipótesis (H1): Sí hay dependencia entre el gusto musical y el gusto cinematográfico de los estudiantes de la ENES
# Hipótesis nula (H0): No hay dependencia entre el gusto musical y el gusto cinematográfico de los estudiantes de la ENES

# Leer .csv
encuestas <- read.csv("encuestas_mc.csv")
str(encuestas)
summary(encuestas)

# Tabla de contingencia 
table(encuestas$musica, encuestas$cine)

# Cálculo de chi cuadrada
chisq.test(encuestas$musica, encuestas$cine)

# El valor es muy pequeño para rechazar la hipótesis nula 

