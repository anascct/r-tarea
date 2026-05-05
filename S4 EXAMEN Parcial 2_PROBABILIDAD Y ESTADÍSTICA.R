# 22 / 04 / 2026 
# Ana Paola Sánchez Cortés 
# EXAMEN - Parcial 2 

# Limpiar ambiente 
rm(list = ls())

# Establecer directorio
setwd("~/UNIVERSIDAD/Probabilidad y Estadística")

# -----------------------------------------------------

# PARTE 1 - Composición mineral en granito vs basalto 

# P1: ¿Cómo se le llama al tipo de tabla presentada?
# R = Tabla de Contingencia

# P2: ¿Cuál es la prueba adecuada?
# R= Chi Cuadrada 

# P3: ¿Cuál es la hipótesis nula?
#      H0: La proporción de diferentes minerales de silicato NO difiere 
#          entre los dos afloramientos rocosos distintos (es la misma)
#      H1: La proporción de diferentes minerales de silicato difiere 
#          significativamente entre los dos afloramientos rocosos distintos

# P4: ¿Cuánto es el valor del estadístico?
# R = El valor de la Prueba Chi Cuadrada es de 4.6667

# PRUEBA - Chi Cuadrada

# Leer .csv
muestras <- read.csv("minerales_gr.csv")
str(muestras)
summary(muestras)

# Tabla de contingencia 
table(muestras$Afloramiento, muestras$Minerales)

# Cálculo de chi cuadrada
chisq.test(muestras$Afloramiento, muestras$Minerales)

# P5: ¿Cuántos grados de libertad hay?
# R = Hay 2 grados de libertad (df) 

# P6: ¿Qué concluyes?
# R = Se rechaza la hipótesis nula 

# -----------------------------------------------------

# PARTE 2 - Medicamento para tratamiento de demencia senil 

# Limpiar ambiente 
rm(list = ls())

# Establecer directorio
setwd("~/UNIVERSIDAD/Probabilidad y Estadística")

# Datos .csv
datos <- read.csv("Glutamato.csv")
str(datos)
summary(datos)

# P1: Primero determina si hay o no homogeneidad de varianzas. Usa un alfa de 0.05
# R= Sí hay homogeneidad de varianzas (p-value = 0.05153 mayor a alfa = 0.05)

# Prueba de homogeneidad de varianzas
# Control vs Experimental

control <- datos$Glutamato_pbb[datos$Tratamiento == "Control"]
experimental <-  datos$Glutamato_pbb[datos$Tratamiento == "Experimental"]

var.test(control, experimental)

# P2: ¿Qué prueba escogiste y por qué?
# R = La prueba T de Student para grupos independientes, porque hay 2 grupos a comparar y se cumplió 
#     la homogeneidad de varianzas

# P4: ¿Cuánto es el valor del estadístico?
# R = El valor de la Prueba T de Student es de 1.807

# PRUEBA - T de Student 
t.test(control, experimental, var.equal = TRUE)

# P5: ¿Cuántos grados de libertad hay?
# R = Hay 22 grados de libertad (df)

# P6: ¿El medicamento disminuye los niveles de glutamato en la sangre?
# R = El medicamento no disminuye los niveles de glutamato en la sagre debido a
# que el valor de p-value = 0.08447 sobrepasa el umbral de significancia (alfa = 0.05). 

# ---------------------------------------------------------------

# PARTE 3 - Contaminación del suelo con Aluminio 

# Limpiar ambiente 
rm(list = ls())

# Establecer directorio
setwd("~/UNIVERSIDAD/Probabilidad y Estadística")

# Datos .csv
datos <- read.csv("Aluminio.csv")
str(datos)
summary(datos)

# Normalizar datos - 'todos' a num
datos$Aluminio <- as.numeric(datos$Aluminio)
general <- datos$Aluminio

control <- datos$Aluminio[datos$Tratamiento == "Control"]
tratamiento_1 <- datos$Aluminio[datos$Tratamiento == "Tratamiento 1"]
tratamiento_2 <- datos$Aluminio[datos$Tratamiento == "Tratamiento 2"]

# P1: ¿Cuál es la prueba adecuada y por qué?
# R = La Prueba ANOVA, debido a que hay 3 grupos a comparar bajo el efecto de un mismo factor
# (los tratamientos)

# P2: ¿Cuál es el valor de la señal?
# R = El valor de la varianza entre grupos (señal) es de 935.9259

# ANOVA: Cálculo de varianza entre grupos (Señal)

media_general <- mean(general)

media_control <- mean(control)
media_tratamiento_1 <- mean(tratamiento_1)
media_tratamiento_2 <- mean(tratamiento_2)

error_control <- (media_control - media_general)^2
error_tratamiento_1 <- (media_tratamiento_1 - media_general)^2
error_tratamiento_2 <- (media_tratamiento_2 - media_general)^2

var_entre_grupos <- (error_control + error_tratamiento_1 + error_tratamiento_2)*6

# P3: ¿Cuál es el valor del ruido?
# R = El valor de la varianza dentro de los grupos (Ruido) es de 819.7333 - CORRECCIÓN 409.86

# ANOVA: Cálculo de varianza dentro de los grupos (Ruido)

var(general)

var_control <- var(control)*4
var_tratamiento_1 <- var(tratamiento_1)*4
var_tratamiento_2 <- var(tratamiento_2)*4

var_dentro_grupos <- (var_control + var_tratamiento_1 + var_tratamiento_2)
ruido <- (var_dentro_grupos/2) 

# P4: ¿Cuánto es el valor del estadístico?
# R = El valor de la prueba ANOVA es de 8.221

# PRUEBA ANOVA - Grados de Libertad

ANOVA <- aov(datos$Aluminio~datos$Tratamiento)
summary(ANOVA)

# P5: ¿Cuántos grados de libertad hay?
# R = Hay 2 grados de libertad para la señal y 15 para el ruido

# P6: ¿Existe un efecto de los tratamientos sobre la concentración de aluminio en el suelo?
# R = No existe un efecto de los tratamientos

