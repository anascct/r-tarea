# 20 / 04 / 2026 
# Ana Paola Sánchez Cortés 
# REPASO - Examen Parcial 2 

# Limpiar ambiente 
rm(list = ls())

# Establecer directorio
setwd("~/UNIVERSIDAD/Probabilidad y Estadística")

# -----------------------------------------------------

# EXAMEN SIMULACRO 

# PARTE 1 - Eficacia de un medicamento contra infeccion cutánea

# P1: ¿Cuál es la prueba adecuada? 
# R= La ANOVA, ya que queremos realizar un análisis de las diferencias entre
# 3 grupos bajo el factor de concentración de componente activo de un medicamento. 

# P2: ¿Cuál es el valor del estadístico (señal/ruido)?
# R= El valor del estadístico F es de 0.1539

# Cargar datos

placebo <- c(4.34, 3.59, 3.79, 5.18, 5.16)
dosis_0.25g <- c(4.14, 3.8, 2.81, 3.82, 3.76)
dosis_0.5g <- c(2.74, 1.04, 3.04, 2.84, 3.97)

todos <- c(placebo, dosis_0.25g, dosis_0.5g)

# PASO 1: Cálculo de varianza dentro de los grupos (Ruido)

var(todos)

var_placebo <- var(placebo)*4
var_dosis_0.25g <- var(dosis_0.25g)*4
var_dosis_0.5g <- var(dosis_0.5g)*4

var_dentro_grupos <- (var_placebo + var_dosis_0.25g + var_dosis_0.5g)
ruido <- (var_dentro_grupos/2) 

# PASO 2: Cálculo de varianza entre grupos (Señal)

media_todos <- mean(todos)

media_placebo <- mean(placebo)
media_dosis_0.25g <- mean(dosis_0.25g)
media_dosis_0.5g <- mean(dosis_0.5g)

error_placebo <- (media_placebo - media_todos)^2
error_dosis_0.25g <- (media_dosis_0.25g - media_todos)^2
error_dosis_0.5g <- (media_dosis_0.5g - media_todos)^2

var_entre_grupos <- (error_placebo + error_dosis_0.25g + error_dosis_0.5g)*5
señal <- (var_entre_grupos/12)

# PASO 3: Cálculo estadístico F

estadístico_F <- (señal / ruido)

# P3: ¿Cuántos grados de libertad hay?
# R= Hay 2 (para la señal) y 12 (para el ruido)

# PRUEBA ANOVA - Grados de Libertad

# Crear vector para categorizar
tratamiento <- c(rep("Placebo",5), rep("Dosis 0.25g",5), rep("dosis 0.5g",5))

# Crear objeto DataFrame 
datos <- as.data.frame(cbind(todos, tratamiento))

# Normalizar datos - Todos a 'numeric'
str(datos)
datos$todos <- as.numeric(datos$todos)

# Ordenar datos
datos$tratamiento <- factor(datos$tratamiento, levels = c("Placebo", "Dosis 0.25g", "Dosis0.5g"))

# Cambio de nombre - 'todos' a 'area_infeccion'
names(datos) <- c("area_infeccion","tratamiento")

# Prueba ANOVA
# Hipótesis 
# H0: "Todos los grupos presentan el mismo tamaño de área de infección" 
# H1: "No todos los grupos presentan el mismo tamaño de área de infección"

ANOVA <- aov(datos$area_infeccion~datos$tratamiento)
summary(ANOVA)

# P4: Podemos rechazar la hipótesis nula ¿verdadero o falso?
# R= Sí se puede rechazar la hipótesis nula porque 

# -----------------------------------------------------

# PARTE 2 - Acortamiento de miembro en relación al sexo

# P5: ¿Qué prueba estadística debes usar? 
# R= La prueba de Chi Cuadrada, ya que permite comparar dos variables cualitativas

# P6: ¿Cuál es el valor del estadístico? 
# R= El valor estadístico de Chi Cuadrada es de 0.93704 

# PRUEBA CHI CUADRADA 
# Hipótesis 
# H0: "---" 
# H1: "---"

# Leer .csv
medidas <- read.csv("medidas_sa.csv")
str(medidas)
summary(medidas)

# Tabla de contingencia 
table(medidas$sexo, medidas$acortamiento)

# Cálculo de chi cuadrada
chisq.test(medidas$sexo, medidas$acortamiento)

# P7: ¿Cuántos grados de libertad hay? 
# R= Hay 4 grados de libertad (df)

# P8: ¿Existe alguna relación entre el sexo del paciente y el tipo de acortamiento?
# R= El valor p es de 0.9192 y su cercanía a 1 indica que la probabilidad de que 
# exista una relación entre ambas variables es sumamente baja

# -----------------------------------------------------

# PARTE 3 - Tamaño de cerebro por especie de humano

# P9: ¿Qué prueba estadística debes usar? 
# R= La prueba ANOVA, ya que se busca comparar las medias del volumen del cerebro
# de 3 especies (grupos) de humanos distintas

# PRUEBA ANOVA - Grados de Libertad
# Hipótesis 
# H0: "No hay diferencias significativas en el volumen cerebral entre las especies" 
# H1: "Hay diferencias significativas en el volumen cerebral entre las especies"

# Cargar datos 
volumen_cerebros <- read.csv("volumen_cerebros.csv")
summary(volumen_cerebros)

# Ordenar datos - Orden correcto: Control, Dosis 1, Dosis 2
volumen_cerebros$Especie <- as.factor(volumen_cerebros$Especie)

# Prueba ANOVA

ANOVA1 <- aov(Volumen.ml ~ Especie, data = volumen_cerebros)
summary(ANOVA1)

# P10: ¿Cuál es el valor del estadístico? 
# R= El valor del estadístico (prueba ANOVA) es de 496.1 

# P11: ¿Cuántos grados de libertad hay? 
# R= 2 (para la señal) y 297 (para el ruido)

# P12: ¿Cuál es tu conclusión? 
# R= El valor p alto indica que sí existe una diferencia altamente significativa
# en el volumen de cerebro entre las especies de humanos estudiadas. 



