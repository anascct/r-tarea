# 08 / 04 / 2026
# Ana Paola Sánchez Cortés 
# Prueba ANOVA - Experimento Grupos 

# Limpiar ambiente
rm(list = ls())

# Datos de grupos
control <- c(10, 13, 14, 13, 15) # Grupo Control
dosis_1 <- c(10, 8, 7, 5, 10) # Grupo con Dosis 1 
dosis_2 <- c(2, 3, 7, 2, 6) # Grupo con Dosis 1 

# Varianza -  

todos <- c(control, dosis_1, dosis_2) 
var(todos)

var_total <- var(todos) * length(todos)-1

# Varianza - Dentro de los grupos / Ruido

var_control <- var(control)*4
var_dosis_1 <- var(dosis_1)*4
var_dosis_2 <- var(dosis_2)*4

var_dentro_grupos <- (var_control + var_dosis_1 + var_dosis_2)

var_dentro_grupos

# Varianza - Entre los grupos / Señal

media_todos <- mean(todos)
media_control <- mean(control)
media_dosis_1 <- mean(dosis_1)
media_dosis_2 <- mean(dosis_2)

error_control <- (media_control - media_todos)^2
error_dosis_1 <- (media_dosis_1 - media_todos)^2
error_dosis_2 <- (media_dosis_2 - media_todos)^2

var_entre_grupos <- (error_control + error_dosis_1 + error_dosis_2)*5

# Suma de varianzas - Varianza Dentro y Varianza Entre
var_general <- (var_dentro_grupos + var_entre_grupos)

# --------------------------------------------------------------

# 13 / 04 / 2026
# Ana Paola Sánchez Cortés 
# Prueba ANOVA - Experimento Grupos 

# Crear vector - Categorías
tratamiento <- c(rep("Control",5), rep("Dosis 1",5), rep("Dosis 2",5))

# Crear objeto df - cbind sirve para 2 o + variables 
datos <- as.data.frame(cbind(todos, tratamiento))

# Normalizar datos - 'todos' a num
str(datos)
datos$todos <- as.numeric(datos$todos)

# Ordenar datos - Orden correcto: Control, Dosis 1, Dosis 2
datos$tratamiento <- factor(datos$tratamiento, levels = c("Control", "Dosis 1", "Dosis 2"))

# Cambio de nombre - 'todos' a 'niveles_estres'
names(datos) <-  c("niveles_estres", "tratamiento")

# Prueba ANOVA - Rechazo H0 - Ha "No todos los grupos tienen el mismo nivel de estrés"

ANOVA1 <- aov(datos$niveles_estres~datos$tratamiento)
summary(ANOVA1)
                       