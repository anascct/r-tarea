# 08 / 04 / 2026
# Ana Paola Sánchez Cortés 
# Prueba T Student - Pastores y Labradores

# Limpiar ambiente
rm(list = ls())

# Datos de estaturas por raza
pastores_est <- c(60.2, 67.4, 60.8, 73, 66, 66.3, 65.8, 65.9, 74.8, 71) # Pastores Alemanes
labradores_est <- c(59.1, 62.3, 62.3, 60.1, 59.6, 64.4, 60.6, 60.7, 66.2, 63.2) # Labradores Alemanes

# Cálculo de Medias y Varianzas

mean(pastores_est)
mean(labradores_est)

var(pastores_est)
var(labradores_est)

# Hipótesis alternativa: las estaturas de las pastores son mayores que las de los labradores
estaturas <- c(60.2, 67.4, 60.8, 73, 66, 66.3, 65.8, 65.9, 74.8, 71, 59.1, 62.3, 62.3, 60.1, 59.6, 64.4, 60.6, 60.7, 66.2, 63.2 )
raza <- c(rep("P",10), rep("L",10))
boxplot(estaturas~raza, main= "Distribución y varianza de estaturas por raza")

# Prueba T Student 
t.test(pastores_est, labradores_est)

# Si utilizamos 'estaturas~raza' para el t.test, toma el orden alfabético y arroja un valor de 't'
# negativo; por lo tanto, es necesario específicar el orden para que la resta sea de mayor a menor 

# --------------------------------------------------------------------------------



