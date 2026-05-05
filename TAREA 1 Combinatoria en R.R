
# 11/02/2026
# Ana Paola Sánchez Cortés 
# Versión R 4.5.2
# Aprendiendo a usar R

# Borrar / limpiar ambiente R
rm(list=ls())

# Establecer directorio de trabajo
setwd("C:\Users\Ana Sánchez\Documents\UNIVERSIDAD\Probabilidad y Estadística")

#--------------------------------------------------------------------------

# Permutación sin reemplazo
Per_sin_remp<-function(n, k){
  valor<-(factorial(n))/(factorial(n-k))
  return(valor)
}
Per_sin_remp(1,1)

#Permutación con reemplazo 
Per_con_remp<-function(n,k){
  valor<-n^k 
  return(valor)
}
Per_con_remp(1,1)


#Combinacion sin reemplazo 
Comb_sin_remp<-function(n,k){
  valor<-(factorial(n))/(factorial(n-k)*factorial(k))
  return(valor)
}
Comb_sin_remp(1,1)

# Combinacion con reemplazo 
Comb_con_remp<-function(n,k){
  valor<-factorial(n+k-1)/(factorial(n-1)*factorial(k))
  return(valor)
}
Comb_sin_remp(8,2)

#-------------------------------------------------------------

# TAREA 1: Combinatoria en R

# Pregunta: ¿cuál es la probabilidad de ganar 
# la lotería nacional si compre 3 boletos?

# Para este ejercicio utilizaré los datos del 
# concurso "Melate" de la lotería nacional


# En este concurso, se eligen 6 números entre el 1 y el 56; 
# para ganar el premio de $30,000,000 , debes acertar los 
# 6 números ganadores sin importar el orden 

# Por lo tanto, el ejercicio puede ser resuelto con la 
# función de Combinación sin reemplazo, donde: 

# n = 56 --- Total de números posibles
# k = 6 --- Números elegidos

# Sustituyendo los valores en la función, 
# obtenemos 32,468,436 posibles combinaciones

# Por lo que, la probabilidad de ganar el premio mayor 
# comprando 3 boletos es de 0.0000000924 o 0.00000924%

#---------------------------------------------------------------------
#TAREA 2: Teorema de Bayes

# Valores posibles
sumas <- 2:12

# Frecuencias
frecuencias <- c(1,2,3,4,5,6,5,4,3,2,1)

# Gráfica de barras
barplot(frecuencias,
        names.arg = sumas,
        col = "lightblue",
        main = "Distribución de la suma de dos dados",
        xlab = "Suma",
        ylab = "Frecuencia")

