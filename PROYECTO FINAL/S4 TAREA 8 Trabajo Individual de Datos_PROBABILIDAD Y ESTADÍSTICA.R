# 15 / 04 / 2026
# Ana Paola Sánchez Cortés 
# PROYECTO FINAL

# Limpiar ambiente
rm(list = ls())

# Establecer directorio
setwd("~/UNIVERSIDAD/Probabilidad y Estadística/PROYECTO FINAL") 

# Importación de datos 
poblacion <- read.csv("poblacion.csv")
rsu_generados <- read.csv("RSU_generados.csv")
rsu_reciclados <- read.csv("RSU_reciclados.csv")

# Verificación de estructura 
str(poblacion)
str(rsu_generados)
str(rsu_reciclados)

# Corrección de variables 
poblacion$Population <- as.numeric(poblacion$Population) # int -> num 
str(poblacion)

# Resumen de variables 
summary(poblacion)
summary(rsu_generados)
summary(rsu_reciclados)

library(dplyr)
library(ggplot2)
library(scales)  # para alpha()

# 1. Preparar variable de respuesta
dataset <- dataset %>%
  mutate(
    recycled_per_capita = recycled / population
  ) %>%
  filter(recycled_per_capita > 0) %>%
  mutate(
    log_recycled = log(recycled_per_capita)
  )

# 2. Crear colores (equivalente a my_oka)
colores <- c("#E69F00", "#56B4E9", "#009E73", "#CC79A7", "#0072B2")

# 3. Gráfica tipo tu ejemplo
ggplot(dataset) + 
  
  # Densidad total (gris)
  geom_density(aes(x = log_recycled),
               fill = "gray70",
               color = "gray40",
               alpha = 0.5) +
  
  # Densidades por país
  geom_density(aes(x = log_recycled,
                   color = Country,
                   fill = Country),
               alpha = 0.5) +
  
  # Escalas de color
  scale_color_manual(values = colores) +
  scale_fill_manual(values = alpha(colores, 0.6)) +
  
  labs(
    x = "Logaritmo de RSU reciclados per cápita",
    y = "Densidad",
    title = "Comparación de densidades por país",
    subtitle = "Distribución total en gris",
    color = "País",
    fill = "País"
  ) +
  
  theme_minimal()