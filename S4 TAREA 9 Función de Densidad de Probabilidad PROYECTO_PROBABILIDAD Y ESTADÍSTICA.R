# 18 / 04 / 2026
# Ana Paola Sánchez Cortés 

# PROYECTO FINAL - Función de Densidad de Probabilidad 

# Limpiar ambiente
rm(list = ls())

# Establecer directorio
setwd("~/UNIVERSIDAD/Probabilidad y Estadística/PROYECTO FINAL") 


# Importación de datos 
poblacion <- read.csv("poblacion.csv")
rsu_generados <- read.csv("RSU_generados_PDF.csv")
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

#------------------------------------------------------------------

# Variable de respuesta: residuos reciclados per cápita. 

# Cargar librerías 

library(dplyr)
library(ggplot2)
library(tidyr)

# Homogeneizar nombres de columnas de cada dataset

poblacion <- poblacion %>%
  rename(country = Country, year = Year, population = Population)

rsu_generados <- rsu_generados %>%
  rename(country = Country, year = Year, waste_generated = Value)

rsu_reciclados <- rsu_reciclados %>%
  rename(country = Country, year = Year, recycled_waste = Value)

# Unir datasets 

dataset <- rsu_reciclados %>%
  left_join(rsu_generados, by = c("country", "year")) %>%
  left_join(poblacion, by = c("country", "year"))

# Corregir variable de respuesta - rsu reciclados per cápita

dataset <- dataset %>%
  mutate(
    recycled_per_capita = recycled_waste / population
  )

# Limpiar datos 

dataset <- dataset %>%
  filter(
    !is.na(recycled_per_capita),
    recycled_per_capita > 0
  )


# Gráfica: comparación de subgrupos 

my_oka <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2") # definir colores

dataset %>%
  ggplot() + 
  geom_histogram(aes(x = dataset, y = after_stat(density), color = country, fill = country),
                 stat = "bin", bins = 10, linewidth = 0.5,
                 alpha = 0.7) + 
  geom_step(mapping = aes(x = dataset, y = after_stat(density)), 
            bins = 10, alpha = 0.9,
            color = "gray30", linewidth = 0.6, 
            stat = "bin",
            direction = "mid") + 
  scale_fill_manual(values = alpha(my_oka, 0.8)) + 
  scale_color_manual(values = alpha(my_oka, 1)) + 
  theme_minimal() +
  guides(color = "none", fill = "none") + 
  labs(x = "Measure", y = "Density", 
       title = "Función de Densidad de Probabilidad", 
       subtitle = "Overall distribution shown in outline") + 
  facet_wrap(~ country, nrow = 1) 


# Segundo intento

ggplot(dataset, aes(x = log_recycled, color = country)) +
  geom_density(linewidth = 1.2) +
  labs(
    title = "Comparación de densidades entre países",
    subtitle = "Residuos reciclados per cápita (1990–2020)",
    x = "Logaritmo de residuos reciclados per cápita",
    y = "Densidad",
    color = "País"
  ) +
  theme_minimal()

# ------------------------------------------------------------------

# Variable de respuesta: residuos reciclados per cápita. 




# Gráfico de Comparación de Densidades

df %>%
  pivot_longer(cols = pop_a:pop_total) %>%
  ggplot() + 
  geom_density(mapping = aes(x = value, 
                             color = name, fill = name), 
               alpha = 0.5) + 
  scale_color_manual(values = alpha(c( my_oka[1:3], "gray40"), 1),
                     labels = as_labeller(grp_names)) + 
  scale_fill_manual(values = alpha(c( my_oka[1:3], "gray40"), 0.6),
                    labels = as_labeller(grp_names)) + 
  labs(x = "Measure", y = "Density", 
       title = "Comparing Subgroups: Density", 
       color = "Group", 
       fill = "Group")

