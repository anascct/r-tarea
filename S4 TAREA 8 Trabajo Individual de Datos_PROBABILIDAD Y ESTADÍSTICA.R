# 15 / 04 / 2026
# Ana Paola Sánchez Cortés 
# PROYECTO FINAL

# 0. Limpiar ambiente 
rm(list = ls())

# 1. Configuración 
setwd("C:/Users/luist/Desktop/Anne's Homework")

# setwd("~/UNIVERSIDAD/Probabilidad y Estadística/PROYECTO FINAL") 

library(dplyr)
library(ggplot2)
library(scales)

# 2. Importación de datos 
poblacion <- read.csv("poblacion.csv")
rsu_generados <- read.csv("RSU_generados.csv")
rsu_reciclados <- read.csv("RSU_reciclados.csv")

# 3. Revisión inicial 
str(poblacion)
str(rsu_generados)
str(rsu_reciclados)

# 4. Limpieza de Datos 'RSU_reciclados.csv'
unique(rsu_reciclados$VAR)
rsu_reciclados_filtrado <- rsu_reciclados %>%
  filter(VAR == "RECYCLING")
unique(rsu_reciclados_filtrado$VAR)

rsu_reciclados_clean <- rsu_reciclados_filtrado %>%
  group_by(Country, Year) %>%
  summarise(
    reciclado_ton = sum(Value * 1000, na.rm = TRUE),
    .groups = "drop"
  )

#4.1 Verificación de duplicados
rsu_reciclados_clean %>%
  count(Country, Year) %>%
  filter(n > 1)

#5 Limpieza de datos 'RSU_generados.csv'
rsu_generados_clean <- rsu_generados %>%
  group_by(Country, Year) %>%
  summarise(
    generado_ton = sum(MSW.generation..t.year., na.rm = TRUE),
    .groups = "drop"
  )

#5.1 Verificación de duplicados
rsu_generados_clean %>%
  count(Country, Year) %>%
  filter(n > 1)


#6 Limpieza de datos 'poblacion.csv'
poblacion_clean <- poblacion %>%
  mutate(
    Population = as.numeric(Population)
  ) %>%
  group_by(Country, Year) %>%
  summarise(
    Population = mean(Population, na.rm = TRUE),
    .groups = "drop"
  )

#6.1 Verificación de duplicados
poblacion_clean %>%
  count(Country, Year) %>%
  filter(n > 1)


#7 Join por Año y País
dataset <- poblacion_clean %>%
  inner_join(rsu_generados_clean, by = c("Country", "Year")) %>%
  inner_join(rsu_reciclados_clean, by = c("Country", "Year")) %>%
  mutate(
    tasa_reciclaje = reciclado_ton / generado_ton,
    generado_pc = generado_ton / Population,
    reciclado_pc = reciclado_ton / Population
  ) %>%
  filter(
    generado_ton > 0,
    reciclado_ton >= 0,
    tasa_reciclaje >= 0,
    tasa_reciclaje <= 1
  )

summary(dataset$tasa_reciclaje)
unique(dataset$Country)
range(dataset$Year)
nrow(dataset)
table(dataset$Country)

dataset %>%
  count(Country, Year) %>%
  filter(n > 1)

#Excluímos Brazil ya que solo tiene un valor disponible
dataset_time <- dataset %>%
  filter(Country != "Brazil")

#Densidad Global de Reciclaje
ggplot(dataset_time, aes(x = tasa_reciclaje)) +
  geom_density(linewidth = 1.2, fill = "seagreen3", alpha = 0.4) +
  labs(
    title = "Densidad de la tasa de reciclaje (global)",
    x = "Tasa de reciclaje",
    y = "Densidad"
  )

#Densidades superpuestas
ggplot(dataset_time, aes(x = tasa_reciclaje, fill = Country, color = Country)) +
  geom_density(alpha = 0.3, linewidth = 1.1) +
  labs(
    title = "Densidad de la tasa de reciclaje por país (superpuestas)",
    x = "Tasa de reciclaje",
    y = "Densidad"
  )

#Distribuciones por país
ggplot(dataset_time, aes(x = tasa_reciclaje)) +
  geom_density(fill = "seagreen3", alpha = 0.4) +
  facet_wrap(~Country, scales = "free_y") +
  labs(
    title = "Distribución de la tasa de reciclaje por país",
    x = "Tasa de reciclaje",
    y = "Densidad"
  )

#Evolución Anual
ggplot(dataset_time, aes(x = Year, y = tasa_reciclaje, color = Country)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "Evolución de la tasa de reciclaje por país",
    subtitle = "Serie temporal de la variable de respuesta",
    x = "Año",
    y = "Tasa de reciclaje",
    color = "País"
  )

#Evolución Anual Separado
ggplot(dataset_time, aes(x = Year, y = tasa_reciclaje)) +
  geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "steelblue", size = 2) +
  facet_wrap(~Country) +
  labs(
    title = "Evolución de la tasa de reciclaje por país",
    subtitle = "Paneles separados por país",
    x = "Año",
    y = "Tasa de reciclaje"
  )


#Analisis per capita

ggplot(dataset_time, aes(x = generado_pc, y = tasa_reciclaje)) +
  geom_point(size = 2, alpha = 0.7, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "black", linewidth = 1) +
  facet_wrap(~Country, scales = "free_x") +
  labs(
    title = "Relación entre generación per cápita y tasa de reciclaje por país",
    subtitle = "Cada punto representa un año",
    x = "Residuos generados per cápita",
    y = "Tasa de reciclaje"
  )


