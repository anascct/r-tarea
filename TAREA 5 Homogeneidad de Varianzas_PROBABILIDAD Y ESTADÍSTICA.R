# 17 / 03 / 2026
# Ana Paola Sánchez Cortés
# TAREA 5: Homogeneidad de Varianzas

rm(list = ls())

# Datos Dataframe Iris 

data("iris")


# 1: Graficación 

boxplot(Petal.Length ~ iris$Species,
        data = iris,
        col = c("lightblue", "lightgreen", "lightpink"),
        main = "Longitud del pétalo por especie",
        xlab = "Especie",
        ylab = "Longitud del pétalo")

# Prueba de homogeneidad de varianzas
# Setosa vs Virginica

setosa <- iris$Petal.Length[iris$Species == "setosa"]
virginica <- iris$Petal.Length[iris$Species == "virginica"]

var.test(setosa, virginica)

# Prueba de homogeneidad de varianzas
# Setosa vs Versicolor

versicolor <- iris$Petal.Length[iris$Species == "versicolor"]

var.test(setosa, versicolor)
