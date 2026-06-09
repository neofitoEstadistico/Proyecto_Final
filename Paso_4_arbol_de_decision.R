# ======================================================
# SCRIPT 04: Árbol de decisión para clasificar estaciones
# Objetivo: Predecir si una estación es de alta demanda
# Usando: ubicación, capacidad y (opcional) ratio_od
# ======================================================

library(dplyr)
library(rpart)
library(rpart.plot)
library(caret)
library(ranger)

#Cargamos datos
#directorio <- "/home/miguel_araujo/Conjuntos_de_Datos/Mi_Bici/"

estaciones <- readRDS("estaciones_con_uso.rds")

#Vamos con la variable binaria: alta demanda (1) si total_viajes > mediana
mediana_viajes <- median(estaciones$total_viajes, na.rm = TRUE)

estaciones$alta_demanda <- factor(
                          ifelse(estaciones$total_viajes > mediana_viajes,
                          "Alta", "Baja"),levels = c("Baja", "Alta"))

#Proporción de clases
table(estaciones$alta_demanda)

#Variables predictores
predictoras <- c("latitude", "longitude", "dpcapacity", "ratio_od")

datos_modelo <- estaciones %>%
  select(all_of(predictoras), alta_demanda) %>% 
  na.omit()

#Dividir en entrenamiento (70%) y prueba (30%)
set.seed(123) #para reproducibilidad
train_index <- createDataPartition(datos_modelo$alta_demanda, 
                                   p = 0.7, list = FALSE)
train_data <- datos_modelo[train_index,]
test_data <- datos_modelo[-train_index,]

cat("Entrenamiento:", nrow(train_data), "estaciones\n")
cat("Prueba:", nrow(test_data), "estaciones\n")

#Árbol de complejidad cp = 0.01 (podado moderado)
arbol <- rpart(alta_demanda ~ .,
               data = train_data,
               method = "class",
               control = rpart.control(cp = 0.01, minsplit = 10))

#Ver el tamaño del árbol
print(arbol$cptable)

# Podar usando el cp que minimiza el error (opcional)
cp_opt <- arbol$cptable[which.min(arbol$cptable[, "xerror"]), "CP"]

# Para la regla 1-SE, podemos hacer:
cp_1se <- arbol$cptable[which(arbol$cptable[, "xerror"] <= min(arbol$cptable[, "xerror"]) + arbol$cptable[which.min(arbol$cptable[, "xerror"]), "xstd"]), ][1, "CP"]
arbol_podado <- prune(arbol, cp = cp_1se)
#arbol_podado <- prune(arbol, cp = cp_opt)

#Visualizar el arbol
rpart.plot(arbol_podado, 
           type = 2, extra = 104, 
           fallen.leaves = FALSE,
           main = "Árbol de decisión para clasificar alta demanda")

#Predicciones
pred_train <- predict(arbol_podado, train_data, type = "class")
pred_test <- predict(arbol_podado, test_data, type = "class")

#Exactitud
acc_train <- mean(pred_train == train_data$alta_demanda)
acc_test <- mean(pred_test == test_data$alta_demanda)

cat("Exactitud en entrenamiento:", round(acc_train, 3), "\n")
cat("Exactitud en prueba:", round(acc_test,3), "\n")

#Matriz de confusión
confusionMatrix(pred_test, test_data$alta_demanda, positive = "Alta")

#Importancia por reducción de impureza
arbol_podado$variable.importance

#Extra Random Forest
# ======================================================
# RANDOM FOREST con ranger
# ======================================================

# Asegurar que los datos de entrenamiento y prueba estén listos

# Entrenar Random Forest con 500 árboles (puedes probar 200 o 500)
set.seed(123)
rf_model <- ranger(alta_demanda ~ .,
                   data = train_data,
                   num.trees = 500,
                   importance = "impurity",  # o "permutation"
                   mtry = 2,                # número de variables probadas en cada split (sqrt(4)=2)
                   seed = 123)

# Predicciones en prueba
pred_rf <- predict(rf_model, data = test_data)
pred_class <- pred_rf$predictions

# Exactitud
acc_rf <- mean(pred_class == test_data$alta_demanda)
cat("Exactitud Random Forest (500 árboles):", round(acc_rf, 3), "\n")

# Matriz de confusión
confusionMatrix(pred_class, test_data$alta_demanda, positive = "Alta")

# Importancia de variables
importancia <- importance(rf_model)
print(importancia)

# (Opcional) Graficar importancia
barplot(sort(importancia), horiz = TRUE, main = "Importancia de variables (Random Forest)")