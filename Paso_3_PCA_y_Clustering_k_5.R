# ======================================================
# SCRIPT 03: PCA y clustering no supervisado
# Objetivo: 
#   - Reducir dimensionalidad con PCA
#   - Identificar grupos naturales de estaciones (k-means)
#   - Visualizar clusters en un mapa
# ======================================================

library(dplyr)
library(ggplot2)
library(FactoMineR)
library(factoextra)
library(cluster)

# Ruta de los archivos
#directorio <- "/home/miguel_araujo/Conjuntos_de_Datos/Mi_Bici/"

# Cargar datos procesados (desde el script anterior)
estaciones_uso <- readRDS("estaciones_con_uso.rds")

# Seleccionar variables para PCA (deben ser numéricas y sin NA)
pca_vars <- estaciones_uso %>%
  select(latitude, longitude, dpcapacity, total_viajes, ratio_od) %>%
  na.omit()   # por si acaso

# Verificar que no haya filas con NA
cat("Filas usadas en PCA:", nrow(pca_vars), "\n")

# Aplicar PCA (escala automática)
res.pca <- PCA(pca_vars, scale.unit = TRUE, graph = FALSE)

#  Mostrar varianza explicada
varianza <- data.frame(
  Componente = 1:length(res.pca$eig[,2]),
  Varianza_individual = round(res.pca$eig[,2], 2),
  Varianza_acumulada = round(res.pca$eig[,3], 2)
)
print(varianza)

# Gráfico de codo
fviz_eig(res.pca, addlabels = TRUE, ylim = c(0, 50),
         main = "Varianza explicada por cada componente")

# Interpretar loadings (contribución de variables)
loadings <- as.data.frame(res.pca$var$coord)
print(round(loadings, 3))

# Gráfico de contribución de variables
fviz_pca_var(res.pca, col.var = "contrib",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE, title = "Contribución de variables al PCA")

# Determinar número óptimo de clusters (usando las primeras componentes)
# Usaremos las coordenadas de las estaciones en el espacio reducido (primeras 2 o 3 componentes)
coords_pca <- res.pca$ind$coord[, 1:3]   # tomamos 3 componentes (ajusta según varianza)

# Método del codo (withinss)
wss <- sapply(1:10, function(k) {
  kmeans(coords_pca, centers = k, nstart = 25)$tot.withinss
})
plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "Número de clusters (k)", ylab = "Suma de cuadrados intra-cluster",
     main = "Método del codo para seleccionar k")

# Coeficiente de silueta (para confirmar)
sil_width <- sapply(2:10, function(k) {
  km <- kmeans(coords_pca, centers = k, nstart = 25)
  ss <- silhouette(km$cluster, dist(coords_pca))
  mean(ss[, 3])
})
plot(2:10, sil_width, type = "b", pch = 19,
     xlab = "Número de clusters (k)", ylab = "Ancho de silueta promedio",
     main = "Validación de clusters con silueta")

# Elige k según los gráficos (normalmente 3 o 4, pero aquí fue 5)
k_optimo <- 5   # ajusta según lo que observes
cat("Número óptimo de clusters elegido:", k_optimo, "\n")

# 7. Aplicar k-means con k óptimo
set.seed(123)   # reproducibilidad
km_result <- kmeans(coords_pca, centers = k_optimo, nstart = 25)

# Asignar cluster a cada estación (solo a las que usamos en PCA)
estaciones_uso_pca <- estaciones_uso %>%
  filter(complete.cases(latitude, longitude, dpcapacity, total_viajes, ratio_od)) %>%
  mutate(cluster = factor(km_result$cluster))

resumen_clusters <- estaciones_uso_pca %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    lat_media = mean(latitude, na.rm = TRUE),
    lon_media = mean(longitude, na.rm = TRUE),
    capacidad_media = mean(dpcapacity, na.rm = TRUE),
    viajes_media = mean(total_viajes, na.rm = TRUE),
    ratio_od_media = mean(ratio_od, na.rm = TRUE)
  )

print(resumen_clusters)


# Ver cuántas estaciones por cluster
table(estaciones_uso_pca$cluster)

# Visualización: Estaciones coloreadas por cluster
mapa_estaciones <- ggplot(estaciones_uso_pca, aes(x = longitude, y = latitude, color = cluster)) +
  geom_point(size = 2, alpha = 0.8) +
  scale_color_brewer(palette = "Set1") +
  labs(title = paste("Clusters de estaciones MiBici (k =", k_optimo, ")"),
       x = "Longitud", y = "Latitud") +
  theme_minimal() +
  coord_quickmap()

print(mapa_estaciones)

# Biplot de las dos primeras componentes con colores de cluster
fviz_cluster(km_result, data = coords_pca, 
             palette = "Set1", 
             ellipse.type = "norm",
             geom = "point",
             main = paste("Clusters sobre las componentes principales (k =", k_optimo, ")"))

# Guardar resultados
saveRDS(estaciones_uso_pca, "estaciones_con_cluster.rds")
write.csv(estaciones_uso_pca, "estaciones_con_cluster.csv", row.names = FALSE)

cat("\n Análisis completado. Archivo guardado: estaciones_con_cluster.rds\n")