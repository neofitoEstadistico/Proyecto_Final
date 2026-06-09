# ==================================================
# SOLUCIÓN: Usar mxmaps con geom_polygon (sin sf)
# ==================================================

library(ggplot2)
library(mxmaps)
library(dplyr)

estaciones_uso_pca <- readRDS("estaciones_con_cluster.rds")  
estaciones_uso_pca$cluster <- as.factor(estaciones_uso_pca$cluster)

estaciones_uso_pca <- estaciones_uso_pca %>%
  mutate(cluster_nombre = case_when(
    cluster == 3 ~ "3 - Super-nodos",
    cluster == 5 ~ "5 - Destino alta demanda",
    cluster == 2 ~ "2 - Origen demanda media",
    cluster == 1 ~ "1 - Origen demanda baja",
    cluster == 4 ~ "4 - Origen muy baja demanda"
  ))

#Obtener los datos de los municipios
data("df_mxmunicipio_2020")
municipios_amg_df <- df_mxmunicipio_2020 %>%
  filter(region %in% c(14039, 14120, 14098))  

# 2. Cargar el mapa base de mxmaps (contiene las geometrías)
data("mxmunicipio.map")

# Filtrar el mapa solo para los municipios que necesitas
#    La columna 'region' es la que une los datos con las geometrías.
#    'group' es importante para que ggplot2 sepa cómo dibujar cada polígono.
mapa_base_sf <- mxmunicipio.map %>%
  filter(region %in% c(14039, 14120, 14098))

# 4. Crear el mapa base con geom_polygon
mapa_base <- ggplot() +
  geom_polygon(data = mapa_base_sf, 
               aes(x = long, y = lat, group = group), 
               fill = "gray90", color = "black", size = 0.3) +
  coord_quickmap() +  # Para mantener la proporción de los mapas
  theme_void()        # Elimina ejes y fondos

mapa_final <- mapa_base +
  geom_point(data = estaciones_uso_pca,
             aes(x = longitude, y = latitude, color = cluster_nombre),
             size = 2.5, alpha = 0.9) +
  scale_color_brewer(palette = "Set1", name = "Cluster") +
  labs(title = "Clusters de estaciones MiBici (k=5) en AMG")

# Visualizar
print(mapa_final)
