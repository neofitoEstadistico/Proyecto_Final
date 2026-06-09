library(dplyr)
library(data.table)

#Ruta de los datos
directorio <- "/home/miguel_araujo/Conjuntos_de_Datos/Mi_Bici/"

#Cargamos los viajes ya depurados
viajes_limpios <- readRDS("viajes_2026_01-05_depurado.rds")

#Ahora las estaciones
estaciones <- fread("nomenclatura_2026_05.csv")

#Vamos a agregar aquellos viajes por estación origen
viajes_origen <- viajes_limpios %>% 
  group_by(Origen_Id) %>% 
  summarise(viajes_origen = n(), .groups = "drop")

#Vamos a agregar aquellos viajes por estación destino
viajes_destino <- viajes_limpios %>% 
  group_by(Destino_Id) %>% 
  summarise(viajes_destino = n(), .groups = "drop")

#La unión con las estaciones
estaciones_uso <- estaciones %>%
  left_join(viajes_origen, by = c("id" = "Origen_Id")) %>%
  left_join(viajes_destino, by = c("id" = "Destino_Id")) %>%
  mutate(
    # Rellenar NA's (estaciones sin viajes como origen o destino)
    viajes_origen = ifelse(is.na(viajes_origen), 0, viajes_origen),
    viajes_destino = ifelse(is.na(viajes_destino), 0, viajes_destino),
    # Total de viajes (origen + destino)
    total_viajes = viajes_origen + viajes_destino,
    # Ratio origen/destino (evitar división por cero)
    ratio_od = viajes_origen / (viajes_destino + 1)
  )

# Estaciones con cero viajes
ceros <- sum(estaciones_uso$total_viajes == 0)
cat("Estaciones sin ningún viaje (origen o destino):", ceros, 
    "(", round(100*ceros/nrow(estaciones_uso), 2), "%)\n")

#No mandamos al juego las estaciones con cero viajes
estaciones_con_viajes <- estaciones_uso %>% filter(total_viajes >0)

#Estadísticas nuevas columnas
cat("\n--- Resumen de uso de estaciones ---\n")
summary(estaciones_uso[, c("viajes_origen", "viajes_destino", "total_viajes", "ratio_od")])

# Guardar el dataframe enriquecido para el siguiente script (PCA y clustering)
saveRDS(estaciones_con_viajes, "estaciones_con_uso.rds")


cat("Archivo guardado: estaciones_con_uso.rds\n")
