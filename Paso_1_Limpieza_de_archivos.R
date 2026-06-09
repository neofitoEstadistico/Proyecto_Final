library(dplyr)
library(lubridate)

#El directorio de la WS
#directorio <- "/home/miguel_araujo/Conjuntos_de_Datos/Mi_Bici/"

# Cargar datos
viajes_2026 <- read.csv("viajes_2026_ene_may.csv")

estaciones_2026 <- read.csv("nomenclatura_2026_05.csv")

# Limpieza
viajes_limpios_t <- viajes_2026 %>%
  
  # Calcular duración en minutos
  mutate(duracion_min = as.numeric(difftime(ymd_hms(Fin_del_viaje), 
                                            ymd_hms(Inicio_del_viaje), 
                                            units = "mins")))

  
  # Filtros
viajes_limpios <- viajes_limpios_t %>%
  filter(duracion_min >= 1 &           # mínimo 1 minuto
         duracion_min <= 1440 &        # máximo 24 horas
         Anio_de_nacimiento >= 1926 &   # máximo 100 años (2026 - 1926 = 100)
         Anio_de_nacimiento <= 2010 &   # mínimo 16 años (2026 - 2010 = 16)
         Origen_Id %in% estaciones_2026$id &
         Destino_Id %in% estaciones_2026$id)

# Reportar pérdida
cat("Registros originales:", nrow(viajes_2026), "\n")
cat("Registros después de limpieza:", nrow(viajes_limpios), "\n")
cat("Porcentaje eliminado:", round((1 - nrow(viajes_limpios)/nrow(viajes_2026))*100, 2), "%\n")

#Vamos ahora con un formato nativo de R, con ventajas ya que para este proyecto
#Trabajaremos con R...tiene ventajas como que ocupa menos espacio y preserva los
# tipos, esto es RDS

saveRDS(viajes_limpios, "viajes_2026_01-05_depurado.rds")