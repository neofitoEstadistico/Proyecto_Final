#Este script une los archivos en uno solo
#para mejor manejo en algunos casos
library(data.table)

directorio <- "/home/miguel_araujo/Conjuntos_de_Datos/Mi_Bici/"

#Tip-descubrimiento (esto pone ceros a la izquierda)
#y crea un arreglo de 5 posiciones ("01","02"...)
meses <- sprintf("%02d",1:5)

#Tip paste0() - NO USA NINGÚN SEPARADOR
archivos <- paste0(directorio,"datos_abiertos_2026_", 
                   meses, ".csv")

#Tip de magia pura rbindlist con fread
#Lee archivos de texto y cada df los va
#apilando (como rdbind) - todo aduciendo a la velocidad
viajes_2026 <- rbindlist(lapply(archivos, fread), fill = TRUE)

#Corregimos manualmente los caracteres en castellano
#la ñ en este caso especifico - la elimina - el nombre de
#columna queda como Ao_de_nacimiento
#nombres_utf8 <- iconv(names(viajes_2026), to = "UTF-8", sub = "")

#setnames(viajes_2026,nombres_utf8)
#Lo guardamos para los procesos futuros

# Estadísticas iniciales
# Número de filas y columnas
dim(viajes_2026)

#Primeras filas
head(viajes_2026)
#Ultimas filas
tail(viajes_2026)
#El clásico Summary(las estadísticas})
summary(viajes_2026)

#Al final deja una columna con el nombre Año_de_nacimiento
#con valores NA, por lo que no la guardamos en el archivo

fwrite(viajes_2026,
       paste0(directorio,"viajes_2026_ene_may.csv"))

