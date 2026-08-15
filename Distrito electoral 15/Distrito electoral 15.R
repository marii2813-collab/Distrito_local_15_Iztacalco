############################################################
# --- DISTRITO ELECTORAL 15.-ALCALDÍA IZTACALCO
############################################################

# 1. Carga de paquetes 
############################################################

# --- Paquetes necesarios
library(leaflet)
library(tmap)
library(mapview)
library(sf)
library(readr)
library(ggplot2)
library(dplyr)
library(here)
library(shiny)
library(lubridate)

############################################################
# 2. Manejo de archivos (.csv y .shp)
############################################################

# Cargar CSV de cines
csvFILES <- list.files(path = here("data"),
                       pattern = ".csv",
                       full.names = TRUE)
Distrito_electoral_15 <- read_csv(file = csvFILES,
                                  locale = locale(encoding = "latin1"))

# Cargar shapefile de Distrito electoral 15
shpFILES_dist15 <- list.files(path = here("data", "Distrito electoral 15"),
                              pattern = ".shp",
                              full.names = TRUE)

shp_dist15 <- st_read(shpFILES_dist15) # Nota: Corregido shpFILES_colonias por shpFILES_dist15 según tus rutas

# Cargar shapefile de secciones electorales
shpFILES_sec_elec <- list.files(path = here("data", "secciones electorales"),
                                pattern = ".shp",
                                full.names = TRUE)

shp_sec_elec <- st_read(shpFILES_sec_elec)

## Unimos el CSV con el SHP
shp_dist15_secc <- left_join(shp_sec_elec, Distrito_electoral_15, by = c("SECCION" = "Sección electoral"))

# Vamos a clasificar por rangos y preparar los datos para pintarlos de colores
secciones_clasificadas <- shp_dist15_secc %>%
  mutate(
    `DIFERENCIA %` = as.numeric(`DIFERENCIA %`),
    categoria_color = case_when(
      VISITADO == "SI"          ~ "green", # Si ya fue visitado se pinta de verde
      `DIFERENCIA %` <= -10     ~ "red",   # Menor o igual a -10
      `DIFERENCIA %` >= 10      ~ "blue",  # Mayor o igual a 10
      TRUE                      ~ "gray"   # Los valores de en medio (-10 a 10)
    )
  )

## Verificamos el conteo en consola
conteo_secciones <- secciones_clasificadas %>%
  group_by(categoria_color) %>%
  summarise(total = n())

print(conteo_secciones)

# Generamos el mapa con tmap v4 optimizado (Título grande y centrado)
tm_shape(secciones_clasificadas) +
  tm_polygons(
    fill = "categoria_color",
    palette = c("red" = "red", "blue" = "blue", "green" = "green", "gray" = "gray"),
    fill_alpha = 0.5,
    border.col = "white",
    fill.legend = tm_legend(title = "Estatus y Diferencia")
  ) +
  tm_shape(shp_dist15_secc) +
  tm_dots(
    col = "blue", 
    size = 0.1,
    popup.vars = c(
      "Sección electoral" = "SECCION",
      "Diferencia %"      = "DIFERENCIA %",
      "Estatus"           = "VISITADO",
      "Número de firmas"  = "NO DE FIRMAS"
    )
  ) +
  tm_title(
    "Distrito Local 15 - Alcaldía Iztacalco", 
    position = c("center", "top") # <--- Posiciona el título centrado en la parte superior
  )