# ==========================================================
# APP.R
# MAPA INTERACTIVO - DISTRITO ELECTORAL 15
# ALCALDÍA IZTACALCO
# VERSIÓN PARA POSIT CONNECT
# ==========================================================

# ==========================================================
# 1. LIBRERÍAS
# ==========================================================

library(shiny)
library(leaflet)
library(sf)
library(readr)
library(dplyr)

# ==========================================================
# 2. RUTAS
# ==========================================================
# Se utiliza getwd() para evitar problemas con "here()"
# al desplegar la aplicación en Posit Connect.

ruta_base <- getwd()

ruta_dist15 <- file.path(
  ruta_base,
  "data",
  "Distrito electoral 15"
)

ruta_secciones <- file.path(
  ruta_base,
  "data",
  "secciones electorales"
)

# ==========================================================
# 3. VERIFICAR CARPETAS
# ==========================================================

if (!dir.exists(ruta_dist15)) {
  
  stop(
    paste0(
      "No se encontró la carpeta del Distrito Electoral 15:\n",
      ruta_dist15
    )
  )
}

if (!dir.exists(ruta_secciones)) {
  
  stop(
    paste0(
      "No se encontró la carpeta de secciones electorales:\n",
      ruta_secciones
    )
  )
}

# ==========================================================
# 4. BUSCAR SHAPEFILES
# ==========================================================

shp_files_dist15 <- list.files(
  path = ruta_dist15,
  pattern = "\\.shp$",
  full.names = TRUE,
  ignore.case = TRUE
)

shp_files_secciones <- list.files(
  path = ruta_secciones,
  pattern = "\\.shp$",
  full.names = TRUE,
  ignore.case = TRUE
)

# ==========================================================
# 5. VERIFICAR SHAPEFILES
# ==========================================================

if (length(shp_files_dist15) == 0) {
  
  stop(
    paste0(
      "No se encontró ningún shapefile del Distrito Electoral 15 en:\n",
      ruta_dist15
    )
  )
}

if (length(shp_files_secciones) == 0) {
  
  stop(
    paste0(
      "No se encontró ningún shapefile de secciones electorales en:\n",
      ruta_secciones
    )
  )
}

# ==========================================================
# 6. CARGAR SHAPEFILES
# ==========================================================

shp_dist15 <- tryCatch(
  
  st_read(
    shp_files_dist15[1],
    quiet = TRUE
  ),
  
  error = function(e) {
    
    stop(
      paste0(
        "No se pudo cargar el shapefile del Distrito Electoral 15:\n",
        e$message
      )
    )
  }
)

shp_sec_elec <- tryCatch(
  
  st_read(
    shp_files_secciones[1],
    quiet = TRUE
  ),
  
  error = function(e) {
    
    stop(
      paste0(
        "No se pudo cargar el shapefile de secciones electorales:\n",
        e$message
      )
    )
  }
)

# ==========================================================
# 7. VERIFICAR GEOMETRÍAS
# ==========================================================

if (nrow(shp_dist15) == 0) {
  stop("El shapefile del Distrito Electoral 15 no contiene geometrías.")
}

if (nrow(shp_sec_elec) == 0) {
  stop("El shapefile de secciones electorales no contiene geometrías.")
}

# ==========================================================
# 8. VERIFICAR CRS
# ==========================================================

crs_dist15 <- st_crs(shp_dist15)
crs_sec_elec <- st_crs(shp_sec_elec)

# No usamos:
#
# if (is.na(st_crs(...)))
#
# porque dependiendo de la versión de sf puede generar
# el error:
# "valor ausente donde TRUE/FALSE es necesario"

if (is.null(crs_dist15) || is.na(crs_dist15$wkt)) {
  
  stop(
    "El shapefile del Distrito Electoral 15 no tiene un CRS válido."
  )
}

if (is.null(crs_sec_elec) || is.na(crs_sec_elec$wkt)) {
  
  stop(
    "El shapefile de secciones electorales no tiene un CRS válido."
  )
}

# ==========================================================
# 9. TRANSFORMAR DISTRITO AL CRS DE LAS SECCIONES
# ==========================================================

shp_dist15 <- st_transform(
  shp_dist15,
  crs_sec_elec
)

# ==========================================================
# 10. NORMALIZAR CAMPO SECCION
# ==========================================================

if (!"SECCION" %in% names(shp_sec_elec)) {
  
  stop(
    "El shapefile de secciones electorales no contiene el campo 'SECCION'."
  )
}

shp_sec_elec <- shp_sec_elec %>%
  
  mutate(
    SECCION = trimws(
      as.character(SECCION)
    )
  )

# ==========================================================
# 11. REPARAR GEOMETRÍAS
# ==========================================================

shp_sec_elec <- st_make_valid(
  shp_sec_elec
)

shp_dist15 <- st_make_valid(
  shp_dist15
)

# ==========================================================
# 12. INTERFAZ DE USUARIO
# ==========================================================

ui <- fluidPage(
  
  titlePanel(
    "Mapa Interactivo - Distrito Local 15"
  ),
  
  sidebarLayout(
    
    # ======================================================
    # PANEL LATERAL
    # ======================================================
    
    sidebarPanel(
      
      h4("Cargar información"),
      
      fileInput(
        
        inputId = "csv_file",
        
        label = "Seleccionar archivo CSV",
        
        accept = c(
          ".csv",
          "text/csv",
          "text/comma-separated-values"
        ),
        
        buttonLabel = "Seleccionar archivo",
        
        placeholder = "Ningún archivo seleccionado"
      ),
      
      helpText(
        "Carga un archivo CSV para actualizar la información del mapa."
      ),
      
      hr(),
      
      h4("Archivo cargado"),
      
      verbatimTextOutput(
        outputId = "info_archivo"
      ),
      
      hr(),
      
      h4("Resumen"),
      
      tableOutput(
        outputId = "resumen"
      )
    ),
    
    # ======================================================
    # MAPA
    # ======================================================
    
    mainPanel(
      
      h3(
        "Distrito Local 15 - Alcaldía Iztacalco"
      ),
      
      leafletOutput(
        outputId = "mapa",
        height = "750px"
      )
    )
  )
)

# ==========================================================
# 13. SERVIDOR
# ==========================================================

server <- function(input, output, session) {
  
  # ========================================================
  # 13.1 LEER CSV
  # ========================================================
  
  datos_reactivos <- reactive({
    
    req(input$csv_file)
    
    # ------------------------------------------------------
    # INTENTAR LEER CSV
    # ------------------------------------------------------
    
    df <- tryCatch(
      
      {
        
        read_csv(
          
          file = input$csv_file$datapath,
          
          locale = locale(
            encoding = "UTF-8"
          ),
          
          na = c(
            "",
            "NA",
            "N/A",
            "NULL",
            "null"
          ),
          
          show_col_types = FALSE
        )
      },
      
      error = function(e) {
        
        showNotification(
          
          paste0(
            "No se pudo leer el archivo CSV: ",
            e$message
          ),
          
          type = "error",
          
          duration = 10
        )
        
        return(NULL)
      }
    )
    
    # ------------------------------------------------------
    # SI NO SE PUDO LEER
    # ------------------------------------------------------
    
    req(!is.null(df))
    
    # ======================================================
    # 13.2 COLUMNAS REQUERIDAS
    # ======================================================
    
    columnas_requeridas <- c(
      "Sección electoral",
      "DIFERENCIA %",
      "VISITADO",
      "NO DE FIRMAS"
    )
    
    columnas_faltantes <- setdiff(
      columnas_requeridas,
      names(df)
    )
    
    if (length(columnas_faltantes) > 0) {
      
      showNotification(
        
        paste0(
          "Faltan estas columnas en el CSV: ",
          paste(
            columnas_faltantes,
            collapse = ", "
          )
        ),
        
        type = "error",
        
        duration = 10
      )
      
      return(NULL)
    }
    
    # ======================================================
    # 13.3 LIMPIEZA DEL CSV
    # ======================================================
    
    df <- df %>%
      
      mutate(
        
        # -----------------------------------------------
        # SECCIÓN
        # -----------------------------------------------
        
        `Sección electoral` = trimws(
          as.character(
            `Sección electoral`
          )
        ),
        
        # -----------------------------------------------
        # DIFERENCIA
        # -----------------------------------------------
        
        `DIFERENCIA %` = suppressWarnings(
          
          as.numeric(
            
            gsub(
              "%",
              "",
              trimws(
                as.character(
                  `DIFERENCIA %`
                )
              )
            )
          )
        ),
        
        # -----------------------------------------------
        # VISITADO
        # -----------------------------------------------
        
        VISITADO = toupper(
          
          trimws(
            as.character(
              VISITADO
            )
          )
        ),
        
        # -----------------------------------------------
        # FIRMAS
        # -----------------------------------------------
        
        `NO DE FIRMAS` = as.character(
          `NO DE FIRMAS`
        )
      )
    
    # ======================================================
    # 13.4 NORMALIZAR VISITADO
    # ======================================================
    
    df$VISITADO <- case_when(
      
      is.na(df$VISITADO) ~ "NO",
      
      df$VISITADO %in% c(
        "SI",
        "SÍ",
        "YES",
        "TRUE",
        "1"
      ) ~ "SI",
      
      TRUE ~ "NO"
    )
    
    # ======================================================
    # 13.5 UNIR CSV CON SHAPEFILE
    # ======================================================
    
    mapa_datos <- tryCatch(
      
      {
        
        shp_sec_elec %>%
          
          left_join(
            
            df,
            
            by = c(
              "SECCION" =
                "Sección electoral"
            )
          )
      },
      
      error = function(e) {
        
        showNotification(
          
          paste0(
            "Error al unir el CSV con las secciones: ",
            e$message
          ),
          
          type = "error",
          
          duration = 10
        )
        
        return(NULL)
      }
    )
    
    req(!is.null(mapa_datos))
    
    # ======================================================
    # 13.6 CLASIFICACIÓN DE COLORES
    # ======================================================
    
    mapa_datos <- mapa_datos %>%
      
      mutate(
        
        categoria_color = case_when(
          
          # VISITADA
          VISITADO == "SI" ~ "green",
          
          # DIFERENCIA MENOR O IGUAL A -10
          !is.na(`DIFERENCIA %`) &
            `DIFERENCIA %` <= -10 ~ "red",
          
          # DIFERENCIA MAYOR O IGUAL A 10
          !is.na(`DIFERENCIA %`) &
            `DIFERENCIA %` >= 10 ~ "blue",
          
          # RESTO
          TRUE ~ "gray"
        )
      )
    
    # ======================================================
    # 13.7 DEVOLVER DATOS
    # ======================================================
    
    return(mapa_datos)
  })
  
  # ========================================================
  # 14. INFORMACIÓN DEL ARCHIVO
  # ========================================================
  
  output$info_archivo <- renderText({
    
    req(input$csv_file)
    
    paste0(
      "Nombre: ",
      input$csv_file$name,
      "\n",
      "Tamaño: ",
      round(
        input$csv_file$size / 1024,
        1
      ),
      " KB"
    )
  })
  
  # ========================================================
  # 15. RESUMEN
  # ========================================================
  
  output$resumen <- renderTable({
    
    datos <- datos_reactivos()
    
    req(datos)
    
    data.frame(
      
      Indicador = c(
        "Secciones",
        "Visitadas",
        "Diferencia ≤ -10%",
        "Diferencia ≥ 10%"
      ),
      
      Cantidad = c(
        
        # Total de secciones
        nrow(datos),
        
        # Visitadas
        sum(
          datos$VISITADO == "SI",
          na.rm = TRUE
        ),
        
        # Diferencia <= -10
        sum(
          datos$`DIFERENCIA %` <= -10,
          na.rm = TRUE
        ),
        
        # Diferencia >= 10
        sum(
          datos$`DIFERENCIA %` >= 10,
          na.rm = TRUE
        )
      ),
      
      check.names = FALSE
    )
  })
  
  # ========================================================
  # 16. MAPA
  # ========================================================
  
  output$mapa <- renderLeaflet({
    
    datos <- datos_reactivos()
    
    req(datos)
    
    # ======================================================
    # PALETA
    # ======================================================
    
    paleta_colores <- colorFactor(
      
      palette = c(
        "red" = "#E53935",
        "blue" = "#1976D2",
        "green" = "#2E7D32",
        "gray" = "#BDBDBD"
      ),
      
      domain = c(
        "red",
        "blue",
        "green",
        "gray"
      ),
      
      na.color = "#BDBDBD"
    )
    
    # ======================================================
    # CREAR MAPA
    # ======================================================
    
    mapa <- leaflet(
      
      options = leafletOptions(
        zoomControl = TRUE
      )
      
    ) %>%
      
      # ----------------------------------------------------
    # MAPA BASE
    # ----------------------------------------------------
    
    addProviderTiles(
      providers$OpenStreetMap
    ) %>%
      
      # ----------------------------------------------------
    # SECCIONES ELECTORALES
    # ----------------------------------------------------
    
    addPolygons(
      
      data = datos,
      
      fillColor = ~paleta_colores(
        categoria_color
      ),
      
      fillOpacity = 0.55,
      
      color = "white",
      
      weight = 1,
      
      opacity = 1,
      
      smoothFactor = 0.5,
      
      highlightOptions = highlightOptions(
        
        weight = 3,
        
        color = "#000000",
        
        fillOpacity = 0.75,
        
        bringToFront = TRUE
      ),
      
      popup = ~paste0(
        
        "<b>Sección electoral:</b> ",
        
        ifelse(
          is.na(SECCION),
          "Sin dato",
          SECCION
        ),
        
        "<br><b>Diferencia %:</b> ",
        
        ifelse(
          is.na(`DIFERENCIA %`),
          "Sin dato",
          `DIFERENCIA %`
        ),
        
        "<br><b>Visitado:</b> ",
        
        ifelse(
          is.na(VISITADO),
          "Sin dato",
          VISITADO
        ),
        
        "<br><b>Número de firmas:</b> ",
        
        ifelse(
          is.na(`NO DE FIRMAS`),
          "Sin dato",
          `NO DE FIRMAS`
        )
      )
    ) %>%
      
      # ----------------------------------------------------
    # LÍMITE DEL DISTRITO 15
    # ----------------------------------------------------
    
    addPolylines(
      
      data = shp_dist15,
      
      color = "black",
      
      weight = 3,
      
      opacity = 1,
      
      fill = FALSE,
      
      popup = "Distrito Local 15"
    ) %>%
      
      # ----------------------------------------------------
    # LEYENDA
    # ----------------------------------------------------
    
    addLegend(
      
      position = "bottomright",
      
      colors = c(
        "#E53935",
        "#1976D2",
        "#2E7D32",
        "#BDBDBD"
      ),
      
      labels = c(
        "Diferencia ≤ -10%",
        "Diferencia ≥ 10%",
        "Visitado",
        "Sin clasificación"
      ),
      
      title = "Estatus y Diferencia",
      
      opacity = 0.8
    )
    
    # ======================================================
    # AJUSTAR EXTENSIÓN DEL MAPA
    # ======================================================
    
    bbox <- st_bbox(
      shp_dist15
    )
    
    # Verificar que el bbox tenga valores válidos
    
    if (
      all(
        is.finite(
          as.numeric(bbox)
        )
      )
    ) {
      
      mapa <- mapa %>%
        
        fitBounds(
          
          lng1 = as.numeric(
            bbox["xmin"]
          ),
          
          lat1 = as.numeric(
            bbox["ymin"]
          ),
          
          lng2 = as.numeric(
            bbox["xmax"]
          ),
          
          lat2 = as.numeric(
            bbox["ymax"]
          )
        )
    }
    
    # ======================================================
    # DEVOLVER MAPA
    # ======================================================
    
    mapa
  })
}

# ==========================================================
# 17. EJECUTAR APLICACIÓN
# ==========================================================

shinyApp(
  ui = ui,
  server = server
)