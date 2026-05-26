

# Load libraries ----------------------------------------------------------
require(pacman)
p_load(
  terra, fs, sf, tidyverse, gtools, stringr, glue, tidyr, plotly, ggspatial, RColorBrewer, leaflet, shiny, bslib
)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Load data ---------------------------------------------------------------

## Tabular data
tble <- read_csv('./www/spei03-spei06_wet-dry_prod-rdto.csv', show_col_types = FALSE)
tble

## Vector data
mpio <- st_read('./www/mpio.gpkg', quiet = T)
mpio <- mutate(mpio, MPIO_CCNCT = as.character(MPIO_CCNCT))

## Departments
dpto <- st_read('./www/dpto.gpkg')

# UI ----------------------------------------------------------------------
ui <- navbarPage(
  
  # ---- NUEVO CÓDIGO: Título con Branding y Autoría ----
  title = "Visor Espacial Agrícola y Climático", 
  windowTitle = "Visor Espacial Agrícola",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  # ---- NUEVO CÓDIGO: Branding flotante en el header ----
  header = tags$div(
    # Al usar z-index y position absolute, obligamos al logo a flotar sobre la barra
    style = "position: absolute; right: 20px; top: 8px; z-index: 1050; display: flex; align-items: center;",
    
    tags$span(
      # Cambié el color a #ecf0f1 (un blanco suave) para que resalte en la barra oscura
      style = "font-size: 11px; color: #ecf0f1; margin-right: 15px; font-weight: normal; letter-spacing: 0.5px;", 
      "Elaborado por Fabio Castro - Llanos"
    ),
    tags$img(
      src = "https://climaloca.org/wp-content/uploads/Alliance-Logo-CGIAR_SP-color.png", 
      height = "40px"
    )
  ),
  # -----------------------------------------------------
  
  # title = "Visor Espacial Agrícola y Climático",
  # theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  # --- PESTAÑA 1: MAPA SPEI ---
  tabPanel(
    title = "Mapa SPEI",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Filtros SPEI"),
        selectInput("spei_var", "Índice SPEI:", 
                    choices = c("SPEI 3" = "spei03", "SPEI 6" = "spei06")),
        selectInput("spei_type", "Temporada:", 
                    choices = c("Húmeda (Wet)" = "wet", "Seca (Dry)" = "dry")),
        sliderInput("year_spei", "Año:", 
                    min = min(tble$date, na.rm = TRUE), 
                    max = max(tble$date, na.rm = TRUE), 
                    value = max(tble$date, na.rm = TRUE), step = 1, sep = ""),
        hr(),
        selectInput("map_var_spei", "Seleccione la métrica SPEI:",
                    choices = c("Media" = "mean", "Mediana" = "median", 
                                "Mínimo" = "min", "Máximo" = "max")),
        
        # ---- Readme
        hr(),
        tags$div(
          style = "font-size: 13px; color: #444; background-color: #f8f9fa; padding: 12px; border-radius: 6px; border: 1px solid #dee2e6;",
          tags$strong("Fuente de datos:"),
          tags$ul(style = "padding-left: 20px; margin-top: 8px; margin-bottom: 0;",
                  tags$li("Precipitación (CHIRPS v3.0)"),
                  tags$li("Temp. Mín. / Temp. Máx (AgERA5)"),
                  tags$li("ETP calculada a partir de Hargreaves modificada"),
                  tags$li("SPEI estimado con la librería SPEI en R (píxel a píxel)")
          )
        )
        # ------------------------------------------------
      ),
      mainPanel(
        width = 9,
        leafletOutput("mapa_spei", height = "calc(100vh - 90px)")
      )
    )
  ),
  
  
  # --- PESTAÑA 2: MAPA AGRÍCOLA ---
  tabPanel(
    title = "Mapa Agrícola",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Filtros Agrícolas"),
        sliderInput("year_agri", "Año:", 
                    min = min(tble$date, na.rm = TRUE), 
                    max = max(tble$date, na.rm = TRUE), 
                    value = max(tble$date, na.rm = TRUE), step = 1, sep = ""),
        hr(),
        selectInput("map_var_agri", "Seleccione la variable:",
                    choices = c("Área Sembrada" = "area_sembrada", 
                                "Área Cosechada" = "area_cosechada", 
                                "Producción" = "prod", 
                                "Rendimiento" = "rdto")),
        
        # ---- NUEVO CÓDIGO: Readme / Fuente de datos Agrícola ----
        hr(),
        tags$div(
          style = "font-size: 13px; color: #444; background-color: #f8f9fa; padding: 12px; border-radius: 6px; border: 1px solid #dee2e6;",
          tags$strong("Fuente de los datos:"),
          tags$ul(style = "padding-left: 20px; margin-top: 8px; margin-bottom: 0;",
                  tags$li(
                    "Evaluación Nacional Agropecuaria (2007 - 2024) ",
                    tags$a(href = "https://agronet.gov.co/estadisticas/agricola#municipal", 
                           target = "_blank", 
                           "[Enlace a Agronet]")
                  )
          )
        )
        # ---------------------------------------------------------
      ),
      mainPanel(
        width = 9,
        leafletOutput("mapa_agri", height = "calc(100vh - 90px)")
      )
    )
  ),
  
  # --- PESTAÑA 3: ANÁLISIS TEMPORAL ---
  tabPanel(
    title = "Análisis Temporal",
    fluidRow(
      # column(
      #   width = 5,
      #   h4("Seleccione un Municipio"),
      #   p("Haga clic en el mapa para visualizar su serie de tiempo."),
      #   leafletOutput("mapa_selec", height = "650px")
      # ),
      # column(
      #   width = 7,
      #   h4("Serie de Tiempo: SPEI vs Rendimiento (Normalizado)"),
      #   plotlyOutput("grafico_series", height = "650px")
      # )
      
      column(
        width = 5,
        h4("Seleccione un Municipio"),
        p("Haga clic en el mapa para visualizar su serie de tiempo."),
        leafletOutput("mapa_selec", height = "calc(100vh - 130px)")
      ),
      column(
        width = 7,
        h4("Serie de Tiempo: SPEI vs Rendimiento (Normalizado)"),
        plotlyOutput("grafico_series", height = "calc(100vh - 130px)")
      )
      
      
    )
  )
)

# Definición del Servidor
server <- function(input, output, session) {
  
  # Preprocesamiento general: asegurar ceros a la izquierda en los shapefiles
  mpio_listo <- reactiveVal()
  observe({
    # Aseguramos el cruce correcto
    m <- mpio %>%
      mutate(MPIO_CCNCT = str_pad(as.character(MPIO_CCNCT), width = 5, pad = "0"))
    mpio_listo(m)
  })
  
  # ==========================================
  # LÓGICA PESTAÑA 1: MAPA SPEI
  # ==========================================
  # datos_spei <- reactive({
  #   tble %>%
  #     filter(variable == input$spei_var,
  #            type == input$spei_type,
  #            date == input$year_spei) %>%
  #     mutate(code = str_pad(as.character(code), width = 5, pad = "0")) %>%
  #     right_join(mpio_listo(), by = c("code" = "MPIO_CCNCT")) %>%
  #     st_as_sf()
  # })
  
  datos_spei <- reactive({
    # 1. Filtramos primero la tabla tabular
    tabla_filt <- tble %>%
      filter(variable == input$spei_var,
             type == input$spei_type,
             date == input$year_spei) %>%
      mutate(code = str_pad(as.character(code), width = 5, pad = "0"))
    
    # 2. Hacemos un inner_join con el shapefile a la izquierda
    # Esto elimina automáticamente cualquier municipio que no esté en 'tabla_filt'
    mpio_listo() %>%
      inner_join(tabla_filt, by = c("MPIO_CCNCT" = "code"))
  })
  
  output$mapa_spei <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -74.0, lat = 4.0, zoom = 5)
  })
  
  observe({
    df <- datos_spei()
    var_map <- df[[input$map_var_spei]]
    
    if (all(is.na(var_map))) {
      leafletProxy("mapa_spei") %>% clearShapes() %>% clearControls()
      return()
    }
    
    # ---- NUEVA LÓGICA DE RECLASIFICACIÓN SPEI ----
    
    # 1. Definimos las etiquetas y la paleta de colores (Tus datos)
    # labs <- c('Extremely Dry','Very Dry','Moderate Dry','Normal', 'Moderate Wet','Very Wet','Extremely Wet')
    labs <- c('Extremadamente seco', 'Muy seco', 'Moderadamente seco', 'Normal', 'Moderadamente húmedo', 'Muy húmedo', 'Extremadamente húmedo')
    clrs <- c('#8c510a','#bf812d','#dfc27d', '#7e7e7e', '#80cdc1', '#35978f','#01665e')
    
    # 2. Usamos cut() para reclasificar la variable continua según tus umbrales
    # Los 'breaks' son equivalentes a los cortes de tu matriz de -Inf a Inf
    var_cat <- cut(var_map, 
                   breaks = c(-Inf, -2, -1.5, -1, 1, 1.5, 2, Inf), 
                   labels = labs, 
                   include.lowest = TRUE)
    
    # 3. Creamos la paleta como colorFactor usando las etiquetas fijas
    pal <- colorFactor(palette = clrs, domain = labs, ordered = TRUE)
    
    # ----------------------------------------------
    
    leafletProxy("mapa_spei", data = df) %>%
      clearShapes() %>% clearControls() %>%
      
      # Polígonos de los municipios (con color categórico)
      addPolygons(
        fillColor = ~pal(var_cat), # Aquí mapeamos usando la variable categorizada
        fillOpacity = 0.7, color = "white", weight = 1,
        # En el popup (label) mantenemos el valor numérico con 3 decimales y mostramos su categoría
        label = ~paste0(MPIO_CNMBR, " (", DPTO_CNMBR, "): ", round(var_map, 3), " [", var_cat, "]"),
        highlightOptions = highlightOptions(weight = 2, color = "#666")
      ) %>%
      
      # Bordes de los departamentos (Mantenemos lo que ya habíamos logrado)
      addPolygons(
        data = dpto,
        fill = FALSE,        
        color = "#2c3e50",   
        weight = 2,          
        opacity = 1,
        options = pathOptions(clickable = FALSE) 
      ) %>%
      
      # Leyenda actualizada para mostrar los factores ordenados
      addLegend("bottomright", 
                pal = pal, 
                values = factor(labs, levels = labs), # Forzamos a que muestre todas las categorías en orden
                title = paste("Categoría"), #input$map_var_spei
                opacity = 0.8)
  })
  
  # ==========================================
  # LÓGICA PESTAÑA 2: MAPA AGRÍCOLA
  # ==========================================
  # Nota: Como la tabla está en formato largo por SPEI, las variables agrícolas
  # se repiten. Tomamos solo el primer registro por municipio/año para mapear el agro.
  datos_agri <- reactive({
    tble %>%
      filter(date == input$year_agri) %>%
      distinct(code, date, .keep_all = TRUE) %>% # Evitar duplicados por municipio/año
      mutate(code = str_pad(as.character(code), width = 5, pad = "0")) %>%
      right_join(mpio_listo(), by = c("code" = "MPIO_CCNCT")) %>%
      st_as_sf()
  })
  
  output$mapa_agri <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -74.0, lat = 4.0, zoom = 5)
  })
  
  observe({
    df <- datos_agri()
    var_map <- df[[input$map_var_agri]]
    
    if (all(is.na(var_map))) {
      leafletProxy("mapa_agri") %>% clearShapes() %>% clearControls()
      return()
    }
    
    titulo_leyenda <- switch(input$map_var_agri,
                             "area_sembrada" = "Área Sembrada (ha)",
                             "area_cosechada" = "Área Cosechada (ha)",
                             "prod" = "Producción (ton)",
                             "rdto" = "Rendimiento (ton/ha)")
    
    unidad_popup <- switch(input$map_var_agri,
                           "area_sembrada" = " ha",
                           "area_cosechada" = " ha",
                           "prod" = " ton",
                           "rdto" = " ton/ha")
    
    pal <- colorNumeric("YlGn", domain = var_map, na.color = "transparent")
    
    leafletProxy("mapa_agri", data = df) %>%
      clearShapes() %>% clearControls() %>%
      addPolygons(
        fillColor = ~pal(var_map), fillOpacity = 0.7, color = "white", weight = 1,
        label = ~paste0(MPIO_CNMBR, " (", DPTO_CNMBR, "): ", round(var_map, 2), unidad_popup),
        # label = ~paste0(MPIO_CNMBR, " (", DPTO_CNMBR, "): ", round(var_map, 2)),
        highlightOptions = highlightOptions(weight = 2, color = "#666")
      ) %>%
      # addLegend("bottomright", pal = pal, values = var_map, title = input$map_var_agri) %>%
      addPolygons(
        data = dpto,
        fill = FALSE,
        color = "#2c3e50",
        weight = 2,
        opacity = 1,
        options = pathOptions(clickable = FALSE) # CRUCIAL: Permite que el clic pase al municipio de abajo
      ) %>%
      addLegend("bottomright", 
                pal = pal, 
                values = var_map, 
                title = titulo_leyenda)
  })
  
  # ==========================================
  # LÓGICA PESTAÑA 3: ANÁLISIS TEMPORAL
  # ==========================================
  # Renderizar el mapa base de selección
  
  output$mapa_selec <- renderLeaflet({
    
    # 1. Extraer códigos que realmente tienen datos en la tabla
    codigos_con_datos <- unique(str_pad(as.character(tble$code), width = 5, pad = "0"))
    
    # 2. Filtrar el shapefile reactivo
    mpio_filtrado <- mpio_listo() %>%
      filter(MPIO_CCNCT %in% codigos_con_datos)
    
    # 3. Dibujar el mapa solo con los municipios filtrados
    leaflet(mpio_filtrado) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -74.0, lat = 4.0, zoom = 5) %>%
      addPolygons(
        layerId = ~MPIO_CCNCT, 
        fillColor = "#3498db", fillOpacity = 0.2, color = "white", weight = 1,
        label = ~paste0(MPIO_CNMBR, " - ", DPTO_CNMBR),
        highlightOptions = highlightOptions(weight = 3, color = "#e74c3c", fillOpacity = 0.5)
      ) %>%
      addPolygons(
        data = dpto,
        fill = FALSE,
        color = "#2c3e50",
        weight = 2,
        opacity = 1,
        options = pathOptions(clickable = FALSE) # CRUCIAL: Permite que el clic pase al municipio de abajo
      )
  })
  
  # Variable reactiva para guardar el código del municipio seleccionado
  mun_seleccionado <- reactiveVal(NULL)
  
  observeEvent(input$mapa_selec_shape_click, {
    mun_seleccionado(input$mapa_selec_shape_click$id)
  })
  
  output$grafico_series <- renderPlotly({
    req(mun_seleccionado()) # Esperar a que el usuario haga clic
    
    cod_mun <- mun_seleccionado()
    
    # Extraer nombre para el título
    info_mun <- mpio_listo() %>% 
      filter(MPIO_CCNCT == cod_mun) %>% 
      st_drop_geometry()
    
    nombre_mun <- if(nrow(info_mun) > 0) paste(info_mun$MPIO_CNMBR[1], "-", info_mun$DPTO_CNMBR[1]) else cod_mun
    
    # 1. Preparar datos del municipio seleccionado
    data_mun <- tble %>%
      mutate(code = str_pad(as.character(code), width = 5, pad = "0")) %>%
      filter(code == cod_mun)
    
    if(nrow(data_mun) == 0) return(plotly::plot_ly() %>% layout(title = "Sin datos en la tabla para este municipio"))
    
    # 2. Datos Agrícolas (Rendimiento normalizado)
    df_rdto <- data_mun %>%
      distinct(date, rdto) %>%
      arrange(date) %>%
      # Usamos scale() y lo convertimos a numérico limpio
      mutate(rdto_norm = as.numeric(scale(rdto)))
    
    # 3. Datos SPEI (Asumiendo que graficamos la 'mean')
    df_spei <- data_mun %>%
      mutate(
        spei_group = case_when(
          variable == "spei03" & type == "dry" ~ "SPEI 03 - Dry",
          variable == "spei03" & type == "wet" ~ "SPEI 03 - Wet",
          variable == "spei06" & type == "dry" ~ "SPEI 06 - Dry",
          variable == "spei06" & type == "wet" ~ "SPEI 06 - Wet",
          TRUE ~ "Otro"
        )
      ) %>%
      group_by(date, spei_group) %>%
      summarise(mean = mean(mean, na.rm = TRUE), .groups = "drop") %>%
      drop_na(mean)
    
    # 4. Crear el gráfico con ggplot2
    g <- ggplot() +
      geom_line(data = df_spei, aes(x = date, y = mean, color = spei_group, group = spei_group), linewidth = 1) +
      geom_line(data = df_rdto, aes(x = date, y = rdto_norm, linetype = "Rendimiento (normalizado)"), color = "black", linewidth = 1) +
      scale_color_manual(values = c("SPEI 03 - Wet" = "#3498db", 
                                    "SPEI 03 - Dry" = "#f39c12", 
                                    "SPEI 06 - Wet" = "#154360", 
                                    "SPEI 06 - Dry" = "#873600"),
                         name = "Índice SPEI") +
      
      scale_linetype_manual(
        values = c("Rendimiento (normalizado)" = "dashed"), 
        name = "Agrícola"
      ) +
      
      theme_minimal() +
      labs(title = paste("Evolución Interanual:", nombre_mun),
           x = "Año", y = "Valor (Índice / Normalizado)") +
      theme(legend.position = "bottom")
    
    # 5. Convertir a interactivo con plotly
    p <- ggplotly(g, tooltip = c("x", "y")) %>%
      layout(legend = list(orientation = "h", x = 0, y = -0.2))
      # ggplotly(g, tooltip = c("x", "y", "color", "linetype")) %>%
      # layout(legend = list(orientation = "h", x = 0, y = -0.2))
    
    for (i in 1:length(p$x$data)) {
      if (!is.null(p$x$data[[i]]$name)) {
        # Usamos expresiones regulares para borrar el inicio "(" y el final ",1)"
        p$x$data[[i]]$name <- gsub("^\\(|,[0-9]+\\)$", "", p$x$data[[i]]$name)
      }
    }
    
    p
    
  })
}

shinyApp(ui = ui, server = server)
