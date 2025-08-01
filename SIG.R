library(shiny)
library(shinyjs)
library(terra)
library(sf)
library(leaflet)
library(dplyr)


options(shiny.maxRequestSize = 7000 * 1024^2)


ui <- tagList(
  useShinyjs(),
  
  navbarPage("🌍 Aplicación SIG: Calculadora y Operaciones Raster",
             
             tabPanel("Carga y operaciones",
                      sidebarLayout(
                        sidebarPanel(
                          selectInput("modo", "Seleccionar herramienta:",
                                      choices = c("Calculadora Raster", "Operaciones Raster", "Operaciones vectoriales")),
                          
                          conditionalPanel(
                            condition = "input.modo == 'Calculadora Raster'",
                            fileInput("rasters_calc", "📂 Cargar Rasters (.tif):", multiple = TRUE, accept = ".tif"),
                            uiOutput("checkbox_rasters_calc"),
                            actionButton("run_sum", "➕ Sumar Capas"),
                            
                            hr(),
                            h4("➗ División:"),
                            selectInput("selected_raster_div", "Seleccionar capa a dividir:", choices = NULL),
                            numericInput("div_value", "Valor divisor:", value = 1, min = 0.0001),
                            actionButton("run_div", "➗ Dividir Capas"),
                            
                            hr(),
                            h4("✖️ Multiplicación:"),
                            selectInput("selected_raster_mult", "Seleccionar capa a multiplicar:", choices = NULL),
                            numericInput("mult_value", "Valor multiplicador:", value = 1),
                            actionButton("run_mult", "✖️ Multiplicar Capas")
                          ),
                          
                          conditionalPanel(
                            condition = "input.modo == 'Operaciones Raster'",
                            fileInput("rasters_op", "📂 Cargar Raster(s) (.tif):", multiple = TRUE, accept = ".tif"),
                            fileInput("vector_layer_raster", "📁 Cargar Capa Vectorial (.shp, .geojson, etc.):", multiple = FALSE),
                            uiOutput("select_raster"),
                            
                            hr(),
                            h4("⚙️ Remuestreo por tamaño de celda"),
                            numericInput("res_value", "Tamaño de celda deseado (en metros):", value = 100, min = 1),
                            actionButton("remuestrear", "📏 Remuestrear capa seleccionada"),
                            
                            hr(),
                            h4("🧮 Reclasificación"),
                            verbatimTextOutput("minmax"),
                            textAreaInput("reclass_rules", "Reglas de reclasificación (ej: 0:50=1;51:100=2), permite valor NA:", rows = 3),
                            actionButton("reclassify", "Reclasificar"),
                            
                            hr(),
                            h4("📏 Distancia Euclidiana"),
                            uiOutput("select_vector_layer_dist"),
                            uiOutput("select_bbox_layer"),
                            numericInput("resolucion_dist", "Resolución del raster (en metros):", value = 100, min = 1),
                            actionButton("calcular_distancia", "Calcular Distancia Euclidiana")
                          ),
                          
                          conditionalPanel(
                            condition = "input.modo == 'Operaciones vectoriales'",
                            fileInput("vector_layer_vectorial", "📁 Cargar Capa Vectorial (.shp, .geojson, etc.):", multiple = FALSE),
                            
                            h4("📌 Seleccionar capa vectorial"),
                            selectInput("selected_vector_op", "Seleccionar capa vectorial:", choices = NULL),
                            
                            hr(),
                            h4("🔵 Buffer"),
                            numericInput("buffer_dist", "Distancia del buffer (metros):", value = 100),
                            actionButton("run_buffer", "Generar Buffer"),
                            
                            hr(),
                            h4("🟨 Rasterizar"),
                            numericInput("res_raster", "Resolución del raster (metros):", value = 100, min = 1),
                            actionButton("run_rasterize", "Rasterizar Capa"),
                            
                            hr(),
                            h4("🧩 Unión de capas"),
                            selectInput("union_layer1", "Primera capa:", choices = NULL),
                            selectInput("union_layer2", "Segunda capa:", choices = NULL),
                            actionButton("run_union", "Unir Capas"),
                            
                            hr(),
                            h4("🔀 Intersección de capas"),
                            selectInput("intersect_layer1", "Primera capa:", choices = NULL),
                            selectInput("intersect_layer2", "Segunda capa:", choices = NULL),
                            actionButton("run_intersection", "Intersecar Capas")
                          )
                        ),
                        
                        mainPanel(
                          uiOutput("select_plot_layer"),
                          conditionalPanel(
                            condition = "input.view_mode == 'leaflet'",
                            leafletOutput("leafmap", height = "500px")
                          ),
                          conditionalPanel(
                            condition = "input.view_mode == 'plot'",
                            plotOutput("map", height = "500px")
                          ),
                          verbatimTextOutput("info"),
                          hr(),
                          h4("🗂️ Capas cargadas:"),
                          verbatimTextOutput("layer_list")
                        )
                      )
             ),
             
             tabPanel("Superposición Ponderada",
                      sidebarLayout(
                        sidebarPanel(
                          h4("🛑 Aplicar restricciones vectoriales sobre raster base"),
                          uiOutput("super_raster_ui"),
                          uiOutput("super_vector_ui_multi"),
                          uiOutput("super_vector_checkboxes"),
                          actionButton("apply_mask", "⚙️ Aplicar Restricción (valor 0 en zonas afectadas)"),
                          
                          hr(),
                          h4("📊 Selección de capas raster y asignación de pesos"),
                          uiOutput("raster_weight_selector"),
                          uiOutput("raster_weight_inputs"),
                          actionButton("run_weighted_sum", "🧮 Calcular Superposición Ponderada")
                        ),
                        mainPanel(
                          h4("Resultado de superposición con restricciones:"),
                          plotOutput("superposicion_result")
                        )
                      )
             ),
             
             tabPanel("📈 Recomendaciones",
                      sidebarLayout(
                        sidebarPanel(
                          fileInput("vector_layer", "📁 Cargar capa vectorial de puntos (.shp, .geojson):", accept = c(".shp", ".geojson", ".gpkg")),
                          uiOutput("checkbox_rasters_select"),
                          actionButton("run_extract", "🔍 Calcular Recomendaciones"),
                          actionButton("show_table_modal", "Mostrar tabla en ventana")
                        ),
                        mainPanel(
                          hr(),
                          h4("Recomendaciones de reclasificación:"),
                          tableOutput("reclassification_recommendations")
                        )
                      )
             ),
             
             tabPanel("Administrar Capas",
                      sidebarLayout(
                        sidebarPanel(
                          h4("📌 Cambiar sistema de coordenadas"),
                          selectInput("selected_reproj_raster", "Seleccionar capa a reproyectar:", choices = NULL),
                          textInput("target_epsg", "Código EPSG destino (ej: EPSG:25830):", value = "EPSG:25830"),
                          actionButton("reproject", "🔄 Reproyectar"),
                          hr(),
                          h4("⬇️ Descargar cualquier capa"),
                          selectInput("download_any_layer", "Seleccionar capa:", choices = NULL),
                          downloadButton("download_any_selected", "⬇️ Descargar"),
                          hr(),
                          h4("👁️ Modo de visualización"),
                          radioButtons("view_mode", "Selecciona el modo de visualización:",
                                       choices = c("🌐 Interactivo (leaflet)" = "leaflet",
                                                   "🖼️ Estático (plot clásico)" = "plot"),
                                       selected = "leaflet", inline = TRUE),
                          hr(),
                          h4("🧹 Borrar caché de capas"),
                          actionButton("clear_cache", "🗑️ Borrar todas las capas"),
                          hr(),
                          h4("🔄 Borrar capas seleccionadas"),
                          selectInput("remove_selected_layer", "Seleccionar capa a eliminar:", choices = NULL),
                          actionButton("remove_layer_btn", "Eliminar capa")
                        ),
                        mainPanel(
                          h4("Vista previa de la capa transformada:"),
                          plotOutput("transformed_plot")
                        )
                      )
             ),
             
             tabPanel("📘 Tutorial", includeHTML("tutorial.html"))
  ),
  
  #  Panel flotante para tabla de recomendaciones
  absolutePanel(
    id = "tabla_panel",
    top = 100, right = 20, width = 1000, height = "auto",
    draggable = TRUE,
    style = "z-index: 9999; background-color: white; padding: 10px; border: 1px solid #ccc; display: none;",
    h4("📊 Tabla de recomendaciones"),
    tableOutput("tabla_recomendaciones_flotante"),
    actionButton("cerrar_tabla_panel", "Cerrar")
  )
)








# BLOQUE 1: Inicialización del servidor, funciones base con almacenamiento en disco y de administración de capas

server <- function(input, output, session) {
  # Creamos el directorio 'data' si no existe
  if (!dir.exists("data")) dir.create("data")
  
  # Listado reactivo de capas como rutas a archivos
  capas <- reactiveVal(list())
  resultado <- reactiveVal(NULL)
  vector_layer <- reactiveVal(NULL)
  capa_transformada <- reactiveVal(NULL)
  
  # Eliminar contenido de carpeta 'data' al cerrar app
  onStop(function() {
    archivos <- list.files("data", full.names = TRUE)
    file.remove(archivos)
  })
  
  # Función para cargar capas desde disco, dada una lista de rutas
  cargarCapasDesdeArchivos <- function(lista_rutas) {
    lapply(lista_rutas, function(path) {
      ext <- tools::file_ext(path)
      if (ext == "tif") {
        rast(path)
      } else if (ext %in% c("geojson")) {
        vect(path)
      } else {
        NULL
      }
    })
  }
  
  leer_capa <- function(ruta) {
    if (is.null(ruta) || !file.exists(ruta)) return(NULL)
    ext <- tolower(tools::file_ext(ruta))
    if (ext == "tif") {
      return(tryCatch(rast(ruta), error = function(e) NULL))
    } else if (ext %in% c("geojson")) {
      return(tryCatch(vect(ruta), error = function(e) NULL))
    } else {
      return(NULL)
    }
  }
  
  
  # Función para actualizar todos los selectores basados en rutas, esto es para que todas las cajas de seleccion de capas se actualicen tras las produccion de una capa
  actualizarSelectores <- function() {
    # Obtener las rutas de archivo desde la lista reactiva 'capas'
    rutas <- unlist(capas(), use.names = FALSE)
    
    # Verificar que todas las rutas sean cadenas de texto
    if (!all(sapply(rutas, is.character))) {
      showNotification("Error: la lista de capas contiene elementos que no son rutas de archivo.", type = "error")
      return()
    }
    
    # Si no hay capas, se inicializan vectores vacíos
    if (length(rutas) == 0) {
      nombres <- character(0)
      rasteres <- character(0)
      vectores <- character(0)
      vector_names <- character(0)
    } else {
      # Extraer el nombre base del archivo para cada ruta
      nombres <- basename(rutas)
      # Cargar los objetos de las rutas
      objetos <- cargarCapasDesdeArchivos(rutas)
      # Determinar la clase del objeto (SpatRaster o SpatVector)
      tipos <- sapply(objetos, function(x) class(x)[1])
      # Filtrar solo los nombres de capas raster
      rasteres <- nombres[tipos == "SpatRaster"]
      # Filtrar solo los nombres de capas vectoriales
      vectores <- nombres[tipos == "SpatVector"]
      # Obtener nombres de capas vectoriales por su extensión
      vector_names <- names(Filter(function(path) grepl("\\.(gpkg|geojson|shp)$", path, ignore.case = TRUE), capas()))
    }
    
    # Actualizar los elementos de la interfaz con las nuevas listas
    updateCheckboxGroupInput(session, "checkbox_rasters_calc", choices = rasteres)
    updateSelectInput(session, "union_layer1", choices = vector_names)
    updateSelectInput(session, "union_layer2", choices = vector_names)
    updateSelectInput(session, "intersect_layer1", choices = vector_names)
    updateSelectInput(session, "intersect_layer2", choices = vector_names)
    updateSelectInput(session, "selected_raster_div", choices = rasteres)
    updateSelectInput(session, "selected_raster_mult", choices = rasteres)
    updateSelectInput(session, "download_layer_calc", choices = nombres)
    updateSelectInput(session, "download_layer_op", choices = nombres)
    updateSelectInput(session, "selected_plot_layer", choices = nombres)
    updateSelectInput(session, "selected_reproj_raster", choices = nombres)
    updateSelectInput(session, "download_any_layer", choices = nombres)
    updateSelectInput(session, "remove_selected_layer", choices = nombres)
    updateSelectInput(session, "selected_vector_op", choices = vectores)
    updateSelectInput(session, "super_raster", choices = rasteres)
    updateSelectInput(session, "super_vector", choices = vectores)
    updateSelectInput(session, "selected_raster", choices = rasteres)
    updateSelectInput(session, "layer_to_transform", choices = nombres)
    updateSelectInput(session, "vector_dist_sel", choices = vectores)
    updateSelectInput(session, "selected_vector", choices = vectores)
    updateSelectInput(session, "selected_bbox", choices = nombres)
  }
  
  
  # Función auxiliar para guardar una capa (raster o vectorial) en disco dentro del directorio 'data'
  # y devolver la ruta completa del archivo guardado
  guardarCapaEnData <- function(capa, nombre_completo) {
    
    # Extrae la extensión del archivo
    ext <- tools::file_ext(nombre_completo)
    
    # Construye la ruta completa donde se guardará el archivo
    nombre_archivo <- file.path("data", nombre_completo)
    
    # Si la capa es un SpatRaster (raster), la guarda usando writeRaster
    if (inherits(capa, "SpatRaster")) {
      writeRaster(capa, nombre_archivo, overwrite = TRUE)
      
      # Si la capa es un SpatVector (vectorial), la guarda con writeVector usando la extensión como tipo
    } else if (inherits(capa, "SpatVector")) {
      writeVector(capa, nombre_archivo, filetype = ext, overwrite = TRUE)
    }
    
    # Devuelve la ruta completa del archivo guardado
    nombre_archivo
  }
  
  
  
  # Entrada de Raster
  observeEvent(input$rasters_calc, {
    req(input$rasters_calc)
    nuevos <- mapply(function(datapath, nombre) {
      destino <- file.path("data", basename(nombre))
      file.copy(datapath, destino, overwrite = TRUE)
      return(destino)
    }, input$rasters_calc$datapath, input$rasters_calc$name, SIMPLIFY = FALSE)
    names(nuevos) <- basename(input$rasters_calc$name)
    capas(c(capas(), nuevos))
    actualizarSelectores()
  })
  
  output$checkbox_rasters_calc <- renderUI({
    checkboxGroupInput("checkbox_rasters_calc", "Seleccionar capas a sumar:", choices = names(capas()))
  })
  
  output$download_any_selected <- downloadHandler(
    filename = function() {
      req(input$download_any_layer)
      ruta <- capas()[[input$download_any_layer]]
      ext <- tools::file_ext(ruta)
      paste0(input$download_any_layer, "_", Sys.Date(), ".", ext)
    },
    content = function(file) {
      req(input$download_any_layer)
      ruta <- capas()[[input$download_any_layer]]
      
      if (grepl("\\.tif$", ruta, ignore.case = TRUE)) {
        r <- rast(ruta)
        writeRaster(r, file, overwrite = TRUE)
      } else if (grepl("\\.geojson$", ruta, ignore.case = TRUE)) {
        v <- vect(ruta)
        writeVector(v, file, filetype = "geojson", overwrite = TRUE)
      } else {
        showNotification("Tipo de capa no soportado para descarga", type = "error")
      }
    }
  )
  
  
  # Reproyección manual desde pestaña
  observeEvent(input$reproject, {
    req(input$selected_reproj_raster, input$target_epsg)
    
    ruta <- capas()[[input$selected_reproj_raster]]
    r <- rast(ruta)
    
    reproj <- tryCatch({
      project(r, input$target_epsg)
    }, error = function(e) {
      showNotification(paste("Error al reproyectar:", e$message), type = "error")
      return(NULL)
    })
    
    if (!is.null(reproj)) {
      nombre_nuevo <- paste0(input$selected_reproj_raster, "_", gsub("EPSG:", "epsg", input$target_epsg), ".tif")
      destino <- file.path("data", nombre_nuevo)
      writeRaster(reproj, destino, overwrite = TRUE)
      
      nuevas_capas <- capas()
      nuevas_capas[[nombre_nuevo]] <- destino
      capas(nuevas_capas)
      
      actualizarSelectores()
    }
  })
  
  
  
  # Borrar caché de capas
  observeEvent(input$clear_cache, {
    unlink(list.files("data", full.names = TRUE), recursive = TRUE, force = TRUE)
    capas(list())
    vector_layer(NULL)
    actualizarSelectores()
  })
  
  observeEvent(input$remove_layer_btn, {
    req(input$remove_selected_layer)
    lista <- capas()
    
    # Eliminar archivo asociado del disco
    ruta <- lista[[input$remove_selected_layer]]
    if (file.exists(ruta)) {
      file.remove(ruta)
    }
    
    lista[[input$remove_selected_layer]] <- NULL
    capas(lista)
    
    actualizarSelectores()
  })
  
  
  output$transformed_plot <- renderPlot({
    req(capa_transformada())
    plot(rast(capa_transformada()), main = "Capa transformada")
  })
  
  
  # Bloque 2 Calculadora Raster
  
  observeEvent(input$run_sum, {
    req(input$checkbox_rasters_calc)
    rutas <- capas()[input$checkbox_rasters_calc]
    rasteres <- lapply(rutas, leer_capa)
    
    if (length(rasteres) < 2) return()
    
    rasteres_resample <- lapply(rasteres[-1], function(r) resample(r, rasteres[[1]]))
    rasteres_resample <- c(list(rasteres[[1]]), rasteres_resample)
    resultado <- Reduce(`+`, rasteres_resample)
    
    nombre <- paste0(paste(input$checkbox_rasters_calc, collapse = "_"), "_suma.tif")
    destino <- file.path("data", nombre)
    writeRaster(resultado, destino, overwrite = TRUE)
    
    nuevas <- capas()
    nuevas[[nombre]] <- destino
    capas(nuevas)
    
    actualizarSelectores()
  })
  
  
  observeEvent(input$run_div, {
    req(input$selected_raster_div)
    ruta <- capas()[[input$selected_raster_div]]
    r <- leer_capa(ruta)
    
    r_div <- r / input$div_value
    
    nombre <- paste0(input$selected_raster_div, "_div.tif")
    destino <- file.path("data", nombre)
    writeRaster(r_div, destino, overwrite = TRUE)
    
    nuevas <- capas()
    nuevas[[nombre]] <- destino
    capas(nuevas)
    
    actualizarSelectores()
  })
  
  
  observeEvent(input$run_mult, {
    req(input$selected_raster_mult)
    ruta <- capas()[[input$selected_raster_mult]]
    r <- leer_capa(ruta)
    
    r_mult <- r * input$mult_value
    
    nombre <- paste0(input$selected_raster_mult, "_mult.tif")
    destino <- file.path("data", nombre)
    writeRaster(r_mult, destino, overwrite = TRUE)
    
    nuevas <- capas()
    nuevas[[nombre]] <- destino
    capas(nuevas)
    
    actualizarSelectores()
  })
  
  
  # Bloque 3 Operaciones Raster
  
  observeEvent(input$vector_layer_raster, {
    req(input$vector_layer_raster)
    nombre <- basename(input$vector_layer_raster$name)
    destino <- file.path("data", nombre)
    
    v <- tryCatch({ vect(input$vector_layer_raster$datapath) }, error = function(e) NULL)
    req(!is.null(v))
    
    writeVector(v, destino, filetype = tools::file_ext(nombre), overwrite = TRUE)
    nuevas_capas <- capas()
    nuevas_capas[[nombre]] <- destino
    capas(nuevas_capas)
    actualizarSelectores()
  })
  
  observeEvent(input$vector_layer_vectorial, {
    req(input$vector_layer_vectorial)
    nombre <- basename(input$vector_layer_vectorial$name)
    destino <- file.path("data", nombre)
    
    v <- tryCatch({ vect(input$vector_layer_vectorial$datapath) }, error = function(e) NULL)
    req(!is.null(v))
    
    writeVector(v, destino, filetype = tools::file_ext(nombre), overwrite = TRUE)
    nuevas_capas <- capas()
    nuevas_capas[[nombre]] <- destino
    capas(nuevas_capas)
    actualizarSelectores()
  })
  
  
  observeEvent(input$rasters_op, {
    req(input$rasters_op)
    nuevos <- mapply(function(datapath, nombre) {
      destino <- file.path("data", nombre)
      file.copy(datapath, destino, overwrite = TRUE)
      return(destino)
    }, input$rasters_op$datapath, input$rasters_op$name, SIMPLIFY = FALSE)
    names(nuevos) <- basename(input$rasters_op$name)
    capas(c(capas(), nuevos))
    actualizarSelectores()
  })
  
  
  output$select_raster <- renderUI({
    selectInput("selected_raster", "Seleccionar capa a reclasificar o remuestrear:", choices = names(capas()))
  })
  
  # REMUESTREAR
  observeEvent(input$remuestrear, {
    req(input$selected_raster, input$res_value)
    
    withProgress(message = "Ejecutando remuestreo...", {
      ruta <- capas()[[input$selected_raster]]
      r <- leer_capa(ruta)
      
      if (is.null(r)) {
        showNotification("❌ No se pudo leer la capa seleccionada para remuestreo.", type = "error")
        return()
      }
      
      # Detectar si está en grados
      is_geographic <- is.lonlat(r)
      
      # Si está en grados, reproyectar temporalmente a un CRS métrico (ej. EPSG:3857)
      if (is_geographic) {
        showNotification("⚠️ Reproyectando temporalmente a EPSG:3857 para aplicar resolución en metros", type = "message")
        r <- project(r, "EPSG:3857")
      }
      
      # Crear plantilla de remuestreo con nueva resolución
      new_res <- input$res_value
      plantilla <- rast(ext = ext(r), resolution = new_res, crs = crs(r))
      
      # Remuestrear
      r_remuestreado <- tryCatch({
        resample(r, plantilla, method = "bilinear")
      }, error = function(e) {
        showNotification(paste("❌ Error durante el remuestreo:", e$message), type = "error")
        return(NULL)
      })
      
      if (is.null(r_remuestreado)) return()
      
      # Si se reproyectó antes, devolver al CRS original
      if (is_geographic) {
        r_remuestreado <- project(r_remuestreado, "EPSG:4326")
      }
      
      # Guardar capa remuestreada
      nombre_nuevo <- paste0(input$selected_raster, "_res_", new_res, "m.tif")
      ruta_out <- file.path("data", nombre_nuevo)
      writeRaster(r_remuestreado, ruta_out, overwrite = TRUE)
      
      nuevas_capas <- capas()
      nuevas_capas[[nombre_nuevo]] <- ruta_out
      capas(nuevas_capas)
      
      actualizarSelectores()
      showNotification(paste("✅ Remuestreo completado:", nombre_nuevo), type = "message")
    })
  })
  

  # RECLASIFICAR
  observeEvent(input$reclassify, {
    req(input$selected_raster, input$reclass_rules)
    ruta <- capas()[[input$selected_raster]]
    r <- leer_capa(ruta)
    
    reglas_texto <- unlist(strsplit(input$reclass_rules, ";"))
    matriz <- list()
    
    for (regla in reglas_texto) {
      partes <- unlist(strsplit(regla, "="))
      
      if (length(partes) != 2) {
        showNotification(paste("Regla malformada:", regla), type = "error")
        next
      }
      
      origen <- trimws(partes[1])
      destino <- trimws(partes[2])
      valor_salida <- if (tolower(destino) == "na") NA else suppressWarnings(as.numeric(destino))
      
      if (grepl(":", origen)) {
        rangos <- suppressWarnings(as.numeric(unlist(strsplit(origen, ":"))))
        if (length(rangos) == 2 && all(!is.na(rangos))) {
          matriz[[length(matriz)+1]] <- c(rangos[1], rangos[2], valor_salida)
        } else {
          showNotification(paste("Rango inválido:", origen), type = "error")
        }
      } else {
        val <- suppressWarnings(as.numeric(origen))
        if (!is.na(val)) {
          matriz[[length(matriz)+1]] <- c(val, val, valor_salida)
        } else {
          showNotification(paste("Valor único inválido:", origen), type = "error")
        }
      }
    }
    
    if (length(matriz) == 0) {
      showNotification("No se pudo procesar ninguna regla válida", type = "error")
      return()
    }
    
    matriz_final <- do.call(rbind, matriz)
    resultado_rcl <- classify(r, matriz_final)
    
    nombre_nueva <- paste0(input$selected_raster, "_reclass.tif")
    ruta_out <- file.path("data", nombre_nueva)
    writeRaster(resultado_rcl, ruta_out, overwrite = TRUE)
    
    nuevas <- capas()
    nuevas[[nombre_nueva]] <- ruta_out
    capas(nuevas)
    
    actualizarSelectores()
  })
  
  # DISTANCIA EUCLIDEA
  output$select_vector_layer_dist <- renderUI({
    vectores <- names(Filter(function(n) {
      grepl("\\.(geojson|gpkg|shp)$", capas()[[n]], ignore.case = TRUE)
    }, names(capas())))
    selectInput("selected_vector", "Seleccionar capa vectorial:", choices = vectores)
  })
  
  output$select_bbox_layer <- renderUI({
    nombres_validos <- names(capas())
    selectInput("selected_bbox", "Seleccionar capa para BBox (raster o vector):", choices = nombres_validos)
  })
  
  observeEvent(input$calcular_distancia, {
    req(input$selected_vector, input$selected_bbox, input$resolucion_dist)
    withProgress(message = "Calculando distancia euclidiana...", {
    vector <- leer_capa(capas()[[input$selected_vector]])
    bbox_capa <- leer_capa(capas()[[input$selected_bbox]])
    
    if (is.null(vector) || is.null(bbox_capa)) {
      showNotification("❌ No se pudieron leer las capas seleccionadas.", type = "error")
      return()
    }
    
    ext_bbox <- ext(bbox_capa)
    r <- rast(ext = ext_bbox, resolution = input$resolucion_dist, crs = crs(vector))
    
    dist_raster <- tryCatch({
      distance(r, vector)
    }, error = function(e) {
      showNotification("❌ Error al calcular la distancia euclidiana.", type = "error")
      return(NULL)
    })
    
    if (is.null(dist_raster)) return()
    
    nombre_nueva <- paste0(input$selected_vector, "_dist_eucl.tif")
    ruta_out <- file.path("data", nombre_nueva)
    writeRaster(dist_raster, ruta_out, overwrite = TRUE)
    
    lista <- capas()
    lista[[nombre_nueva]] <- ruta_out
    capas(lista)
    
    actualizarSelectores()
   })
  })
  
  
  # Bloque 4 Operaciones Vectoriales
  output$vector_layer_ui <- renderUI({
    req(capas())
    vectores <- names(Filter(function(n) grepl("\\.(geojson|gpkg|shp)$", n, ignore.case = TRUE), capas()))
    selectInput("selected_vector_op", "Seleccionar capa vectorial:", choices = vectores)
  })
  
  
  # BUFFER
  observeEvent(input$run_buffer, {
    req(input$selected_vector_op)
    
    withProgress(message = "Generando buffer...", {
      nombre <- input$selected_vector_op
      ruta <- capas()[[nombre]]
      
      if (!is.character(ruta) || !file.exists(ruta)) {
        showNotification("⚠️ Capa vectorial no válida para generar buffer.", type = "error")
        return()
      }
      
      v <- tryCatch({
        vect(ruta)
      }, error = function(e) {
        showNotification("❌ Error al leer la capa vectorial para buffer.", type = "error")
        return(NULL)
      })
      if (is.null(v)) return()
      
      # Reproyección si está en WGS84
      if (crs(v, describe = TRUE)$code == "EPSG:4326") {
        showNotification("ℹ️ Reproyectando a EPSG:25830 para aplicar el buffer en metros.", type = "message")
        v <- tryCatch(project(v, "EPSG:25830"), error = function(e) {
          showNotification(paste("❌ Error al reproyectar:", e$message), type = "error")
          return(NULL)
        })
        if (is.null(v)) return()
      }
      
      v_simplificado <- simplifyGeom(v, tolerance = 10)
      
      buffered <- tryCatch({
        buffer(v_simplificado, input$buffer_dist)
      }, error = function(e) {
        showNotification(paste("❌ Error al generar buffer:", e$message), type = "error")
        return(NULL)
      })
      if (is.null(buffered)) return()
      
      # Guardar como GeoJSON
      nombre_out <- paste0(nombre, "_buffer.geojson")
      ruta_out <- file.path("data", nombre_out)
      writeVector(buffered, ruta_out, filetype = "GeoJSON", overwrite = TRUE)
      
      nuevas <- capas()
      nuevas[[nombre_out]] <- ruta_out
      capas(nuevas)
      actualizarSelectores()
      
      showNotification(paste("✅ Buffer generado:", nombre_out), type = "message")
    })
  })
  
  
  
  
  
  # RASTERIZAR
  observeEvent(input$run_rasterize, {
    req(input$selected_vector_op)
    withProgress(message = "Rasterizando capa...", {
      nombre <- input$selected_vector_op
      ruta <- capas()[[nombre]]
      
      v <- leer_capa(ruta)
      if (is.null(v)) {
        showNotification("❌ Error al leer la capa vectorial para rasterización.", type = "error")
        return()
      }
      
      r <- rast(ext = ext(v), resolution = input$res_raster, crs = crs(v))
      r_ras <- rasterize(v, r, field = 1, background = NA)
      
      nombre_out <- paste0(nombre, "_raster.tif")
      ruta_out <- file.path("data", nombre_out)
      writeRaster(r_ras, ruta_out, overwrite = TRUE)
      
      nuevas <- capas()
      nuevas[[nombre_out]] <- ruta_out
      capas(nuevas)
      actualizarSelectores()
    })
  })
  
  
  
  
  # Union de capas vectoriales
  observeEvent(input$run_union, {
    req(input$union_layer1, input$union_layer2)
    
    v1 <- leer_capa(capas()[[input$union_layer1]])
    v2 <- leer_capa(capas()[[input$union_layer2]])
    req(!is.null(v1), !is.null(v2))
    
    if (!identical(crs(v1), crs(v2))) {# Comprobamos que tengan mismo CRS
      v2 <- project(v2, crs(v1))
    }
    
    tryCatch({
      unionado <- rbind(v1, v2)# Ejecutamos la union
      nombre <- paste0(input$union_layer1, "_", input$union_layer2, "_union.geojson")
      ruta <- file.path("data", nombre)
      writeVector(unionado, ruta, overwrite = TRUE)
      
      nuevas <- capas()
      nuevas[[nombre]] <- ruta
      capas(nuevas)
      actualizarSelectores()
      showNotification("✅ Capas unidas exitosamente", type = "message")
    }, error = function(e) {
      showNotification(paste("❌ Error en unión:", e$message), type = "error")
    })
  })
  
  # Intersección de capas vectoriales
  observeEvent(input$run_intersection, {
    req(input$intersect_layer1, input$intersect_layer2)
    
    v1 <- leer_capa(capas()[[input$intersect_layer1]])
    v2 <- leer_capa(capas()[[input$intersect_layer2]])
    req(!is.null(v1), !is.null(v2))
    
    if (!identical(crs(v1), crs(v2))) {# Comprobamos que tengan mismo CRS
      v2 <- project(v2, crs(v1))
    }
    
    tryCatch({
      intersecado <- intersect(v1, v2)# Ejecutamos la intersección
      nombre <- paste0(input$intersect_layer1, "_", input$intersect_layer2, "_intersect.geojson")
      ruta <- file.path("data", nombre)
      writeVector(intersecado, ruta, overwrite = TRUE)
      
      nuevas <- capas()
      nuevas[[nombre]] <- ruta
      capas(nuevas)
      actualizarSelectores()
      showNotification("✅ Intersección realizada exitosamente", type = "message")
    }, error = function(e) {
      showNotification(paste("❌ Error en intersección:", e$message), type = "error")
    })
  })
  
  
  
  
  # Bloque 5 Superposicion Ponderada
  output$super_raster_ui <- renderUI({
    req(capas())
    rasteres <- names(Filter(function(n) grepl("\\.tif$", n, ignore.case = TRUE), capas()))
    selectInput("super_raster", "Seleccionar raster base:", choices = rasteres)
  })
  
  output$super_vector_ui_multi <- renderUI({
    req(capas())
    vectores <- names(Filter(function(n) grepl("\\.(geojson|gpkg|shp)$", n, ignore.case = TRUE), capas()))
    checkboxGroupInput("super_vector", "Seleccionar capas vectoriales de restricción:", choices = vectores)
  })
  
  output$super_vector_checkboxes <- renderUI({
    req(capas())
    vectores <- names(Filter(function(n) grepl("\\.(geojson|gpkg|shp)$", n, ignore.case = TRUE), capas()))
    checkboxGroupInput("super_vector", "Seleccionar capas vectoriales de restricción:", choices = vectores)
  })
  
  
  
  # Aplicar restricción: zonas donde intersecta con el vector pasan a valor 0
  observeEvent(input$apply_mask, {
    req(input$super_raster, input$super_vector)
    
    withProgress(message = "Aplicando restricción...", {
      # Leer raster
      raster <- leer_capa(capas()[[input$super_raster]])
      if (is.null(raster)) {
        showNotification("❌ No se pudo leer la capa raster.", type = "error")
        return()
      }
      
      # Leer vectores
      vectores <- lapply(input$super_vector, function(n) leer_capa(capas()[[n]]))
      if (any(sapply(vectores, is.null))) {
        showNotification("❌ Una o más capas vectoriales no se pudieron leer.", type = "error")
        return()
      }
      
      # Reproyectar los vectores si es necesario
      vectores_proj <- lapply(vectores, function(v) {
        if (!identical(crs(raster), crs(v))) {
          tryCatch(project(v, crs(raster)), error = function(e) {
            showNotification("Error reproyectando vectorial.", type = "error")
            return(NULL)
          })
        } else {
          v
        }
      })
      
      if (any(sapply(vectores_proj, is.null))) {
        showNotification("❌ Error al reproyectar alguna capa vectorial.", type = "error")
        return()
      }
      
      # Combinar geometrías
      vector_comb <- tryCatch({
        do.call(rbind, vectores_proj)
      }, error = function(e) {
        showNotification("❌ Error al combinar capas vectoriales.", type = "error")
        return(NULL)
      })
      
      if (is.null(vector_comb)) return()
      
      # Debug extents
      print("📦 Extensión del raster:")
      print(ext(raster))
      print("📦 Extensión del vector reproyectado:")
      print(ext(vector_comb))
      
      # Rasterizar vector sobre el raster con touches = TRUE
      mascara <- tryCatch({
        rasterize(vector_comb, raster, field = 1, touches = TRUE)
      }, error = function(e) {
        showNotification("❌ Error al rasterizar la capa vectorial.", type = "error")
        return(NULL)
      })
      
      if (is.null(mascara)) return()
      
      if (all(is.na(values(mascara)))) {
        showNotification("⚠️ Las capas vectoriales no intersectan con el raster.", type = "warning")
        return()
      }
      
      # Aplicar la máscara
      resultado <- raster
      resultado[!is.na(mascara)] <- 0
      
      # Guardar resultado
      nombre <- paste0(input$super_raster, "_restric")
      ruta_out <- file.path("data", paste0(nombre, ".tif"))
      writeRaster(resultado, ruta_out, overwrite = TRUE)
      
      nuevas <- capas()
      nuevas[[nombre]] <- ruta_out
      capas(nuevas)
      
      actualizarSelectores()
      
      output$superposicion_result <- renderPlot({
        plot(resultado, main = paste("Restricción sobre", input$super_raster))
      })
    })
  })
  
  
  observeEvent(input$run_weighted_sum, {
    req(input$selected_rasters_weight)
    withProgress(message = "Generando superposicion...", {
    rasteres <- input$selected_rasters_weight
    rutas <- capas()[rasteres]
    capas_sel <- lapply(rutas, leer_capa)
    
    if (any(sapply(capas_sel, is.null))) {
      showNotification("❌ Error al leer una o más capas raster seleccionadas.", type = "error")
      return()
    }
    
    pesos <- sapply(rasteres, function(nombre) {
      input[[paste0("peso_", nombre)]]
    })
    
    if (any(is.null(pesos)) || any(!sapply(pesos, is.numeric))) {
      showNotification("⚠️ Verifica que todos los pesos sean numéricos y estén definidos.", type = "error")
      return()
    }
    
    base <- capas_sel[[1]]
    capas_ponderadas <- mapply(function(r, p) {
      r_res <- if (!compareGeom(r, base, stopOnError = FALSE)) {
        tryCatch(resample(r, base), error = function(e) {
          showNotification("❌ Error al remuestrear una capa.", type = "error")
          return(NULL)
        })
      } else {
        r
      }
      if (is.null(r_res)) return(NULL)
      r_res * p
    }, capas_sel, pesos, SIMPLIFY = FALSE)
    
    if (any(sapply(capas_ponderadas, is.null))) {
      showNotification("❌ Error al ponderar una o más capas.", type = "error")
      return()
    }
    
    resultado <- tryCatch({
      Reduce(`+`, capas_ponderadas)
    }, error = function(e) {
      showNotification("❌ Error al combinar capas ponderadas.", type = "error")
      return(NULL)
    })
    
    if (is.null(resultado)) return()
    
    nombre <- paste0("superposicion_ponderada_", Sys.Date(), ".tif")
    ruta_out <- file.path("data", nombre)
    writeRaster(resultado, ruta_out, overwrite = TRUE)
    
    nuevas <- capas()
    nuevas[[nombre]] <- ruta_out
    capas(nuevas)
    
    actualizarSelectores()
    
    showNotification("✅ Superposición ponderada calculada correctamente.", type = "message")
    output$superposicion_result <- renderPlot({
      plot(resultado, main = "Resultado superposición ponderada")
    })
    })
  })
  
  
  
  output$raster_weight_selector <- renderUI({
    req(capas())
    rasteres <- names(Filter(function(n) grepl("\\.tif$", n, ignore.case = TRUE), capas()))
    checkboxGroupInput("selected_rasters_weight", "Seleccionar capas raster:", choices = rasteres)
  })
  
  output$raster_weight_inputs <- renderUI({
    req(input$selected_rasters_weight)
    lapply(input$selected_rasters_weight, function(rast) {
      numericInput(inputId = paste0("peso_", rast),
                   label = paste("Peso para", rast),
                   value = 1, min = 0)
    })
  })
  
  
  
  
  
  
  
  
  
  
  
  # Bloque 6 Calcular tabla de recomendaciones
  observe({
    req(capas())
    rasters <- names(capas())[grepl("\\.tif$", names(capas()), ignore.case = TRUE)]
    output$checkbox_rasters_select <- renderUI({
      checkboxGroupInput("selected_rasters", "Selecciona rasters para el análisis:", 
                         choices = rasters, selected = rasters)
    })
  })
  
  # Calcular los 4 rangos de cuantiles
  calcular_rangos <- function(valores) {
    cuantiles <- quantile(valores, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
    list(
      rango_1 = paste0(round(cuantiles[1], 2), " - ", round(cuantiles[2], 2)),
      rango_2 = paste0(round(cuantiles[2], 2), " - ", round(cuantiles[3], 2)),
      rango_3 = paste0(round(cuantiles[3], 2), " - ", round(cuantiles[4], 2)),
      rango_4 = paste0(round(cuantiles[4], 2), " - ", round(cuantiles[5], 2))
    )
  }
  
  # Función que calcula una tabla resumen estadística a partir de varias capas raster y un vector
  calcular_tabla_resumen <- function(rasters, vector) {
    
    # Itera sobre cada raster y construye una tabla con los resultados de cada uno
    tabla_resumen <- lapply(names(rasters), function(nombre) {
      r <- rasters[[nombre]]  # Extrae el raster por nombre
      valores <- terra::extract(r, vector)  # Extrae valores del raster usando geometría del vector
      
      # Si no se obtienen valores, retorna una fila vacía con NAs
      if (is.null(valores) || nrow(valores) == 0) {
        return(data.frame(Capa = nombre, Media = NA, Desv_Tipica = NA, Peso_Sugerido = NA, 
                          Rango_1 = NA, Rango_2 = NA, Rango_3 = NA, Rango_4 = NA))
      }
      
      # Limpia la primera columna (ID de feature) y elimina valores NA
      valores <- as.vector(valores[, -1])
      valores <- valores[!is.na(valores)]
      
      # Calcula estadísticos: media, desviación estándar y peso (1 / sd)
      media <- mean(valores)
      sd <- sd(valores)
      rangos <- calcular_rangos(valores)  # Calcula los rangos sugeridos para reclasificación
      peso <- ifelse(sd > 0, 1 / sd, 0)
      
      # Devuelve una fila con todos los resultados
      data.frame(
        Capa = nombre,
        Media = round(media, 2),
        Desv_Tipica = round(sd, 2),
        Peso_Sugerido = round(peso, 4),
        Rango_1 = rangos$rango_1,
        Rango_2 = rangos$rango_2,
        Rango_3 = rangos$rango_3,
        Rango_4 = rangos$rango_4,
        stringsAsFactors = FALSE
      )
    })
    
    tabla_final <- do.call(rbind, tabla_resumen)
    
    # Normaliza los pesos sugeridos para que sumen 1 (o 100%)
    tabla_final$Peso_Sugerido <- round(tabla_final$Peso_Sugerido / sum(tabla_final$Peso_Sugerido, na.rm = TRUE), 3)
    
    tabla_final  # Devuelve tabla final
  }
  
  
  # Función que genera una columna adicional de recomendación basada en los pesos sugeridos
  generar_recomendaciones <- function(tabla_resumen) {
    tabla_resumen %>%
      mutate(Recomendación = ifelse(Peso_Sugerido > 0.2, "Alta prioridad", 
                                    ifelse(Peso_Sugerido > 0.1, "Media prioridad", "Baja prioridad")))
  }
  
  
  # Evento principal que se activa al hacer clic en el botón 'run_extract' en la pestaña de "Recomendaciones"
  extract_results <- eventReactive(input$run_extract, {
    # Carga y comprobaciónq
    req(input$vector_layer, input$selected_rasters)
    vector <- leer_capa(input$vector_layer$datapath)
    req(!is.null(vector))
    raster_paths <- capas()[input$selected_rasters]
    rasters <- lapply(raster_paths, leer_capa)
    names(rasters) <- input$selected_rasters
    # Llamada a la funcion
    tabla <- calcular_tabla_resumen(rasters, vector)
    # Genera las recomendaciones en base a los pesos de la tabla y devuelve la tabla
    recos <- generar_recomendaciones(tabla)
    list(tabla_resumen = tabla, recomendaciones = recos)
  })
  
  
  
  output$reclassification_recommendations <- renderTable({
    req(extract_results())
    extract_results()$recomendaciones
  })
  
  #Sacar tabla por pantalla
  # Mostrar tabla flotante
  output$tabla_recomendaciones_flotante <- renderTable({
    req(extract_results())
    extract_results()$recomendaciones
  })
  
  # Mostrar el panel cuando se pulsa el botón
  observeEvent(input$show_table_modal, {
    shinyjs::show(id = "tabla_panel")
  })
  
  # Ocultar el panel al cerrar
  observeEvent(input$cerrar_tabla_panel, {
    shinyjs::hide(id = "tabla_panel")
  })
  
  
  
  
  # Bloque 7 Visualización
  
  output$leafmap <- renderLeaflet({
    req(input$selected_plot_layer)
    ruta <- capas()[[input$selected_plot_layer]]
    req(!is.null(ruta) && file.exists(ruta))
    
    capa <- leer_capa(ruta)
    req(!is.null(capa))
    
    # Reproyectar a WGS84 si no está ya en EPSG:4326 (esto produce gran carga computacional)
    if ((inherits(capa, "SpatRaster") || inherits(capa, "SpatVector")) &&
        crs(capa, describe = TRUE)$code != "EPSG:4326") {
      capa <- project(capa, "EPSG:4326")
    }
    
    # Simplificar geometría si es vectorial, excepto si es un buffer calculado en la aplicación
    if (inherits(capa, "SpatVector")) {
      if (!grepl("_buffer", input$selected_plot_layer)) {
        capa <- simplifyGeom(capa, tolerance = 100)
      }
    }
    
    # Reduccion de la resolución si es un raster grande debido a las limitaciones de leaflet
    if (inherits(capa, "SpatRaster")) {
      dims <- dim(capa)
      scale_factor <- max(dims[1:2] / 100)
      if (scale_factor > 1) {
        capa <- aggregate(capa, fact = ceiling(scale_factor), fun = mean)
      }
    }
    
    #Añadimos las capas
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      {
        if (inherits(capa, "SpatRaster")) {
          addRasterImage(., capa, opacity = 0.7, project = FALSE)
        } else if (inherits(capa, "SpatVector")) {
          sf_obj <- st_as_sf(capa)
          geom_type <- unique(st_geometry_type(sf_obj))
          
          if (all(geom_type %in% c("POLYGON", "MULTIPOLYGON"))) {
            addPolygons(., data = sf_obj, fillOpacity = 0.5, color = "blue")
          } else if (all(geom_type %in% c("LINESTRING", "MULTILINESTRING"))) {
            addPolylines(., data = sf_obj, color = "darkgreen", weight = 2)
          } else if (all(geom_type %in% c("POINT", "MULTIPOINT"))) {
            addCircleMarkers(., data = sf_obj, radius = 4, color = "red", fillOpacity = 0.8)
          } else {
            showNotification("Tipo de geometría no soportado para visualización en leaflet.", type = "error")
          }
        }
      }
  })
  
  
  # Plot simple, recomendado para archivos grandes
  output$map <- renderPlot({
    req(input$selected_plot_layer)
    ruta <- capas()[[input$selected_plot_layer]]
    req(!is.null(ruta) && file.exists(ruta))
    
    obj <- leer_capa(ruta)
    req(!is.null(obj))
    
    plot(obj, main = input$selected_plot_layer, col = terrain.colors(100))
  })
  
  # UI: Selector de capa a visualizar
  output$select_plot_layer <- renderUI({
    selectInput("selected_plot_layer", "Seleccionar capa a visualizar:", choices = names(capas()))
  })
  
  # Mostrar min/max de raster
  output$minmax <- renderPrint({
    req(input$selected_plot_layer)
    ruta <- capas()[[input$selected_plot_layer]]
    
    if (is.null(ruta) || !file.exists(ruta)) {
      cat("Ruta no válida o archivo no encontrado.\n")
      return()
    }
    
    if (grepl("\\.tif$", ruta, ignore.case = TRUE)) {
      capa <- tryCatch(rast(ruta), error = function(e) NULL)
      if (inherits(capa, "SpatRaster")) {
        suppressWarnings(minmax(capa))  # Fuerza cálculo si no existen
        print(global(capa, fun = c("min", "max"), na.rm = TRUE))
      } else {
        cat("No se pudo leer el raster.\n")
      }
    } else {
      cat("No aplica: la capa seleccionada no es raster.\n")
    }
  })
  
  
  # Mostrar información de la capa seleccionada
  output$info <- renderPrint({
    req(input$selected_plot_layer)
    ruta <- capas()[[input$selected_plot_layer]]
    capa <- leer_capa(ruta)
    
    if (is.null(capa)) {
      cat("❌ No se pudo leer la capa.")
    } else {
      print(capa)
    }
  })
  
  # Mostrar lista de nombres de capas cargadas
  output$layer_list <- renderPrint({
    nombres <- names(capas())
    if (length(nombres) == 0) {
      "No hay capas cargadas."
    } else {
      nombres
    }
  })
  
  # Actualizar selector para transformación
  observe({
    updateSelectInput(session, "layer_to_transform", choices = names(capas()))
  })
  
  # CRS transformation
  capa_transformada <- reactiveVal(NULL)
  
  observeEvent(input$transform_btn, {
    req(input$layer_to_transform)
    ruta <- capas()[[input$layer_to_transform]]
    
    if (is.null(ruta) || !file.exists(ruta)) {
      showNotification("❌ La ruta no es válida o el archivo no existe.", type = "error")
      return()
    }
    
    obj <- leer_capa(ruta)
    if (is.null(obj)) {
      showNotification("❌ No se pudo leer la capa.", type = "error")
      return()
    }
    
    nuevo_crs <- input$target_crs
    if (inherits(obj, "SpatRaster") || inherits(obj, "SpatVector")) {
      transformada <- tryCatch(project(obj, nuevo_crs), error = function(e) NULL)
      
      if (is.null(transformada)) {
        showNotification("❌ Error al reproyectar la capa.", type = "error")
        return()
      }
      
      ext <- if (inherits(transformada, "SpatRaster")) ".tif" else ".gpkg"
      nombre <- paste0(input$layer_to_transform, "_crs", ext)
      ruta_out <- file.path("data", nombre)
      
      if (inherits(transformada, "SpatRaster")) {
        writeRaster(transformada, ruta_out, overwrite = TRUE)
      } else {
        writeVector(transformada, ruta_out, overwrite = TRUE)
      }
      
      nuevas <- capas()
      nuevas[[nombre]] <- ruta_out
      capas(nuevas)
      capa_transformada(transformada)
      
      showNotification(paste("✅ Capa transformada y guardada como", nombre), type = "message")
    } else {
      showNotification("⚠️ Tipo de capa no soportado para transformación", type = "error")
    }
  })
  
  # Visualizar capa transformada para la pestaña de "Administracion de capas"
  output$transformed_plot <- renderPlot({
    req(capa_transformada())
    plot(capa_transformada(), main = "Capa transformada")
  })
  
  
}

shinyApp(ui, server)