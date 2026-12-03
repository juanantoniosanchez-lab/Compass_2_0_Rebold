# =========================================================
# project_manager.R — Gestión de proyectos .rds
# © Compass 2.0 · ISPD · v2.1.0
# =========================================================

library(purrr)
library(stringr)
library(janitor)

# =========================================================
# 1. Crear un nuevo proyecto desde cero
# =========================================================
crear_nuevo_proyecto <- function(usuario) {
  list(
    metadata = list(
      creado_por     = usuario,
      fecha_creacion = Sys.time(),
      ultima_modif_por = usuario,
      fecha_ultima_mod = Sys.time(),
      version_app    = "2.1.0"
    ),
    datos_proyecto = list(
      nombre        = NULL, pais          = NULL, agencia       = NULL,
      categoria     = NULL, campaña       = NULL, cliente       = NULL,
      anunciante    = NULL, sector        = NULL, marca         = NULL,
      audiencia     = NULL, tamano_aud    = NULL, objetivo      = NULL,
      presupuesto   = NULL, periodo       = c(NA, NA), observaciones = NULL
    ),
    datos_cargados = NULL,
    datos_procesados = NULL,
    ajustes_por_medio = NULL,
    escenarios_guardados = list(),
    kpi_results = list(), # Para guardar los resultados de los KPIs
    ui_inputs = list()    # Para guardar el estado de la UI
  )
}


# =========================================================
# 2. Tomar snapshot del proyecto actual (VERSIÓN CORREGIDA)
# =========================================================

# =========================================================

snapshot_proyecto <- function(rv, rv_kpi, input, version_app = "2.1.0") {
  
  # Usamos isolate() para asegurar que no creamos dependencias innecesarias
  proyecto_a_guardar <- isolate(rv$proyecto_actual())
  
  # --- CORRECCIÓN FINAL ---
  # Leemos cada variable de la forma correcta:
  # Con () si es un reactiveVal, sin () si es una variable normal.
  proyecto_a_guardar$datos_cargados   <- isolate(rv$datos_cargados)
  proyecto_a_guardar$datos_procesados <- isolate(rv$datos_procesados)
  proyecto_a_guardar$ajustes_por_medio  <- isolate(rv$ajustes_por_medio())
  proyecto_a_guardar$formato_detectado  <- isolate(rv$formato_detectado)
  
  # El resto de la función permanece igual
  proyecto_a_guardar$datos_proyecto <- list(
    nombre = input$nombre_proyecto, pais = input$pais, agencia = input$agencia,
    categoria = input$categoria, campaña = input$campaña, cliente = input$cliente,
    objetivo = input$objetivo_proyecto, marca = input$marca, audiencia = input$audiencia_estrategica,
    tamano_aud = input$tamano_audiencia_estrategica, presupuesto = input$presupuesto,
    periodo = input$periodo_campaña, observaciones = input$observaciones
  )
  
  proyecto_a_guardar$metadata$ultima_modif_por <- rv$credenciales$usuario
  proyecto_a_guardar$metadata$fecha_ultima_mod <- Sys.time()
  
  proyecto_a_guardar$escenarios_guardados <- reactiveValuesToList(rv$escenarios)
  proyecto_a_guardar$kpi_results <- reactiveValuesToList(rv_kpi)
  
  proyecto_a_guardar$ui_inputs <- list(
    idioma_activo = isolate(rv$idioma_activo()),
    presupuesto_kpi = if (!is.null(input$presupuesto_kpi)) input$presupuesto_kpi else NA
  )
  
  kpi_names <- names(reactiveValuesToList(rv$ponderadores_kpi))
  if (length(kpi_names) > 0) {
    proyecto_a_guardar$ui_inputs$ponderadores_kpi <- sapply(kpi_names, function(name) {
      input_id <- paste0("pond_", name)
      if (!is.null(input[[input_id]])) input[[input_id]] else NA
    }, simplify = FALSE)
  }
  
  # =========================================================================
  # ## INICIO DE LA CORRECCIÓN: Guardar las restricciones Min/Max ##
  # =========================================================================
  
  # --- CORRECCIÓN DEL BUG: Asegurar que las fuentes de canales son vectores atómicos ---
  # Inicializar con un vector vacío o NULL seguro
  canales_from_ajustes <- NULL
  if (!is.null(isolate(rv$ajustes_por_medio()))) { # Asegurarse que no es NULL
    canales_from_ajustes <- sapply(isolate(rv$ajustes_por_medio()), function(x) x$channel)
  }
  
  canales_from_kpis <- NULL
  if (!is.null(isolate(rv$datos_cargados$kpis))) { # Asegurarse que no es NULL
    canales_from_kpis <- unique(isolate(rv$datos_cargados$kpis$media))
  }
  
  # Combinar de forma segura, evitando NULLs o listas no atómicas que sort no pueda manejar
  # na.omit para limpiar NAs si los hubiera en los nombres de canal
  canales_activos <- sort(unique(na.omit(c(canales_from_ajustes, canales_from_kpis))))
  
  if (length(canales_activos) > 0) {
    proyecto_a_guardar$ui_inputs$restricciones_inversion <- sapply(canales_activos, function(canal) {
      id_min <- paste0("min_inv_kpi_", make.names(canal))
      id_max <- paste0("max_inv_kpi_", make.names(canal))
      list(
        min = input[[id_min]] %||% 0,
        max = input[[id_max]] %||% NA
      )
    }, simplify = FALSE)
  } else {
    proyecto_a_guardar$ui_inputs$restricciones_inversion <- list() # Guardar una lista vacía si no hay canales
  }
  # =======================================================================
  # ## FIN DE LA CORRECCIÓN ##
  # =======================================================================
  
  return(proyecto_a_guardar)
}


# snapshot_proyecto <- function(rv, rv_kpi, input, version_app = "2.1.0") {
#   
#   # Usamos isolate() para asegurar que no creamos dependencias innecesarias
#   proyecto_a_guardar <- isolate(rv$proyecto_actual())
#   
#   # --- CORRECCIÓN FINAL ---
#   # Leemos cada variable de la forma correcta:
#   # Con () si es un reactiveVal, sin () si es una variable normal.
#   proyecto_a_guardar$datos_cargados   <- isolate(rv$datos_cargados)      # Sin ()
#   proyecto_a_guardar$datos_procesados <- isolate(rv$datos_procesados)  # Sin ()
#   proyecto_a_guardar$ajustes_por_medio  <- isolate(rv$ajustes_por_medio()) # Con ()
#   proyecto_a_guardar$formato_detectado  <- isolate(rv$formato_detectado)   # Sin ()
#   
#   # El resto de la función permanece igual
#   proyecto_a_guardar$datos_proyecto <- list(
#     nombre = input$nombre_proyecto, pais = input$pais, agencia = input$agencia,
#     categoria = input$categoria, campaña = input$campaña, cliente = input$cliente,
#     objetivo = input$objetivo_proyecto, marca = input$marca, audiencia = input$audiencia_estrategica,
#     tamano_aud = input$tamano_audiencia_estrategica, presupuesto = input$presupuesto,
#     periodo = input$periodo_campaña, observaciones = input$observaciones
#   )
#   
#   proyecto_a_guardar$metadata$ultima_modif_por <- rv$credenciales$usuario
#   proyecto_a_guardar$metadata$fecha_ultima_mod <- Sys.time()
#   
#   proyecto_a_guardar$escenarios_guardados <- reactiveValuesToList(rv$escenarios)
#   proyecto_a_guardar$kpi_results <- reactiveValuesToList(rv_kpi)
#   
#   proyecto_a_guardar$ui_inputs <- list(
#     idioma_activo = isolate(rv$idioma_activo()),
#     presupuesto_kpi = if (!is.null(input$presupuesto_kpi)) input$presupuesto_kpi else NA
#   )
#   
#   kpi_names <- names(reactiveValuesToList(rv$ponderadores_kpi))
#   if (length(kpi_names) > 0) {
#     proyecto_a_guardar$ui_inputs$ponderadores_kpi <- sapply(kpi_names, function(name) {
#       input_id <- paste0("pond_", name)
#       if (!is.null(input[[input_id]])) input[[input_id]] else NA
#     }, simplify = FALSE)
#   }
#   
#   # =========================================================================
#   # ## INICIO DE LA CORRECCIÓN: Guardar las restricciones Min/Max ##
#   # =========================================================================
#   canales_activos <- sort(unique(na.omit(c(
#     sapply(isolate(rv$ajustes_por_medio()), function(x) x$channel),
#     unique(isolate(rv$datos_cargados$kpis$media))
#   ))))
#   
#   if (length(canales_activos) > 0) {
#     proyecto_a_guardar$ui_inputs$restricciones_inversion <- sapply(canales_activos, function(canal) {
#       id_min <- paste0("min_inv_kpi_", make.names(canal))
#       id_max <- paste0("max_inv_kpi_", make.names(canal))
#       list(
#         min = input[[id_min]] %||% 0,
#         max = input[[id_max]] %||% NA
#       )
#     }, simplify = FALSE)
#   }
#   
#   # =======================================================================
#   # ## FIN DE LA CORRECCIÓN ##
#   # =======================================================================
#   
#   return(proyecto_a_guardar)
# }

# snapshot_proyecto <- function(rv, rv_kpi, input, version_app = "2.1.0") {
#   
#   # Iniciar con el esqueleto del proyecto actual
#   proyecto_a_guardar <- rv$proyecto_actual()
#   
#   # **CORRECCIÓN**: Añadir explícitamente los datos de trabajo al objeto a guardar
#   # Se usa isolate() para leer el valor actual sin crear una dependencia reactiva.
#   proyecto_a_guardar$datos_cargados <- isolate(rv$datos_cargados)
#   proyecto_a_guardar$datos_procesados <- isolate(rv$datos_procesados)
#   proyecto_a_guardar$ajustes_por_medio <- isolate(rv$ajustes_por_medio()) # Es un reactiveVal
#   proyecto_a_guardar$formato_detectado <- isolate(rv$formato_detectado)
#   # Capturar datos del formulario del proyecto
#   proyecto_a_guardar$datos_proyecto <- list(
#     nombre = input$nombre_proyecto, pais = input$pais, agencia = input$agencia,
#     categoria = input$categoria, campaña = input$campaña, cliente = input$cliente,
#     objetivo = input$objetivo_proyecto, marca = input$marca, audiencia = input$audiencia_estrategica,
#     tamano_aud = input$tamano_audiencia_estrategica, presupuesto = input$presupuesto,
#     periodo = input$periodo_campaña, observaciones = input$observaciones
#   )
#   
#   # Actualizar metadatos
#   proyecto_a_guardar$metadata$ultima_modif_por <- rv$credenciales$usuario
#   proyecto_a_guardar$metadata$fecha_ultima_mod <- Sys.time()
#   
#   # Guardar escenarios y resultados de KPI
#   proyecto_a_guardar$escenarios_guardados <- reactiveValuesToList(rv$escenarios)
#   proyecto_a_guardar$kpi_results <- reactiveValuesToList(rv_kpi)
#   
#   # Guardar otros estados de la UI
#   proyecto_a_guardar$ui_inputs <- list(
#     idioma_activo = isolate(rv$idioma_activo()),
#     presupuesto_kpi = if (!is.null(input$presupuesto_kpi)) input$presupuesto_kpi else NA
#   )
#   
#   # Capturar ponderadores de KPI
#   kpi_names <- names(reactiveValuesToList(rv$ponderadores_kpi))
#   
#   if (length(kpi_names) > 0) {
#     # Guardamos el valor de cada input de ponderador
#     proyecto_a_guardar$ui_inputs$ponderadores_kpi <- sapply(kpi_names, function(name) {
#       input_id <- paste0("pond_", name)
#       if (!is.null(input[[input_id]])) input[[input_id]] else NA
#     }, simplify = FALSE)
#   }
#   
#   return(proyecto_a_guardar)
# }

# =========================================================
# 3. Guardar el proyecto actual a disco (VERSIÓN MODIFICADA)
# =========================================================
guardar_proyecto <- function(rv, rv_kpi, input, nombre_archivo, carpeta, version_app = "2.1.0") {
  
  req(carpeta, nombre_archivo)
  
  # --- INICIO DE LA LÓGICA MEJORADA ---
  
  # 1. Limpia el nombre que introduce el usuario:
  #    - Elimina la extensión .rds (sin importar mayúsculas/minúsculas) si la tuviera.
  #    - Convierte espacios y caracteres especiales a un formato seguro (ej: "Mi Proyecto" -> "mi_proyecto").
  nombre_base <- make_clean_names(gsub("\\.rds$", "", nombre_archivo, ignore.case = TRUE))
  
  # 2. Construye el nombre final, añadiendo siempre la extensión .rds correcta.
  nombre_final_con_extension <- paste0(nombre_base, ".rds")
  
  # --- FIN DE LA LÓGICA MEJORADA ---
  
  # El resto de la función sigue igual...
  dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)
  
  snap <- snapshot_proyecto(rv, rv_kpi, input, version_app)
  ruta <- file.path(carpeta, nombre_final_con_extension) # Usamos el nombre final y seguro
  
  
  # Desactivamos la opción de backup, podemos recuperarla en algún momento...
  # if (file.exists(ruta)) {
  #   file.rename(ruta, file.path(carpeta, paste0(nombre_base, "_backup_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")))
  # }
  # 
  # FIN Desactivamos la opción de backup, podemos recuperarla en algún momento...
  
  ok <- tryCatch({
    saveRDS(snap, ruta, compress = "xz")
    TRUE
  }, error = function(e) {
    message("❌ Error al guardar proyecto: ", e$message)
    FALSE
  })
  
  if (ok && is.function(rv$unsaved_changes)) rv$unsaved_changes(FALSE)
  invisible(if (ok) ruta else NULL)
  
  
  # 
  # # La 'carpeta' ahora es un argumento obligatorio
  # req(carpeta)
  # 
  # nombre_archivo <- gsub("[[:space:]/\\\\]", "_", nombre_archivo)
  # dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)
  # 
  # snap <- snapshot_proyecto(rv, rv_kpi, input, version_app)
  # ruta <- file.path(carpeta, paste0(nombre_archivo, ".rds"))
  # 
  # # El resto de la función no necesita cambios...
  # if (file.exists(ruta)) {
  #   file.rename(ruta, file.path(carpeta, paste0(nombre_archivo, "_backup_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")))
  # }
  # 
  # ok <- tryCatch({
  #   saveRDS(snap, ruta, compress = "xz")
  #   TRUE
  # }, error = function(e) {
  #   message("❌ Error al guardar proyecto: ", e$message)
  #   FALSE
  # })
  # 
  # if (ok && is.function(rv$unsaved_changes)) rv$unsaved_changes(FALSE)
  # invisible(if (ok) ruta else NULL)
}


# =========================================================
# 4. Restaurar los valores del snapshot al UI
# =========================================================
restaurar_inputs_proyecto <- function(snap, session, rv) {
  # Restaurar datos del proyecto a la UI
  dp <- snap$datos_proyecto
  safe_update <- function(fun, id, value) {
    if (!is.null(value)) fun(session, id, value = value)
  }
  
  safe_update(updateTextInput, "pais", dp$pais)
  safe_update(updateTextInput, "agencia", dp$agencia)
  safe_update(updateTextInput, "categoria", dp$categoria)
  safe_update(updateTextInput, "campaña", dp$campaña)
  safe_update(updateTextInput, "cliente", dp$cliente)
  safe_update(updateTextInput, "objetivo_proyecto", dp$objetivo)
  safe_update(updateTextInput, "nombre_proyecto", dp$nombre)
  safe_update(updateTextInput, "marca", dp$marca)
  safe_update(updateTextInput, "audiencia_estrategica", dp$audiencia)
  safe_update(updateNumericInput, "tamano_audiencia_estrategica", dp$tamano_aud)
  safe_update(updateNumericInput, "presupuesto", dp$presupuesto)
  safe_update(updateTextAreaInput, "observaciones", dp$observaciones)
  if (!is.null(dp$periodo) && length(dp$periodo) == 2) {
    updateDateRangeInput(session, "periodo_campaña", start = dp$periodo[1], end = dp$periodo[2])
  }
  
  # Restaurar inputs de la UI guardados
  if (!is.null(snap$ui_inputs)) {
    if (!is.null(snap$ui_inputs$idioma_activo)) {
      rv$idioma_activo(snap$ui_inputs$idioma_activo)
    }
    if (!is.null(snap$ui_inputs$presupuesto_kpi)) {
      updateNumericInput(session, "presupuesto_kpi", value = snap$ui_inputs$presupuesto_kpi)
    }
    # Restaurar los valores de los ponderadores en la interfaz
    if (!is.null(snap$ui_inputs$ponderadores_kpi)) {
      for(name in names(snap$ui_inputs$ponderadores_kpi)) {
        # Actualizamos cada input numérico con su valor guardado
        updateNumericInput(session, paste0("pond_", name), value = snap$ui_inputs$ponderadores_kpi[[name]])
      }
    }
    
    # =========================================================================
    # ## INICIO DE LA CORRECCIÓN: Restaurar las restricciones Min/Max en la UI ##
    # =========================================================================
    if (!is.null(snap$ui_inputs$restricciones_inversion)) {
      for (canal in names(snap$ui_inputs$restricciones_inversion)) {
        id_min <- paste0("min_inv_kpi_", make.names(canal))
        id_max <- paste0("max_inv_kpi_", make.names(canal))
        
        restriccion <- snap$ui_inputs$restricciones_inversion[[canal]]
        
        if (!is.null(restriccion$min)) {
          updateNumericInput(session, id_min, value = restriccion$min)
        }
        if (!is.null(restriccion$max)) {
          updateNumericInput(session, id_max, value = restriccion$max)
        }
      }
    }
    # =======================================================================
    # ## FIN DE LA CORRECCIÓN ##
    # =======================================================================
    
  }
}


# =========================================================
# 5. Cargar un proyecto previamente guardado (VERSIÓN CORREGIDA)
# =========================================================
cargar_proyecto <- function(ruta, rv, rv_kpi, session) {
  
  proyecto_cargado <- readRDS(ruta)
  
  if (!is.null(proyecto_cargado$version_app) && !identical(proyecto_cargado$version_app, "2.1.0")) {
    warning("⚠️ Versión de la app distinta. Revisa compatibilidad.")
  }
  
  # Restaurar el objeto del proyecto principal
  rv$proyecto_actual(proyecto_cargado)
  
  # **NUEVA LÍNEA: Restaurar el formato numérico**
  rv$formato_detectado <- proyecto_cargado$formato_detectado
  
  # Restaurar los datos de trabajo
  rv$datos_cargados <- proyecto_cargado$datos_cargados
  rv$datos_procesados <- proyecto_cargado$datos_procesados
  
  # Restaurar el reactiveVal anidado
  if (is.function(rv$ajustes_por_medio)) {
    if (!is.null(proyecto_cargado$ajustes_por_medio)) {
      rv$ajustes_por_medio(proyecto_cargado$ajustes_por_medio)
    } else {
      rv$ajustes_por_medio(NULL)
    }
  }
  
  # El resto de la función permanece igual...
  if (!is.null(proyecto_cargado$kpi_results)) {
    for (name in names(proyecto_cargado$kpi_results)) {
      rv_kpi[[name]] <- proyecto_cargado$kpi_results[[name]]
    }
  }
  if (!is.null(proyecto_cargado$escenarios_guardados)) {
    lapply(names(rv$escenarios), function(x) rv$escenarios[[x]] <- NULL)
    for (name in names(proyecto_cargado$escenarios_guardados)) {
      rv$escenarios[[name]] <- proyecto_cargado$escenarios_guardados[[name]]
    }
  }
  
  restaurar_inputs_proyecto(proyecto_cargado, session, rv)
  
  #if (is.function(rv$unsaved_changes)) rv$unsaved_changes(FALSE)
  
  invisible(TRUE)
}
# =========================================================
# 6. Activar proyecto desde template (setup + curvas)
# =========================================================
activar_proyecto_desde_template <- function(rv, archivo, usuario = NULL) {
  # 1. Crear un nuevo proyecto vacío si no hay proyecto actual
  if (is.null(rv$proyecto_actual())) {
    rv$proyecto_actual(crear_nuevo_proyecto(usuario))
  }
  
  # 2. Extraer el nombre del archivo como nombre del proyecto
  nombre <- if (is.character(archivo)) tools::file_path_sans_ext(basename(archivo)) else "proyecto_desconocido"
  
  # 3. Asignar el nombre al proyecto
  proyecto <- rv$proyecto_actual()
  proyecto$datos_proyecto$nombre <- nombre
  rv$proyecto_actual(proyecto)
  
  # 4. Registrar nombre y marcar como no guardado
  rv$nombre_proyecto(nombre)
  rv$unsaved_changes(TRUE)
}

# =========================================================
# 7. Resetear todos los datos del proyecto
# =========================================================
reset_estado_datos <- function(rv) {
  
  # rv$credenciales$usuario <- NULL
  # rv$credenciales$rol     <- NULL 
  
  rv$datos_cargados          <- NULL
  rv$datos_procesados        <- NULL
  rv$datos_validos_por_medio <- NULL
  rv$resumen_ajuste          <- NULL
  rv$resultado_incrementos   <- list()
  rv$datos_incrementos       <- NULL
  rv$modal_mostrado          <- FALSE
  rv$escenarios              <- reactiveValues()
  
  if (is.function(rv$ajustes_por_medio)) {
    rv$ajustes_por_medio(NULL)
  } else {
    rv$ajustes_por_medio <- NULL
  }
}

# =========================================================
# 8. Función robusta para volcar los valores del setup a la interfaz de usuario ----
# =========================================================
volcar_setup_en_ui <- function(setup, session, formato = NULL) {
  library(janitor)
  
  # 1. Limpiar nombres de columna para hacer búsqueda tolerante
  nombres_originales <- names(setup)
  nombres_limpios <- make_clean_names(nombres_originales)
  names(setup) <- nombres_limpios
  
  # 2. Función auxiliar para obtener un valor por nombre original
  get_valor <- function(nombre_col_original) {
    idx <- which(nombres_limpios == make_clean_names(nombre_col_original))
    if (length(idx) == 1) {
      val <- setup[[idx]][1]
      # Asegurarse de que no sea una lista o factor
      if (is.list(val)) val <- unlist(val)
      if (is.factor(val)) val <- as.character(val)
      return(val)
    }
    return(NA)
  }
  
  # 3. Detectar formato si no se pasa como argumento
  if (is.null(formato) && exists("rv", envir = .GlobalEnv)) {
    formato <- get("rv", envir = .GlobalEnv)$formato_detectado
  }
  
  # 4. Funciones robustas para conversión de número y fecha
  parse_numero <- function(x) {
    if (is.null(x) || is.na(x)) return(NA_real_)
    x <- as.character(x)
    x <- stringr::str_trim(x)
    x <- gsub("[^0-9.,]", "", x)
    if (formato == "europeo") {
      x <- gsub("\\.", "", x)
      x <- gsub(",", ".", x)
    } else if (formato == "ingles") {
      x <- gsub(",", "", x)
    }
    suppressWarnings(as.numeric(x))
  }
  
  parse_fecha <- function(x) {
    # Si ya es fecha, perfecto
    if (inherits(x, "Date")) return(x)
    
    # Si es NA o nulo, devolver NA para que se pueda poner un default
    if (is.null(x) || is.na(x) || x == "") return(NA)
    
    # Si es numérico (Excel), convertir
    if (!is.na(suppressWarnings(as.numeric(x)))) {
      num_val <- as.numeric(x)
      if (num_val > 10000) { # Heurística para números de fecha de Excel
        return(as.Date(num_val, origin = "1899-12-30"))
      }
    }
    
    # Si es texto, intentar varios formatos
    x <- as.character(x)
    formatos <- c("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d", "%m/%d/%Y")
    for (fmt in formatos) {
      f <- as.Date(x, format = fmt)
      if (!is.na(f)) return(f)
    }
    
    # Si todo falla
    return(NA)
  }
  
  # 5. Aplicar los valores a la UI (mantener texto original)
  updateTextInput(session, "pais",                    value = get_valor("País"))
  updateTextInput(session, "agencia",                 value = get_valor("Agencia"))
  updateTextInput(session, "categoria",               value = get_valor("Categoría / Sector"))
  updateTextInput(session, "cliente",                 value = get_valor("Cliente"))
  updateTextInput(session, "campaña",                 value = get_valor("Nombre Campaña"))
  updateTextInput(session, "nombre_proyecto",         value = get_valor("Proyecto"))
  updateTextInput(session, "marca",                   value = get_valor("Marca"))
  updateTextInput(session, "audiencia_estrategica",   value = get_valor("Audiencia Estratégica"))
  updateTextAreaInput(session, "observaciones",       value = get_valor("Observaciones"))
  
  # 6. Campos numéricos
  updateNumericInput(session, "tamano_audiencia_estrategica",
                     value = parse_numero(get_valor("Tamaño Audiencia Estratégica")))
  updateNumericInput(session, "presupuesto",
                     value = parse_numero(get_valor("Presupuesto")))
  
  # 7. SelectInput de objetivo
  updateSelectInput(session, "objetivo_proyecto",
                    selected = get_valor("Objetivo campaña"))
  
  # 8. Rango de fechas con FALLBACK
  fecha_ini_raw <- get_valor("Fecha inicio campaña")
  fecha_fin_raw <- get_valor("Fecha fin campaña")
  
  fecha_ini <- parse_fecha(fecha_ini_raw)
  fecha_fin <- parse_fecha(fecha_fin_raw)
  
  # Si alguna fecha es NA, usar un valor por defecto para evitar el error en la UI
  if (is.na(fecha_ini)) {
    fecha_ini <- Sys.Date()
  }
  if (is.na(fecha_fin)) {
    fecha_fin <- Sys.Date() + 30
  }
  
  updateDateRangeInput(session, "periodo_campaña",
                       start = fecha_ini,
                       end   = fecha_fin)
}




# # =========================================================
# #  OTRAS FUNCIONES
# # =========================================================

# ---- Función auxiliar para verificar archivo cargado ----
verificar_archivo_cargado_en_browser <- function(input_archivo, idioma = "ES") {
  dic <- diccionario[[idioma]]
  
  if (is.null(input_archivo)) {
    showNotification(dic$aviso_fichero_no_disponible, type = "error")
    return(FALSE)
  }
  
  return(TRUE)
}




# # =========================================================
# #   FUNCIONES para la COMPARATIVA DE SCENARIOS
# # =========================================================



