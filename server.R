# ---- server.R ----

# ============================================================
# CAPÍTULO 1. Librerías y fuentes externas
# ============================================================
library(shiny)
library(shinyjs)
library(DT)
library(ggplot2)
library(openxlsx)
library(shinyFiles) # KEEP THIS for local development, it will be ignored on web for specific actions
library(janitor)
library(tidyr)
library(plotly)
library(fs) # Asegurarse de que fs esté cargada para path_home()
library(sodium)
library(log4r)
library(googlesheets4)

# Cargar fuentes externas del proyecto
source("diccionario.R")        # Diccionario multilingüe
source("login_module.R")       # Módulo de login de usuarios
source("helper_functions.R")   # Funciones auxiliares de procesamiento y optimización
source("data_loader.R")        # Funciones de carga, validación y preparación de datos
source("project_manager.R")    # Funciones para la gestión del proyecto: Recogida información, UX y .rds
source("auth_helpers.R")    # Funciones para la gestión de los usuarios
source("admin_module.R")

initialize_user_db()

# --- INICIO DEL BLOQUE DE LOGGING DUAL (VERSIÓN CORREGIDA Y DEFINITIVA) ---

# 1. Carga AMBAS librerías
library(log4r)
library(googlesheets4)

# 2. Configura el logger LOCAL (log4r)
activity_logger <- logger(
  threshold = "INFO",
  appenders = file_appender("compass_activity.log")
)

# 3. Configura el logger REMOTO (Google Sheets)
LOG_SHEET_ID <- "1dFhz_vlolFcBlRF80q5WQctaXlTuPDXVNJpxwk_cGZ4"

gs4_auth(path = "angelic-turbine-472216-u4-c33ebaa986f8.json")

# 4. Función de log que hace AMBAS cosas (con la corrección)
log_activity <- function(user, session_token, event, details = "", pais = NA, compania = NA) {
  
  # Construimos el mensaje para el log local (esto no cambia)
  mensaje_log <- sprintf("User: %s | Session: %s | Event: %s | Pais: %s | Compania: %s | Details: %s",
                         user, session_token, event, pais, compania, details)
  
  log4r::info(activity_logger, mensaje_log)
  
  # --- ACCIÓN 2: Escribir en Google Sheets (con los nombres de columna corregidos) ---
  tryCatch({
    new_log_entry <- data.frame(
      Timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      User = as.character(user),
      Session = as.character(session_token),
      Event = as.character(event),
      Details = as.character(details),
      Country = as.character(pais),         # <-- ¡NOMBRE CORREGIDO!
      Business_unit = as.character(compania)   # <-- ¡NOMBRE CORREGIDO!
    )
    sheet_append(ss = LOG_SHEET_ID, data = new_log_entry)
    
  }, error = function(e) {
    error_msg <- paste("Fallo al escribir en Google Sheets:", as.character(e))
    log4r::error(activity_logger, error_msg) # Anota el error en el log local
    cat(error_msg, "\n")
  })
}


# --- FIN DEL BLOQUE DE LOGGING DUAL ---

# --- INICIO DEL BLOQUE DE LISTAS DINÁMICAS DESDE XLSX ---

# 1. Definimos la ruta a nuestro fichero de configuración
config_file_path <- "Compass_2_0_Listas.xlsx"

# Listas por defecto en caso de que el fichero no exista o falle
lista_paises_default <- c("México", "Colombia", "Chile", "España", "EEUU", "Otro")
lista_companias_default <- c("Anagram", "LetsRebold", "ISPD", "Cliente", "Otro")

tryCatch({
  # 2. Intentamos leer las listas desde el fichero de Excel
  if (file.exists(config_file_path)) {
    
    # Leemos la columna "Nombre" de la hoja "Paises"
    lista_paises <- readxl::read_excel(config_file_path, sheet = "Paises")$Nombre_pais
    
    # Leemos la columna "Nombre" de la hoja "Companias"
    lista_companias <- readxl::read_excel(config_file_path, sheet = "Companias")$Nombre_compania
    
    # Nos aseguramos de que no haya valores NA o vacíos
    lista_paises <- na.omit(lista_paises[lista_paises != ""])
    lista_companias <- na.omit(lista_companias[lista_companias != ""])
    
    cat("✅ Listas de países y compañías cargadas desde 'Compass_2_0_Listas.xlsx'.\n")
    
  } else {
    # 3. Si el fichero no existe, usamos unas listas por defecto para que la app no falle
    warning("ADVERTENCIA: No se encontró 'Compass_2_0_Listas.xlsx'. Usando listas por defecto.")
    lista_paises <- lista_paises_default
    lista_companias <- lista_companias_default
  }
}, error = function(e) {
  # 4. Si hay un error al leer el Excel, también usamos las listas por defecto
  warning(paste("ERROR al leer 'Compass_2_0_Listas.xlsx':", e$message, ". Usando listas por defecto."))
  lista_paises <- lista_paises_default
  lista_companias <- lista_companias_default
})

# --- FIN DEL BLOQUE DE LISTAS DINÁMICAS ---


# ============================================================
# Utilidad global: genera IDs seguros para la UI
# ============================================================
make_safe_id <- function(x) {
  # minúsculas + solo letras, números y "_"
  gsub("[^a-z0-9_]", "_", x)
}

# ─────────────────────────────────────────────────────────────
#  Utilidad general: convertir cualquier texto en un id seguro
# ─────────────────────────────────────────────────────────────
make_safe_id <- function(txt) {
  janitor::make_clean_names(txt, allow_dupes = TRUE)          # “Audio & Video” → "audio_video"
}

# ─────────────────────────────────────────────────────────────
#  IDs seguros para salidas Shiny
# ─────────────────────────────────────────────────────────────
make_safe_id <- function(x) janitor::make_clean_names(x, allow_dupes = TRUE)


ShinyServer <- function(input, output, session) {
  # ============================================================
  # CAPÍTULO 2. Variables reactivas globales e identificación colores curvas medios
  # ============================================================
  rv <- reactiveValues(
    credenciales            = reactiveValues(usuario = NULL),
    proyecto_actual         = reactiveVal(NULL),
    nombre_proyecto         = reactiveVal(NULL),
    formato_detectado       = NULL,
    datos_cargados          = NULL,
    datos_procesados        = NULL,
    datos_validos_por_medio = NULL,
    ajustes_por_medio       = reactiveVal(NULL),
    resumen_ajuste          = NULL,
    resultado_incrementos   = NULL,
    modal_mostrado          = FALSE,
    unsaved_changes         = reactiveVal(FALSE),
    ponderadores_kpi        = reactiveValues(),
    escenarios              = reactiveValues(),
    paleta_colores_activa = NULL,
    # rv$ruta_guardado_actual will now primarily indicate if a project has been loaded/named.
    # Its value will be a path *on the server* for temporary storage,
    # or NULL if no project is active/named.
    ruta_guardado_actual = NULL,
    estado_guardado         = NULL # <-- LÍNEA CLAVE AÑADIDA
  )
  
  logout_trigger <- reactiveVal(0)
  
  # 1. ✅ CORRECCIÓN: Leer los datos de log desde Google Sheets de forma reactiva
  log_data_main <- reactive({
    # Disparador para que se recargue cada 60 segundos
    invalidateLater(60000, session)
    
    cat("🔄 Leyendo datos de log desde Google Sheets...\n")
    tryCatch({
      # Leemos la hoja y la procesamos
      df <- read_sheet(LOG_SHEET_ID)
      
      # Aseguramos que la columna Timestamp sea del tipo correcto (POSIXct)
      df$Timestamp <- as.POSIXct(df$Timestamp, format="%Y-%m-%d %H:%M:%S", tz = "UTC")
      
      cat("✅ Datos de log cargados correctamente. Filas:", nrow(df), "\n")
      return(df)
      
    }, error = function(e) {
      # Si hay un error, lo notificamos y devolvemos NULL
      error_msg <- paste("❌ Error al leer los datos del log de Google Sheets:", e$message)
      log4r::error(activity_logger, error_msg)
      showNotification(error_msg, type = "error", duration = 10)
      return(NULL)
    })
  })
  
  # Leer paleta de colores definida en JSON (conforme al CSS)
  paleta_colores <- jsonlite::fromJSON("www/colores_medios.json")
  paleta_colores <- unname(unlist(paleta_colores))  # Vector de colores sin nombres
  
  
  # ============================================================
  # GESTIÓN DE USUARIOS Y SESIONES (VERSIÓN DEFINITIVA)
  # ============================================================
  
  # 1. Se definen los reactiveVal para el idioma Y el trigger de logout
  idioma_activo <- reactiveVal("EN")
  rv$idioma_activo <- idioma_activo
  
  
  # 2. Se llama al módulo de login UNA SOLA VEZ, pasándole el trigger
  user_data_from_module <- loginServer("login", 
                                       idioma_activo = idioma_activo)
  
  # 3. Se crea un observer que escucha el resultado del login
  observeEvent(user_data_from_module(), {
    user_info <- user_data_from_module()
    if (!is.null(user_info)) {
      rv$credenciales$usuario <- user_info$usuario
      rv$credenciales$rol     <- user_info$rol
      rv$credenciales$pais     <- user_info$pais     # <-- AÑADIR
      rv$credenciales$compania <- user_info$compania # <-- AÑADIR
      rv$credenciales$email   <- user_info$email
      
      # La llamada al log ahora incluye la nueva información
      log_activity(
        user = rv$credenciales$usuario, 
        session_token = session$token, 
        event = "LOGIN_SUCCESS",
        pais = rv$credenciales$pais,       # <-- AÑADIR
        compania = rv$credenciales$compania # <-- AÑADIR
      )
      
      shinyjs::show("main_app_container", anim = TRUE, animType = "fade")
    }
  }, ignoreNULL = TRUE)
  
  # ---- Mostrar usuario activo en el header ----
  output$usuario_activo <- renderText({
    user <- rv$credenciales$usuario
    if (!is.null(user)) paste(diccionario[[idioma_activo()]]$usuario_activo, user)
  })
  
  # ---- Registro de Fin de Sesión ----
  session$onSessionEnded(function() {
    isolate({
      if (!is.null(rv$credenciales$usuario)) {
        log_activity(
          user = rv$credenciales$usuario, 
          session_token = session$token, 
          event = "SESSION_END",
          pais = rv$credenciales$pais,
          compania = rv$credenciales$compania
        )      }
    })
  })
  
  # # 1. AÑADE ESTE BLOQUE para crear el enlace de "Cambiar Contraseña"
  # output$change_password_ui <- renderUI({
  #   req(rv$credenciales$usuario) # Solo se muestra si hay un usuario logueado
  #   actionLink("change_password_link", "", icon = icon("key"),
  #              style = "color: white; font-size: 14px; padding-right: 10px;")
  # })
  
  # 2. AÑADE ESTE BLOQUE para manejar TODO el proceso de cambio de contraseña
  observeEvent(input$change_password_link, {

    dic <- diccionario[[idioma_activo()]] # Obtenemos el diccionario activo
    
    # Muestra la ventana modal con el formulario y los textos traducidos
    showModal(modalDialog(
      title = dic$cambiar_contrasena_titulo,
      passwordInput("current_pass", dic$contrasena_actual_label),
      passwordInput("new_pass", dic$nueva_contrasena_label),
      passwordInput("confirm_pass", dic$confirmar_contrasena_label),
      footer = tagList(
        modalButton(dic$modal_cancelar), # Usamos el texto de cancelar que ya existía
        actionButton("save_password_btn", dic$guardar_cambios_btn, class = "btn-primary")
      )
    ))
  })
  
  # 3. AÑADE ESTE BLOQUE para procesar el guardado
  observeEvent(input$save_password_btn, {
    
    dic <- diccionario[[idioma_activo()]] # Obtenemos el diccionario activo
    
    # Validaciones con notificaciones traducidas
    if (input$new_pass == "" || input$current_pass == "") {
      showNotification(dic$error_campos_obligatorios, type = "warning")
      return()
    }
    if (input$new_pass != input$confirm_pass) {
      showNotification(dic$error_contrasenas_no_coinciden, type = "warning")
      return()
    }
    
    # Llamamos a nuestra función del backend (esto no cambia)
    resultado <- change_password(
      usuario = rv$credenciales$usuario,
      pass_antigua = input$current_pass,
      pass_nueva = input$new_pass
    )
    
    # Mostramos el resultado con notificaciones traducidas
    if (resultado$success) {
      
      # <-- AÑADIR ESTA LLAMADA AL LOG
      log_activity(
        user = rv$credenciales$usuario,
        session_token = session$token,
        event = "USER_CHANGE_PASSWORD",
        details = "User changed their own password successfully.",
        pais = rv$credenciales$pais,
        compania = rv$credenciales$compania
      )
      # --- FIN DEL CAMBIO ---
      
      removeModal()
      # Usamos el mensaje de éxito del diccionario si el backend no devuelve uno específico
      showNotification(resultado$message %||% dic$contrasena_actualizada_exito, type = "message")
    } else {
      # El mensaje de error suele venir del backend (ej: "contraseña incorrecta"), así que lo mantenemos
      showNotification(resultado$message, type = "error")
    }
  })
  
  
  
  
  # ============================================================
  # LÓGICA DE CIERRE DE SESIÓN (LOGOUT)
  # ============================================================
  
  # ---- 1. Observador para el botón de logout del HEADER (ahora muestra un modal) ----
  observeEvent(input$logout_btn_header, {
    req(rv$credenciales$usuario) # Asegura que solo funcione si hay una sesión activa
    
    # Obtenemos los textos del diccionario según el idioma activo
    dic <- diccionario[[idioma_activo()]]
    
    # Mostramos la ventana modal de confirmación
    showModal(modalDialog(
      title = dic$modal_titulo_logout,
      p(dic$modal_texto_logout),
      footer = tagList(
        modalButton(dic$modal_cancelar), # Botón "Cancelar" que cierra el modal
        actionButton("confirm_logout_btn", # Nuevo ID para el botón de confirmación
                     label = dic$modal_confirmar_logout,
                     class = "btn-danger") # Estilo rojo para indicar una acción final
      ),
      easyClose = TRUE
    ))
  })
  
  # ---- 2. NUEVO observador que escucha la confirmación desde el modal ----
  observeEvent(input$confirm_logout_btn, {
    # Cerramos el modal
    removeModal()
    # Activamos el trigger de logout que ya teníamos
    logout_trigger(logout_trigger() + 1)
  })
  
  # ---- 3. Observador PRINCIPAL que ejecuta el logout ----
  observeEvent(logout_trigger(), {
    # Nos aseguramos que se ejecute solo cuando el trigger cambia (y no en el arranque)
    req(logout_trigger() > 0)
    
    # Registramos la actividad de logout
    log_activity(
      user = isolate(rv$credenciales$usuario), 
      session_token = session$token, 
      event = "LOGOUT_SUCCESS",
      pais = isolate(rv$credenciales$pais),     # <-- AÑADIR
      compania = isolate(rv$credenciales$compania) # <-- AÑADIR
    )
    
    # Reseteamos todas las variables reactivas al estado inicial
    reset_estado_datos(rv)
    
    # Mostramos una notificación al usuario
    showNotification("Has cerrado la sesión. La página se recargará.", type = "message", duration = 5)
    
    # CORRECCIÓN DEFINITIVA: Usamos runjs() para ejecutar el comando de JavaScript
    shinyjs::delay(10, shinyjs::runjs("location.reload();"))
  })
  
  # ============================================================
  # CONTROL DE VISIBILIDAD DE ICONOS DEL HEADER
  # ============================================================
  observe({
    # Este observador depende del estado de inicio de sesión
    req(rv$credenciales) # Asegura que el reactiveValues exista
    
    # Si hay un usuario logueado, muestra los botones
    if (!is.null(rv$credenciales$usuario)) {
      shinyjs::show("change_password_link")
      shinyjs::show("logout_btn_header")
    } else {
      # Si no hay nadie logueado (o se ha cerrado sesión), los oculta
      shinyjs::hide("change_password_link")
      shinyjs::hide("logout_btn_header")
    }
  }) 

  # ============================================================
  # FIN GESTIÓN DE USUARIOS Y SESIONES (VERSIÓN DEFINITIVA)
  # ============================================================
  
  
  
  # ============================================================
  # INICIALIZACIÓN DE MÓDULOS
  # ============================================================
  
  output$admin_panel_menu_ui <- renderUI({
    # Requiere que el rol del usuario esté definido y sea "admin"
    req(rv$credenciales$rol == "admin")
    
    # Si se cumple la condición, dibuja el elemento del menú
    menuItem("Panel de Administración", tabName = "admin_panel", icon = icon("user-shield"))
  })

  
  ## <-- AÑADE ESTA LÍNEA PARA LLAMAR AL MÓDULO DE ADMIN
  adminPanelServer("admin", 
                   rv = rv,
                   logout_trigger = logout_trigger,
                   lista_paises = lista_paises,
                   lista_companias = lista_companias,
                   log_activity = log_activity,
                   LOG_SHEET_ID = LOG_SHEET_ID,
                   log_data = log_data_main)
  
  
  
  # ============================================================
  # INICIO DEL CAMBIO: Añadir Helpers de Estado (sin cambios)
  # ============================================================
  
  # 1. FUNCIÓN HELPER PARA CAPTURAR EL ESTADO ACTUAL DEL PROYECTO
  capturar_estado_actual <- function() {
    req(rv$proyecto_actual())
    isolate({
      todos_inputs <- reactiveValuesToList(input)
      inputs_dinamicos <- todos_inputs[grepl("^(pond_|min_inv_kpi_|max_inv_kpi_)", names(todos_inputs))]
      
      estado_completo <- list(
        formulario = list(
          pais = input$pais, agencia = input$agencia, categoria = input$categoria,
          campaña = input$campaña, cliente = input$cliente, objetivo_proyecto = input$objetivo_proyecto,
          nombre_proyecto = input$nombre_proyecto, audiencia_estrategica = input$audiencia_estrategica,
          marca = input$marca, tamano_audiencia_estrategica = input$tamano_audiencia_estrategica,
          presupuesto = input$presupuesto, periodo_campaña = input$periodo_campaña,
          observaciones = input$observaciones
        ),
        dinamicos = inputs_dinamicos,
        escenarios = reactiveValuesToList(rv$escenarios)
      )
      return(estado_completo)
    })
  }
  
  # 2. VIGILANTE DEFINITIVO POR COMPARACIÓN DE ESTADO
  observe({
    req(rv$estado_guardado)
    estado_actual <- capturar_estado_actual()
    hay_cambios <- !identical(estado_actual, rv$estado_guardado)
    rv$unsaved_changes(hay_cambios)
  }, label = "FinalChangeComparator")
  
  # ============================================================
  # FIN DEL CAMBIO
  # ============================================================
  
  
  # ============================================================
  # CAPÍTULO 2A. Gestión de proyectos y UX (sin cambios)
  # ============================================================
  
  # ---- Captura de los campos del proyecto ----
  observe({
    req(rv$proyecto_actual())
    
    proyecto <- rv$proyecto_actual()
    
    proyecto$datos_proyecto$pais       <- input$pais
    proyecto$datos_proyecto$agencia    <- input$agencia
    proyecto$datos_proyecto$categoria  <- input$categoria
    proyecto$datos_proyecto$campaña    <- input$campaña
    proyecto$datos_proyecto$cliente    <- input$cliente
    proyecto$datos_proyecto$objetivo   <- input$objetivo_proyecto
    proyecto$datos_proyecto$nombre     <- input$nombre_proyecto
    proyecto$datos_proyecto$audiencia  <- input$audiencia_estrategica
    proyecto$datos_proyecto$marca      <- input$marca
    proyecto$datos_proyecto$tamano_aud <- input$tamano_audiencia_estrategica
    proyecto$datos_proyecto$presupuesto <- input$presupuesto
    proyecto$datos_proyecto$periodo     <- input$periodo_campaña
    proyecto$datos_proyecto$observaciones <- input$observaciones
    
    rv$proyecto_actual(proyecto)
  })
  
  # ============================================================
  # CAPÍTULO 2B. Gestión de Proyecto: Crear, Guardar, Cargar
  # ============================================================
  
  ## 0 · Inicializar selector de ruta para shinySaveButton
  # KEEP THIS FOR LOCAL DEVELOPMENT. It will not work for web users to browse their local files.
  volumes <- c(Home = fs::path_home(), "Directorio Actual" = getwd())
  shinyFileSave(input, "archivo_guardar", roots = volumes, session = session)
  
  ## Nombre del proyecto en el header (sin cambios)
  output$nombre_proyecto_activo <- renderText({
    nombre <- rv$nombre_proyecto()
    if (is.null(nombre)) {
      return(diccionario[[idioma_activo()]]$sin_proyecto_activo)
    }
    # Añade un asterisco si hay cambios sin guardar
    if (isTRUE(rv$unsaved_changes())) {
      paste0(nombre, "*")
    } else {
      nombre
    }
  })
  

  
  # ============================================================
  # INICIO DEL CAMBIO: Lógica de "Nuevo Proyecto"
  # ============================================================
  # LÓGICA BOTÓN "NUEVO PROYECTO"
  observeEvent(input$btn_nuevo_proyecto, {
    if (!is.null(rv$proyecto_actual()) && isTRUE(rv$unsaved_changes())) {
      showModal(modalDialog(
        title  = diccionario[[idioma_activo()]]$modal_titulo_nuevo_proyecto,
        diccionario[[idioma_activo()]]$modal_texto_nuevo_proyecto,
        footer = tagList(
          actionButton("confirmar_guardar_y_nuevo",
                       diccionario[[idioma_activo()]]$modal_guardar_y_nuevo,
                       class = "btn btn-primary"),
          actionButton("confirmar_nuevo_sin_guardar",
                       diccionario[[idioma_activo()]]$modal_nuevo_sin_guardar,
                       class = "btn btn-danger"),
          modalButton(diccionario[[idioma_activo()]]$modal_cancelar)
        )
      ))
    } else {
      # Si no hay cambios, crea uno nuevo directamente
      rv$proyecto_actual(crear_nuevo_proyecto(rv$credenciales$usuario))
      reset_estado_datos(rv)
      rv$nombre_proyecto(NULL)
      # When creating a new project, there is no known "save path" on the user's local machine.
      # So, rv$ruta_guardado_actual should be set to NULL or an empty string.
      rv$ruta_guardado_actual <- NULL
      limpiar_campos_proyecto(session)
      
      # Se toma la "foto" del proyecto vacío y se resetea el estado
      rv$estado_guardado <- capturar_estado_actual()
      rv$unsaved_changes(FALSE)
      
      updateTabItems(session, "tabs", "proyecto")
      showNotification(diccionario[[idioma_activo()]]$mensaje_nuevo_proyecto_creado, type = "message")
    }
  })
  
  ## 1.1 Confirmar: GUARDAR → NUEVO
  observeEvent(input$confirmar_guardar_y_nuevo, {
    removeModal()
    
    # If the project has no known save path (e.g., it was created fresh or loaded from a new upload),
    # then "Save and Create New" implies saving it for the first time, which requires "Save As".
    if (is.null(rv$ruta_guardado_actual)) {
      # This effectively pushes the user to use the "Save As" modal.
      showNotification(diccionario[[idioma_activo()]]$aviso_sin_nombre_usar_guardar_como, type = "warning", duration = 7)
      # After the notification, optionally re-open the "Save As" modal or just let them click it.
      # For now, just notifying them.
    } else {
      # If a path IS known (meaning it was loaded from a persistent server path, or previously saved "As"),
      # then perform a quick save to that server path.
      guardar_proyecto(
        rv = rv,
        rv_kpi = rv_kpi,
        input = input,
        nombre_archivo = rv$nombre_proyecto(),
        carpeta = dirname(rv$ruta_guardado_actual) # Use dirname to get the folder for project_manager's save_project
      )
      showNotification(diccionario[[idioma_activo()]]$mensaje_guardado_exito, type = "message")
      
      # After saving, proceed to create the new project.
      rv$proyecto_actual(crear_nuevo_proyecto(rv$credenciales$usuario))
      reset_estado_datos(rv)
      rv$nombre_proyecto(NULL)
      rv$ruta_guardado_actual <- NULL # New project has no local save path known.
      limpiar_campos_proyecto(session)
      
      # Take snapshot of empty project state.
      rv$estado_guardado <- capturar_estado_actual()
      rv$unsaved_changes(FALSE)
      
      updateTabItems(session, "tabs", "proyecto")
      showNotification(diccionario[[idioma_activo()]]$mensaje_nuevo_proyecto_creado, type = "message")
    }
  })
  
  ## 1.2 Confirmar: NUEVO sin guardar (sin cambios significativos en lógica)
  observeEvent(input$confirmar_nuevo_sin_guardar, {
    removeModal()
    rv$proyecto_actual( crear_nuevo_proyecto(rv$credenciales$usuario) )
    reset_estado_datos(rv)
    rv$nombre_proyecto(NULL)
    rv$ruta_guardado_actual <- NULL # New project has no local save path known.
    rv$unsaved_changes(FALSE)
    limpiar_campos_proyecto(session)
    updateTabItems(session, "tabs", "proyecto")
    showNotification(diccionario[[idioma_activo()]]$mensaje_nuevo_proyecto_creado,
                     type = "message")
  })
  
  # ============================================================
  # FIN DEL CAMBIO "Nuevo Proyecto"
  # ============================================================
  
  
  # ─────────────────────────────────────────────────────────────
  # 2 · BOTÓN “CARGAR PROYECTO” (Revised for Web-compatibility)
  # ─────────────────────────────────────────────────────────────
  
  # Removed shinyFileChoose initialization here as it's not the primary web mechanism.
  # If you want it for local dev, keep it within its own observeEvent or structure.
  
  # ============================================================
  # INICIO DEL CAMBIO: Lógica de Carga de Proyectos (VERSIÓN DEFINITIVA WEB)
  # ============================================================
  
  observeEvent(input$btn_cargar_proyecto, {
    # If there are unsaved changes, show the warning modal first.
    if (!is.null(rv$proyecto_actual()) && isTRUE(rv$unsaved_changes())) {
      showModal(modalDialog(
        title  = diccionario[[idioma_activo()]]$modal_titulo_cargar_proyecto,
        diccionario[[idioma_activo()]]$modal_texto_cargar_proyecto,
        footer = tagList(
          actionButton("confirmar_guardar_y_cargar",
                       diccionario[[idioma_activo()]]$modal_guardar_y_cargar,
                       class = "btn btn-primary"),
          actionButton("confirmar_cargar_sin_guardar",
                       diccionario[[idioma_activo()]]$modal_cargar_sin_guardar,
                       class = "btn btn-danger"),
          modalButton(diccionario[[idioma_activo()]]$modal_cancelar)
        )
      ))
    } else {
      # If no unsaved changes, open the direct upload/load dialog.
      showModal(modalDialog(
        title  = diccionario[[idioma_activo()]]$cargar_proyecto,
        # This is the PRIMARY way for web users to load a project from their PC.
        fileInput("uploaded_project_file",
                  label = diccionario[[idioma_activo()]]$seleccionar_archivo_proyecto_local, #%||% "Seleccionar un archivo de proyecto (.rds) desde tu ordenador:"#,
                  accept = c(".rds", ".Rds", ".RDS"),
                  multiple = FALSE),
        
        # Removed the shinyFilesButton and verbatimTextOutput("ruta_fichero_cargado") here.
        # If you still want shinyFilesButton for local desktop use, add a condition here
        # or have a separate button for it.
        # For this web-focused implementation, we simplify.
        
        footer = tagList(
          modalButton(diccionario[[idioma_activo()]]$modal_cancelar),
          actionButton("confirmar_carga_directa", # New ID for direct load from fileInput
                       diccionario[[idioma_activo()]]$cargar_proyecto,
                       class = "btn btn-primary")
        )
      ))
    }
  })
  
  # Removed output$ruta_fichero_cargado <- renderText(...)
  
  # --- Lógica al pulsar "Guardar y Cargar Otro" ---
  observeEvent(input$confirmar_guardar_y_cargar, {
    removeModal() # Close the warning modal
    
    # This save action will trigger a DOWNLOAD to the user's local machine.
    # We do NOT save persistently to a server folder here unless it's a separate feature.
    # The downloadHandler will handle the file creation and sending it to the browser.
    if (!is.null(rv$proyecto_actual()) && !is.null(rv$nombre_proyecto())) {
      showNotification(diccionario[[idioma_activo()]]$mensaje_guardado_para_descargar %||% "Guardando proyecto para descarga...", type = "message")
      # Trigger the download. The downloadHandler for 'descargar_proyecto_header_btn'
      # or 'descargar_proyecto_rds_btn' is already set up to snapshot and save.
      # We can't *force* a download from an actionButton in the same way as a downloadButton.
      # The best way is to show the download button, or direct the user.
      # For simplicity, we'll just show the main load dialog after saving.
      # The user would then manually click the download button if they want to save their work.
      
      # To simplify, we'll assume "Guardar y Cargar Otro" implies the user intends to download the current state
      # manually if they want to preserve it, before proceeding to load.
      # This is a UX tradeoff for web security.
    } else {
      showNotification(diccionario[[idioma_activo()]]$aviso_no_proyecto_activo %||% "No hay un proyecto activo para guardar.", type = "warning")
    }
    
    # Now, open the main load dialog, after potentially saving (or warning).
    showModal(modalDialog(
      title  = diccionario[[idioma_activo()]]$cargar_proyecto,
      fileInput("uploaded_project_file",
                label = diccionario[[idioma_activo()]]$seleccionar_archivo_proyecto_local, # %||% "Seleccionar un archivo de proyecto (.rds) desde tu ordenador:",
                accept = c(".rds", ".Rds", ".RDS"),
                multiple = FALSE),
      footer = tagList(
        modalButton(diccionario[[idioma_activo()]]$modal_cancelar),
        actionButton("confirmar_carga_directa",
                     diccionario[[idioma_activo()]]$cargar_proyecto,
                     class = "btn btn-primary")
      )
    ))
  })
  
  # --- Lógica al pulsar "Cargar Sin Guardar" ---
  observeEvent(input$confirmar_cargar_sin_guardar, {
    removeModal() # Close the warning modal
    rv$unsaved_changes(FALSE) # Reset changes flag
    
    # Open the direct upload/load dialog.
    showModal(modalDialog(
      title  = diccionario[[idioma_activo()]]$cargar_proyecto,
      fileInput("uploaded_project_file",
                label = diccionario[[idioma_activo()]]$seleccionar_archivo_proyecto_local, #%||% "Seleccionar un archivo de proyecto (.rds) desde tu ordenador:",
                accept = c(".rds", ".Rds", ".RDS"),
                multiple = FALSE),
      footer = tagList(
        modalButton(diccionario[[idioma_activo()]]$modal_cancelar),
        actionButton("confirmar_carga_directa",
                     diccionario[[idioma_activo()]]$cargar_proyecto,
                     class = "btn btn-primary")
      )
    ))
  })
  
  # --- Lógica FINAL al confirmar la carga del fichero via fileInput ---
  observeEvent(input$confirmar_carga_directa, {
    req(input$uploaded_project_file) # Ensure a file was actually uploaded.
    removeModal()
    
    ruta_temporal_en_servidor <- input$uploaded_project_file$datapath
    nombre_original_del_archivo <- input$uploaded_project_file$name
    
    reset_estado_datos(rv)
    cargar_proyecto(ruta_temporal_en_servidor, rv, rv_kpi, session)
    
    # Set project name and update the current save path.
    # This path is a temporary server path, not a local user path.
    rv$nombre_proyecto(tools::file_path_sans_ext(basename(nombre_original_del_archivo)))
    rv$ruta_guardado_actual <- ruta_temporal_en_servidor # Store the temporary server path if needed for internal logic
    
    # Take the initial "snapshot" and reset unsaved changes flag.
    rv$estado_guardado <- capturar_estado_actual()
    rv$unsaved_changes(FALSE)
    
    updateTabItems(session, "tabs", "proyecto")
    
    # <-- AÑADIR ESTA LLAMADA AL LOG
    log_activity(
      user = rv$credenciales$usuario,
      session_token = session$token,
      event = "PROJECT_LOAD",
      details = paste0("Loaded project file: '", input$uploaded_project_file$name, "'"),
      pais = rv$credenciales$pais,
      compania = rv$credenciales$compania
    )
    # --- FIN DEL CAMBIO ---
    
    showNotification(diccionario[[idioma_activo()]]$mensaje_proyecto_cargado, type = "message")
  })
  
  # ============================================================
  # FIN DEL CAMBIO "Cargar Proyecto"
  # ============================================================
  
  
  # ─────────────────────────────────────────────────────────────
  # 3 · BOTÓN “GUARDAR COMO…” (VERSIÓN MODIFICADA)
  # ─────────────────────────────────────────────────────────────
  observeEvent(input$guardar_proyecto_btn, {
    if (is.null(rv$proyecto_actual())) {
      showNotification(diccionario[[idioma_activo()]]$aviso_no_proyecto_activo, type = "error")
      return(NULL)
    }
    showModal(modalDialog(
      title = diccionario[[idioma_activo()]]$modal_titulo_guardar_como,
      
      # >> INICIO DEL BLOQUE MODIFICADO <<
      textInput("nombre_guardar_como", 
                label = diccionario[[idioma_activo()]]$label_nombre_archivo %||% "Nombre del archivo:", 
                value = rv$nombre_proyecto() %||% paste0("Proyecto_", format(Sys.Date(), "%Y%m%d"))),
      
      # Botón para seleccionar el directorio
      shinyDirButton("dir_guardar", 
                     label = diccionario[[idioma_activo()]]$label_seleccionar_carpeta %||% "Seleccionar carpeta...", 
                     title = diccionario[[idioma_activo()]]$titulo_seleccionar_carpeta %||% "Seleccionar Carpeta"),
      
      # Muestra la ruta seleccionada
      verbatimTextOutput("ruta_guardado_seleccionada"),
      # >> FIN DEL BLOQUE MODIFICADO <<
      
      footer = tagList(
        modalButton(diccionario[[idioma_activo()]]$modal_cancelar),
        actionButton("confirmar_guardar_como", diccionario[[idioma_activo()]]$modal_guardar, class="btn-primary")
      )
    ))
  })
  volumes <- c(Home = fs::path_home(), "Working Directory" = getwd())
  shinyDirChoose(
    input,
    'dir_guardar',
    roots = volumes,
    session = session,
    restrictions = system.file(package = "base")
  )
  
  # Renderiza y muestra la ruta que el usuario ha seleccionado
  output$ruta_guardado_seleccionada <- renderText({
    dic <- diccionario[[idioma_activo()]]
    # Obtenemos el texto base desde el diccionario
    texto_base <- dic$texto_se_guardara_en %||% "Se guardará en:"
    
    if (is.integer(input$dir_guardar)) {
      # Si aún no se ha seleccionado nada, muestra la ruta por defecto
      paste(texto_base, "./proyectos_guardados")
    } else {
      # Si se seleccionó, parsea y muestra la ruta
      paste(texto_base, parseDirPath(volumes, input$dir_guardar))
    }
  })
  
  
  # ---- Lógica para confirmar y ejecutar "Guardar Como" (VERSIÓN MODIFICADA) ----
  observeEvent(input$confirmar_guardar_como, {
    req(input$nombre_guardar_como, rv$proyecto_actual())
    removeModal()
    
    ruta_carpeta <- if (is.integer(input$dir_guardar)) {
      "proyectos_guardados"
    } else {
      parseDirPath(volumes, input$dir_guardar)
    }
    
    nombre_base <- make_clean_names(input$nombre_guardar_como)
    
    ruta_completa <- guardar_proyecto(rv, rv_kpi, input, nombre_base, carpeta = ruta_carpeta)
    
    if (!is.null(ruta_completa)) {
      
      # <-- AÑADIR ESTA LLAMADA AL LOG
      log_activity(
        user = rv$credenciales$usuario,
        session_token = session$token,
        event = "PROJECT_SAVE",
        details = paste0("Saved project as: '", nombre_base, ".rds'"),
        pais = rv$credenciales$pais,
        compania = rv$credenciales$compania
      )
      # --- FIN DEL CAMBIO ---
      
      rv$ruta_guardado_actual <- ruta_carpeta # <-- AÑADIDO: Recuerda la carpeta
      rv$nombre_proyecto(nombre_base)
      rv$unsaved_changes(FALSE)                # <-- CORREGIDO: Usa paréntesis
      showNotification(diccionario[[idioma_activo()]]$mensaje_guardado_exito, type = "message")
    }
  })
  
  
  # ─────────────────────────────────────────────────────────────
  # 4 · BOTÓN “GUARDAR” del header
  # ─────────────────────────────────────────────────────────────
  
  observeEvent(input$btn_guardar_proyecto_header, {
    
    print (rv$ruta_guardado_actual)
    if (is.null(rv$proyecto_actual())) {
      showNotification(diccionario[[idioma_activo()]]$aviso_no_proyecto_activo, type = "error")
      return(NULL)
    }
    
    # Si la ruta no se conoce, es un proyecto nuevo. Obliga a "Guardar como..."
    if (is.null(rv$ruta_guardado_actual)) {
      showNotification(diccionario[[idioma_activo()]]$aviso_sin_nombre_usar_guardar_como, type = "warning")
      return(NULL)
    }
    
    # Si ya hay una ruta, úsala para guardar directamente
    guardar_proyecto(
      rv = rv,
      rv_kpi = rv_kpi,
      input = input,
      nombre_archivo = rv$nombre_proyecto(), # <-- Usa paréntesis para leer
      carpeta = rv$ruta_guardado_actual      # <-- Usa la ruta recordada
    )
    
    rv$unsaved_changes(FALSE) # <-- Usa paréntesis para escribir
    showNotification(diccionario[[idioma_activo()]]$mensaje_guardado_exito, type = "message")
    
    print ("Archvivo guardado")
    print (rv$nombre_proyecto)
    print("En la carpeta")
    print(rv$ruta_guardado_actual)
  })
  

  # ============================================================
  # FIN DEL CAMBIO GUARDAR HEADER
  # ============================================================
  
  # ============================================================
  #   Vacía los campos de la pestaña Proyecto (sin cambios)
  # ============================================================
  limpiar_campos_proyecto <- function(session) {
    updateTextInput(session, "pais",      value = "")
    updateTextInput(session, "agencia",   value = "")
    updateTextInput(session, "categoria", value = "")
    updateTextInput(session, "campaña",   value = "")
    updateTextInput(session, "cliente",   value = "")
    updateTextInput(session, "nombre_proyecto", value = "")
    updateTextInput(session, "audiencia_estrategica", value = "")
    updateTextInput(session, "marca",     value = "")
    updateNumericInput(session, "tamano_audiencia_estrategica", value = NA)
    updateNumericInput(session, "presupuesto", value = NA)
    updateDateRangeInput(session, "periodo_campaña",
                         start = Sys.Date(), end  = Sys.Date())
    updateTextAreaInput(session, "observaciones", value = "")
  }
  
  
  # ─────────────────────────────────────────────────────────────
  # 5 · BOTÓN “CARGAR TODO EL PROYECTO (Template)” desde modal (sin cambios)
  # ─────────────────────────────────────────────────────────────
  observeEvent(input$confirmar_carga_todo_proyecto, {
    req(input$archivo_campaña)
    removeModal()
    
    archivo <- input$archivo_campaña$datapath
    formato <- rv$formato_detectado
    idioma  <- isolate(rv$idioma_activo())
    dic     <- diccionario[[idioma]]
    
    data <- tryCatch({
      switch(formato,
             "europeo" = leer_template_europeo(archivo),
             "ingles"  = leer_template_ingles(archivo),
             stop(dic$formato_desconocido_aviso))
    }, error = function(e) {
      showNotification(paste0("❌ ", dic$formato_desconocido_aviso, ": ", e$message),
                       type = "error", duration = 8)
      return(NULL)
    })
    
    req(!is.null(data$setup), !is.null(data$curvas))
    
    # <-- AÑADIR ESTA LLAMADA AL LOG
    log_activity(
      user = rv$credenciales$usuario,
      session_token = session$token,
      event = "DATA_UPLOAD",
      details = paste0("Uploaded template: '", input$archivo_campaña$name, "'"),
      pais = rv$credenciales$pais,
      compania = rv$credenciales$compania
    )
    # --- FIN DEL CAMBIO ---
    
    rv$datos_cargados <- data
    
    activar_proyecto_desde_template(rv, archivo, rv$credenciales$usuario)
    volcar_setup_en_ui(data$setup, session, formato)
    
    updateTabItems(session, "tabs", "proyecto")
    showNotification(dic$mensaje_datos_cargados, type = "message")
  })
  
  # ─────────────────────────────────────────────────────────────
  # 6 · DESCARGA DE PROYECTO: BOTÓN EN PROYECTO Y BOTÓN EN HEADER (MODIFIED)
  # ─────────────────────────────────────────────────────────────
  # 1. Se define la lógica de descarga UNA SOLA VEZ para que sea reutilizable.
  projectDownloadLogic <- downloadHandler(
    
    filename = function() {
      # Use rv$nombre_para_descarga if set by a "Save As" or "Save" button,
      # otherwise default to the current project name or a generic name.
      nombre_proy <- isolate(rv$nombre_para_descarga) %||% isolate(rv$nombre_proyecto())
      if (is.null(nombre_proy) || nombre_proy == "") {
        nombre_proy <- "ProyectoSinGuardar"
      }
      
      # Ensure the filename is clean and has the .rds extension.
      nombre_base <- tools::file_path_sans_ext(nombre_proy)
      paste0(
        "CompassProject_",
        make.names(nombre_base), # Clean filename for file system compatibility
        "_",
        format(Sys.time(), "%Y%m%d"),
        ".rds" # Ensure .rds extension
      )
    },
    
    content = function(file) {
      dic <- diccionario[[idioma_activo()]]
      showNotification(dic$notificacion_preparando_descarga, type = "message", duration = 3)
      proyecto_a_descargar <- snapshot_proyecto(rv, rv_kpi, input)
      saveRDS(proyecto_a_descargar, file = file)
      # Reset rv$nombre_para_descarga after use
      rv$nombre_para_descarga <- NULL
      
      # --- INICIO DEL CAMBIO ---
      # <-- AÑADIR ESTE BLOQUE DE LOG AL INICIO DE LA FUNCIÓN 'content'
      log_activity(
        user = rv$credenciales$usuario,
        session_token = session$token,
        event = "PROJECT_DOWNLOAD",
        details = paste0("Downloaded project: '", isolate(rv$nombre_proyecto()), "'"),
        pais = rv$credenciales$pais,
        compania = rv$credenciales$compania
      )
      # --- FIN DEL CAMBIO ---
    }
  )
  
  # Add a custom message handler to trigger the download from action buttons
  observeEvent(input$download_trigger, {
    # This empty observer is just to catch the message. The actual download is handled by the downloadHandler
    # which is associated with a downloadButton, but we can trigger it programmatically using a custom message.
    # Note: This pattern requires a small JS snippet in ui.R to listen for the message.
  }, ignoreInit = TRUE)
  
  
  # 2. Creación del botón en la Pestaña "Proyecto" y asignación de la lógica.
  output$descargar_proyecto_rds_ui <- renderUI({
    req(rv$proyecto_actual()) # El botón solo aparece si hay un proyecto activo.
    dic <- diccionario[[idioma_activo()]]
    downloadButton("descargar_proyecto_rds_btn",
                   label = dic$descargar_proyecto_rds,
                   class = "btn-info",
                   style = "width: 100%; margin-top: 10px;")
  })
  output$descargar_proyecto_rds_btn <- projectDownloadLogic # Assign the downloadHandler
  
  # 3. Creación del botón en el "Header" y asignación de la MISMA lógica.
  output$btn_descargar_proyecto_header_ui <- renderUI({
    req(rv$proyecto_actual()) # El botón solo aparece si hay un proyecto activo.
    downloadButton("descargar_proyecto_header_btn",
                   label = NULL, # Sin texto, solo el icono.
                   icon = icon("download"),
                   class = "btn-info",
                   style = "padding: 6px 12px; font-size: 14px;")
  })
  output$descargar_proyecto_header_btn <- projectDownloadLogic # Assign the downloadHandler
  
  
  # # ============================================================
  # # CAPÍTULO 3. Gestión de usuarios (sin cambios)
  # # ============================================================
  # 
  # 
  # # ---- 3.2 Módulo de login (solo si no hay usuario activo) ----
  # observe({
  #   if (is.null(rv$credenciales$usuario)) {
  #     mod <- loginServer("login", idioma_activo = idioma_activo)
  #     
  #     observeEvent(mod$usuario(), {
  #       if (!is.null(mod$usuario())) {
  #         rv$credenciales$usuario <- mod$usuario()
  #         # For web deployment, rv$ruta_guardado_actual might not be very meaningful
  #         # for direct user local file interaction after login. Set to NULL or a default.
  #         rv$ruta_guardado_actual <- NULL # Or a temporary server-side path if you have persistent server storage.
  #       }
  #     })
  #   }
  # })
  # 
  # # ---- 3.3 Mostrar usuario activo en el header ----
  # output$usuario_activo <- renderText({
  #   user <- rv$credenciales$usuario
  #   if (!is.null(user)) paste(diccionario[[idioma_activo()]]$usuario_activo, user)
  # })
  
  # ============================================================
  # CAPÍTULO 3.1 CREACIÓN DE LA PALETA DE COLORES MAESTRA (sin cambios)
  # ============================================================
  
  observeEvent(rv$datos_cargados, {
    req(rv$datos_cargados)
    
    # 1. Recolectar todos los medios únicos de las diferentes fuentes
    medios_kpis <- character(0)
    if (!is.null(rv$datos_cargados$kpis)) {
      medios_kpis <- unique(rv$datos_cargados$kpis$media)
    }
    
    medios_curvas <- character(0)
    if (!is.null(rv$datos_cargados$curvas)) {
      medios_curvas <- unique(rv$datos_cargados$curvas$Media)
    }
    
    todos_los_medios <- sort(unique(c(medios_kpis, medios_curvas)))
    
    if (length(todos_los_medios) == 0) return(NULL)
    
    # 2. Leer la paleta de colores del archivo JSON
    ruta_json <- "www/colores_medios.json"
    if (!file.exists(ruta_json)) stop("No se encuentra el archivo de colores: ", ruta_json)
    
    colores_paleta <- jsonlite::fromJSON(ruta_json)
    paleta_vector <- unname(unlist(colores_paleta))
    
    # 3. Crear la paleta maestra y guardarla en rv
    n_medios <- length(todos_los_medios)
    paleta_maestra <- setNames(rep(paleta_vector, length.out = n_medios), todos_los_medios)
    
    rv$paleta_colores_activa <- paleta_maestra
    
    message("--> Paleta de colores maestra creada con éxito para la sesión.")
    print(rv$paleta_colores_activa)
  })
  
  # ---- 3.1 Inicializar idioma por defecto ----
  idioma_activo <- reactiveVal("EN")  #### Establecemos el idioma por defecto
  rv$idioma_activo <- idioma_activo
  
  # ============================================================
  # CAPÍTULO 4. Configuración de idioma e interfaz (sin cambios)
  # ============================================================
  
  # ---- 4.1 Header dinámico con logo, usuario e idioma ----
  output$header_dinamico <- renderUI({
    idioma <- idioma_activo()
    dic <- diccionario[[idioma]]
    
    dashboardHeader(
      title = div(
        tags$img(src = "icono_compass20_transparente_blanco.png", alt = "Compass 2.0",
                 width = "60px", style = "margin-right: 10px;"),
        "COMPASS 2.0"
      ),
      tags$li(class = "dropdown",
              div(
                style = "display: flex; align-items: center; gap: 15px; padding: 5px 15px;",
                uiOutput("btn_guardar_proyecto_header_ui"), # This button will now trigger a download directly.
                uiOutput("btn_descargar_proyecto_header_ui"), # This is an explicit download button.
                span(textOutput("usuario_activo"), style = "color: white; font-weight: bold; font-size: 14px;"),
                htmlOutput("selector_idioma_links", inline = TRUE),
                tags$img(src = "ISPD_Logotype_White.png", alt = "ISPD Logo", width = "80px")
              )
      )
    )
  })
  
  
  
  # ---- 4.2 Selector de idioma (HTML interactivo) ----
  output$selector_idioma_links <- renderUI({
    idioma <- idioma_activo()
    idiomas_disponibles <- c("ES", "EN", "IT")
    
    tags$div(style = "color: white; font-size: 14px;",
             HTML(paste0(
               "🌐 ",
               paste0(sapply(idiomas_disponibles, function(id) {
                 if (id == idioma) {
                   sprintf("<strong>%s</strong>", id)
                 } else {
                   sprintf("<a href='#' onclick='Shiny.setInputValue(\"selector_idioma\", \"%s\", {priority: \"event\"})' style='color: white; text-decoration: underline;'>%s</a>", id, id)
                 }
               }), collapse = " | ")
             ))
    )
  })
  
  # ---- 4.3 Cambio de idioma al hacer clic ----
  observeEvent(input$selector_idioma, {
    idioma_activo(input$selector_idioma)
    
    if (input$tabs == "portada") {
      output$botones_portada <- renderUI({
        dic <- diccionario[[idioma_activo()]]
        tagList(
          actionButton("btn_nuevo_proyecto", label = dic$nuevo_proyecto,
                       class = "btn btn-primary", style = "width: 200px; margin-right: 20px;"),
          actionButton("btn_cargar_proyecto", label = dic$cargar_proyecto,
                       class = "btn btn-secondary", style = "width: 200px;")
        )
      })
    }
  })
  
  # ---- 4.4 Render dinámico de botones de portada ----
  output$botones_portada <- renderUI({
    dic <- diccionario[[idioma_activo()]]
    tagList(
      actionButton("btn_nuevo_proyecto", label = dic$nuevo_proyecto,
                   class = "btn btn-primary", style = "width: 200px; margin-right: 20px;"),
      actionButton("btn_cargar_proyecto", label = dic$cargar_proyecto,
                   class = "btn btn-secondary", style = "width: 200px;")
    )
  })
  
  # ---- 4.5 Crear el botón de logout en la cabecera ----
  # output$logout_button_ui <- renderUI({
  #   # Esta condición es clave: solo se ejecuta si hay un usuario con sesión iniciada
  #   req(rv$credenciales$usuario)
  # 
  #   actionLink("logout_btn_header",
  #              label = NULL, # Sin texto
  #              icon = icon("door-open"),
  #              title = "", # Texto que aparece al pasar el ratón
  #              style = "color: white; font-size: 20px; padding: 0 5px; display: flex; align-items: center;")
  # })
  # 
  # ============================================================
  # CAPÍTULO 4.5: RENDERIZADO DINÁMICO DE BOTONES (some changes for headers)
  # ============================================================
  
  # ---- Botones de la página de inicio ----
  output$botones_portada <- renderUI({
    dic <- diccionario[[idioma_activo()]]
    tagList(
      actionButton("btn_nuevo_proyecto", label = dic$nuevo_proyecto,
                   class = "btn btn-primary", style = "width: 200px; margin-right: 20px;"),
      actionButton("btn_cargar_proyecto", label = dic$cargar_proyecto,
                   class = "btn btn-secondary", style = "width: 200px;")
    )
  })
  
  # ---- Botón Guardar en el Header ----
  output$btn_guardar_proyecto_header_ui <- renderUI({
    # This button will directly trigger a download. Its label is just an icon.
    actionButton("btn_guardar_proyecto_header", label = NULL, icon = icon("save"),
                 class = "btn btn-primary",
                 style = "padding: 6px 12px; font-size: 14px;")
  })
  
  # ---- Botones de la Pestaña Proyecto ----
  output$cargar_todo_proyecto_ui <- renderUI({
    actionButton("cargar_todo_proyecto", label = diccionario[[idioma_activo()]]$btn_cargar_todo,
                 class = "btn btn-info", style = "width: 100%; margin-top: 10px;")
  })
  
  output$procesar_archivo_ui <- renderUI({
    actionButton("procesar_archivo", label = diccionario[[idioma_activo()]]$texto_procesar_archivo,
                 class = "btn btn-primary", style = "width: 100%; margin-top: 10px;")
  })
  
  output$descargar_plantilla_ui <- renderUI({
    downloadButton("descargar_plantilla_btn", label = diccionario[[idioma_activo()]]$descargar_plantilla_excel_label,
                   class = "btn btn-primary", style = "width: 100%; margin-top: 10px;")
  })
  
  output$guardar_proyecto_btn_ui <- renderUI({
    # This button now acts as a "Save As" which triggers a download with a custom name.
    actionButton("guardar_proyecto_btn", label = diccionario[[idioma_activo()]]$guardar_proyecto,
                 class = "btn btn-primary")
  })
  
  # ---- Botón de la Pestaña Curvas de Medios ----
  output$fit_curve_btn_ui <- renderUI({
    actionButton("fit_curve_btn", label = diccionario[[idioma_activo()]]$ajuste_curvas,
                 class = "btn btn-primary")
  })
  
  # ---- Botones de la Pestaña KPIs ----
  output$calcular_mix_optimo_global_ui <- renderUI({
    actionButton("calcular_mix_optimo_global", label = diccionario[[idioma_activo()]]$calcular_mix_kpi_label,
                 class = "btn-primary", width = "100%", icon = icon("cogs"))
  })
  
  output$rescalar_pesos_ui <- renderUI({
    actionButton("rescalar_pesos", label = diccionario[[idioma_activo()]]$ajustar_ponderacion_100_label,
                 icon = icon("sync"), class = "btn-info", width = "100%")
  })
  
  output$load_escenario_optimo_ui <- renderUI({
    actionButton("load_escenario_optimo", label = diccionario[[idioma_activo()]]$load_escenario_kpi_label,
                 class = "btn-info", width = "100%", icon = icon("download"), style = "margin-top: 25px;")
  })
  
  output$guardar_escenario_optimo_ui <- renderUI({
    actionButton("guardar_escenario_optimo", label = diccionario[[idioma_activo()]]$guardar_escenario_kpi_label,
                 class = "btn-success", width = "100%", icon = icon("save"))
  })
  
  output$borrar_escenario_sel_ui <- renderUI({
    actionButton("borrar_escenario_sel", label = diccionario[[idioma_activo()]]$borrar_escenario_sel,
                 class = "btn-danger", width = "100%", icon = icon("trash"))
  })
  
  
  
  # ---- 4.6 Renderizado de textos traducidos (no significant changes) ----
  output$titulo_app        <- renderText({ diccionario[[idioma_activo()]]$titulo_app })
  output$subtitulo_app     <- renderText({ diccionario[[idioma_activo()]]$subtitulo_app })
  output$descripcion_app   <- renderText({ diccionario[[idioma_activo()]]$descripcion_app })
  output$copyright         <- renderText({ diccionario[[idioma_activo()]]$copyright })
  
  output$nuevo_proyecto    <- renderText({ diccionario[[idioma_activo()]]$nuevo_proyecto })
  output$cargar_proyecto   <- renderText({ diccionario[[idioma_activo()]]$cargar_proyecto })
  output$guardar_proyecto  <- renderText({ diccionario[[idioma_activo()]]$guardar_proyecto })
  
  output$tab_inicio        <- renderText({ diccionario[[idioma_activo()]]$tab_inicio })
  output$tab_proyecto      <- renderText({ diccionario[[idioma_activo()]]$tab_proyecto })
  output$tab_carga_datos   <- renderText({ diccionario[[idioma_activo()]]$tab_carga_datos })
  output$tab_curvas_medios <- renderText({ diccionario[[idioma_activo()]]$tab_curvas_medios })
  output$tab_mix_medios_solver        <- renderText({ diccionario[[idioma_activo()]]$tab_mix_medios_solver })
  output$tab_mix_medios_incrementos   <- renderText({ diccionario[[idioma_activo()]]$tab_mix_medios_incrementos })
  output$tab_comparador_escenarios <- renderText({diccionario[[idioma_activo()]]$tab_comparador_escenarios})
  output$tab_alcance                  <- renderText({ diccionario[[idioma_activo()]]$tab_alcance })
  
  
  output$informacion_proyecto <- renderText({ diccionario[[idioma_activo()]]$informacion_proyecto })
  output$pais                 <- renderText({ diccionario[[idioma_activo()]]$pais })
  output$nombre_proyecto      <- renderText({ diccionario[[idioma_activo()]]$nombre_proyecto })
  output$cliente              <- renderText({ diccionario[[idioma_activo()]]$cliente })
  output$categoria            <- renderText({ diccionario[[idioma_activo()]]$categoria })
  output$campaña              <- renderText({ diccionario[[idioma_activo()]]$campaña })
  output$objetivo_campaña     <- renderText({ diccionario[[idioma_activo()]]$objetivo_campaña })
  output$periodo_campaña      <- renderText({ diccionario[[idioma_activo()]]$periodo_campaña })
  output$titulo_grupo_archivo_proyecto <- renderText({ diccionario[[idioma_activo()]]$titulo_grupo_archivo_proyecto })
  
  
  output$carga_edicion_datos   <- renderText({ diccionario[[idioma_activo()]]$carga_edicion_datos })
  output$archivo_cargado_proyecto <- renderText({ diccionario[[idioma_activo()]]$archivo_cargado_proyecto })
  output$selecciona_archivo    <- renderText({ diccionario[[idioma_activo()]]$selecciona_archivo })
  output$guardar_estructura    <- renderText({ diccionario[[idioma_activo()]]$guardar_estructura })
  output$setup                 <- renderText({ diccionario[[idioma_activo()]]$setup })
  output$medios                <- renderText({ diccionario[[idioma_activo()]]$medios })
  output$curvas                <- renderText({ diccionario[[idioma_activo()]]$curvas })
  output$revision_curvas       <- renderText({ diccionario[[idioma_activo()]]$revision_curvas })
  output$visualizacion_curva   <- renderText({ diccionario[[idioma_activo()]]$visualizacion_curva })
  output$titulo_calculos_target <- renderText({ diccionario[[idioma_activo()]]$titulo_calculos_target })
  
  output$seleccionar_canales           <- renderText({ diccionario[[idioma_activo()]]$seleccionar_canales })
  output$curvas_ajustadas              <- renderText({ diccionario[[idioma_activo()]]$curvas_ajustadas })
  output$optimizacion_solver           <- renderText({ diccionario[[idioma_activo()]]$optimizacion_solver })
  output$nivel_inversion               <- renderText({ diccionario[[idioma_activo()]]$nivel_inversion })
  output$calcular_mix                  <- renderText({ diccionario[[idioma_activo()]]$calcular_mix })
  output$resultados                    <- renderText({ diccionario[[idioma_activo()]]$resultados })
  output$curva_cobertura_total         <- renderText({ diccionario[[idioma_activo()]]$curva_cobertura_total })
  output$incluir_curvas_medios         <- renderText({ diccionario[[idioma_activo()]]$incluir_curvas_medios })
  output$resumen_ajustes               <- renderText({ diccionario[[idioma_activo()]]$resumen_ajustes })
  output$exportar_resultados           <- renderText({ diccionario[[idioma_activo()]]$exportar_resultados })
  output$optimizacion_incrementos      <- renderText({ diccionario[[idioma_activo()]]$optimizacion_incrementos })
  output$calcular_mix_incrementos      <- renderText({ diccionario[[idioma_activo()]]$calcular_mix_incrementos })
  output$exportar_resultados_incrementos <- renderText({ diccionario[[idioma_activo()]]$exportar_resultados_incrementos })
  output$incluir_curvas_medios_incrementos <- renderText({ diccionario[[idioma_activo()]]$incluir_curvas_medios_incrementos })
  output$exportar_curvas               <- renderText({ diccionario[[idioma_activo()]]$exportar_curvas })
  output$exportar_escenarios           <- renderText({ diccionario[[idioma_activo()]]$exportar_escenarios })
  output$gestion_informacion_canal     <- renderText({ diccionario[[idioma_activo()]]$gestion_informacion_canal })
  output$vista_preliminar_datos        <- renderText({ diccionario[[idioma_activo()]]$vista_preliminar_datos })
  output$aviso_fichero_no_disponible        <- renderText({ diccionario[[idioma_activo()]]$aviso_fichero_no_disponible})
  output$aviso_no_proyecto_activo        <- renderText({ diccionario[[idioma_activo()]]$aviso_no_proyecto_activo})
  output$aviso_no_cambios_guardar        <- renderText({ diccionario[[idioma_activo()]]$aviso_no_cambios_guardar})
  
  # ---- Títulos de los boxes de optimización por incrementos ----
  output$titulo_box_sliders_incrementos  <- renderText({ diccionario[[idioma_activo()]]$titulo_box_sliders_incrementos })
  output$titulo_box_tabla_incrementos    <- renderText({ diccionario[[idioma_activo()]]$titulo_box_tabla_incrementos })
  output$titulo_box_grafico_incrementos  <- renderText({ diccionario[[idioma_activo()]]$titulo_box_grafico_incrementos })
  output$titulo_box_resumen_incrementos  <- renderText({ diccionario[[idioma_activo()]]$titulo_box_resumen_incrementos })
  output$titulo_box_tabla_coeficientes   <- renderText({ diccionario[[idioma_activo()]]$titulo_box_tabla_coeficientes })
  
  
  # Pestaña Proyecto
  output$descargar_plantilla_excel_label <- renderText({ diccionario[[idioma_activo()]]$descargar_plantilla_excel })
  output$marca_label <- renderText({ diccionario[[idioma_activo()]]$marca })
  output$presupuesto_ui_label <- renderText({ diccionario[[idioma_activo()]]$presupuesto_ui })
  output$agencia_label <- renderText({ diccionario[[idioma_activo()]]$agencia })
  output$audiencia_estrategica_label <- renderText({ diccionario[[idioma_activo()]]$audiencia_estrategica })
  output$tamano_audiencia_estrategica_label <- renderText({ diccionario[[idioma_activo()]]$tamano_audiencia_estrategica })
  output$observaciones_label <- renderText({ diccionario[[idioma_activo()]]$observaciones })
  
  # Pestaña Carga de Datos
  output$exportar_verificacion_label <- renderText({ diccionario[[idioma_activo()]]$exportar_verificacion })
  
  # Pestaña Ajuste curvas --- NUEVO: Renderización para la etiqueta del límite del eje X ---
  output$label_x_axis_limit <- renderText({ diccionario[[idioma_activo()]]$label_x_axis_limit })
  
  
  # Pestaña Mix de Medios Incrementos
  output$presupuesto_total_inc_label <- renderText({ diccionario[[idioma_activo()]]$presupuesto_total_inc })
  output$exportar_resultados_inc_label <- renderText({ diccionario[[idioma_activo()]]$exportar_resultados_inc })
  output$incluir_curvas_por_medio_label <- renderText({ diccionario[[idioma_activo()]]$incluir_curvas_por_medio })
  output$iteraciones_diagnostico_title <- renderText({ diccionario[[idioma_activo()]]$iteraciones_diagnostico })
  
  # Pestaña KPIs
  output$presupuesto_kpi_title <- renderText({ diccionario[[idioma_activo()]]$presupuesto_kpi })
  output$calcular_mix_kpi_label <- renderText({ diccionario[[idioma_activo()]]$calcular_mix_kpi })
  output$guardar_escenario_kpi_label <- renderText({ diccionario[[idioma_activo()]]$guardar_escenario_kpi })
  output$load_escenario_optimo <- renderText({ diccionario[[idioma_activo()]]$load_escenario_optimo })
  output$ponderacion_indicadores_title <- renderText({ diccionario[[idioma_activo()]]$ponderacion_indicadores })
  output$ajustar_ponderacion_100_label <- renderText({ diccionario[[idioma_activo()]]$ajustar_ponderacion_100 })
  output$filtros_inversion_title <- renderText({ diccionario[[idioma_activo()]]$filtros_inversion })
  output$resumen_resultados_title <- renderText({ diccionario[[idioma_activo()]]$resumen_resultados })
  output$desglose_mix_optimo_title <- renderText({ diccionario[[idioma_activo()]]$desglose_mix_optimo })
  output$media_mix_optimo_kpi_title <- renderText({ diccionario[[idiado_activo()]]$media_mix_optimo_kpi })
  
  # ---- Textos para la pestaña de Comparación de Escenarios ----
  output$titulo_box_seleccion <- renderText({diccionario[[idioma_activo()]]$titulo_box_seleccion})
  output$titulo_box_escenario_A <- renderText({diccionario[[idioma_activo()]]$titulo_box_escenario_A})
  output$titulo_box_comparativa <- renderText({diccionario[[idioma_activo()]]$titulo_box_comparativa})
  output$titulo_box_escenario_B <- renderText({diccionario[[idioma_activo()]]$titulo_box_escenario_B})
  
  # ============================================================
  # CAPÍTULO 5. Procesamiento y visualización de datos cargados
  # ============================================================

  
  # ---- 5.0 Botón de descarga de plantilla oficial ----
  output$descargar_plantilla_btn <- downloadHandler(
    filename = function() {
      paste0(format(Sys.Date(), "%Y%m%d"), " Compass 2.0 Template v1.xlsx")
    },
    content = function(file) {
      plantilla_path <- normalizePath("www/20250414 Compass 2.0 Template v1.xlsx")
      if (!file.exists(plantilla_path)) stop(diccionario[[idioma_activo()]]$mensaje_no_se_encuentra_plantilla, plantilla_path) # "No se encuentra la plantilla en www/: "
      file.copy(plantilla_path, file, overwrite = TRUE)
    },
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
  )
  
  
  
  # ---- 5.1 Botón "Cargar solo curvas" ----
  observeEvent(input$procesar_archivo, {
    idioma <- idioma_activo()
    dic <- diccionario[[idioma]]
    if (!verificar_archivo_cargado_en_browser(input$archivo_campaña, idioma)) return(NULL)
    rv$modo_carga <- "solo_curvas"
    mostrar_modal_deteccion_formato(input$archivo_campaña$datapath, dic, rv)
  })
  
  # ---- 5.2 Botón "Cargar todo el proyecto" ----
  observeEvent(input$cargar_todo_proyecto, {
    idioma <- idioma_activo()
    dic <- diccionario[[idioma]]
    if (!verificar_archivo_cargado_en_browser(input$archivo_campaña, idioma)) return(NULL)
    rv$modo_carga <- "todo_proyecto"
    showModal(modalDialog(
      title = dic$confirmacion_carga_todo,
      p(dic$mensaje_modal_carga_completa),
      footer = tagList(
        modalButton(dic$modal_cancelar),
        actionButton("continuar_con_carga_total", dic$btn_cargar_todo)
      )
    ))
  })
  
  # ---- 5.3 Modal de detección de formato tras confirmar carga total ----
  observeEvent(input$continuar_con_carga_total, {
    idioma <- idioma_activo()
    dic <- diccionario[[idioma]]
    archivo <- input$archivo_campaña$datapath
    mostrar_modal_deteccion_formato(archivo, dic,rv)
  })
  
  # ---- 5.4 Confirmar formato detectado ----
  observeEvent(input$confirmar_formato_modal_si, {
    removeModal()
    archivo <- input$archivo_campaña$datapath
    formato <- rv$formato_detectado
    if (rv$modo_carga == "todo_proyecto") {
      cargar_proyecto_completo(archivo, formato, rv, session, idioma_activo())
    } else {
      cargar_solo_curvas(archivo, formato, rv)
    }
  })
  
  # ---- 5.5 Forzar formato manual ----
  observeEvent(input$forzar_formato_europeo, {
    removeModal()
    archivo <- input$archivo_campaña$datapath
    rv$formato_detectado <- "europeo"
    
    if (rv$modo_carga == "todo_proyecto") {
      cargar_proyecto_completo(archivo, "europeo", rv, session, idioma_activo())
    } else {
      cargar_solo_curvas(archivo, "europeo", rv)
    }
  })
  
  
  observeEvent(input$forzar_formato_ingles, {
    removeModal()
    archivo <- input$archivo_campaña$datapath
    rv$formato_detectado <- "ingles"
    
    if (rv$modo_carga == "todo_proyecto") {
      cargar_proyecto_completo(archivo, "ingles", rv, session, idioma_activo())
    } else {
      cargar_solo_curvas(archivo, "ingles", rv)
    }
  })
  
  
  # ---- 5.6 Mostrar tablas cargadas (setup / medios / curvas) ----
  output$tabla_setup <- renderUI({
    req(rv$datos_cargados)
    DT::dataTableOutput("tabla_setup_data")
  })
  
  output$tabla_medios <- renderUI({
    req(rv$datos_procesados)
    DT::dataTableOutput("tabla_medios_data")
  })
  
  output$tabla_curvas <- renderUI({
    req(rv$datos_cargados)
    DT::dataTableOutput("tabla_curvas_data")
  })
  
  output$tabla_setup_data <- DT::renderDataTable({
    formatear_tabla(rv$datos_cargados$setup, formato = rv$formato_detectado, idioma = idioma_activo())
  })
  
  output$tabla_medios_data <- DT::renderDataTable({
    df <- rv$datos_cargados$indicadores
    formatear_tabla(df, formato = rv$formato_detectado, idioma = idioma_activo())
  })
  
  output$tabla_curvas_data <- DT::renderDataTable({
    formatear_tabla(rv$datos_cargados$curvas, formato = rv$formato_detectado, idioma = idioma_activo())
  })
  
 
  # ---- 5.6 NUEVO: Gráfico de dispersión con datos originales (Box 2) ----
  output$plot_curva_medio_cargado <- renderPlot({
    req(rv$datos_cargados$curvas)
    df <- rv$datos_cargados$curvas
    medios <- input$medios_plot
    req(medios)
    df_filtrado <- df[df$Media %in% medios, ]
    
    ggplot(df_filtrado, aes(x = Spend, y = `Buying_Target_Unique_Users_(UU)`, color = Media)) +
      geom_point(size = 2, alpha = 0.7) +
      labs(
        title = diccionario[[idioma_activo()]]$titulo_nube_puntos,
        x = diccionario[[idioma_activo()]]$grafico_curvas_eje_x_inversion , y = diccionario[[idioma_activo()]]$grafico_curvas_eje_y_uu_target_buying
      ) +
      theme_minimal() +
      #scale_color_brewer(palette = "Dark2") +
      scale_color_manual(values = asignar_colores_medios(unique(df_filtrado$Media)))+
      theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))
  })
  
  # ---- 5.7 NUEVO: Selector único de medio para tabla de cálculos (Box 3) ----
  output$selector_medio_curvas_carga <- renderUI({
    req(rv$datos_procesados)
    medios <- unique(rv$datos_procesados$Medio)
    selectInput("medio_calculos", label = diccionario[[idioma_activo()]]$selector_medio_curvas,
                choices = medios, selected = medios[1])
  })
  
  output$exportar_verificacion_target_btn <- downloadHandler(
    filename = function() {
      paste0(Sys.Date()," Target Verificacion.xlsx")
    },
    content = function(file) {
      req(rv$datos_procesados)
      req(rv$datos_cargados)
      req(input$medio_calculos)
      
      medio <- input$medio_calculos
      df_proc <- rv$datos_procesados
      strategic_audience_size <- rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1]
      
      df_export <- obtener_tabla_verificacion_target(df_proc, medio, strategic_audience_size)
      
      exportar_resultados_excel(
        list(Verificación_Target = df_export),
        file = file,
        formato = rv$formato_detectado,
        idioma = idioma_activo()
      )
    }
  )
  
  output$selector_medios_puntos <- renderUI({
    req(rv$datos_cargados$curvas)
    
    # Detecta automáticamente si la columna se llama "Media" o "Medio"
    col_medios <- if ("Media" %in% names(rv$datos_cargados$curvas)) "Media" else "Medio"
    medios <- unique(rv$datos_cargados$curvas[[col_medios]])
    
    selectInput(
      inputId = "medios_plot",
      label = diccionario[[idioma_activo()]]$selector_medios_plot,  # O texto literal
      choices = medios,
      selected = medios,
      multiple = TRUE,
      width = "100%"
    )
  })
  
  
  # ---- 5.8 NUEVO: Tabla con cálculos de target estratégico (Box 3) ----
  output$tabla_calculos_target <- DT::renderDataTable({
    req(rv$datos_procesados)
    req(input$medio_calculos)
    
    medio <- input$medio_calculos
    strategic_audience_size <- rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1]
    
    df_medio_proc <- extraer_info_medio(
      df_proc = rv$datos_procesados,
      medio = medio,
      strategic_audience_size = strategic_audience_size
    )
    
    formatear_tabla(df_medio_proc, formato = rv$formato_detectado, idioma = idioma_activo())
  })
  
  
  # ---- 5.9 Exportar Verificación Target (Box 3) ----
  output$exportar_verificacion_target_btn <- downloadHandler(
    filename = function() {
      paste0(Sys.Date(), " Target Verification.xlsx")
    },
    content = function(file) {
      req(rv$datos_procesados)
      req(rv$datos_cargados)
      req(input$medio_calculos)
      
      medio <- input$medio_calculos
      df_proc <- rv$datos_procesados
      strategic_audience_size <- rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1]
      
      df_export <- obtener_tabla_verificacion_target(df_proc, medio, strategic_audience_size)
      
      exportar_resultados_excel(
        list(Verificación_Target = df_export),
        file = file,
        formato = rv$formato_detectado,
        idioma = idioma_activo()
      )
    }
  )
  
  # ---- 5.11 Visualización curva de cobertura total (línea negra, estilo ISPD, multilingüe) ----
  output$plot_curva_total_ajustada <- renderPlot({
    req(rv$resultado_incrementos$datos_total_curve)
    req(rv$resultado_incrementos$ajuste_total_curve)
    
    df <- rv$resultado_incrementos$datos_total_curve
    ajuste <- rv$resultado_incrementos$ajuste_total_curve
    idioma <- idioma_activo()
    dic <- diccionario[[idioma]]
    
    # 1. Rango de inversión
    x_vals <- seq(0, max(df$Inversion, na.rm = TRUE), length.out = 100)
    df_fit <- data.frame(
      Inversion = x_vals,
      Cobertura = ajuste$fit_curve(x_vals)
    )
    
    # 2. Base del gráfico
    p <- ggplot() +
      geom_point(data = df, aes(x = Inversion, y = Cobertura), size = 3, alpha = 0.75, color = "#2645F5") +
      # geom_line(data = df_fit, aes(x = Inversion, y = Cobertura), color = "black", size = 1.5, linetype = "solid") +
      labs(
        title = dic$titulo_box_grafico_incrementos,
        x = dic$eje_inversion,
        y = dic$eje_cobertura
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, size = 18, face = "bold", family = "Darker Grotesque"),
        axis.title = element_text(size = 14, family = "Darker Grotesque"),
        axis.text = element_text(size = 12, family = "Darker Grotesque")
      )
    
    # 3. Añadir curvas individuales por medio si está activado
    if (isTRUE(input$incluir_curvas_medios_incrementos) && !is.null(rv$ajustes_por_medio())) {
      canales <- names(rv$ajustes_por_medio())
      df_medios <- do.call(rbind, lapply(canales, function(canal) {
        data.frame(
          Inversion = x_vals,
          Cobertura = rv$ajustes_por_medio()[[canal]]$fit_curve(x_vals),
          Canal = canal
        )
      }))
      
      p <- p +
        geom_line(data = df_medios, aes(x = Inversion, y = Cobertura, color = Canal), size = 1.2) +
        scale_color_manual(values = asignar_colores_medios(unique(df_medios$Canal)))
    }
    
    return(p)
  })
  
  
  
  # ============================================================
  # CAPÍTULO 6. Ajuste de curvas por medio
  # ===========================================================
  # ---- 6.0 Selector de medios para estimar curvas (LÓGICA CORREGIDA Y ROBUSTA) ----
  output$channel_select <- renderUI({
    # Solo necesitamos que los datos estén cargados para empezar
    req(rv$datos_cargados)
    
    # Usamos un 'if' para manejar el caso inicial donde input$selected_kpi_curves es NULL
    if (is.null(input$selected_kpi_curves)) {
      # Al arrancar, por defecto mostramos los canales de "Reach"
      req(rv$datos_procesados)
      canales_disponibles <- unique(rv$datos_procesados$Medio)
    } else {
      # Una vez el usuario interactúa, usamos el KPI seleccionado
      selected_kpi <- input$selected_kpi_curves
      
      if (selected_kpi == "Reach") {
        req(rv$datos_procesados)
        canales_disponibles <- unique(rv$datos_procesados$Medio)
      } else {
        req(rv$datos_cargados$kpis)
        canales_disponibles <- rv$datos_cargados$kpis %>%
          filter(kpi == selected_kpi) %>%
          pull(media) %>%
          unique()
      }
    }
    
    # Si no hay canales para la selección, mostramos un mensaje
    if (length(canales_disponibles) == 0) {
      return(tags$p("No hay medios definidos para este KPI."))
    }
    
    # Creamos el checkbox group con las opciones filtradas
    checkboxGroupInput(
      inputId = "medios_seleccionados",
      label = diccionario[[idioma_activo()]]$selector_medios_estimar,
      choices = canales_disponibles,
      selected = canales_disponibles, 
      inline = TRUE
    )
  })
  
  
  # ---- Selector de KPI para el gráfico de curvas (sin cambios) ----
  output$kpi_selector_ui <- renderUI({
    req(rv$datos_cargados)
    kpis <- c("Reach")
    
    if (!is.null(rv$datos_cargados$kpis)) {
      kpis <- c(kpis, unique(rv$datos_cargados$kpis$kpi))
    }
    
    selectInput("selected_kpi_curves", 
                label = diccionario[[idioma_activo()]]$seleccionar_kpi_grafico,
                choices = unique(kpis), # Usamos unique para evitar duplicados si "Reach" estuviera en el excel
                selected = "Reach")
  })
  
  
  # ---- 6.1 Ajustar curvas por medio con nlsLM ----
# ---- 6.1 Ajustar curvas por medio con nlsLM y generar curva total ----
observeEvent(input$fit_curve_btn, {
  req(rv$datos_procesados)
  medios_seleccionados <- input$medios_seleccionados
  req(length(medios_seleccionados) > 0)

  # 1. Filtrar datos válidos
  datos_validos <- preparar_datos_para_ajuste(rv$datos_procesados)
  datos_filtrados <- datos_validos[names(datos_validos) %in% medios_seleccionados]

  # 2. Ajustar curvas por medio
  ajustes <- list()
  for (medio in names(datos_filtrados)) {
    datos <- datos_filtrados[[medio]]
    ajuste <- ajustar_curva(datos)
    ajuste$channel <- medio
    ajustes[[medio]] <- ajuste
  }

  # 3. Guardar en reactivas
  rv$datos_validos_por_medio <- datos_filtrados
  rv$ajustes_por_medio(ajustes)
  rv$resumen_ajuste <- resumen_ajuste_curvas(bind_rows(datos_filtrados))

  # 4. Crear incrementales y calcular curva total conjunta
  presupuesto_max <- max(rv$datos_procesados$Spend, na.rm = TRUE)
  tramo <- 1000
  df_incrementos <- preparar_datos_incrementos(ajustes, max_inversion = presupuesto_max, step = tramo)

  df_total_curve <- df_incrementos %>%
    mutate(
      Cobertura = 1 - apply(select(., starts_with("Inc_")), 1, function(x) {
        1 - prod(1 - cumsum(x))
      })
    ) %>%
    select(Inversion, Cobertura) %>%
    arrange(Inversion)

  ajuste_total <- ajustar_curva(df_total_curve)

  rv$resultado_incrementos$datos_total_curve <- df_total_curve
  rv$resultado_incrementos$ajuste_total_curve <- ajuste_total
  rv$resultado_incrementos$resumen_total_curve <- data.frame(
    A = ajuste_total$a,
    B = ajuste_total$b,
    R2 = ajuste_total$metrica_ajuste$R2,
    AIC = ajuste_total$metrica_ajuste$AIC,
    BIC = ajuste_total$metrica_ajuste$BIC,
    RMSE = ajuste_total$metrica_ajuste$RMSE
  )
})
  
  # ============================================================
  # CAPÍTULO 7. Visualización de curvas ajustadas
  # ============================================================
  
  # ============================================================
  # CAPÍTULO 7. Visualización de curvas ajustadas
  # ============================================================
  
  # ---- 7.1 Tabla resumen del ajuste (LÓGICA ACTUALIZADA Y DINÁMICA) ----
  
  # ---- 7.1 Tabla resumen del ajuste (LÓGICA CORREGIDA) ----
  output$tabla_resumen_ajuste <- DT::renderDataTable({
    # Requerimos que el selector de KPI tenga un valor
    req(input$selected_kpi_curves)
    selected_kpi <- input$selected_kpi_curves
    
    # --- CASO 1: Si el KPI es "Reach", CONSTRUIMOS el resumen desde los ajustes individuales ---
    if (selected_kpi == "Reach") {
      # Usamos el objeto correcto que tiene la lista de ajustes
      req(rv$ajustes_por_medio())
      
      # Extraemos los resultados de cada ajuste y los unimos en una sola tabla
      resumen_correcto <- purrr::map_dfr(rv$ajustes_por_medio(), function(ajuste) {
        data.frame(
          Medio = ajuste$channel,
          A = ajuste$a,
          B = ajuste$b,
          R2 = ajuste$metrica_ajuste$R2,
          RMSE = ajuste$metrica_ajuste$RMSE
        )
      })
      
      # Ahora sí, formateamos y mostramos la tabla correcta
      formatear_tabla(resumen_correcto, formato = rv$formato_detectado, idioma = idioma_activo())
      
      # --- CASO 2: Si es cualquier otro KPI, la lógica se mantiene ---
    } else {
      req(rv$datos_cargados$kpis)
      
      kpi_summary_data <- rv$datos_cargados$kpis %>%
        filter(kpi == selected_kpi) %>%
        select(Medio = media, A = potential, B = speed)
      
      kpi_summary_data$R2 <- "N/A"
      kpi_summary_data$RMSE <- "N/A"
      
      formatear_tabla(kpi_summary_data, formato = rv$formato_detectado, idioma = idioma_activo())
    }
  })
  
  # output$tabla_resumen_ajuste <- DT::renderDataTable({
  #   # Requerimos que el selector de KPI tenga un valor
  #   req(input$selected_kpi_curves)
  #   selected_kpi <- input$selected_kpi_curves
  #   
  #   # --- CASO 1: Si el KPI es "Reach", mostramos el resumen del ajuste del modelo ---
  #   if (selected_kpi == "Reach") {
  #     req(rv$resumen_ajuste)
  #     formatear_tabla(rv$resumen_ajuste, formato = rv$formato_detectado, idioma = idioma_activo())
  #     
  #     # --- CASO 2: Si es cualquier otro KPI, mostramos sus parámetros base ---
  #   } else {
  #     req(rv$datos_cargados$kpis)
  #     
  #     # Filtramos los datos para el KPI seleccionado
  #     kpi_summary_data <- rv$datos_cargados$kpis %>%
  #       filter(kpi == selected_kpi) %>%
  #       select(Medio = media, A = potential, B = speed) # Renombramos para consistencia
  #     
  #     # Añadimos columnas N/A para las métricas que no aplican
  #     kpi_summary_data$R2 <- "N/A"
  #     kpi_summary_data$RMSE <- "N/A"
  #     
  #     # Formateamos y mostramos la tabla adaptada
  #     formatear_tabla(kpi_summary_data, formato = rv$formato_detectado, idioma = idioma_activo())
  #   }
  # })
  # 
  # ============================================================
  # CAPÍTULO 7. VISUALIZACIÓN DE CURVAS AJUSTADAS
  # ============================================================
  
  output$grafico_curvas <- renderPlotly({
    req(
      input$selected_kpi_curves,
      input$medios_seleccionados,
      rv$paleta_colores_activa,
      input$x_axis_limit_curves
    )
    
    selected_kpi <- input$selected_kpi_curves
    selected_media <- input$medios_seleccionados
    dic <- diccionario[[idioma_activo()]]
    
    # --- NUEVO: Usar el valor del input para el límite del eje X ---
    # Aseguramos que el límite no sea NULL y sea al menos 0.
    limite_eje_x <- max(0, input$x_axis_limit_curves)
    
    # =================================================================
    # 🎨 ESTILO PROFESIONAL CENTRALIZADO
    # =================================================================
    tema_profesional <- theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "plain", size = 10),
        legend.title = element_text(face = "plain", size=7),
        legend.text= element_text(size = 7),
        axis.title = element_text(size = 7),
        axis.text = element_text(size = 8),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#EAEAEA", linetype = "dashed")
      )
    # =================================================================
    # ქმ CASO 1: "Reach"
    # =================================================================
    if (selected_kpi == "Reach") {
      req(rv$datos_validos_por_medio, rv$ajustes_por_medio())
      datos_plot_original <- bind_rows(rv$datos_validos_por_medio[names(rv$datos_validos_por_medio) %in% selected_media])
      ajustes <- rv$ajustes_por_medio()[names(rv$ajustes_por_medio()) %in% selected_media]
      if (length(ajustes) == 0) return(NULL)
      
      # Usar limite_eje_x para filtrar datos y definir el rango de x_vals
      datos_plot <- datos_plot_original %>% filter(Inversion <= limite_eje_x)
      x_vals <- seq(0, limite_eje_x, length.out = 200)
      
      predicciones <- do.call(rbind, lapply(ajustes, function(res) {
        data.frame(
          Inversion = x_vals,
          Valor = res$fit_curve(x_vals),
          Medio = res$channel
        )
      }))
      
      p <- ggplot() +
        geom_point(data = datos_plot,
                   aes(x = Inversion, y = Cobertura, color = Medio,
                       text = paste0("<b>", Medio, "</b>\n",
                                     dic$grafico_tooltip_inversion, ": ", scales::dollar(Inversion, prefix = "¤"), "\n",
                                     dic$grafico_tooltip_valor, ": ", scales::percent(Cobertura, accuracy = 0.1))),
                   size = 1, alpha = 0.6) +
        geom_line(data = predicciones,
                  aes(x = Inversion, y = Valor, color = Medio, group = Medio,
                      text = paste0("<b>", Medio, "</b>\n",
                                    dic$grafico_tooltip_inversion, ": ", scales::dollar(Inversion, prefix = "¤"), "\n",
                                    dic$grafico_tooltip_valor, ": ", scales::percent(Valor, accuracy = 0.1))),
                  linewidth = 0.75) +
        labs(title = paste(dic$grafico_titulo_curvas_ajustadas, "- Reach"),
             x = dic$grafico_eje_x_inversion,
             y = dic$grafico_eje_y_reach,
             color = dic$grafico_leyenda_titulo) +
        scale_y_continuous(labels = scales::percent) +
        scale_x_continuous(labels = scales::label_number(prefix = "¤", accuracy = 1, scale_cut = scales::cut_short_scale())) +
        scale_color_manual(values = rv$paleta_colores_activa) +
        tema_profesional+
        coord_cartesian(xlim = c(0, limite_eje_x)) # <-- Usar limite_eje_x aquí
      
      return(ggplotly(p, tooltip = "text"))
      
      # =================================================================
      # ქმ CASO 2: Otros KPIs
      # =================================================================
    } else {
      req(rv$datos_cargados$kpis)
      
      kpi_data <- rv$datos_cargados$kpis %>% filter(kpi == selected_kpi, media %in% selected_media)
      if (nrow(kpi_data) == 0) return(NULL)
      
      # max_investment <- max(rv$datos_cargados$curvas$Spend, na.rm = TRUE) # <-- Esta línea ya no es el límite principal
      # investment_range <- seq(0, max_investment, length.out = 200) # <-- Esta línea ya no es el límite principal
      # limite_automatico <- max_investment * 0.5 # <-- Esta línea ya no es el límite principal
      
      # Decidir cómo formatear el Valor y el tooltip
      is_percentage_kpi <- kpi_data$kpi_type[1] %in% c("Percentage", "Brand Health")
      
      # Usar limite_eje_x para definir el rango de investment_range
      investment_range <- seq(0, limite_eje_x, length.out = 200) # <-- Usar limite_eje_x aquí
      
      curve_plot_data <- kpi_data %>%
        rowwise() %>%
        mutate(curve_func = list(crear_funcion_curva_incremental(potential, speed))) %>%
        ungroup() %>%
        tidyr::crossing(Inversion = investment_range) %>%
        mutate(
          Valor = map2_dbl(curve_func, Inversion, ~.x(.y)),
          Valor_Total = Valor + baseline,
          Valor_Formateado_Tooltip = if (is_percentage_kpi) {
            scales::percent(Valor_Total, accuracy = 0.1)
          } else {
            scales::comma(Valor_Total, accuracy = 0.01)
          }
        ) %>%
        select(Medio = media, Inversion, Valor_Total, Valor_Formateado_Tooltip) %>%
        arrange(Medio, Inversion)
      
      baseline <- kpi_data$baseline[1]
      
      p <- ggplot(curve_plot_data,
                  aes(x = Inversion, y = Valor_Total, color = Medio, group = Medio,
                      text = paste0("<b>", Medio, "</b>\n",
                                    dic$grafico_tooltip_inversion, ": ", scales::dollar(Inversion, prefix = "¤"), "\n",
                                    selected_kpi, ": ", Valor_Formateado_Tooltip))) +
        geom_line(linewidth = 0.75) +
        labs(title = paste(dic$grafico_titulo_curvas_ajustadas, "-", selected_kpi),
             x = dic$grafico_eje_x_inversion,
             y = selected_kpi,
             color = dic$grafico_leyenda_titulo) +
        scale_x_continuous(labels = scales::label_number(prefix = "¤", accuracy = 1, scale_cut = scales::cut_short_scale())) +
        scale_color_manual(values = rv$paleta_colores_activa) +
        tema_profesional +
        coord_cartesian(xlim = c(0, limite_eje_x)) # <-- Usar limite_eje_x aquí
      
      if (is_percentage_kpi) {
        p <- p + scale_y_continuous(labels = scales::percent_format(accuracy = 0.1))
      } else {
        p <- p + scale_y_continuous(labels = scales::comma_format(big.mark = ".", decimal.mark = ","))
      }
      
      return(ggplotly(p, tooltip = "text"))
    }
  })    
    

  
  
  # output$grafico_curvas <- renderPlotly({
  #   req(
  #     input$selected_kpi_curves, 
  #     input$medios_seleccionados, 
  #     rv$paleta_colores_activa, # Requerimos la paleta maestra
  #     input$presupuesto_kpi
  #   )
  #   
  #   selected_kpi <- input$selected_kpi_curves
  #   selected_media <- input$medios_seleccionados
  #   dic <- diccionario[[idioma_activo()]]
  #   limite_x_grafico <- input$presupuesto_kpi
  #   
  #   # --- CASO 1: "Reach" ---
  #  
  #   
  #   
  #    # if (selected_kpi == "Reach") {
  #   #   req(rv$datos_validos_por_medio, rv$ajustes_por_medio())
  #   #   
  #   #   datos_plot <- bind_rows(rv$datos_validos_por_medio[names(rv$datos_validos_por_medio) %in% selected_media])
  #   #   ajustes <- rv$ajustes_por_medio()[names(rv$ajustes_por_medio()) %in% selected_media]
  #   #   
  #   #   if (length(ajustes) == 0) return(NULL)
  #   #   
  #   #   x_max_global <- max(rv$datos_procesados$Spend, na.rm = TRUE)
  #   #   x_vals <- seq(0, x_max_global, length.out = 100)
  #   #   
  #   #   predicciones <- do.call(rbind, lapply(ajustes, function(res) {
  #   #     data.frame(
  #   #       Inversion = x_vals,
  #   #       Valor = res$fit_curve(x_vals),
  #   #       Medio = res$channel
  #   #     )
  #   #   }))
  #   
  #   
  #   if (selected_kpi == "Reach") {
  #     req(rv$datos_validos_por_medio, rv$ajustes_por_medio())
  #     
  #     datos_plot_original <- bind_rows(rv$datos_validos_por_medio[names(rv$datos_validos_por_medio) %in% selected_media])
  #     ajustes <- rv$ajustes_por_medio()[names(rv$ajustes_por_medio()) %in% selected_media]
  #     
  #     if (length(ajustes) == 0) return(NULL)
  #     
  #     # --- INICIO: LÓGICA AUTOMÁTICA ---
  #     # 1. Calculamos el límite "razonable" a partir del punto de inversión más alto.
  #     #    Le añadimos un 5% de margen para que no quede justo en el borde.
  #     limite_automatico <- max(datos_plot_original$Inversion, na.rm = TRUE) * 1.05 
  #     
  #     # 2. Filtramos los puntos que se van a mostrar (esto ya lo teníamos, pero ahora usa el nuevo límite).
  #     datos_plot <- datos_plot_original %>% dplyr::filter(Inversion <= limite_automatico)
  #     # --- FIN: LÓGICA AUTOMÁTICA ---
  #     
  #     # El rango para las predicciones ahora respeta el límite automático.
  #     x_vals <- seq(0, limite_automatico, length.out = 200)
  #     
  #     predicciones <- do.call(rbind, lapply(ajustes, function(res) {
  #       data.frame(
  #         Inversion = x_vals,
  #         Valor = res$fit_curve(x_vals),
  #         Medio = res$channel
  #       )
  #     }))
  #     
  #    p <- ggplot() +
  #       geom_point(data = datos_plot, aes(x = Inversion, y = Cobertura, color = Medio), size = 2, alpha = 0.6) +
  #       geom_line(data = predicciones, aes(x = Inversion, y = Valor, color = Medio), linewidth = 1.2) +
  #       labs(title = paste(dic$curvas_ajustadas, "- Reach"), x = "Budget", y = "Reach") +
  #       theme_minimal(base_size = 14) +
  #       scale_y_continuous(labels = scales::percent) +
  #       scale_color_manual(values = rv$paleta_colores_activa) #+
  #       # Usamos el nuevo límite automático para el "zoom".
  #       #coord_cartesian(xlim = c(0, limite_automatico/10)) # EN ALGÚN MOMENTO TENDREMOS QUE QUITAR /2
  #       
  #     return(ggplotly(p))
  #       
  #     # --- CASO 2: Otros KPIs ---
  #   } else {
  #     req(rv$datos_cargados$kpis)
  #     
  #     kpi_data <- rv$datos_cargados$kpis %>% 
  #       filter(kpi == selected_kpi, media %in% selected_media)
  #     
  #     if (nrow(kpi_data) == 0) return(NULL)
  #     
  #     max_investment <- max(rv$datos_cargados$curvas$Spend, na.rm = TRUE)
  #     investment_range <- seq(0, max_investment, length.out = 100)
  #     
  #     curve_plot_data <- kpi_data %>%
  #       rowwise() %>%
  #       mutate(curve_func = list(crear_funcion_curva_incremental(potential, speed))) %>%
  #       ungroup() %>%
  #       tidyr::crossing(Inversion = investment_range) %>%
  #       mutate(Valor = map2_dbl(curve_func, Inversion, ~.x(.y))) %>%
  #       select(Medio = media, Inversion, Valor) %>%
  #       arrange(Medio, Inversion)
  #     
  #     baseline <- kpi_data$baseline[1]
  #     
  #     p <- ggplot(curve_plot_data, aes(x = Inversion, y = Valor + baseline, color = Medio, group = Medio)) +
  #       geom_line(linewidth = 1.2) +
  #       labs(title = paste(dic$curvas_ajustadas, "-", selected_kpi), x = "Budget", y = selected_kpi) +
  #       theme_minimal(base_size = 14) +
  #       scale_color_manual(values = rv$paleta_colores_activa) # Usamos la paleta maestra
  #     
  #     if (kpi_data$kpi_type[1] == "Percentage") {
  #       p <- p + scale_y_continuous(labels = scales::percent_format(accuracy = 1))
  #     } else {
  #       p <- p + scale_y_continuous(labels = scales::comma_format(big.mark = ".", decimal.mark = ","))
  #     }
  #     #p
  #     return(ggplotly(p))
  #   }
  # })
  
  
  # ============================================================
  # CAPÍTULO 8. Optimización del Mix de Medios - Incrementos
  # ============================================================
  
  # ---- 8.1 Sliders mín y máx para la optimización ----
  output$sliders_inversion <- renderUI({
    req(rv$ajustes_por_medio())
    canales <- names(rv$ajustes_por_medio())
    inversion_total <- input$nivel_inversion_incrementos
    
    tagList(
      lapply(canales, function(canal) {
        tags$div(
          class = "slider-wrapper",
          tags$div(
            class = "slider-container align-left",
            tags$label(canal, `for` = paste0("rango_inv_", canal)),
            sliderInput(
              inputId = paste0("rango_inv_", canal),
              label = NULL,
              min = 0,
              max = inversion_total,
              value = c(0, inversion_total),
              step = 100,
              width = "85%"
            )
          )
        )
      })
    )
  })
  
 
  # ---- 8.2 Cálculo del mix optimizado (con estimación de curva total) ----
 

   observeEvent(input$calcular_mix_incrementos, {
    req(rv$ajustes_por_medio())
    curvas <- rv$ajustes_por_medio()
    
    strategic_audience_size <- tryCatch({
      as.numeric(rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1])
    }, error = function(e) NA)
    
    if (is.na(strategic_audience_size) || strategic_audience_size <= 0) {
      showNotification(diccionario[[idioma_activo()]]$mensaje_tamano_audiencia_no_disponible, type = "error")
      return(NULL)
    }

withProgress(message = diccionario[[idioma_activo()]]$mensaje_calculando_media_mix_optimo, value = 0, {     
    # Datos incrementales base
    datos_incrementos <- preparar_datos_incrementos(curvas, max_inversion = input$nivel_inversion_incrementos)
    rv$datos_incrementos <- datos_incrementos
    
    canales <- names(curvas)
    limites <- lapply(canales, function(canal) input[[paste0("rango_inv_", canal)]])
    names(limites) <- canales
    limites_min <- sapply(limites, `[[`, 1)
    limites_max <- sapply(limites, `[[`, 2)
    
    if (sum(limites_min) > input$nivel_inversion_incrementos) {
      showNotification(diccionario[[idioma_activo()]]$mensaje_suma_minimos_superior_inversion, type = "error")
      return(NULL)
    }
    
    # Optimización
    withProgress(message = diccionario[[idioma_activo()]]$mensaje_optimizando_presupuesto_por_incrementos, value = 0, {
      resultado_opt <- simular_curva_total_con_limites(
        fit_results = curvas,
        strategic_audience_size = strategic_audience_size,
        presupuesto_total = input$nivel_inversion_incrementos,
        tramo = 100,
        min_inversion = limites_min,
        max_inversion = limites_max
      )
    }) 
    
    rv$resultado_incrementos$diagnostico_incrementos <- simular_incrementos_dinamicos(
      curvas,
      max_inversion = input$nivel_inversion_incrementos,
      tramo = 100,
      strategic_audience_size = strategic_audience_size,
      min_inversion = limites_min,
      max_inversion_por_medio = limites_max
    )
    
    # Tabla resumen
    # ---- Recalcular resumen final a partir de diagnóstico paso a paso ----
    diagnostico <- rv$resultado_incrementos$diagnostico_incrementos
    ultima_fila <- diagnostico[nrow(diagnostico), ]
    
    canales <- names(rv$ajustes_por_medio())
    df_final <- data.frame(
      Canal                = canales,
      Inversion_Final      = sapply(canales, function(c) ultima_fila[[paste0("Inv_", c)]]),
      # Cobertura_Individual = pmin(
      #   sapply(canales, function(c) ultima_fila[[paste0("Cov_", c)]]),
      #   1
      # ),
      stringsAsFactors = FALSE
    )
    
    
    df_final$Cobertura_Individual <- mapply(
      function(canal, inversion) {
        rv$ajustes_por_medio()[[canal]]$fit_curve(inversion)
      },
      df_final$Canal,
      df_final$Inversion_Final
    )
    # Calcular usuarios únicos
    df_final$Usuarios_Unicos <- df_final$Cobertura_Individual * strategic_audience_size
    print("Cobertura individual")
    print(df_final$Cobertura_Individual)
    print("Audiencia estratégica")
    print(strategic_audience_size)
    #round(df_final$Cobertura_Individual * strategic_audience_size)
    
    # 1. Unir CPM Target Estratégico solo UNA VEZ por canal (evita duplicados)
    df_final$CPM_Target_Estrategico <- rv$datos_procesados$CPM_On_Target[
      match(df_final$Canal, rv$datos_procesados$Medio)
    ]
    
    
    # 2. Calcular Impresiones y Frecuencia
    df_final <- df_final %>%
      mutate(
        Impresiones_Estrategicas = ifelse(
          CPM_Target_Estrategico > 0,
          Inversion_Final / CPM_Target_Estrategico * 1000,
          NA_real_
        ),
        Frecuencia_Media = ifelse(
          Usuarios_Unicos > 0,
          Impresiones_Estrategicas / Usuarios_Unicos,
          NA_real_
        ),
        Share_of_Investment = Inversion_Final / input$nivel_inversion_incrementos
      )
    
    # 3. Calcular totales
    inversion_total   <- sum(df_final$Inversion_Final, na.rm = TRUE)
    cobertura_total   <- diagnostico$Cobertura_Total_Sainsbury[nrow(diagnostico)]  #1 - prod(1 - df_final$Cobertura_Individual)
    usuarios_total    <- round(cobertura_total * strategic_audience_size)
    impresiones_total <- sum(df_final$Impresiones_Estrategicas, na.rm = TRUE)
    
    
    cpm_total <- ifelse(
      impresiones_total > 0,
      inversion_total / impresiones_total * 1000,
      NA_real_
    )
    frecuencia_total <- ifelse(
      usuarios_total > 0,
      impresiones_total / usuarios_total,
      NA_real_
    )
    
    
    df_total <- data.frame(
      Canal                    = "TOTAL",
      Inversion_Final          = inversion_total,
      Cobertura_Individual     = cobertura_total,
      Usuarios_Unicos          = usuarios_total,
      CPM_Target_Estrategico   = cpm_total,
      Impresiones_Estrategicas = impresiones_total,
      Frecuencia_Media         = frecuencia_total,
      Share_of_Investment      = 1,
      stringsAsFactors         = FALSE
    )
    
    # 4. Construir la tabla final y guardar
    df_final                                     <- bind_rows(df_final, df_total)
    rv$resultado_incrementos$resumen_iteraciones <- resultado_opt$resumen_iteraciones
    rv$resultado_incrementos$resumen_final       <- df_final
    
    
    # ⚠️ Ajustar y guardar curva total aquí mismo
    df_total_curve <- rv$resultado_incrementos$diagnostico_incrementos %>%
      dplyr::select(Inversion = Total_Inversion, Cobertura = Cobertura_Total_Sainsbury) %>%
      dplyr::arrange(Inversion)
    
    ajuste_total <- tryCatch({
      ajustar_curva(df_total_curve)
    }, error = function(e) {
      showNotification(paste("❌ Error al ajustar la curva total:", e$message), type = "error")
      return(NULL)
    })
    
    if (!is.null(ajuste_total)) {
      rv$resultado_incrementos$datos_total_curve <- df_total_curve
      rv$resultado_incrementos$ajuste_total_curve <- ajuste_total
      rv$resultado_incrementos$resumen_total_curve <- data.frame(
        A = ajuste_total$a,
        B = ajuste_total$b,
        R2 = ajuste_total$metrica_ajuste$R2,
        AIC = ajuste_total$metrica_ajuste$AIC,
        BIC = ajuste_total$metrica_ajuste$BIC,
        RMSE = ajuste_total$metrica_ajuste$RMSE
      )
    }
    
    # 6) Actualizar los cuatro textOutputs
    iso <- idioma_activo()
    tot  <- df_final[df_final$Canal=="TOTAL", ]
    covp <- round(100 * tot$Cobertura_Individual, 1)
    usrp <- formatC(tot$Usuarios_Unicos/1000, big.mark=".", decimal.mark=",")
    impp <- formatC(tot$Impresiones_Estrategicas/1000,
                    format = "f",    # fixed
                    digits = 1,      # 1 decimales
                    big.mark = ".",
                    decimal.mark = ",")
    freq <- round(tot$Frecuencia_Media, 1)
    
    output$lbl_cobertura   <- renderText({ diccionario[[idioma_activo()]]$lbl_cobertura })
    output$val_cobertura   <- renderText({ paste0(covp, " %") })
    output$lbl_usuarios    <- renderText({ diccionario[[idioma_activo()]]$lbl_usuarios_unicos })
    output$val_usuarios    <- renderText({ paste0(usrp, " k") })
    output$lbl_impresiones <- renderText({ diccionario[[idioma_activo()]]$lbl_impresiones_totales })
    output$val_impresiones <- renderText({ paste0(impp, " k")})
    output$lbl_frecuencia  <- renderText({ diccionario[[idioma_activo()]]$lbl_frecuencia_media })
    output$val_frecuencia  <- renderText({ paste0(freq, " ×") })
    
    incProgress(1)
    
    
  })
  

    
    
  # ---- 8.3.b Pie Chart del mix óptimo ----
  output$grafico_pie_mix_incrementos <- renderPlot({
    req(rv$resultado_incrementos$resumen_final)
    idioma <- idioma_activo()
    dic <- diccionario[[idioma]]
    
    df <- rv$resultado_incrementos$resumen_final
    df <- df[df$Canal != "TOTAL" & df$Inversion_Final > 0, ]
    
    df <- df[order(-df$Inversion_Final), ]
    df$Canal <- factor(df$Canal, levels = df$Canal)
    
    total <- sum(df$Inversion_Final, na.rm = TRUE)
    df$Porcentaje <- df$Inversion_Final / total
    
    # 💬 Etiquetas multilínea: Canal + cantidad + %
    df$label <- paste0(
      df$Canal, "\n",
      formatC(df$Inversion_Final, format = "f", digits = 0, big.mark = ".", decimal.mark = ","), " ¤\n",
      sprintf("%.1f%%", 100 * df$Porcentaje)
    )
    
    ggplot(df, aes(x = "", y = Inversion_Final, fill = Canal)) +
      geom_bar(stat = "identity", width = 1, color = "white") +
      coord_polar("y", start = 0) +
      geom_text(
        aes(label = label),
        position = position_stack(vjust = 0.5),
        size = 4.2,
        fontface = "bold",
        #family = "Darker Grotesque",
        color = "white",
        lineheight = 1.2
      ) +
      scale_fill_manual(values = asignar_colores_medios(levels(df$Canal))) +
      theme_void() +
      theme(
        legend.position = "none",
        plot.title = element_text(hjust = 0.5, face = "bold", size = 18)
      ) +
      labs(title = switch(
        idioma,
        ES = "📊 Distribución del Media Mix Óptimo",
        EN = "📊 Optimal Media Mix Distribution",
        IT = "📊 Distribuzione del Mix Ottimale"
      ))
  })
  
  
  # ---- 8.4 Tabla resumen de resultados óptimos ----
  
  output$tabla_resultados_incrementos <- DT::renderDataTable({
    req(rv$resultado_incrementos$resumen_final)
    df <- rv$resultado_incrementos$resumen_final
    df <- df[, ! names(df) %in% c("Reach_On_Target","Reach On Target")]
    
    # 1) Generamos la tabla formateada
    tbl <- formatear_tabla(
      df,
      formato = rv$formato_detectado,
      idioma  = idioma_activo()
    )
    
    # 2) Ajustamos las opciones de scroll, paginado y lengthMenu
    tbl$x$options$scrollX    <- TRUE
    tbl$x$options$scrollY    <- "400px"
    tbl$x$options$autoWidth  <- TRUE
    tbl$x$options$dom        <- "lfrtip"                             # l = lengthMenu, f = filter, r = processing, t = table, i = info, p = paging
    tbl$x$options$lengthMenu <- list(c(5, 10, 20, -1), c("5","10","20","Todo"))
    tbl$x$options$pageLength <- 10
    
    # 3) Devolvemos el widget ya personalizado
    tbl
    
  })
  
  incProgress(1, detail = "¡Listo!")
}) # end withProgress
  
  # ---- 8.5 Curva de cobertura total e individuales ----
  output$grafico_incrementos <- renderPlot({
    req(rv$resultado_incrementos$diagnostico_incrementos)
    req(rv$ajustes_por_medio())
    idioma <- idioma_activo()
    
    df_sim <- rv$resultado_incrementos$diagnostico_incrementos
    
    if (nrow(df_sim) >= 5) {
      df_total <- df_sim %>%
        mutate(Inversion = Total_Inversion, Cobertura = Cobertura_Total_Salisbury) %>%
        select(Inversion, Cobertura)
      
      ajuste_total <- ajustar_curva(df_total)
      curva_total <- ajuste_total$fit_curve
      df_suavizada <- data.frame(
        Inversion = seq(min(df_total$Inversion), max(df_total$Inversion), length.out = 100)
      )
      df_suavizada$Cobertura <- curva_total(df_suavizada$Inversion)
      
      df_suavizada <- rbind(
        data.frame(Inversion = 0, Cobertura = 0),
        df_suavizada[df_suavizada$Inversion > 0, ]
      )
      
    } else {
      curva_total <- NULL
      df_suavizada <- NULL
    }
    
    p <- ggplot() +
      labs(
        x = diccionario[[idioma_activo()]]$grafico_curvas_eje_x_inversion,
        y = diccionario[[idioma_activo()]]$grafico_curvas_eje_x_reach,
        title = diccionario[[idioma]]$curva_cobertura_total
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
        axis.title = element_text(size = 13),
        axis.text = element_text(size = 12)
      )
    
    if (!is.null(df_suavizada)) {
      p <- p +
        geom_line(data = df_suavizada, aes(x = Inversion, y = Cobertura),
                  size = 1.5, color = "black")
    }
    
    if (input$incluir_curvas_medios_incrementos && !is.null(rv$ajustes_por_medio)) {
      canales <- names(rv$ajustes_por_medio())
      x_vals <- seq(0, max(df_sim$Total_Inversion, na.rm = TRUE), length.out = 100)
      df_medios <- do.call(rbind, lapply(canales, function(canal) {
        data.frame(
          Inversion = x_vals,
          Cobertura = rv$ajustes_por_medio()[[canal]]$fit_curve(x_vals),
          Canal = canal
        )
      }))
      p <- p +
        geom_line(data = df_medios, aes(x = Inversion, y = Cobertura, color = Canal), size = 1.2) +
        scale_color_manual(values = asignar_colores_medios(unique(df_medios$Canal)))
    }
    
    return(p)
  })
  
  
  # ---- 8.6 Tablas resumen Optimización ----
  # ---- 8.6.1 Tabla de iteraciones completas (versión extendida con diagnóstico completo) ----
  
  output$tabla_incrementos <- DT::renderDataTable({
    req(rv$resultado_incrementos$diagnostico_incrementos)
    
    # 1. Obtenemos los datos y el idioma activo
    df <- rv$resultado_incrementos$diagnostico_incrementos
    idioma <- idioma_activo()
    
    # 2. Creamos la tabla con las traducciones
    tbl <- formatear_tabla(
      df,
      formato = rv$formato_detectado,
      idioma = idioma
    )
    
    # 3. Obtenemos los nombres de las columnas YA TRADUCIDOS para aplicar el estilo
    traducciones <- diccionario[[idioma]]$nombres_columnas_indicadores
    nombres_originales <- names(df)
    
    # Usamos un truco para obtener los nombres que realmente tiene la tabla en la UI
    nombres_traducidos <- sapply(nombres_originales, function(nombre) {
      if (nombre %in% names(traducciones)) {
        return(traducciones[[nombre]])
      } else {
        return(nombre)
      }
    }, USE.NAMES = FALSE)
    
    # 4. Aplicamos el estilo usando los nombres de columna correctos (traducidos)
    tbl %>%
      DT::formatStyle(
        columns = nombres_traducidos,
        fontSize = '90%'
      )
  })

  # ============================================================
  # CAPÍTULO 9. Exportación de resultados
  # ============================================================
  
  # ---- 9.1 Exportar verificación Target (curvas por medio) ----
  output$exportar_verificacion_target_btn <- downloadHandler(
    filename = function() {
      nombre_proyecto <- isolate(rv$nombre_proyecto())
      if (is.null(nombre_proyecto) || nombre_proyecto == "") nombre_proyecto <- "Project"
      paste0(strftime(Sys.time(), "%Y%m%d - %H%M"),
             " Compass 2_0 (", nombre_proyecto, ") Data Media Curves.xlsx")
    },
    content = function(file) {
      req(rv$datos_procesados)
      req(rv$datos_cargados)
      req(input$medio_calculos)
      
      medio <- isolate(input$medio_calculos)
      df_proc <- rv$datos_procesados
      strategic_audience_size <- rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1]
      
      if (is.null(medio) || medio == "") {
        showNotification(diccionario[[idioma_activo()]]$error_selecciona_almenos_unmedio, type = "error")
        return(NULL)
      }
      
      df_export <- tryCatch({
        obtener_tabla_verificacion_target(
          df_proc = df_proc,
          medio = medio,
          strategic_audience_size = strategic_audience_size
        )
      }, error = function(e) {
        showNotification(paste(diccionario[[idioma_activo()]]$error_generar_tabla, e$message), type = "error")
        return(NULL)
      })
      
      if (is.null(df_export)) return(NULL)
      
      exportar_resultados_excel(
        list(Verificación_Target = df_export),
        file = file,
        formato = rv$formato_detectado,
        idioma = idioma_activo()
      )
    }
  )
  
  
  # ---- 9.2 Exportar resultados completos del Mix Óptimo
  output$export_results_incrementos_btn <- downloadHandler(
    filename = function() {
      nombre_proyecto <- isolate(rv$nombre_proyecto())
      if (is.null(nombre_proyecto) || nombre_proyecto == "") nombre_proyecto <- "No_name_project"
      paste0(strftime(Sys.time(), "%Y%m%d - %H%M"),
             " Compass 2_0 (", nombre_proyecto, ") Reach - Media Mix Optimization.xlsx")
    },
    content = function(file) {
      idioma <- idioma_activo()
      formato <- rv$formato_detectado
      
      lista <- list(
        Setup = rv$datos_cargados$setup %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        Indicadores = rv$datos_cargados$indicadores %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        Curvas = rv$datos_cargados$curvas %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        Datos_Base_Curvas = rv$datos_incrementos %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        #Resumen_Final = rv$resultado_incrementos$resumen_final %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        Resumen_Final = {
          df <- rv$resultado_incrementos$resumen_final
          if (!is.null(df) && "Reach_On_Target" %in% names(df)) {
            df <- df[, !(names(df) %in% c("Reach_On_Target", "Reach On Target"))]
          }
          df %||% data.frame(Mensaje = mensaje_no_datos[[idioma]])
        },
        Curva_Total_Simulada = rv$resultado_incrementos$diagnostico_incrementos %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        Resumen_Curva_Total = rv$resultado_incrementos$resumen_total_curve %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        `Paso a paso - Optimización` = rv$resultado_incrementos$diagnostico_incrementos %||% data.frame(Mensaje = mensaje_no_datos[[idioma]]),
        `Auditoría y contenido` = data.frame(`📘 Contenido` = diccionario$readme_export[[idioma]])
      )
      
      exportar_resultados_excel(lista, file, formato = formato, idioma = idioma)
    }
  )
  
  
  # ===================================================================================
  # ---- CAPÍTULO 12. LÓGICA COMPLETA PARA "KPIs - MEDIA MIX ÓPTIMO" ----
  # ===================================================================================
  
  # ---- 12.1. Almacenamiento Reactivo ----
  rv_kpi <- reactiveValues(
    resultados_individuales = NULL 
  )
  
  # ---- 12.2. Renderizado de la Interfaz Dinámica (Títulos y Controles) ----
  output$tab_kpis_mix_optimo <- renderText({diccionario[[idioma_activo()]]$tab_kpis_mix_optimo})
  output$kpi_box_title_config_ui <- renderText({ diccionario[[idioma_activo()]]$kpi_box_title_config })
  output$kpi_box_title_ponderacion_ui <- renderText({ diccionario[[idioma_activo()]]$kpi_box_title_ponderacion })
  output$kpi_box_title_resultados_ui <- renderText({ diccionario[[idioma_activo()]]$kpi_box_title_resultados })
  output$kpi_box_title_resumen_indicador_ui <- renderText({ diccionario[[idioma_activo()]]$kpi_box_title_resumen_indicador_ui })
  output$kpi_label_reach_ui <- renderText({ diccionario[[idioma_activo()]]$kpi_label_reach })
  
  # ---- Renderizado de la Tabla de Verificación de KPIs ----
  output$titulo_box_kpis_cargados <- renderText({
    req(diccionario, idioma_activo())
    diccionario[[idioma_activo()]]$titulo_box_kpis_cargados
  })
  
  output$tabla_kpis_cargados <- DT::renderDataTable({
    req(rv$datos_cargados$kpis)
    formatear_tabla(
      rv$datos_cargados$kpis,
      formato = rv$formato_detectado,
      idioma = idioma_activo()
    )
  })
  
  # ---- Renderizado de la ponderación ----
  output$ponderacion_kpis_dinamicas_ui <- renderUI({
    
    cat("--- DEBUG: Iniciando renderUI para ponderadores ---\n")
    
    # 1. La lista de KPIs siempre incluirá "Reach"
    opciones_kpi <- c("Reach")
    
    # 2. Si hay datos cargados, se añaden los KPIs del archivo
    if (!is.null(rv$datos_cargados$kpis)) {
      kpis_del_archivo <- unique(rv$datos_cargados$kpis$kpi)
      kpis_dinamicos <- kpis_del_archivo[!kpis_del_archivo %in% "Reach"]
      opciones_kpi <- c(opciones_kpi, kpis_dinamicos)
    }
    
    cat("-> KPIs a renderizar en la UI:", paste(opciones_kpi, collapse = ", "), "\n")
    
    # 3. Dibujar un input para cada KPI
    lapply(opciones_kpi, function(kpi) {
      kpi_id <- janitor::make_clean_names(kpi)
      
      # El valor del input se lee del almacén reactivo.
      # Si no existe, se usa un valor por defecto (100 para Reach, 0 para los demás).
      valor_actual <- rv$ponderadores_kpi[[kpi_id]] %||% ifelse(kpi == "Reach", 100, 0)
      
      cat(sprintf("   -> Creando input para '%s' con valor: %s\n", kpi, valor_actual))
      
      column(
        width = 4,
        numericInput(
          inputId = paste0("pond_", kpi_id),
          label = strong(kpi),
          value = valor_actual,
          min = 0, max = 100, step = 5, width = "95%"
        )
      )
    })
  })
  
  # ---- Renderizado de los filtros de inversión (Cajas Numéricas) ----
  output$filtros_inversion_kpi_ui <- renderUI({
    # Requiere que los datos de los medios ya estén cargados
    req(rv$ajustes_por_medio(), rv$datos_cargados$kpis)
    dic <- diccionario[[idioma_activo()]]
    
    # 1. Obtenemos una lista única y ordenada de TODOS los canales
    todos_los_canales <- sort(unique(c(names(rv$ajustes_por_medio()), rv$datos_cargados$kpis$media)))
    
    # 2. El valor máximo para los inputs será el presupuesto total de la pestaña
    presupuesto_max_total <- input$presupuesto_kpi
    
    # 3. Usamos lapply para crear una fila de inputs para cada canal
    lapply(todos_los_canales, function(canal) {
      
      # IDs únicos y predecibles para cada input
      id_min <- paste0("min_inv_kpi_", make.names(canal))
      id_max <- paste0("max_inv_kpi_", make.names(canal))
      
      # Creamos la fila que contiene la etiqueta y las dos cajas numéricas
      fluidRow(
        column(width = 4, 
               tags$label(strong(canal), `for` = id_min, style = "line-height: 2.2;")
        ),
        column(width = 4,
               numericInput(
                 inputId = id_min,
                 label = dic$label_minimo,
                 value = 0, # Por defecto, 0
                 min = 0,
                 max = presupuesto_max_total
               )
        ),
        column(width = 4,
               numericInput(
                 inputId = id_max,
                 label = dic$label_maximo,
                 value = presupuesto_max_total, # Por defecto, el presupuesto total
                 min = 0,
                 max = presupuesto_max_total
               )
        )
      )
    })
  })
  outputOptions(output, "filtros_inversion_kpi_ui", suspendWhenHidden = FALSE)
  
  # ---- Implementación lógica botón Rescalar (tiene que sumar 100) 
  observeEvent(input$rescalar_pesos, {
    cat("\n--- DEBUG: Clic en 'rescalar_pesos' (forzando reactividad) ---\n")
    
    # Usamos isolate() para leer los inputs sin crear una dependencia directa
    isolate({
      kpis_activos <- c("Reach")
      if (!is.null(rv$datos_cargados$kpis)) {
        kpis_dinamicos <- unique(rv$datos_cargados$kpis$kpi)
        kpis_dinamicos <- kpis_dinamicos[!kpis_dinamicos %in% "Reach"]
        kpis_activos <- c(kpis_activos, kpis_dinamicos)
      }
      ids_kpis <- janitor::make_clean_names(kpis_activos)
      
      valores_actuales <- sapply(ids_kpis, function(id) {
        input[[paste0("pond_", id)]] %||% 0
      })
      
      suma_total <- sum(valores_actuales, na.rm = TRUE)
    }) # Fin de isolate
    
    if (suma_total > 0) {
      cat("-> Re-escalando y actualizando el almacén 'rv$ponderadores_kpi'...\n")
      for (kpi_id in ids_kpis) {
        rv$ponderadores_kpi[[kpi_id]] <- round((valores_actuales[kpi_id] / suma_total) * 100, 1)
      }
      showNotification(diccionario[[idioma_activo()]]$mensaje_pesos_reescalados, type = "message")
    } else {
      # ... (lógica para suma cero) ...
      n_kpis <- length(ids_kpis)
      if (n_kpis > 0) {
        valor_equitativo <- round(100 / n_kpis, 1)
        for (kpi_id in ids_kpis) {
          rv$ponderadores_kpi[[kpi_id]] <- valor_equitativo
        }
        showNotification(diccionario[[idioma_activo()]]$mensaje_ponderacion_iniciada, type = "message")
      }
    }
  })
  
  
  
  ## ---- Comenzamos el proceso de cálculo ----   
  # ===================================================================================
  # ---- CAPÍTULO 12. LÓGICA KPIs (VERSIÓN FINAL CON TRAZABILIDAD) ----
  # ===================================================================================
  
  # ---- 12.3. Lógica del Botón Principal ("Manager") ----
  observeEvent(input$calcular_mix_optimo_global, {
    
    # --- FASE 0: INICIO DEL PROCESO ---
    cat("\n\n===========================================================\n")
    cat(sprintf("--- 🔵 INICIO DEL PROCESO (%s) ---\n", Sys.time()))
    cat("===========================================================\n")
    
    # --- FASE 1: VALIDACIONES Y RECOLECCIÓN DE DATOS ---
    req(rv$datos_cargados$kpis, input$presupuesto_kpi > 0, rv$ajustes_por_medio())
    cat("✅ PASO 1: Validaciones iniciales superadas.\n")
    
    # <-- AÑADIR ESTA LLAMADA AL LOG
    log_activity(
      user = rv$credenciales$usuario,
      session_token = session$token,
      event = "ANALYSIS_RUN_OPTIMIZATION",
      details = paste0("Budget: ", input$presupuesto_kpi),
      pais = rv$credenciales$pais,
      compania = rv$credenciales$compania
    )
    # --- FIN DEL CAMBIO ---
    
    
    # ✅ --- CREACIÓN DE LA PALETA DE COLORES FIJA ---
    # Se recogen todos los medios posibles de todas las fuentes de datos.
    medios_reach <- names(rv$ajustes_por_medio())
    medios_kpis <- unique(rv$datos_cargados$kpis$media)
    todos_los_medios <- unique(c(medios_reach, medios_kpis))
    
    # Se genera la paleta maestra y se guarda en un reactive value.
    # Esta paleta se usará en TODOS los gráficos de esta sesión.
    rv$paleta_colores_activa <- asignar_colores_medios(todos_los_medios)
    cat("🎨 Paleta de colores maestra creada y guardada para la sesión.\n")
    # ----------------------------------------------------
    
    
    
    rv_kpi$resultados_finales <- list()
    
    todos_los_canales <- sort(unique(c(names(rv$ajustes_por_medio()), rv$datos_cargados$kpis$media)))
    min_inv <- sapply(todos_los_canales, function(c) input[[paste0("min_inv_kpi_", make.names(c))]] %||% 0)
    max_inv <- sapply(todos_los_canales, function(c) input[[paste0("max_inv_kpi_", make.names(c))]] %||% input$presupuesto_kpi)
    
    cat("✅ PASO 2: Filtros de inversión leídos.\n")
    cat(" -> Presupuesto Total:", format(input$presupuesto_kpi, big.mark=","), "¤\n")
    
    if (sum(min_inv, na.rm = TRUE) > input$presupuesto_kpi) {
      showNotification("Error: La suma de inversiones mínimas supera el presupuesto.", type = "error"); return(NULL)
    }
    
    kpis_a_procesar <- c("Reach", unique(rv$datos_cargados$kpis$kpi))
    cat("✅ PASO 3: KPIs a procesar en esta ejecución:\n"); print(kpis_a_procesar)
    
    resultados_completos <- list()
    
    # --- FASE 2: PROCESO DE OPTIMIZACIÓN EN BUCLE ---
    # withProgress(message = diccionario[[idioma_activo()]]$mensaje_optimizando_kpis, value = 0, {
    #   
    #   for (i in seq_along(kpis_a_procesar)) {
    #     kpi_actual <- kpis_a_procesar[i]
    #     setProgress(value = i / length(kpis_a_procesar), detail = paste("Processing:", kpi_actual))
    #     
    #     cat("\n----------------------------------------------------------\n")
    #     cat(sprintf("--- 🔄 Procesando KPI: '%s' ---\n", kpi_actual))
    #     
    #     resultado_final <- NULL
    #     
    #     if (kpi_actual == "Reach") {
    #       cat("  -> Ruta de cálculo: REACH (caso especial)\n")
    #       
    #       # --- Lógica para Reach ---
    #       canales_reach <- names(rv$ajustes_por_medio())
    #       min_inv_reach <- min_inv[canales_reach]; max_inv_reach <- max_inv[canales_reach]
    #       
    #       cat("    -> Llamando al motor 'simular_curva_total_con_limites'...\n")
    #       resultado_bruto <- simular_curva_total_con_limites(
    #         fit_results = rv$ajustes_por_medio(),
    #         strategic_audience_size = as.numeric(rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1]),
    #         presupuesto_total = input$presupuesto_kpi,
    #         tramo = 100,
    # 
    #         # min_inversion = min_inv_reach,
    #         # max_inversion = max_inv_reach
    #       )
    #       
    #       cat("    -> Salida de 'simular_curva_total_con_limites' (raw_results):\n"); str(resultado_bruto, max.level = 1); print(head(resultado_bruto$resumen_final))
    #       
    #       cat("    -> Llamando a 'generar_tabla_resumen_reach' para formatear la tabla...\n")
    #       tabla_final <- generar_tabla_resumen_reach(
    #         reach_opt_results = resultado_bruto,
    #         datos_procesados = rv$datos_procesados,
    #         datos_setup = rv$datos_cargados$setup
    #       )
    #       
    #       resultado_final <- list(df_final = tabla_final, raw_results = resultado_bruto, tipo = "Percentage", baseline = 0, curvas = lapply(rv$ajustes_por_medio(), function(x) x$fit_curve))
    #       
    #     } else {
    #       cat("  -> Ruta de cálculo: KPI Genérico\n")
    #       
    #       # --- Lógica para el resto de KPIs ---
    #       cat(sprintf("    -> Llamando al worker 'optimizar_y_formatear_kpi' para '%s'...\n", kpi_actual))
    #       resultado_final <- optimizar_y_formatear_kpi(
    #         kpi_a_optimizar = kpi_actual, df_kpis_completo = rv$datos_cargados$kpis,
    #         presupuesto = input$presupuesto_kpi, min_inv = min_inv, max_inv = max_inv)
    #     }
    #     
    #     # --- VERIFICACIÓN DE LA SALIDA DE CADA KPI ---
    #     cat("\n  -- Verificando objeto de resultado final para:", kpi_actual, "--\n")
    #     if (!is.null(resultado_final) && "df_final" %in% names(resultado_final)) {
    #       cat("  --> ✅ ¡Éxito! Objeto de resultado generado. Imprimiendo tabla final:\n\n")
    #       print(resultado_final$df_final)
    #     } else {
    #       cat(sprintf("  --> ❌ ADVERTENCIA: No se ha generado ninguna tabla para '%s'.\n", kpi_actual))
    #     }
    #     
    #     if (!is.null(resultado_final)) {
    #       resultados_completos[[kpi_actual]] <- resultado_final
    #     }
    #   } # Fin del bucle
    # })
    
    # --- FASE 3: ALMACENAMIENTO FINAL ---
    rv_kpi$resultados_finales <- resultados_completos
    cat("\n===========================================================\n")
    cat("--- ✅ PROCESO FINALIZADO. Resultados guardados. ---\n")
    cat("===========================================================\n\n")
    showNotification(diccionario[[idioma_activo()]]$mensaje_analisis_optimización_completado, type = "message")
    
    
    ##############################
    # HASTA AQUÍ TODO BIEN. IMPLEMENTAMOS OPTIMIZACIÓN PONDERADA
    #############################    
   
    
    cat("\n\n===========================================================\n")
    cat(sprintf("--- 🔵 INICIO DEL PROCESO GLOBAL (%s) ---\n", Sys.time()))
    cat("===========================================================\n")
    
    # --- FASE 1: VALIDACIONES Y RECOLECCIÓN DE DATOS ---
    req(
      rv$datos_cargados$kpis, 
      input$presupuesto_kpi > 0, 
      rv$ajustes_por_medio()
    )
    cat("-> Validación de datos iniciales: OK.\n")
    
    # Recolección de pesos
    kpis_activos <- c("Reach", unique(rv$datos_cargados$kpis$kpi))
    valores_pesos <- sapply(janitor::make_clean_names(kpis_activos), function(id) input[[paste0("pond_", id)]] %||% 0)
    names(valores_pesos) <- kpis_activos
    
    if (abs(sum(valores_pesos, na.rm = TRUE) - 100) > 0.1) {
      showNotification("Cálculo ponderado omitido: la suma de los pesos debe ser 100%.", type = "warning", duration = 8)
      return()
    }
    
    # Recolección de canales (MÉTODO ROBUSTO Y ÚNICO)
    cat("-> Recolectando lista de canales activos...\n")
    nombres_canales_reach <- sapply(rv$ajustes_por_medio(), function(x) x$channel)
    nombres_canales_kpis <- unique(rv$datos_cargados$kpis$media)
    canales_activos <- sort(unique(na.omit(c(nombres_canales_reach, nombres_canales_kpis))))
    cat("-> Canales para la optimización:\n"); print(canales_activos)
    
    # Recolección de filtros de inversión
    min_inv <- setNames(sapply(canales_activos, function(c) input[[paste0("min_inv_kpi_", make.names(c))]] %||% 0), canales_activos)
    max_inv <- setNames(sapply(canales_activos, function(c) input[[paste0("max_inv_kpi_", make.names(c))]] %||% input$presupuesto_kpi), canales_activos)
    
    # --- FASE 2: PREPARACIÓN DE DATOS PARA EL OPTIMIZADOR ---
    cat("-> Preparando estructuras de datos para el optimizador...\n")
    
    # Preparar curvas y parámetros (se hace solo una vez)
    curvas_unificadas <- preparar_curvas_unificadas(rv$ajustes_por_medio(), rv$datos_cargados$kpis)
    parametros_kpi <- rv$datos_cargados$kpis %>%
      dplyr::group_by(kpi) %>%
      dplyr::summarise(
        kpi_type = first(kpi_type),
        baseline = first(baseline), 
        potential_total = sum(potential, na.rm=TRUE),
        .groups = 'drop'
      )
    
    # --- FASE 3: EJECUCIÓN DEL PIPELINE DE OPTIMIZACIÓN ---
    cat("-> Creando motor de puntuación...\n")
    funcion_puntuacion <- crear_motor_puntuacion(curvas_unificadas, parametros_kpi, valores_pesos / 100)
    
    cat("-> Ejecutando optimización incremental...\n")
    resultado_base <- NULL
    
    # --- NUEVO: Cálculo del tramo dinámico ---
    # Dividimos el presupuesto en 250 pasos para un buen equilibrio velocidad/precisión.
    # Usamos max() para poner un suelo y evitar tramos demasiado pequeños.
    tramo_dinamico <- max(1000, round(input$presupuesto_kpi / 250))
    
    withProgress(message = diccionario[[idioma_activo()]]$mensaje_calculando_mix_optimo, value = 0.5, {
      
      
      resultado_base <- ejecutar_optimizacion_incremental(
        canales_a_optimizar = canales_activos,
        funcion_puntuacion = funcion_puntuacion,
        presupuesto_total = input$presupuesto_kpi,
        min_inversion = min_inv,
        max_inversion = max_inv,
        tramo = tramo_dinamico # <- AÑADIDO
      )
    })
    req(resultado_base)
    cat("-> Resultado base del optimizador:\n"); print(resultado_base)
    
    # --- FASE 4: POST-PROCESAMIENTO Y GUARDADO ---
    cat("-> Post-procesamiento de resultados finales...\n")
    
    # (Esta es la lógica de post-procesamiento que ya teníamos, ahora funcionará correctamente)
    cpm_lookup <- rv$datos_procesados %>% distinct(Medio, .keep_all = TRUE) %>% select(Medio, CPM_On_Target)
    df_final <- resultado_base %>% left_join(cpm_lookup, by = c("Canal" = "Medio"))
    
    for(kpi_name in names(curvas_unificadas)) {
      df_final[[kpi_name]] <- sapply(df_final$Canal, function(canal) {
        if (!is.null(curvas_unificadas[[kpi_name]][[canal]]) && is.function(curvas_unificadas[[kpi_name]][[canal]]$fit_curve)) {
          return(curvas_unificadas[[kpi_name]][[canal]]$fit_curve(df_final$Inversion_Final[df_final$Canal == canal]))
        }
        return(0)
      })
    }
    if("Reach" %in% names(df_final)) {
      df_final <- df_final %>% rename(Cobertura_Individual = Reach)
    }
    
    df_final <- df_final %>%
      mutate(
        Usuarios_Unicos = Cobertura_Individual * as.numeric(rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1]),
        Impresiones = ifelse(!is.na(CPM_On_Target) & CPM_On_Target > 0, Inversion_Final / CPM_On_Target * 1000, 0),
        Frecuencia = ifelse(Usuarios_Unicos > 0, Impresiones / Usuarios_Unicos, 0),
        Share_of_Investment = Inversion_Final/input$presupuesto_kpi #ifelse(input$presupuesto_kpi > 0, Inversion_Final / input$presupuesto_kpi*100, 0)
      )
    # ------------------------------------------------------------------
    # ➊  Añadimos fila Baseline para todos los KPI (Reach sin baseline)
    # ------------------------------------------------------------------
    baseline_row <- tibble(
      Canal                = "Baseline",
      Inversion_Final      = NA_real_,
      Cobertura_Individual = NA_real_,
      Usuarios_Unicos      = NA_real_,
      Impresiones          = NA_real_,
      Frecuencia           = NA_real_,
      Share_of_Investment  = NA_real_
    )
    
    # Recuperamos la lista de KPI presentes en el template
    kpis_en_template <- unique(rv$datos_cargados$kpis$kpi)
    
    # Para cada KPI ≠ Reach añadimos su baseline (si falta, 0)
    for (kpi in kpis_en_template) {
      base_val <- (parametros_kpi %>%
                     filter(kpi == !!kpi) %>%
                     pull(baseline))[1] %||% 0
      baseline_row[[kpi]] <- base_val
    }
    
    # Insertamos la fila Baseline al principio del data-frame
    df_final <- bind_rows(baseline_row, df_final)
    #### hasta aquí......
    
    
    total_inversion <- sum(df_final$Inversion_Final, na.rm=TRUE)
    total_reach <- 1 - prod(1 - df_final$Cobertura_Individual, na.rm = TRUE)
    total_usuarios <- total_reach * as.numeric(rv$datos_cargados$setup$Tamaño_Audiencia_Estratégica[1])
    total_impresiones <- sum(df_final$Impresiones, na.rm=TRUE)
    total_frecuencia <- ifelse(total_usuarios > 0, total_impresiones / total_usuarios, 0)
    
    fila_total <- tibble(Canal = "TOTAL", Inversion_Final = total_inversion, Cobertura_Individual = total_reach, Usuarios_Unicos = total_usuarios, Impresiones = total_impresiones, Frecuencia = total_frecuencia, Share_of_Investment = 1.0)
    
    kpis_en_template <- unique(rv$datos_cargados$kpis$kpi)
    
    
    for (kpi in kpis_en_template) {
      if (!is.null(df_final[[kpi]])) {
        
        # 1. Obtenemos el tipo de KPI para decidir cómo agregarlo
        tipo_kpi <- (parametros_kpi %>% filter(kpi == !!kpi) %>% pull(kpi_type))[1] %||% "Business"
        
        # 2. Extraemos los valores de los canales (excluyendo Baseline y TOTAL)
        valores_canales <- df_final %>%
          filter(!Canal %in% c("Baseline", "TOTAL")) %>%
          pull(!!sym(kpi))
        
        # 3. Aplicamos la fórmula de agregación correcta según el tipo de KPI
        valor_agregado_incremental <- if (tipo_kpi %in% c("Percentage", "Brand Health", "Influence")) {
          
          # Para Influence, los valores vienen en absoluto, hay que normalizarlos ANTES de Sainsbury
          valores_normalizados <- if (tipo_kpi == "Influence") {
            valores_canales / 10000
          } else {
            valores_canales # Los porcentajes ya están normalizados (0-1)
          }
          
          # Aplicamos Sainsbury a los valores ya normalizados
          resultado_agregado_normalizado <- 1 - prod(1 - valores_normalizados, na.rm = TRUE)
          
          # --- INICIO DEL CAMBIO ---
          # "Desnormalizamos" el resultado si es un Score para llevarlo a su escala real
          if (tipo_kpi == "Influence") {
            resultado_agregado_normalizado * 10000
          } else {
            resultado_agregado_normalizado # Devolvemos el porcentaje (0-1)
          }
          # --- FIN DEL CAMBIO ---
          
        } else {
          # Lógica ADITIVA (Suma) para KPIs de negocio
          sum(valores_canales, na.rm = TRUE)
        }
        
        # Añadimos el baseline una única vez al valor ya agregado correctamente
        base_val <- (parametros_kpi %>%
                       filter(kpi == !!kpi) %>%
                       pull(baseline))[1] %||% 0
        fila_total[[kpi]] <- valor_agregado_incremental + base_val
      }
    }
    
    
    df_final_completo <- bind_rows(df_final, fila_total)
    
    # Guardar el resultado final en el reactiveValue para que la UI lo dibuje
    rv_kpi$resultados_ponderados <- df_final_completo
    
    cat("-> Tabla de resultados finales completa guardada.\n")
    print(df_final_completo)
    
    cat("--- 🔵 FIN DEL PROCESO GLOBAL COMPLETO ---\n\n")
  })
    



  # =========================================================================
  # --- SECCIÓN DE RENDERIZADO PARA LOS RESULTADOS PONDERADOS ---
  # He movido y corregido esta sección para que sea más clara
  # =========================================================================
  
  # Renderizado de la tabla principal de resultados PONDERADOS
  # CORRECCIÓN: El ID ahora es 'tabla_resultado_ponderado' para coincidir con la UI
  output$tabla_resultado_ponderado <- DT::renderDataTable({
    req(rv_kpi$resultados_ponderados)
    cat("--- [TRACE] Renderizando 'tabla_resultado_ponderado' ---\n")
    
    # Seleccionamos las columnas que no sean todo NA y quitamos el CPM que no es relevante aquí
    df_mostrar <- rv_kpi$resultados_ponderados %>%
      select_if(~!all(is.na(.))) %>%
      select(-any_of("CPM_On_Target"))
    
    # Usamos la función de formateo genérica
    formatear_tabla(df_mostrar, formato = rv$formato_detectado, idioma = idioma_activo())
  })
  
  
  output$pie_chart_ponderado <- renderPlot({
    req(rv_kpi$resultados_ponderados)
    dic <- diccionario[[idioma_activo()]]
    cat("--- [TRACE] Renderizando 'pie_chart_ponderado' ---\n")
    
    df_pie <- rv_kpi$resultados_ponderados %>%
      filter(Canal != "TOTAL", Inversion_Final > 0)
    
    if(nrow(df_pie) == 0) {
      return(ggplot() + labs(title = "Sin inversión para mostrar") + theme_void())
    }
    
    # Lógica del gráfico (ordenar, etiquetas, etc.)
    cfg <- if (idioma_activo() == "EN") list(dec = ".", thou = ",") else list(dec = ",", thou = ".") # <-- Añade esta línea
    df_pie <- df_pie[order(-df_pie$Inversion_Final), ]
    df_pie$Canal <- factor(df_pie$Canal, levels = df_pie$Canal)
    df_pie$label <- paste0(df_pie$Canal, "\n",
                           formatC(df_pie$Inversion_Final, format="f", digits=0, big.mark = cfg$thou), " ¤\n",
                           scales::percent(df_pie$Share_of_Investment, accuracy = 0.1, 
                                           big.mark = cfg$thou, decimal.mark = cfg$dec))
    
    ggplot(df_pie, aes(x = "", y = Inversion_Final, fill = Canal)) +
      geom_bar(stat = "identity", width = 1, color = "white") +
      coord_polar("y", start = 0) +
      geom_text(aes(label = label),
                position = position_stack(vjust = 0.5), color = "white",
                size = 4, fontface = "bold") + #, family = "Darker Grotesque") +
      # ✅ CAMBIO CLAVE: Usar la paleta fija guardada en rv$paleta_colores_activa
      scale_fill_manual(values = rv$paleta_colores_activa) +
      theme_void() +
      theme(legend.position = "none",
            plot.title = element_text(hjust = 0.5, face = "bold", size = 16, family = "Darker Grotesque")) +
      labs(title = dic$titulo_grafico_ponderado)
  }, bg = "transparent") # Fondo transparente para integrarse mejor
  
  
  # Renderizado de las Cajas de Resumen (ValueBox) para el resultado PONDERADO

  output$kpi_summary_value_boxes_ui <- renderUI({
    req(rv_kpi$resultados_ponderados)
    dic <- diccionario[[idioma_activo()]]
    cat("--- [TRACE] Renderizando cajas de resumen centradas y con espaciado. ---\n")
    
    totales <- rv_kpi$resultados_ponderados %>% filter(Canal == "TOTAL")
    if(nrow(totales) == 0) return(NULL)
    
    # ====================================================================
    # 1. Función auxiliar para crear las cajas de resumen.
    #    Ya no devuelve un column(), sino directamente el div con estilo.
    # ====================================================================

    # ─────────────────────────────────────────────────────────────
    # 0 · Helpers de formato  (en-US: 1,234.5)
    # ─────────────────────────────────────────────────────────────
    cfg <- if (idioma_activo() == "EN") list(dec = ".", thou = ",") else list(dec = ",", thou = ".")
    fmt_int <- function(x)         scales::comma(round(x),         big.mark = cfg$thou, decimal.mark = cfg$dec)
    fmt_k   <- function(x) paste0( scales::comma(round(x/1e3, 1),  big.mark = cfg$thou, decimal.mark = cfg$dec), " K")
    fmt_m   <- function(x) paste0( scales::comma(round(x/1e6, 1),  big.mark = cfg$thou, decimal.mark = cfg$dec), " M")
    fmt_pct <- function(x)         scales::percent(x, accuracy = 0.1, big.mark = cfg$thou, decimal.mark = cfg$dec)
    fmt_score <- function(x) scales::comma(x, accuracy = 0.1, big.mark = cfg$thou, decimal.mark = cfg$dec)    
    # ─────────────────────────────────────────────────────────────
    # 1 · Constructor de la caja KPI (resumen)
    # ─────────────────────────────────────────────────────────────
    crear_caja_resumen_kpi <- function(valor, subtitulo) {
      tags$div(
        class  = "shadow-box centered box-mix-opt",
        style  = "width:220px;height:110px;padding:15px;",
        tags$h4(subtitulo,
                style = "font-size:15px;font-weight:500;margin-top:0;"),
        tags$h4(valor,
                style = "font-weight:700;font-size:24px;margin-top:5px;")
      )
    }
    
    # ─────────────────────────────────────────────────────────────
    # 2 · FILA 1  · KPIs principales
    # ─────────────────────────────────────────────────────────────
    lista_kpis_principales <- list(
      # Reach – siempre porcentaje
      crear_caja_resumen_kpi(
        valor     = fmt_pct(totales$Cobertura_Individual),
        subtitulo = dic$kpi_reach_total
      )
    )
    
    kpis_en_template <- unique(rv$datos_cargados$kpis$kpi)
    
    for (kpi_name in kpis_en_template) {
      if (kpi_name %in% names(totales)) {
        
        # Averiguamos el tipo de KPI (Percentage / Business / Brand Health)
        tipo_kpi <- rv$datos_cargados$kpis %>%
          dplyr::filter(kpi == kpi_name) %>%
          dplyr::pull(kpi_type) %>% .[1]
        
        valor_crudo <- totales[[kpi_name]]
        
        valor_formateado <- if (tipo_kpi %in% c("Percentage", "Brand Health")) {
          fmt_pct(valor_crudo)
        } else if (tipo_kpi == "Influence") {
          fmt_score(valor_crudo) # <-- APLICA EL NUEVO FORMATO
        } else {                 # Business
          fmt_int(valor_crudo)
        }
            
        # valor_formateado <- if (tipo_kpi %in% c("Percentage", "Brand Health")) {
        #   fmt_pct(valor_crudo)
        # } else if (tipo_kpi == "Influence") {
        #   fmt_k(valor_crudo) # <-- APLICA EL NUEVO FORMATO "K"
        # } else {             # Business
        #   fmt_int(valor_crudo)
        # }
        
        # valor_formateado <- if (tipo_kpi %in% c("Percentage", "Brand Health")) {
        #   fmt_pct(valor_crudo)          # 12.3 %
        # } else {                        # Business → entero con coma de miles
        #   fmt_int(valor_crudo)          # 123,456
        # }
        
        lista_kpis_principales <- append(
          lista_kpis_principales,
          list(
            crear_caja_resumen_kpi(
              valor     = valor_formateado,
              subtitulo = kpi_name
            )
          )
        )
      }
    }
    
    # ─────────────────────────────────────────────────────────────
    # 3 · FILA 2  · Indicadores de medios
    # ─────────────────────────────────────────────────────────────
    lista_indicadores_medios <- list(
      crear_caja_resumen_kpi(
        valor     = fmt_k(totales$Inversion_Final),
        subtitulo = dic$kpi_inversion
      ),
      crear_caja_resumen_kpi(
        valor     = fmt_k(totales$Usuarios_Unicos),
        subtitulo = dic$kpi_usuarios_unicos
      ),
      crear_caja_resumen_kpi(
        valor     = paste(scales::comma(totales$Impresiones / 1e6, accuracy = 0.1), "M"), #valor     = fmt_m(totales$Impresiones),
        subtitulo = dic$kpi_impresiones
      ),
      crear_caja_resumen_kpi(
        valor     = round(totales$Frecuencia, 1),
        subtitulo = dic$kpi_frecuencia
      )
    )
    
    
  
    # ====================================================================
    # 2. Devolver la estructura final con contenedores Flexbox para centrar
    # ====================================================================
    tagList(
      # Div principal que añade un margen inferior para crear espacio
      tags$div(style = "margin-bottom: 25px;",
               
               # Contenedor para la primera fila de KPIs
               tags$div(
                 style = "display: flex; justify-content: center; flex-wrap: wrap; gap: 15px;",
                 lista_kpis_principales
               ),
               
               tags$hr(), 
               
               # Contenedor para la segunda fila de indicadores
               tags$div(
                 style = "display: flex; justify-content: center; flex-wrap: wrap; gap: 15px;",
                 lista_indicadores_medios
               )
      )
    )
  })
  
  
  
  
  ##############################
  # A PARTIR DE AQUÍ TODO BIEN
  ############################# 
    
  # ---- 12.4. Renderizado Dinámico de los Módulos de Resultados ----
  output$resumen_detallado_indicadores_ui <- renderUI({
    req(rv_kpi$resultados_finales)
    if (length(rv_kpi$resultados_finales) == 0) return(NULL)
    
    lapply(names(rv_kpi$resultados_finales), function(kpi_name) {
      ns <- session$ns
      id_pie <- paste0("pie_chart_", make.names(kpi_name))
      id_tabla <- paste0("table_", make.names(kpi_name))
      id_curvas <- paste0("curves_chart_", make.names(kpi_name))
      
      box(
        title = paste( diccionario[[idioma_activo()]]$mensaje_analisis_detallado, kpi_name),
        width = 12, solidHeader = TRUE, status = "success", collapsible = TRUE, collapsed = TRUE,
        fluidRow(
          box(title = diccionario[[idioma_activo()]]$mensaje_distribucion_inversion, width = 4, solidHeader = TRUE, plotOutput(ns(id_pie), height="400px")),
          box(title = diccionario[[idioma_activo()]]$mensaje_resultados_optimos, width = 4, solidHeader = TRUE, div(style="height: 400px;", DT::dataTableOutput(ns(id_tabla)))),
          box(title = diccionario[[idioma_activo()]]$mensaje_curva_respuesta_total, width = 4, solidHeader = TRUE, plotOutput(ns(id_curvas), height="400px"))
        )
      )
    })
  })
  
  # ---- 12.5. Generación Dinámica de Contenidos para cada Módulo ----
  observe({
    req(rv_kpi$resultados_finales)
    
    for (kpi_name in names(rv_kpi$resultados_finales)) {
      local({
        kpi_local <- kpi_name
        resultados <- rv_kpi$resultados_finales[[kpi_local]]
        if (is.null(resultados)) return()
        
        id_pie <- paste0("pie_chart_", make.names(kpi_local))
        id_tabla <- paste0("table_", make.names(kpi_local))
        id_curvas <- paste0("curves_chart_", make.names(kpi_local))
        
        # --- 1. Renderizado del Pie Chart ---
        output[[id_pie]] <- renderPlot({
          df_pie <- resultados$df_final %>% 
            filter(Canal != "TOTAL" & Canal != "Baseline" & !is.na(Inversion_Final) & Inversion_Final > 0)
          
          if(nrow(df_pie) == 0) return(ggplot() + labs(title = "Sin inversión que distribuir") + theme_void())
          
          df_pie <- df_pie[order(-df_pie$Inversion_Final), ]
          df_pie$Canal <- factor(df_pie$Canal, levels = df_pie$Canal)
          df_pie$label <- paste0(df_pie$Canal, "\n", formatC(df_pie$Inversion_Final, format = "f", digits = 0, big.mark = ".", decimal.mark = ","), " ¤")
          
          ggplot(df_pie, aes(x = "", y = Inversion_Final, fill = Canal)) +
            geom_bar(stat = "identity", width = 1, color = "white") +
            coord_polar("y", start = 0) +
            geom_text(aes(label = label), position = position_stack(vjust = 0.5), color = "white", size = 4, fontface = "bold") +
            scale_fill_manual(values = asignar_colores_medios(levels(df_pie$Canal))) +
            theme_void() + theme(legend.position = "none")
        })
        
        # --- 2. Renderizado de la Tabla Detallada ---
        output[[id_tabla]] <- DT::renderDataTable({
          df_tabla <- resultados$df_final
          datatable(df_tabla, class = 'compact stripe nowrap', rownames = FALSE, options = list(dom = 't', paging = FALSE, scrollY = "320px")) %>%
            formatCurrency(intersect(names(df_tabla), c("Inversion_Final", "Usuarios_Unicos", "Impresiones_Estrategicas", "Sales", "Tickets")), currency = "", interval = 3, mark = ".", digits = 0) %>%
            formatCurrency(intersect(names(df_tabla), c("CPM_On_Target", "Frecuencia_Media")), currency = "", interval = 3, mark = ".", digits = 1) %>%
            formatPercentage(intersect(names(df_tabla), c("Cobertura_Individual", "SOI", "Share_of_Investment", "Reach_On_Target", "Purchase Intent", "Awareness", "Consideration", "Customer")), digits = 1)
        })
        
        # --- 3. Renderizado del Gráfico de Curvas ---
        output[[id_curvas]] <- renderPlot({
          baseline <- resultados$baseline %||% 0
          raw_results <- resultados$raw_results
          kpi_type <- resultados$tipo
          
          df_puntos <- if (kpi_type == "Business") {
            raw_results$iteraciones %>% select(Inversion, Valor_Incremental = Contribucion_Total)
          } else { # Percentage o Reach
            raw_results$resumen_iteraciones %>% select(Inversion = Inversion_Asignada, Valor_Incremental = Cobertura_Total)
          }
          
          if (is.null(df_puntos) || nrow(df_puntos) == 0) {
            return(ggplot() + labs(title = "No hay datos para graficar.") + theme_void())
          }
          df_puntos <- df_puntos %>% mutate(Valor_Total = baseline + Valor_Incremental)
          
          curvas_a_graficar <- resultados$curvas
          x_vals <- seq(0, max(df_puntos$Inversion, na.rm = TRUE), length.out = 200)
          df_curvas_individuales <- do.call(rbind, lapply(names(curvas_a_graficar), function(canal) {
            data.frame(Inversion = x_vals, Valor_Total = baseline + curvas_a_graficar[[canal]](x_vals), Canal = canal)
          }))
          
          p <- ggplot() +
            geom_point(data = df_puntos, aes(x = Inversion, y = Valor_Total), color = "grey50", alpha = 0.5) +
            geom_line(data = df_curvas_individuales, aes(x = Inversion, y = Valor_Total, color = Canal), linewidth = 1.1) +
            scale_color_manual(values = asignar_colores_medios(names(curvas_a_graficar))) +
            labs(y = paste("Valor Total", kpi_local), x = "Inversión (¤)") +
            theme_minimal() + theme(legend.position = "bottom")
          
          if (kpi_type %in% c("Percentage", "Brand Health")) {
            p <- p + scale_y_continuous(labels = scales::percent_format(accuracy = 0.1))
          } else {
            p <- p + scale_y_continuous(labels = scales::comma_format(big.mark = ".", decimal.mark = ","))
          }
          return(p)
        })
      })
    }
  })
  
  ##############################
  # Selector ESCENARIOS
  #############################
  # ---- Renderiza el selector de escenarios en la UI ----
  output$scenario_selector_ui <- renderUI({
    dic <- diccionario[[idioma_activo()]]
    escenarios_disponibles <- escenarios_vivos()
    
    # Creamos una lista de opciones que incluye un placeholder inicial.
    # El primer elemento tiene un valor vacío "" y un texto traducido.
    opciones <- setNames(
      c("", escenarios_disponibles), 
      c(dic$placeholder_seleccionar_escenario %||% "", escenarios_disponibles)
    )
    
    selectInput(
      inputId = "escenario_a_cargar",
      label   = dic$label_escenario_a_cargar,
      choices = opciones,
      selected = "" # Esto hace que la opción con valor "" sea la seleccionada por defecto.
    )
  })
  
  
  # ---- Observador para el botón "Cargar Escenario" ----
  observeEvent(input$load_escenario_optimo, {
    # 1. Validar que hay un escenario seleccionado para cargar
    req(input$escenario_a_cargar)
    nombre_escenario <- input$escenario_a_cargar
    
    # 2. Recuperar el escenario de la lista reactiva
    escenario_cargado <- rv$escenarios[[nombre_escenario]]
    req(escenario_cargado)
    
    # 3. ¡ACCIÓN CLAVE! Volcar los resultados del escenario en la variable reactiva
    #    que alimenta el resumen. Esto actualizará automáticamente toda la UI.
    if (!is.null(escenario_cargado$resultados)) {
      rv_kpi$resultados_ponderados <- escenario_cargado$resultados
    }
    
    # 4. (Opcional pero recomendado) Restaurar los ponderadores de ese escenario
    if (!is.null(escenario_cargado$pesos_kpi)) {
      pesos <- escenario_cargado$pesos_kpi
      for (id_kpi in names(pesos)) {
        # El id ya viene limpio (ej: "purchase_intent")
        updateNumericInput(session, paste0("pond_", id_kpi), value = pesos[[id_kpi]])
      }
    }
    if (!is.null(escenario_cargado$presupuesto)) {
      updateNumericInput(session, "presupuesto_kpi", value = escenario_cargado$presupuesto)
    }
    
    # =========================================================================
    # ## INICIO DE LA CORRECCIÓN: Actualizar la UI con las restricciones guardadas ##
    # =========================================================================
    if (!is.null(escenario_cargado$restricciones) && nrow(escenario_cargado$restricciones) > 0) {
      df_restricciones <- escenario_cargado$restricciones
      
      for (i in 1:nrow(df_restricciones)) {
        canal  <- df_restricciones$Canal[i]
        minimo <- df_restricciones$Minimo[i]
        maximo <- df_restricciones$Maximo[i]
        
        id_min <- paste0("min_inv_kpi_", make.names(canal))
        id_max <- paste0("max_inv_kpi_", make.names(canal))
        
        updateNumericInput(session, id_min, value = minimo)
        updateNumericInput(session, id_max, value = maximo)
      }
    }
    # =======================================================================
    # ## FIN DE LA CORRECCIÓN ##
    # =======================================================================
    
    # 5. Notificación al usuario para confirmar la carga
    showNotification(
      paste(diccionario[[idioma_activo()]]$mensaje_escenario_cargado, ":", nombre_escenario),
      type = "message"
    )
  })
  
  ##############################
  # COMPARATIVA ESCENARIOS
  #############################
  
  # GUARDAMOS ESCENARIOS ----- 
  observeEvent(input$guardar_escenario_optimo, {
    req(rv_kpi$resultados_ponderados)                 # solo si hay algo que guardar
    
    showModal(modalDialog(
      title = diccionario[[idioma_activo()]]$modal_titulo_guardar_escenario,
      
      textInput(
        inputId = "nombre_escenario_nuevo",
        label   = diccionario[[idioma_activo()]]$placeholder_nombre_escenario,
        value   = paste0("Esc_", format(Sys.time(), "%Y%m%d_%H%M"))
      ),
      
      textAreaInput(
        inputId = "nota_escenario_nuevo",
        label   = diccionario[[idioma_activo()]]$placeholder_nota_escenario,
        rows    = 2,
        placeholder = ""
      ),
      
      footer = tagList(
        modalButton(diccionario[[idioma_activo()]]$modal_cancelar),
        actionButton(
          inputId = "confirmar_guardar_escenario",
          label   = diccionario[[idioma_activo()]]$btn_guardar,
          class   = "btn btn-primary"
        )
      ),
      easyClose = TRUE
    ))
  })
  
  ### cerrar el modal al pulsar “Guardar”Añade un manejador vacío que solo quite el diálogo; después lo completaremos:
  # =========================================================================
  # MODIFICACIÓN 1: ACTUALIZAR EL GUARDADO DE ESCENARIOS
  # Localiza el observador 'confirmar_guardar_escenario' y reemplázalo con este.
  # =========================================================================
  # En server.R
  
  observeEvent(input$confirmar_guardar_escenario, {
    
    ## 1 — Cerrar el modal
    removeModal()
    
    ## 2 — Validaciones
    nombre <- stringr::str_trim(input$nombre_escenario_nuevo)
    
    validate(
      need(nombre != "", diccionario[[idioma_activo()]]$mensaje_indicar_nombre),
      need(is.null(rv$escenarios[[nombre]]), diccionario[[idioma_activo()]]$mensaje_ya_existe)
    )
    
    # <-- AÑADIR ESTA LLAMADA AL LOG
    log_activity(
      user = rv$credenciales$usuario,
      session_token = session$token,
      event = "SCENARIO_SAVE",
      details = paste0("Saved scenario: '", nombre, "' with budget: ", input$presupuesto_kpi),
      pais = rv$credenciales$pais,
      compania = rv$credenciales$compania
    )
    # --- FIN DEL CAMBIO ---
    
    
    # =========================================================================
    # ## INICIO DE LA CORRECCIÓN: Capturar las restricciones de inversión ##
    # =========================================================================
    
    # Lista de todos los canales activos para asegurar que capturamos todas las restricciones
    canales_activos <- sort(unique(na.omit(c(
      sapply(rv$ajustes_por_medio(), function(x) x$channel),
      unique(rv$datos_cargados$kpis$media)
    ))))
    
    # Data frame con las restricciones de inversión leídas desde la UI
    restricciones_df <- data.frame(
      Canal = canales_activos,
      Minimo = sapply(canales_activos, function(c) {
        input[[paste0("min_inv_kpi_", make.names(c))]] %||% 0
      }),
      Maximo = sapply(canales_activos, function(c) {
        input[[paste0("max_inv_kpi_", make.names(c))]] %||% input$presupuesto_kpi
      })
    )
    
    # Lista con los pesos de los KPIs
    pesos_kpi_list <- sapply(
      janitor::make_clean_names(c("Reach", unique(rv$datos_cargados$kpis$kpi))),
      \(id) input[[paste0("pond_", id)]],
      simplify = FALSE
    )
    
    ## 4-Persistir el escenario con TODA la información
    rv$escenarios[[nombre]] <- list(
      datetime      = Sys.time(),
      nota          = input$nota_escenario_nuevo,
      presupuesto   = input$presupuesto_kpi,
      pesos_kpi     = pesos_kpi_list,
      restricciones = restricciones_df, # <-- SE AÑADE EL DATA FRAME DE RESTRICCIONES
      resultados    = rv_kpi$resultados_ponderados
    )
    
    # =======================================================================
    # ## FIN DE LA CORRECCIÓN ##
    # =======================================================================
    
    rv$unsaved_changes(TRUE)
    
    ## 5 — Refrescar selectores y notificar (sin cambios)
    escs <- escenarios_vivos()
    updateSelectInput(session, "selector_escenario_A", choices = escs, selected = isolate(input$selector_escenario_A) %||% nombre)
    updateSelectInput(session, "selector_escenario_B", choices = escs, selected = isolate(input$selector_escenario_B))
    showNotification(diccionario[[idioma_activo()]]$mensaje_escenario_grabado, type = "message")
  })

  # ABRIMOS EL MODAL PARA LA ELIMINACIÓN DE ESCENARIOS ----- 
  
  observeEvent(input$borrar_escenario_sel, {
    escs <- escenarios_vivos()
    if (length(escs) == 0) {
      showNotification(diccionario[[idioma_activo()]]$aviso_sin_escenarios,
                       type = "warning"); return()
    }
    
    showModal(modalDialog(
      title = diccionario[[idioma_activo()]]$modal_titulo_borrar_escenario,
      
      selectInput("escenario_a_borrar", NULL, choices = escs,
                  selected = escs[1], width = "100%"),
      
      footer = tagList(
        modalButton(diccionario[[idioma_activo()]]$modal_cancelar),
        actionButton("confirmar_borrar_escenario",
                     diccionario[[idioma_activo()]]$modal_confirmar_borrar,
                     class = "btn btn-danger")
      ),
      easyClose = TRUE
    ))
  })
  
  # ELIMINAMOS REALMENTE EL ESCENARIO ----- 
  
  escenarios_vivos <- function() {
    vals <- reactiveValuesToList(rv$escenarios)
    names(Filter(Negate(is.null), vals))
  }
  
  observeEvent(input$confirmar_borrar_escenario, {
    removeModal()
    nombre <- input$escenario_a_borrar
    validate(need(!is.null(rv$escenarios[[nombre]]),
                  diccionario[[idioma_activo()]]$mensaje_escenario_no_encontrado))
    
    rv$escenarios[[nombre]] <- NULL         # borra correctamente
    rv$unsaved_changes(TRUE)
    
    escs <- escenarios_vivos()   # ← solo vivos
    
    updateSelectInput(session, "selector_escenario_A",
                      choices  = escs,
                      selected = if (length(escs)) escs[1] else character(0))
    
    updateSelectInput(session, "selector_escenario_B",
                      choices  = escs,
                      selected = if (length(escs) > 1) escs[2]
                      else if (length(escs)==1) escs[1]
                      else character(0))
    
    showNotification(diccionario[[idioma_activo()]]$aviso_borrado_ok, type = "message")
  })

  
  
  # ============================================================
  # Selectores dinámicos A / B
  # ============================================================
  
  output$selector_escenario_A_ui <- renderUI({
    
    selectInput(
      inputId  = "selector_escenario_A",
      label    = NULL,
      choices  = escenarios_vivos(),
      selected = if (length(escenarios_vivos())) escenarios_vivos()[1] else NULL,
      width    = "100%"
    )
  })
  
  output$selector_escenario_B_ui <- renderUI({
    
    selectInput(
      inputId  = "selector_escenario_B",
      label    = NULL,
      choices  = escenarios_vivos(),
      selected = if (length(escenarios_vivos())) escenarios_vivos()[1] else NULL,
      width    = "100%"
    )
  })
    

  
  # ============================================================
  #  A)   ESCENARIO A
  # ============================================================
  output$info_escenario_A_ui <- renderUI({
    nombre <- input$selector_escenario_A
    req(nombre, rv$escenarios[[nombre]])
    esc <- rv$escenarios[[nombre]]
    
    id_tbl <- paste0("tblA_", make_safe_id(nombre))
    
    output[[id_tbl]] <- DT::renderDataTable({
      render_tabla_escenario(
        df = esc$resultados,
        formato = rv$formato_detectado,
        idioma = idioma_activo()
      )
    })
    
    ## 👇 NUEVO: envolvemos todo el bloque en un div con estilo propio
    tagList(
      tags$div(
        style = "
        background: #f0f8ff;           /* azul muy suave  */
        border: 3px solid #2c7be5;     /* azul principal  */
        border-radius: 8px;
        padding: 12px;
      ",
        build_resumen_escenario(esc, dic = diccionario[[idioma_activo()]]),
        hr(),
        div(style = 'height:300px; overflow:auto;',
            DT::dataTableOutput(id_tbl)
        )
      )
    )
  })
  
  # ============================================================
  #  B)   ESCENARIO B  (misma lógica)
  # ============================================================
  output$info_escenario_B_ui <- renderUI({
    nombre <- input$selector_escenario_B
    req(nombre, rv$escenarios[[nombre]])
    esc <- rv$escenarios[[nombre]]
    
    id_tbl <- paste0("tblB_", make_safe_id(nombre))
    
    output[[id_tbl]] <- DT::renderDataTable({
      render_tabla_escenario(
        df = esc$resultados,
        formato = rv$formato_detectado,
        idioma = idioma_activo()
      )
    })
    
    ## 👇 NUEVO: envolvemos todo el bloque en un div con estilo propio
    tagList(
      tags$div(
        style = "
        background: white;           /* blanco  */
        border: 3px solid white;     /* blanco  */
        border-radius: 8px;
        padding: 12px;
      ",
        build_resumen_escenario(esc, dic = diccionario[[idioma_activo()]]),
        hr(),
        div(style = 'height:300px; overflow:auto;',
            DT::dataTableOutput(id_tbl)
        )
      )
    )
  })
 
  ## ------------------------------------------------------------------
  ##  Caja central: DELTAS Escenario A ↔ B  (orden fijo + KPIs dinámicos)
  ## ------------------------------------------------------------------
  output$comparativa_escenarios_ui <- renderUI({
    
    ## 1 – input & datos ------------------------------------------------
    req(input$selector_escenario_A, input$selector_escenario_B)
    escA <- rv$escenarios[[input$selector_escenario_A]]
    escB <- rv$escenarios[[input$selector_escenario_B]]
    req(escA$resultados, escB$resultados)
    dic <- diccionario[[idioma_activo()]] # <--- AÑADIR ESTA LÍNEA
    
    
    totA <- escA$resultados %>% dplyr::filter(Canal == "TOTAL")
    totB <- escB$resultados %>% dplyr::filter(Canal == "TOTAL")
    
    ## 2 – orden deseado ------------------------------------------------
    orden_fijo <- c("Inversion_Final",          # 1) Inversión
                    "Cobertura_Individual",     # 2) Reach (renombrado después)
                    "Impresiones",              # 4) Impresiones
                    "Usuarios_Unicos",          # 5) UU
                    "Frecuencia")               # 6) Frecuencia
    
    metricas_disp <- intersect(
      names(totA)[sapply(totA, is.numeric)],
      names(totB)[sapply(totB, is.numeric)]
    )
    metricas_filtradas <- setdiff(metricas_disp,
                                  c("Share_of_Investment", "CPM_On_Target", "Share"))
    
    ## KPIs extra = numéricas que no están en orden_fijo
    kpis_extra   <- setdiff(metricas_filtradas, orden_fijo)
    
    ## Orden definitivo  ⇒ INV · REACH · KPIs dinámicos · IMP · UU · FREQ
    orden_def <- c("Inversion_Final", "Cobertura_Individual",
                   kpis_extra,
                   "Impresiones", "Usuarios_Unicos", "Frecuencia")
    metricas  <- intersect(orden_def, metricas_filtradas)  # respeta el orden
    
    ## 3 – helper para etiquetas ----------------------------------------
    etiqueta <- function(m){
      key <- switch(m,
                    "Inversion_Final" = "comp_inversion_final",
                    "Cobertura_Individual" = "comp_reach",
                    "Impresiones" = "comp_impresiones",
                    "Usuarios_Unicos" = "comp_usuarios_unicos",
                    "Frecuencia" = "comp_frecuencia",
                    # Para KPIs dinámicos, usa el nombre directamente
                    m 
      )
      return(dic[[key]] %||% key) # Usa la traducción o el nombre como fallback
    }
    
    ## 4 – generar las cajas --------------------------------------------
    cajas <- lapply(metricas, function(m){
      
      vA <- totA[[m]][1];    vB <- totB[[m]][1];    delta <- vA - vB
      
      ## --- Formateo coherente del valor --------------------------------
      valor_mostrar <- dplyr::case_when(
        m == "Inversion_Final"      ~ fmt_valor(delta, "moneda", idioma_activo()),
        m == "Cobertura_Individual" ~ fmt_valor(delta*100, "dif_porc", idioma_activo()),
        grepl("Impresiones", m)     ~ fmt_valor(delta, "millones", idioma_activo()),
        grepl("Usuarios", m)        ~ fmt_valor(delta, "entero",   idioma_activo()),
        m == "Frecuencia"           ~ fmt_valor(delta, "frecuencia", idioma_activo()),
        # —— NUEVO: KPIs de negocio en entero ——————————————
        grepl("Sales|Revenue|Profit|Tickets", m, ignore.case = TRUE) ~ 
          fmt_valor(delta, "entero",  idioma_activo()),
        
        # --- CORRECCIÓN: Usar "dif_porc" que ya existe en tu función ---
        grepl("%|porcentaje|Brand Health|awareness|consideration|purchase|intent|customer", m, ignore.case = TRUE) ~ 
          fmt_valor(delta * 100, "dif_porc", idioma_activo()), # <- Cambio aquí
        
        
        TRUE                        ~ fmt_valor(delta, "miles", idioma_activo())
      )
      
      ## --- Color segun signo (+ / – / 0) -------------------------------
      col <- ifelse(delta > 0, "#34c759",
                    ifelse(delta < 0, "#ff3b30", "#d1d1d6"))
      
      ## --- Caja HTML ---------------------------------------------------
      tags$div(class = "shadow-box delta",
               style = sprintf("background:%s20;width:180px;text-align:center;", col),
               tags$h5(etiqueta(m),
                       style = "margin:4px 0;font-weight:500;"),
               tags$h4(valor_mostrar,
                       style = "margin:0;font-weight:700;"))
    })
    
    ## 5 – salida final --------------------------------------------------
    div(style = "display:flex; flex-wrap:wrap; gap:15px; justify-content:center;",
        cajas)
  })
  
  
  
  # =========================================================================
  # EXPORTACIÓN RESULTADOS PROYECTO A EXCEL.......
  # MODIFICACIÓN 2: AÑADIR LA LÓGICA DE EXPORTACIÓN A EXCEL
  # Añade este bloque de código al final de tu archivo server.R
  # =========================================================================
  
  # ---- Renderizado del nuevo botón de exportación ----
  output$exportar_kpis_ui <- renderUI({
    # El botón solo aparece si hay resultados para exportar
    req(rv_kpi$resultados_ponderados)
    dic <- diccionario[[idioma_activo()]]
    downloadButton("exportar_kpis_btn", 
                   label = dic$exportar_escenarios_label %||% "📤 Exportar Resultados y Escenarios", 
                   class = "btn-success",
                   style = "width: 100%; margin-top: 5px;")
  })
  
  # ---- Lógica del Download Handler ----
  output$exportar_kpis_btn <- downloadHandler(
    
    filename = function() {
      nombre_proy <- isolate(rv$nombre_proyecto()) %||% "Proyecto"
      paste0(
        format(Sys.time(), "%Y%m%d"),
        " - Compass 2.0 Escenarios (", 
        janitor::make_clean_names(nombre_proy), 
        ").xlsx"
      )
    },
    
    content = function(file) {
      withProgress(message = "Generando archivo Excel...", value = 0, {
        
        # --- 1. Preparación inicial ---
        idioma <- isolate(idioma_activo())
        dic <- diccionario[[idioma]]
        
        wb <- createWorkbook()
        header_style <- createStyle(
          fontSize = 11, fontColour = "#FFFFFF", halign = "center",
          fgFill = "#2645F5", textDecoration = "bold", border = "Bottom"
        )
        title_style <- createStyle(textDecoration = "bold", fontSize = 12)
        
        # --- 2. Añadir hojas base (Setup, Resultados Actuales, etc.) ---
        setProgress(0.1, detail = "Añadiendo datos del proyecto...")
        addWorksheet(wb, "Setup")
        writeData(wb, "Setup", rv$datos_cargados$setup %||% data.frame(Info = dic$mensaje_no_datos), headerStyle = header_style)
        setColWidths(wb, "Setup", cols = 1:2, widths = "auto")
        
        addWorksheet(wb, "Resultados_Actuales")
        writeData(wb, "Resultados_Actuales", rv_kpi$resultados_ponderados %||% data.frame(Info = dic$mensaje_no_datos), headerStyle = header_style)
        setColWidths(wb, "Resultados_Actuales", cols = 1:20, widths = "auto") # Ancho para ~20 columnas
        
        # --- 3. Procesar y añadir cada escenario en su propia hoja numerada ---
        escenarios_guardados <- reactiveValuesToList(rv$escenarios)
        escenario_counter <- 1 # Contador para asegurar nombres de hoja únicos
        
        if (length(escenarios_guardados) > 0) {
          for (i in seq_along(escenarios_guardados)) {
            nombre_real_esc <- names(escenarios_guardados)[i]
            esc <- escenarios_guardados[[i]]
            
            # Crear nombre de hoja único y numerado
            sheet_name <- paste("Escenario", escenario_counter)
            addWorksheet(wb, sheet_name)
            
            setProgress(0.1 + (i * 0.8 / length(escenarios_guardados)), detail = paste("Creando:", sheet_name))
            
            # --- Encabezado de la hoja con Nombre y Nota ---
            writeData(wb, sheet_name, paste("Nombre del Escenario:", nombre_real_esc), startCol = 1, startRow = 1, headerStyle = title_style)
            writeData(wb, sheet_name, paste("Nota:", esc$nota %||% "-"), startCol = 1, startRow = 2)
            
            current_row <- 4 # Dejar una fila de espacio
            
            # --- BLOQUE 1: Configuración General ---
            df_conf <- data.frame(Presupuesto_Total = as.character(esc$presupuesto %||% "N/A"))
            writeData(wb, sheet_name, df_conf, startRow = current_row, headerStyle = header_style)
            current_row <- current_row + nrow(df_conf) + 2
            
            # --- BLOQUE 2: Pesos de los KPIs ---
            if (!is.null(esc$pesos_kpi)) {
              df_pesos <- as.data.frame(t(unlist(esc$pesos_kpi)))
              writeData(wb, sheet_name, "Ponderación de KPIs (%)", startCol = 1, startRow = current_row, headerStyle = title_style)
              current_row <- current_row + 1
              writeData(wb, sheet_name, df_pesos, startRow = current_row, headerStyle = header_style)
              current_row <- current_row + nrow(df_pesos) + 2
            }
            
            # --- BLOQUE 3: Restricciones de Inversión ---
            # =========================================================================
            # ## INICIO DE LA CORRECCIÓN: Escribir la tabla de restricciones ##
            # =========================================================================
            if (!is.null(esc$restricciones)) {
              writeData(wb, sheet_name, "Restricciones de Inversión", startCol = 1, startRow = current_row, headerStyle = title_style)
              current_row <- current_row + 1
              writeData(wb, sheet_name, esc$restricciones, startRow = current_row, headerStyle = header_style)
              current_row <- current_row + nrow(esc$restricciones) + 2
            }
            # =======================================================================
            # ## FIN DE LA CORRECCIÓN ##
            # =======================================================================
            
            
            # --- BLOQUE 4: Resultados del Mix Óptimo ---
            if (!is.null(esc$resultados)) {
              writeData(wb, sheet_name, "Resultados del Mix Óptimo", startCol = 1, startRow = current_row, headerStyle = title_style)
              current_row <- current_row + 1
              writeData(wb, sheet_name, esc$resultados, startRow = current_row, headerStyle = header_style)
            }
            
            setColWidths(wb, sheet_name, cols = 1:20, widths = "auto")
            escenario_counter <- escenario_counter + 1 # Incrementar para la siguiente hoja
          }
        }
        
        # --- 4. Guardar el libro de trabajo ---
        setProgress(0.95, detail = "Guardando archivo...")
        saveWorkbook(wb, file, overwrite = TRUE)
        
        showNotification("✅ Exportación a Excel completada.", type = "message")
      })
    },
    
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
  )
  
  
} #End Server



