# admin_module.R

# ============================================================
# Interfaz de Usuario (UI) del Módulo de Administración
# ============================================================


adminPanelUI <- function(id) {
  ns <- NS(id)
  
  tabItem(tabName = "admin_panel",
          tabBox(
            id = "admin_tabs",
            width = 12,
            
            # --- Pestaña 1: Gestión de Usuarios (Sin cambios) ---
            tabPanel("Gestión de Usuarios", icon = icon("users-cog"),
                     fluidRow(
                       box(
                         title = "Añadir Nuevo Usuario",
                         solidHeader = TRUE, class = "box-ispd", width = 4,
                         textInput(ns("new_user"), "Nombre de Usuario:"),
                         passwordInput(ns("new_pass"), "Contraseña Provisional:"),
                         textInput(ns("new_email"), "Correo Electrónico:"),
                         selectInput(ns("new_country"), "País:", choices = NULL),
                         selectInput(ns("new_company"), "Compañía/Unidad:", choices = NULL),
                         selectInput(ns("new_role"), "Rol:", choices = c("user", "admin")),
                         actionButton(ns("add_user_btn"), "Añadir Usuario", icon = icon("plus"), class = "btn-success"),
                         hr(),
                         actionButton(ns("logout_btn_admin"), "Cerrar Sesión de Administrador", icon = icon("sign-out-alt"), class = "btn-danger", width = "100%")
                       ),
                       box(
                         title = "Usuarios Registrados",
                         solidHeader = TRUE, class = "box-ispd", width = 8,
                         DT::dataTableOutput(ns("user_table")),
                         br(),
                         actionButton(ns("reset_user_pass_btn"), "Resetear Contraseña", icon = icon("rotate-left"), class = "btn-warning"),
                         actionButton(ns("delete_user_btn"), "Eliminar Usuario Seleccionado", icon = icon("trash"), class = "btn-danger")
                       )
                     )
            ),
            
            # --- Pestaña 2: Análisis de Actividad (VERSIÓN SIMPLIFICADA) ---
            tabPanel("Análisis de Actividad", icon = icon("chart-line"),
                     fluidRow(
                       # Un único 'box' que se muestra por defecto
                       box(
                         title = "Análisis de Actividad de Usuarios",
                         solidHeader = TRUE, class = "box-ispd", width = 12,
                         
                         # Sección de Filtros
                         wellPanel(
                           fluidRow(
                             column(3, dateRangeInput(ns("log_date_range"), "Rango de Fechas:", start = Sys.Date() - 30, end = Sys.Date(), separator = " a ", language = "es")),
                             column(3, uiOutput(ns("log_user_filter_ui"))),
                             column(2, uiOutput(ns("log_event_filter_ui"))),
                             column(2, uiOutput(ns("log_country_filter_ui"))),
                             column(2, uiOutput(ns("log_bunit_filter_ui")))
                           )
                         ),
                         hr(),
                         
                         # Sección de Gráficos
                         fluidRow(
                           column(7, 
                                  h4("Evolución Diaria de Eventos"), 
                                  plotlyOutput(ns("plot_log_evolution"))
                           ),
                           column(5, 
                                  h4("Distribución de Eventos"),
                                  selectInput(ns("pie_chart_dimension"), "Agrupar por:", choices = c("Usuario" = "User", "Evento" = "Event", "País" = "Country", "Unidad de Negocio" = "Business_unit")),
                                  plotlyOutput(ns("plot_log_pie_chart"))
                           )
                         )
                       )
                     )
            )
          )
  )
}




# ============================================================
# Lógica del Servidor del Módulo de Administración
# ============================================================
adminPanelServer <- function(id, rv, logout_trigger, lista_paises, lista_companias, log_activity, LOG_SHEET_ID, log_data) {
  moduleServer(id, function(input, output, session) {
    
    # --- Lógica de Gestión de Usuarios (sin cambios) --- 
    # 1. Actualiza los selectores con las listas
    observe({
      updateSelectInput(session, "new_country", choices = lista_paises)
      updateSelectInput(session, "new_company", choices = lista_companias)
    })
    
    # 2. Lógica para añadir un nuevo usuario
    observeEvent(input$add_user_btn, {
      if (is.null(rv$credenciales$rol) || rv$credenciales$rol != "admin") { return() }
      if (input$new_user == "" || input$new_pass == "") {
        showNotification("El nombre de usuario y la contraseña no pueden estar vacíos.", type = "warning")
        return()
      }
      success <- add_user(
        usuario = input$new_user, password = input$new_pass,
        rol = input$new_role, pais = input$new_country, compania = input$new_company, email = input$new_email
      )
      if (success) {
        
        log_activity(
          user = rv$credenciales$usuario, # El admin que realiza la acción
          session_token = session$token,
          event = "ADMIN_ADD_USER",
          details = paste0("New user created: '", input$new_user, "', Role: '", input$new_role, "'"),
          pais = rv$credenciales$pais,
          compania = rv$credenciales$compania
        )
        
        showNotification(paste("Usuario", input$new_user, "creado con éxito."), type = "message")
        updateTextInput(session, "new_user", value = ""); updateTextInput(session, "new_pass", value = "")
        user_table_trigger(user_table_trigger() + 1)
      } else {
        showNotification(paste("Error: El usuario", input$new_user, "ya existe."), type = "error")
      }
    })
    
    # 3. Lógica para mostrar y refrescar la tabla de usuarios
    user_table_trigger <- reactiveVal(0)
    output$user_table <- DT::renderDataTable({
      user_table_trigger()
      df <- get_user_list_safe()
      DT::datatable(df, options = list(pageLength = 10, autoWidth = TRUE), rownames = FALSE, selection = 'single')
    })
    
    # 4. Lógica para el botón ELIMINAR
    observeEvent(input$delete_user_btn, {
      selected_row <- input$user_table_rows_selected
      if (length(selected_row) == 0) {
        showNotification("Por favor, selecciona un usuario de la tabla para eliminar.", type = "warning")
        return()
      }
      user_list <- get_user_list_safe()
      usuario_a_eliminar <- user_list$usuario[selected_row]
      if (identical(usuario_a_eliminar, rv$credenciales$usuario)) {
        showNotification("No puedes eliminar tu propio usuario mientras tienes la sesión iniciada.", type = "error")
        return()
      }
      showModal(modalDialog(
        title = "Confirmar Eliminación",
        paste("¿Estás seguro de que quieres eliminar permanentemente al usuario:", strong(usuario_a_eliminar), "?"),
        footer = tagList(modalButton("Cancelar"), actionButton(session$ns("confirm_delete_btn"), "Sí, Eliminar", class = "btn-danger")),
        easyClose = TRUE
      ))
    })
    
    # 5. Lógica para la CONFIRMACIÓN de borrado
    observeEvent(input$confirm_delete_btn, {
      removeModal()
      selected_row <- input$user_table_rows_selected
      user_list <- get_user_list_safe()
      usuario_a_eliminar <- user_list$usuario[selected_row]
      success <- delete_user(usuario_a_eliminar)
      if (success) {
        
        # <-- AÑADIR ESTA LLAMADA AL LOG
        log_activity(
          user = rv$credenciales$usuario,
          session_token = session$token,
          event = "ADMIN_DELETE_USER",
          details = paste0("Deleted user: '", usuario_a_eliminar, "'"),
          pais = rv$credenciales$pais,
          compania = rv$credenciales$compania
        )
        # --- FIN DEL CAMBIO ---
        
        showNotification(paste("Usuario", usuario_a_eliminar, "eliminado con éxito."), type = "message")
        user_table_trigger(user_table_trigger() + 1)
      } else {
        showNotification("Error: No se pudo eliminar al usuario.", type = "error")
      }
    })
    
    
    # 7. --- Lógica para el botón RESETEAR CONTRASEÑA (inicia el proceso) ---
    observeEvent(input$reset_user_pass_btn, {
      selected_row <- input$user_table_rows_selected
      
      if (length(selected_row) == 0) {
        showNotification("Por favor, selecciona un usuario de la tabla.", type = "warning")
        return()
      }
      
      user_list <- get_user_list_safe()
      usuario_a_resetear <- user_list$usuario[selected_row]
      
      # Mostramos un modal para que el admin introduzca la nueva contraseña temporal
      showModal(modalDialog(
        title = paste("Resetear Contraseña para", usuario_a_resetear),
        passwordInput(session$ns("new_temp_pass"), "Introduce la nueva contraseña temporal:"),
        footer = tagList(
          modalButton("Cancelar"),
          actionButton(session$ns("confirm_reset_pass_btn"), "Confirmar Reseteo", class = "btn-warning")
        )
      ))
    })
    
    # 8. --- Lógica para el botón de CONFIRMACIÓN de reseteo ---
    observeEvent(input$confirm_reset_pass_btn, {
      selected_row <- input$user_table_rows_selected
      user_list <- get_user_list_safe()
      usuario_a_resetear <- user_list$usuario[selected_row]
      
      if (input$new_temp_pass == "") {
        
        # <-- AÑADIR ESTA LLAMADA AL LOG
        log_activity(
          user = rv$credenciales$usuario,
          session_token = session$token,
          event = "ADMIN_RESET_PASSWORD",
          details = paste0("Password reset for user: '", usuario_a_resetear, "'"),
          pais = rv$credenciales$pais,
          compania = rv$credenciales$compania
        )
        # --- FIN DEL CAMBIO ---
        
        showNotification("La contraseña temporal no puede estar vacía.", type = "warning")
        return()
      }
      
      removeModal()
      
      success <- admin_reset_password(
        usuario_a_resetear = usuario_a_resetear,
        nueva_pass_temporal = input$new_temp_pass
      )
      
      if (success) {
        showNotification(paste("Contraseña para", usuario_a_resetear, "reseteada con éxito."), type = "message")
      } else {
        showNotification("Error: No se pudo resetear la contraseña.", type = "error")
      }
    })
    
    # ---- Lógica para el botón "Cerrar Sesión de Administrador" ----
    observeEvent(input$logout_btn_admin, {
      # Simplemente activamos el disparador central.
      # La lógica de logout se ejecutará en el servidor principal.
      logout_trigger(logout_trigger() + 1)
    })
    
    # En adminPanelServer, dentro de admin_module.R
    
    # ============================================================
    # LÓGICA DEL MÓDULO DE ANÁLISIS DE EVENTOS (VERSIÓN CORREGIDA)
    # ============================================================
    
    # -- A. Renderizado de los filtros (Corregido y sin duplicados) --
    
    # Filtro de Evento
    output$log_event_filter_ui <- renderUI({
      df <- log_data()
      req(df, "Event" %in% names(df)) # Aseguramos que la columna exista
      choices_event <- unique(df$Event)
      selectInput(session$ns("log_event_filter"), "Filtrar por Evento:",
                  choices = choices_event,
                  selected = "LOGIN_SUCCESS", # Mantenemos tu selección por defecto
                  multiple = TRUE)
    })
    
    # Filtro de Usuario
    output$log_user_filter_ui <- renderUI({
      df <- log_data()
      req(df, "User" %in% names(df))
      choices_user <- unique(df$User)
      selectInput(session$ns("log_user_filter"), "Filtrar por Usuario:",
                  choices = choices_user, selected = choices_user, multiple = TRUE)
    })
    
    # Filtro de País
    output$log_country_filter_ui <- renderUI({
      df <- log_data()
      req(df, "Country" %in% names(df))
      choices_raw <- unique(df$Country)
      # tidyr::replace_na ya no es necesario si se maneja bien en el filtro
      selectInput(session$ns("log_country_filter"), "Filtrar por País:",
                  choices = choices_raw, selected = choices_raw, multiple = TRUE)
    })
    
    # Filtro de Unidad de Negocio
    output$log_bunit_filter_ui <- renderUI({
      df <- log_data()
      req(df, "Business_unit" %in% names(df))
      choices_raw <- unique(df$Business_unit)
      selectInput(session$ns("log_bunit_filter"), "Filtrar por Unidad:",
                  choices = choices_raw, selected = choices_raw, multiple = TRUE)
    })
    
    # -- B. Expresión reactiva que filtra los datos (Lógica Robusta) --
    filtered_log_data <- reactive({
      # Empezamos con los datos completos
      df <- log_data()
      
      # ✅ Usamos req() solo en los datos. Si los datos no llegan, no hacemos nada.
      req(df)
      
      # Filtramos por fecha (este input siempre tiene un valor)
      df_filtered <- df %>%
        filter(as.Date(Timestamp) >= input$log_date_range[1] & as.Date(Timestamp) <= input$log_date_range[2])
      
      # ✅ APLICAMOS CADA FILTRO SOLO SI SU INPUT CORRESPONDIENTE EXISTE Y TIENE UN VALOR
      if (!is.null(input$log_event_filter)) {
        df_filtered <- df_filtered %>% filter(Event %in% input$log_event_filter)
      }
      if (!is.null(input$log_user_filter)) {
        df_filtered <- df_filtered %>% filter(User %in% input$log_user_filter)
      }
      if (!is.null(input$log_country_filter)) {
        df_filtered <- df_filtered %>% filter(Country %in% input$log_country_filter)
      }
      if (!is.null(input$log_bunit_filter)) {
        df_filtered <- df_filtered %>% filter(Business_unit %in% input$log_bunit_filter)
      }
      
      # Imprimimos en consola para verificar el resultado del filtro
      cat("\n--- Datos después de aplicar filtros ---\n")
      cat("-> Filas resultantes:", nrow(df_filtered), "\n")
      print(head(df_filtered))
      cat("-----------------------------------------\n\n")
      
      return(df_filtered)
    })
    
    # -- C. Renderizado de los gráficos (Sin cambios, ahora recibirán datos) --
    output$plot_log_evolution <- renderPlotly({
      df <- filtered_log_data()
      req(nrow(df) > 0)
      
      plot_data <- df %>%
        mutate(Fecha = floor_date(Timestamp, "day")) %>%
        count(Fecha, name = "Eventos")
      
      plot_ly(plot_data, x = ~Fecha, y = ~Eventos, type = 'bar',
              # ✅ AÑADIDO: Texto que se mostrará sobre la barra
              text = ~Eventos, 
              textposition = 'outside',
              marker = list(color = '#FF8C00')) %>%
        layout(title = "", 
               xaxis = list(title = "Fecha"), 
               yaxis = list(title = "Nº de Eventos"))
    })
    
    # output$plot_log_pie_chart <- renderPlotly({
    #   df <- filtered_log_data()
    #   dimension <- input$pie_chart_dimension
    #   req(nrow(df) > 0, dimension)
    #   
    #   df_valid <- df %>% mutate(!!sym(dimension) := tidyr::replace_na(!!sym(dimension), "(No asignado)"))
    #   
    #   plot_data <- df_valid %>%
    #     count(!!sym(dimension), name = "Eventos") %>%
    #     arrange(desc(Eventos))
    #   
    #   plot_ly(plot_data, labels = ~get(dimension), values = ~Eventos, type = 'pie',
    #           textinfo = 'label+percent', insidetextorientation = 'radial') %>%
    #     layout(title = "")
    # })
    
    output$plot_log_pie_chart <- renderPlotly({
      df <- filtered_log_data()
      dimension <- input$pie_chart_dimension
      req(nrow(df) > 0, dimension)
      
      df_valid <- df %>% mutate(!!sym(dimension) := tidyr::replace_na(!!sym(dimension), "(No asignado)"))
      
      # ✅ PASO 1: Preparar los datos y crear la etiqueta de texto personalizada
      plot_data <- df_valid %>%
        count(!!sym(dimension), name = "Eventos") %>%
        arrange(desc(Eventos)) %>%
        mutate(
          # Creamos una nueva columna con el texto formateado en HTML
          texto_etiqueta = paste0(
            scales::percent(Eventos / sum(Eventos), accuracy = 0.1),
            "<br>(", Eventos, ")" # Salto de línea y el número entre paréntesis
          )
        )
      
      # ✅ PASO 2: Usar la nueva etiqueta en el gráfico
      plot_ly(plot_data, 
              labels = ~get(dimension), 
              values = ~Eventos, 
              type = 'pie',
              # Le decimos a plotly que use nuestra etiqueta personalizada
              text = ~texto_etiqueta,
              # Y que el formato del texto viene de la variable 'text'
              textinfo = 'label+text', 
              insidetextorientation = 'radial',
              hoverinfo = 'label+percent+value') %>% # Mejoramos también el texto que aparece al pasar el ratón
        layout(title = "")
    })
  
  })
}
