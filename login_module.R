
source("auth_helpers.R")

# ---- login_module.R ----

loginUI <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("login_ui"))
  )
}



loginServer <- function(id, idioma_activo) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    user_data <- reactiveVal(NULL)
    
    # --- Lógica de cambio de idioma ---
    observeEvent(input$idioma_ES, { idioma_activo("ES") })
    observeEvent(input$idioma_EN, { idioma_activo("EN") })
    observeEvent(input$idioma_IT, { idioma_activo("IT") })
    
    # --- Interfaz del modal ---
    output$login_ui <- renderUI({
      idioma <- idioma_activo()
      txt <- diccionario[[idioma]]
      tags$div(
        id = ns("login_modal"), class = "modal fade in",
        style = "display: block; background: rgba(0,0,0,0.8); z-index: 9999; position: fixed; top: 0; left: 0; width: 100%; height: 100%;",
        div(
          style = "width: 400px; margin: 10% auto; background: white; padding: 30px; border-radius: 10px; box-shadow: 0 0 15px rgba(0,0,0,0.3);",
          div(style = "text-align: center;", tags$img(src = "ISPD_Logotype_Blue.png", height = "60px")),
          br(), h3(txt$titulo_login, style = "text-align: center; color: #2645F5;"),
          div(style = "text-align: center;",
              actionLink(ns("idioma_ES"), "ES"), " | ",
              actionLink(ns("idioma_EN"), "EN"), " | ",
              actionLink(ns("idioma_IT"), "IT")
          ),
          br(), textInput(ns("user"), txt$usuario, placeholder = txt$usuario),
          passwordInput(ns("password"), txt$pass, placeholder = txt$pass),
          br(), actionButton(ns("login_btn"), txt$btn, class = "btn btn-primary", style = "width: 100%;"),
          br(), br(), div(style = "text-align: center; color: red;", textOutput(ns("login_error")))
        )
      )
    })
    
    # --- Lógica de verificación ---
    observeEvent(input$login_btn, {
      req(input$user, input$password)
      verified_user <- verify_user(input$user, input$password)
      if (!is.null(verified_user)) {
        user_data(verified_user)
        shinyjs::hide("login_modal")
        showNotification(paste(diccionario[[idioma_activo()]]$bienvenido, verified_user$usuario), type = "message")
      } else {
        output$login_error <- renderText(diccionario[[idioma_activo()]]$error_login)
      }
    })
    
    return(user_data)
  })
}