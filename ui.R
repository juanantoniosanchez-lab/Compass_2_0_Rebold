# ----------------------------------------------------------
# ui.R - Interfaz de Compass 2.0 (versión shinydashboard)
# ----------------------------------------------------------

# ============================================================
# ---- Paso 0: Cargar librerías necesarias ----
# ============================================================
#install.packages("plotly")

library(shiny)
library(shinydashboard)
library(shinyjs)
library(plotly)

source("login_module.R")
source("admin_module.R")


# ============================================================
# ---- Paso 1: Estilos, máscaras y funciones JS ----
# ============================================================
tags_head <- tags$head(
  tags$link(rel = "stylesheet", type = "text/css", href = "css_ISPD.css"),
  tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/jquery.mask/1.14.16/jquery.mask.min.js"),
  
  tags$script(HTML("
    // Este código escucha un mensaje personalizado desde el servidor de Shiny
    // llamado 'update-reach-input' y actualiza el valor del input '#pond_reach'
    $(document).ready(function() {
      Shiny.addCustomMessageHandler('update-reach-input', function(message) {
          $('#pond_reach').val(message.value).trigger('change');
      });
    });
  ")),
  
  tags$script(HTML("
    $(document).ready(function() {
      $('#numero_input').mask('0.000.000.000', {reverse: true});
      $('#moneda_input').mask('0.000.000.000 €', {reverse: true});
      $('#porcentaje_input').mask('0.000,00 %', {reverse: true});
    });
  "))
)

# ============================================================
# ---- Paso 2: Header (estático con componentes dinámicos en el interior) ----
# ============================================================
header <- dashboardHeader(
  title = div(
    tags$img(src = "ispd-compass-blanco.png", alt = "Compass 2.0",
             width = "200px", style = "margin-right: 2px;")
  ),
  
  tags$li(class = "dropdown",
          div(
            style = "display: flex; align-items: center; gap: 10px; padding: 5px 15px;", # Ajustado el gap
            
            # Botones de acción en el Header
            uiOutput("btn_guardar_proyecto_header_ui"),
            uiOutput("btn_descargar_proyecto_header_ui"), # <-- BOTÓN AÑADIDO AQUÍ
            
            # Resto de elementos del header
            div(
              style = "display: flex; flex-direction: column;",
              span(textOutput("usuario_activo"), style = "color: white; font-weight: bold; font-size: 14px;"),
              span(textOutput("nombre_proyecto_activo"), style = "color: #D0D6FF; font-size: 13px;")
            ),
            htmlOutput("selector_idioma_links", inline = TRUE),
            
            # --- INICIO DEL CAMBIO ---

              tagList(
                # Botón estático para cambiar contraseña
                actionLink("change_password_link", "", icon = icon("key"),
                           style = "color: white; font-size: 20px; padding: 0 5px; display: flex; align-items: center;"),
                
                # Botón estático para cerrar sesión
                actionLink("logout_btn_header", "", icon = icon("door-open"),
                           style = "color: white; font-size: 20px; padding: 0 5px; display: flex; align-items: center;")
              ),
            # --- FIN DEL CAMBIO ---
            
            tags$img(src = "ISPD_Logotype_White.png", alt = "ISPD Logo", width = "80px")
          )
  )
)

# ============================================================
# ---- Paso 3: Menú lateral con textos dinámicos ----
# ============================================================
sidebar <- dashboardSidebar(
  tags$style(HTML("
    .main-sidebar {
      background-color: var(--color-ispd-blue) !important;
    }
    .sidebar-menu > li > a {
      color: var(--color-white) !important;
      font-family: var(--font-main);
    }
    .sidebar-menu > li.active > a {
      background-color: var(--color-ispd-light-blue) !important;
      color: var(--color-white) !important;
    }
  ")),
  sidebarMenu(id = "tabs",
              menuItem(textOutput("tab_inicio", inline = TRUE), tabName = "portada", icon = icon("home")),
              menuItem(textOutput("tab_proyecto", inline = TRUE), tabName = "proyecto", icon = icon("file-pen")),
              menuItem(textOutput("tab_carga_datos", inline = TRUE), tabName = "carga_datos", icon = icon("upload")),
              menuItem(textOutput("tab_curvas_medios", inline = TRUE), tabName = "curvas_medios", icon = icon("chart-line")),
              menuItem(textOutput("tab_kpis_mix_optimo", inline = TRUE), tabName = "kpis_mix_optimo", icon = icon("bullseye")),
              menuItem(textOutput("tab_comparador_escenarios", inline = TRUE), tabName = "comparador_escenarios", icon = icon("balance-scale")),
              uiOutput("admin_panel_menu_ui")
  )
)


# ============================================================
# ---- Paso 4: Cuerpo de la app con textos dinámicos ----
# ============================================================
body <- dashboardBody(
  useShinyjs(),
  tags_head,
  tabItems(
    
    # ------------------------------------------------------------
    # 🟦 Portada / Inicio
    # ------------------------------------------------------------
    tabItem(tabName = "portada",
            fluidRow(
              column(12, box(width = 12, solidHeader = FALSE, status = "primary",
                             div(style = "text-align: center; padding: 30px; background-color: var(--color-fondo);",
                                 div(style = "display: flex; justify-content: center; align-items: center; gap: 50px;",
                                     tags$img(src = "ispd-compass-azul-ispd.png", height = "190px")
                                 ), br(),
                                 h1(textOutput("titulo_app"), style = "color: var(--color-titulo); font-weight: bold;"),
                                 h3(textOutput("subtitulo_app"), style = "color: var(--color-subtitulo);"),
                                 p(textOutput("descripcion_app"), style = "color: var(--color-texto); font-size: 18px; max-width: 800px; margin: auto;"),
                                 br(), tags$img(src = "ISPD_Logotype_Blue.png", height = "25px"), br(), br(), br(),
                                 div(style = "text-align: center; margin-top: 20px;",
                                     uiOutput("botones_portada"),
                                     br(), br()
                                 ),
                                 br(), br(),
                                 p(textOutput("copyright"), style = "text-align: center;")
                             )
              ))
            )
    ),
    
    # ------------------------------------------------------------
    # 🟦 Proyecto - Datos del nuevo proyecto
    # ------------------------------------------------------------
    tabItem(tabName = "proyecto",
            fluidRow(
              column(12, 
                     box(width = 12,
                         title = textOutput("titulo_grupo_archivo_proyecto"),
                         solidHeader = TRUE, class = "box-ispd", 
                         fluidRow(
                           column(width = 6,
                                  fileInput(
                                    inputId = "archivo_campaña",
                                    label   = textOutput("selecciona_archivo"),
                                    accept  = ".xlsx"
                                  )
                           )
                         ),
                         fluidRow(
                           column(width = 3, uiOutput("cargar_todo_proyecto_ui")),
                           column(width = 3, uiOutput("procesar_archivo_ui")),
                           column(width = 3, uiOutput("descargar_plantilla_ui")),
                           column(width = 3, uiOutput("descargar_proyecto_rds_ui"))
                         )
                     )
              )
            ),
            fluidRow(
              column(12, uiOutput("mensaje_nuevo_proyecto")),
              box(
                title = textOutput("informacion_proyecto", inline = TRUE),
                solidHeader = TRUE, class = "box-ispd", width = 12,
                fluidRow(
                  column(6,
                         textInput("pais",            label = textOutput("pais", inline = TRUE)),
                         textInput("categoria",       label = textOutput("categoria", inline = TRUE)),
                         textInput("cliente",         label = textOutput("cliente", inline = TRUE)),
                         textInput("nombre_proyecto", label = textOutput("nombre_proyecto", inline = TRUE)),
                         textInput("marca",           label = textOutput("marca_label", inline = TRUE)),
                         numericInput("presupuesto",  label = textOutput("presupuesto_ui_label", inline = TRUE), value = 0, min = 0, step = 1000)
                  ),
                  column(6,
                         textInput("agencia",        label = textOutput("agencia_label", inline = TRUE)),
                         textInput("campaña",        label = textOutput("campaña", inline = TRUE)),
                         textInput("objetivo_proyecto", label = textOutput("objetivo_campaña", inline = TRUE)),
                         textInput("audiencia_estrategica", label = textOutput("audiencia_estrategica_label", inline = TRUE)),
                         numericInput("tamano_audiencia_estrategica",
                                      label = textOutput("tamano_audiencia_estrategica_label", inline = TRUE), value = 0, min = 0),
                         dateRangeInput("periodo_campaña",
                                        label = textOutput("periodo_campaña", inline = TRUE),
                                        start = Sys.Date(), end = Sys.Date() + 30)
                  )
                ),
                br(),
                textAreaInput("observaciones",
                              label  = textOutput("observaciones_label", inline = TRUE),
                              width  = "100%", height = "50px", resize = "vertical"),
                br(),
                uiOutput("guardar_proyecto_btn_ui")
              )
            )
    ),
    
    # ------------------------------------------------------------
    # 🟦 Carga de Datos
    # ------------------------------------------------------------
    tabItem(tabName = "carga_datos",
            fluidPage(
              box(title = textOutput("carga_edicion_datos", inline = TRUE),
                  width = 12, solidHeader = TRUE, class = "box-ispd",collapsible = TRUE, collapsed = TRUE,
                  tabBox(width = 12,
                         tabPanel(textOutput("medios", inline = TRUE), uiOutput("tabla_medios")),
                         tabPanel(textOutput("curvas", inline = TRUE), uiOutput("tabla_curvas"))
                  )
              ), br(),
              box(title = textOutput("visualizacion_curva", inline = TRUE),
                  width = 12, solidHeader = TRUE, class = "box-ispd",
                  fluidRow(
                    column(12,
                           h4(textOutput("titulo_nube_puntos"), style = "font-weight: bold;"),
                           div(style = "display: flex; flex-wrap: wrap; gap: 10px;",
                               uiOutput("selector_medios_puntos")),
                           br(),
                           plotOutput("plot_curva_medio_cargado", height = "400px")
                    )
                  )
              ), br(),
              box(
                title = textOutput("titulo_calculos_target", inline = TRUE),
                width = 12, solidHeader = TRUE, class = "box-ispd",
                collapsible = TRUE, collapsed = TRUE,
                fluidRow(
                  column(
                    12,
                    h4(textOutput("selector_medio_curvas"), style = "font-weight: bold;"),
                    uiOutput("selector_medio_curvas_carga"),
                    div(
                      style = "overflow-x: auto; width: 100%;",
                      DT::dataTableOutput("tabla_calculos_target")
                    )
                  )
                )#,
                # br(),
                # downloadButton("exportar_verificacion_target_btn", label = textOutput("exportar_verificacion_label", inline = TRUE), class = "btn btn-primary")
              ),
              verbatimTextOutput("resumen_guardado")
            )
    ),
    
    # ------------------------------------------------------------
    # 🟦 Curvas de Medios
    # ------------------------------------------------------------
    tabItem(tabName = "curvas_medios",
            fluidRow(
              box(title = textOutput("seleccionar_canales", inline = TRUE),
                  class = "box-ispd", solidHeader = TRUE, width = 12,
                  fluidRow(
                    column(8, uiOutput("channel_select")),
                    column(4, uiOutput("kpi_selector_ui"))
                  ),
                  fluidRow(
                    column(12,
                           uiOutput("fit_curve_btn_ui")
                    )
                  )
              )
            ),
            fluidRow(
              box(title = textOutput("curvas_ajustadas", inline = TRUE),
                  class = "box-ispd", solidHeader = TRUE, width = 12,
                  fluidRow(
                    column(2,
                    numericInput("x_axis_limit_curves", # Nuevo ID para el input
                                 label = textOutput("label_x_axis_limit", inline = TRUE), # Etiqueta dinámica
                                 value = 1000000, # Valor inicial por defecto (ej. 1 millón)
                                 min = 0,
                                 step = 100), # Paso del input numérico
                    )
                  ),
                  plotlyOutput("grafico_curvas", height = "400px")
              )
            ),
            fluidRow(
              box(title = textOutput("resumen_ajustes", inline = TRUE),
                  class = "box-ispd", solidHeader = TRUE, width = 12,collapsible = TRUE,
                  collapsed = TRUE,
                  DT::dataTableOutput("tabla_resumen_ajuste")
              )
            )
    ),
    
    # ------------------------------------------------------------
    # 🟦 KPIs - Media Mix Óptimo
    # ------------------------------------------------------------
    tabItem(tabName = "kpis_mix_optimo",
            fluidRow(
              box(
                title = textOutput("presupuesto_kpi_title", inline = TRUE),
                width = 6,
                solidHeader = TRUE, class = "box-ispd",
                numericInput("presupuesto_kpi",
                             label = NULL,
                             value = 1000000, min = 0, step = 100, width = "100%"),
                tags$div(style = "margin-top: 10px;",
                         uiOutput("calcular_mix_optimo_global_ui")
                ),
                tags$hr(),
                fluidRow(
                  column(width = 7,
                         uiOutput("scenario_selector_ui")
                  ),
                  column(width = 5,
                         uiOutput("load_escenario_optimo_ui")
                  )
                ),
                tags$div(style = "margin-top: 10px;",
                         fluidRow(
                           column(width = 6,
                                  uiOutput("guardar_escenario_optimo_ui")
                           ),
                           column(width = 6,
                                  uiOutput("borrar_escenario_sel_ui")
                           )
                         )
                )
              ),
              box(
                title = textOutput("ponderacion_indicadores_title", inline = TRUE),
                width = 6,
                solidHeader = TRUE, class = "box-ispd",
                fluidRow(
                  uiOutput("ponderacion_kpis_dinamicas_ui")
                ),
                br(),
                uiOutput("rescalar_pesos_ui")
              ),
              box(
                fluidRow(
                  column(width = 12, uiOutput("exportar_kpis_ui"))
                )
              )
            ),
            fluidRow(
              box(
                title = textOutput("filtros_inversion_title", inline = TRUE),
                width = 12,
                solidHeader = TRUE,
                class = "box-ispd",
                collapsible = TRUE,
                collapsed = TRUE,
                uiOutput("filtros_inversion_kpi_ui"),
                hr()
              )
            ),
            fluidRow(
              box(
                title = textOutput("resumen_resultados_title", inline = TRUE),
                width = 12, solidHeader = TRUE,class = "box-ispd",
                fluidRow(
                  uiOutput("kpi_summary_value_boxes_ui")
                ),
                fluidRow(
                  column(width = 5,
                         plotOutput("pie_chart_ponderado", height = "500px")
                  ),
                  column(width = 7,
                         div(style="height: 500px; overflow-y: auto;",
                             DT::dataTableOutput("tabla_resultado_ponderado")
                         )
                  )
                )
              )
            )#,
            # fluidRow(
            #   box(
            #     title = textOutput("media_mix_optimo_kpi_title", inline = TRUE),
            #     width = 12, 
            #     solidHeader = TRUE, class = "box-ispd",
            #     collapsible = TRUE,
            #     collapsed = TRUE,
            #     uiOutput("resumen_detallado_indicadores_ui"),
            #     hr()
            #   )
            # ),
            # fluidRow(
            #   box(
            #     title = textOutput("titulo_box_kpis_cargados", inline = TRUE),
            #     width = 12,
            #     solidHeader = TRUE,
            #     class = "box-ispd",
            #     style = "overflow-x: auto; overflow-y: auto;",
            #     collapsible = TRUE,
            #     collapsed = TRUE,
            #     DT::dataTableOutput("tabla_kpis_cargados")
            #   )
            # )
    ),
    
    # ------------------------------------------------------------
    # 🟦 Comparador de Escenarios
    # ------------------------------------------------------------
    tabItem(tabName = "comparador_escenarios",
            fluidRow(
              box(
                title = textOutput("titulo_box_seleccion"),
                class = "box-ispd.box-comparativa" ,
                solidHeader = TRUE,
                width = 12,
                fluidRow(
                  column(width = 6,
                         uiOutput("selector_escenario_A_ui")
                  ),
                  column(width = 6,
                         uiOutput("selector_escenario_B_ui")
                  )
                )
              )
            ),
            fluidRow(
              column(width = 5,
                     box(
                       title = textOutput("titulo_box_escenario_A"),
                       solidHeader = TRUE,
                       class = "box-ispd scenario-box",
                       width = NULL,
                       hr(),
                       uiOutput("info_escenario_A_ui")
                     )
              ),
              column(width = 2,
                     box(
                       title = textOutput("titulo_box_comparativa"),
                       class = "box-ispd box-comparativa scenario-box",
                       solidHeader = TRUE,
                       width = NULL,
                       uiOutput("comparativa_escenarios_ui")
                     )
              ),
              column(width = 5,
                     box(
                       title = textOutput("titulo_box_escenario_B"),
                       class = "box-ispd scenario-box",
                       solidHeader = TRUE,
                       width = NULL,
                       hr(),
                       uiOutput("info_escenario_B_ui")
                     )
              )
            )
    ),
    
    
    # ------------------------------------------------------------
    # 🟦 Panel para el Administrador para la gestión de usuarios
    # ------------------------------------------------------------  
    
    tabItem(tabName = "admin_panel",
            fluidRow(
              adminPanelUI(id = "admin")
            )
    )
    
    
    
    #   tabItem(tabName = "admin_panel", 
    #           fluidRow(
    #             # Columna para añadir nuevos usuarios
    #             box(
    #               title = "Añadir Nuevo Usuario",
    #               solidHeader = TRUE, class = "box-ispd", width = 4,
    #               textInput("admin_new_user", "Nombre de Usuario:"),
    #               passwordInput("admin_new_pass", "Contraseña Provisional:"),
    #               
    #               ## <-- CAMBIO CLAVE: Añadimos los nuevos selectores
    #               selectInput("admin_new_country", "País:", choices = NULL),
    #               selectInput("admin_new_company", "Compañía/Unidad:", choices = NULL),
    #               ## ---------------------------------------------
    #               
    #               selectInput("admin_new_role", "Rol:", choices = c("user", "admin")),
    #               actionButton("admin_add_user_btn", "Añadir Usuario", icon = icon("plus"), class = "btn-success"),
    #               hr(), 
    #               actionButton("logout_btn", "Cerrar Sesión de Administrador", icon = icon("sign-out-alt"), class = "btn-danger", width = "100%")
    #             ),
    #             # Columna para ver los usuarios existentes
    #             box(
    #               title = "Usuarios Registrados",
    #               solidHeader = TRUE, class = "box-ispd", width = 8,
    #               DT::dataTableOutput("admin_user_table"),
    #               br(),
    #               actionButton("admin_delete_user_btn", "Eliminar Usuario Seleccionado", 
    #                            icon = icon("trash"), class = "btn-danger")
    #             )
    #           )
    # )
  )
)

# ============================================================
# ---- Paso 5: UI FINAL CON ASIGNACIÓN ----
# ============================================================
ShinyUi <- tagList(
  useShinyjs(),
  loginUI("login"),
  
  # --- INICIO DE LA CORRECCIÓN ---
  # Ocultamos la página principal por defecto. El servidor la mostrará
  # después de que el usuario inicie sesión correctamente.
  shinyjs::hidden(
    div(
      id = "main_app_container", # Le damos un ID para controlarla desde el servidor
      dashboardPage(
        title = "ISPD - Compass 2.0",
        skin = "blue",
        header = header,
        sidebar = sidebar,
        body = body
      )
    )
  )
  # --- FIN DE LA CORRECCIÓN ---
)