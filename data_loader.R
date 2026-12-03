# ==== Compass 2.0 - Lectura robusta del template en formato europeo e inglés ====

# --- Librerías necesarias ---
library(readxl)
library(dplyr)
library(stringr)
library(tibble)
library(lubridate)


# ============================================================
# ---- BLOQUE 0. Detección automática del formato numérico ----
# ============================================================
# 1. Detecta si el archivo usa formato europeo (1.234,56) o inglés (1,234.56)
detectar_formato_numerico <- function(file_path) {
  muestra <- read_excel(file_path, sheet = "setup", col_names = FALSE)[[2]]
  
  # Convertir todo a texto, eliminar NAs, quitar símbolos y espacios
  muestra_texto <- muestra %>%
    as.character() %>%
    str_replace_all("[^0-9,\\.]", "") %>%
    na.omit()
  
  texto_colapsado <- paste(muestra_texto, collapse = " ")
  
  print(">> Texto analizado para detectar formato:")
  print(texto_colapsado)
  
  if (grepl("\\d{1,3}\\.\\d{3}", texto_colapsado) && grepl("\\d+,\\d{1,2}", texto_colapsado)) {
    return("europeo")  # ej: 1.234.567,89
  } else if (grepl("\\d{1,3},\\d{3}", texto_colapsado) && grepl("\\d+\\.\\d{1,2}", texto_colapsado)) {
    return("ingles")   # ej: 1,234,567.89
  } else {
    return("desconocido")
  }
}


# 2. Limpia símbolos extraños (espacios, letras, símbolos) antes de aplicar as.numeric
limpiar_columnas_numericas <- function(df, columnas) {
  for (col in columnas) {
    if (col %in% names(df)) {
      df[[col]] <- df[[col]] %>%
        str_trim() %>%
        str_replace_all("[^\\d,\\.\\-]", "")  # solo deja números, comas, puntos y signo
    }
  }
  return(df)
}

# 3. Verifica que todas las columnas requeridas estén presentes en un data.frame
validar_columnas <- function(df, requeridas, nombre_hoja = "hoja") {
  faltantes <- setdiff(requeridas, names(df))
  if (length(faltantes) > 0) {
    stop(paste0("❌ Faltan columnas en '", nombre_hoja, "': ", paste(faltantes, collapse = ", ")))
  }
}

# ============================================================
# ---- BLOQUE 1. Lectura del template en formato EUROPEO ----
# ============================================================

# 1. Convierte columnas numéricas europeas ("1.234,56" → 1234.56)
convertir_columnas_europeas <- function(df, columnas_numericas) {
  for (col in columnas_numericas) {
    if (col %in% names(df)) {
      df[[col]] <- df[[col]] %>%
        str_replace_all("\\s", "") %>%
        str_replace_all(",", ".") %>%
        str_replace_all("(?<=\\d)\\.(?=\\d{3}(\\.|$))", "") %>%
        as.numeric()
    }
  }
  return(df)
}

# 2. Convierte porcentajes tipo "85%" → 0.85
convertir_porcentaje_europeo <- function(col) {
  col <- str_replace_all(col, "\\s|%", "")
  col <- str_replace_all(col, ",", ".")
  val <- suppressWarnings(as.numeric(col))
  
  # Si es mayor que 1, interpretamos que está en porcentaje y lo pasamos a decimal
  val <- ifelse(val > 1, val / 100, val)
  return(val)
}

# 3. Lee la hoja 'setup' en formato europeo (estructura actualizada)
leer_setup_europeo <- function(file_path) {
  df_raw <- read_excel(file_path, sheet = "setup", col_names = FALSE)
  colnames(df_raw) <- c("Parametro", "Valor")
  
  df_raw <- df_raw %>% filter(!is.na(Parametro) & !is.na(Valor))
  df_raw$Parametro <- str_trim(df_raw$Parametro)
  df_raw$Valor <- str_trim(df_raw$Valor)
  
  # Limpieza formato europeo
  df_raw$Valor <- df_raw$Valor %>%
    str_replace_all("\\s", "") %>%
    str_replace_all(",", ".") %>%
    str_replace_all("(?<=\\d)\\.(?=\\d{3}(\\.|$))", "")
  
  # # Conversión robusta
  # convertir_valor <- function(nombre, valor) {
  #   if (grepl("fecha", nombre, ignore.case = TRUE)) {
  #     if (suppressWarnings(!is.na(as.numeric(valor)))) {
  #       # Fecha como número de Excel
  #       return(as.Date(as.numeric(valor), origin = "1899-12-30"))
  #     } else {
  #       # Fecha como texto
  #       return(suppressWarnings(as.Date(parse_date_time(valor, orders = c("dmy", "dmY", "d-m-y", "d-m-Y", "Ymd", "ymd")))))
  #     }
  #   } else if (grepl("presupuesto", nombre, ignore.case = TRUE)) {
  #     return(suppressWarnings(as.numeric(valor)))
  #   } else {
  #     return(valor)
  #   }
  # }
  # 
  # df_raw$Valor <- mapply(convertir_valor, df_raw$Parametro, df_raw$Valor, USE.NAMES = FALSE)
  # 
  # # Fechas por defecto si están vacías
  # if ("Fecha inicio campaña" %in% df_raw$Parametro) {
  #   idx <- which(df_raw$Parametro == "Fecha inicio campaña")
  #   if (is.na(df_raw$Valor[idx])) df_raw$Valor[idx] <- Sys.Date()
  # }
  # if ("Fecha fin campaña" %in% df_raw$Parametro) {
  #   idx <- which(df_raw$Parametro == "Fecha fin campaña")
  #   if (is.na(df_raw$Valor[idx])) df_raw$Valor[idx] <- Sys.Date() + 30
  # }
  
  setup <- as_tibble(t(df_raw$Valor))
  colnames(setup) <- make.names(df_raw$Parametro, unique = TRUE)
  colnames(setup) <- gsub("\\.", "_", colnames(setup))
  
  return(setup)
}


# 4. Lee la hoja 'data_entry_indicators' en formato europeo
leer_indicadores_europeo <- function(file_path) {
  df <- read_excel(file_path, sheet = "data_entry_indicators", col_types = "text")
  colnames(df) <- str_trim(colnames(df)) %>% str_replace_all("\\s+", "_")
  df <- df %>% mutate(across(everything(), as.character))
  
  columnas_numericas <- c("CPM", "Potential_Audience_Size_per_Media")
  df <- limpiar_columnas_numericas(df, columnas_numericas)
  df <- convertir_columnas_europeas(df, columnas_numericas)
  validar_columnas(df, columnas_numericas, "data_entry_indicators")
  
  if ("Potential_Reach_per_Media_for_Strategic_Audience" %in% colnames(df)) {
    df$Potential_Reach_per_Media_for_Strategic_Audience <- convertir_porcentaje_europeo(df$Potential_Reach_per_Media_for_Strategic_Audience)
  }
  
  return(df)
}

# 5. Lee la hoja 'data_entry_spends' en formato europeo
leer_spends_europeo <- function(file_path) {
  df <- read_excel(file_path, sheet = "data_entry_spends", col_types = "text")
  colnames(df) <- str_trim(colnames(df)) %>% str_replace_all("\\s+", "_")
  df <- df %>% mutate(across(everything(), as.character))
  
  columnas_numericas <- c("Spend", "Buying_Target_Unique_Users_(UU)")
  df <- limpiar_columnas_numericas(df, columnas_numericas)
  df <- convertir_columnas_europeas(df, columnas_numericas)
  validar_columnas(df, columnas_numericas, "data_entry_spends")
  
  return(df)
}

# 6. Función principal de lectura para archivos europeos
leer_template_europeo <- function(file_path) {
  message("✅ Leyendo archivo en formato europeo...")
  
  setup       <- leer_setup_europeo(file_path)
  indicadores <- leer_indicadores_europeo(file_path)
  curvas      <- leer_spends_europeo(file_path)
  kpis        <- leer_kpis(file_path, formato = "europeo") # <-- LÍNEA NUEVA
  
  return(list(
    setup = setup,
    indicadores = indicadores,
    curvas = curvas,
    kpis = kpis  # <-- LÍNEA NUEVA
  ))
}

# ============================================================
# ---- BLOQUE 2. Lectura del template en formato INGLÉS ----
# ============================================================

# 1. Convierte columnas numéricas inglesas ("1,234.56" → 1234.56)
convertir_columnas_inglesas <- function(df, columnas_numericas) {
  for (col in columnas_numericas) {
    if (col %in% names(df)) {
      df[[col]] <- df[[col]] %>%
        str_replace_all(",", "") %>%
        as.numeric()
    }
  }
  return(df)
}

# 2. Convierte porcentajes tipo "85%" → 0.85
convertir_porcentaje_ingles <- function(col) {
  col <- str_replace_all(col, "\\s|%", "")
  val <- suppressWarnings(as.numeric(col))
  
  val <- ifelse(val > 1, val / 100, val)
  return(val)
}

# 3. Lee la hoja 'setup' en formato inglés (estructura actualizada)
leer_setup_ingles <- function(file_path) {
  df_raw <- read_excel(file_path, sheet = "setup", col_names = FALSE)
  colnames(df_raw) <- c("Parametro", "Valor")
  
  df_raw <- df_raw %>% filter(!is.na(Parametro) & !is.na(Valor))
  df_raw$Parametro <- str_trim(df_raw$Parametro)
  df_raw$Valor <- str_trim(df_raw$Valor)
  
  # Limpieza formato inglés
  df_raw$Valor <- df_raw$Valor %>% str_replace_all(",", "")
  
  # # Conversión robusta
  # convertir_valor <- function(nombre, valor) {
  #   if (grepl("fecha", nombre, ignore.case = TRUE)) {
  #     if (suppressWarnings(!is.na(as.numeric(valor)))) {
  #       # Fecha como número de Excel
  #       return(as.Date(as.numeric(valor), origin = "1899-12-30"))
  #     } else {
  #       return(suppressWarnings(as.Date(parse_date_time(valor, orders = c("mdy", "dmy", "ymd", "Ymd", "d-m-y", "d-m-Y")))))
  #     }
  #   } else if (grepl("presupuesto", nombre, ignore.case = TRUE)) {
  #     return(suppressWarnings(as.numeric(valor)))
  #   } else {
  #     return(valor)
  #   }
  # }
   
   df_raw$Valor <- mapply(convertir_valor, df_raw$Parametro, df_raw$Valor, USE.NAMES = FALSE)
   
  # # Fechas por defecto si están vacías
  # if ("Fecha inicio campaña" %in% df_raw$Parametro) {
  #   idx <- which(df_raw$Parametro == "Fecha inicio campaña")
  #   if (is.na(df_raw$Valor[idx])) df_raw$Valor[idx] <- Sys.Date()
  # }
  # if ("Fecha fin campaña" %in% df_raw$Parametro) {
  #   idx <- which(df_raw$Parametro == "Fecha fin campaña")
  #   if (is.na(df_raw$Valor[idx])) df_raw$Valor[idx] <- Sys.Date() + 30
  # }
  
  setup <- as_tibble(t(df_raw$Valor))
  colnames(setup) <- make.names(df_raw$Parametro, unique = TRUE)
  colnames(setup) <- gsub("\\.", "_", colnames(setup))
  
  return(setup)
}


# 4. Lee la hoja 'data_entry_indicators' en formato inglés
leer_indicadores_ingles <- function(file_path) {
  df <- read_excel(file_path, sheet = "data_entry_indicators", col_types = "text")
  colnames(df) <- str_trim(colnames(df)) %>% str_replace_all("\\s+", "_")
  df <- df %>% mutate(across(everything(), as.character))
  
  columnas_numericas <- c("CPM", "Potential_Audience_Size_per_Media")
  df <- limpiar_columnas_numericas(df, columnas_numericas)
  df <- convertir_columnas_inglesas(df, columnas_numericas)
  validar_columnas(df, columnas_numericas, "data_entry_indicators")
  
  if ("Potential_Reach_per_Media_for_Strategic_Audience" %in% colnames(df)) {
    df$Potential_Reach_per_Media_for_Strategic_Audience <- convertir_porcentaje_ingles(df$Potential_Reach_per_Media_for_Strategic_Audience)
  }
  
  return(df)
}

# 5. Lee la hoja 'data_entry_spends' en formato inglés
leer_spends_ingles <- function(file_path) {
  df <- read_excel(file_path, sheet = "data_entry_spends", col_types = "text")
  colnames(df) <- str_trim(colnames(df)) %>% str_replace_all("\\s+", "_")
  df <- df %>% mutate(across(everything(), as.character))
  
  columnas_numericas <- c("Spend", "Buying_Target_Unique_Users_(UU)")
  df <- limpiar_columnas_numericas(df, columnas_numericas)
  df <- convertir_columnas_inglesas(df, columnas_numericas)
  validar_columnas(df, columnas_numericas, "data_entry_spends")
  
  return(df)
}

# 6. Función principal de lectura para archivos ingleses

leer_template_ingles <- function(file_path) {
  message("✅ Reading file in English format...")
  
  setup       <- leer_setup_ingles(file_path)
  indicadores <- leer_indicadores_ingles(file_path)
  curvas      <- leer_spends_ingles(file_path)
  kpis        <- leer_kpis(file_path, formato = "ingles")
  
  return(list(
    setup = setup,
    indicadores = indicadores,
    curvas = curvas,
    kpis = kpis
  ))
}


# ===================================================================================
# ---- BLOQUE 3. Lectura de data_entry_kpis (Versión 7.0 - Simple y Estable) ----
# ===================================================================================

# Lee una hoja 'data_entry_kpis' con una única tabla ordenada ("tidy").
# Este es el método definitivo, simple y robusto.
leer_kpis <- function(file_path, formato = "europeo") {
  
  sheet_name <- "data_entry_kpis"
  
  # 1. Validar que la hoja existe
  if (!(sheet_name %in% readxl::excel_sheets(file_path))) {
    warning(paste("⚠️ No se encontró la hoja '", sheet_name, "'."))
    return(NULL)
  }
  
  # 2. Leer la tabla directamente
  df_leida <- read_excel(file_path, sheet = sheet_name, col_types = "text")
  
  # 3. Limpiar los nombres de columna
  nombres_limpios <- janitor::make_clean_names(names(df_leida))
  
  # 4. Crear un diccionario para renombrar de forma segura
  #    Busca el nombre limpio y lo asigna al nombre estándar que usaremos en la app.
  nombres_estandar <- c(
    kpi       = "kpi",
    kpi_type  = "kpi_type",
    media     = "media",
    type      = "type",
    baseline  = "baseline",
    potential = "potencial", # Nombre en el Excel es "Potencial"
    speed     = "speed"
  )
  
  # Renombra solo las columnas que encuentra
  df_renombrada <- df_leida
  names(df_renombrada) <- nombres_limpios
  
  # 5. Seleccionar y renombrar a la estructura final
  #    Esto crea la tabla final solo con las columnas que nos interesan
  df_final <- tibble::tibble(
    kpi       = df_renombrada[[nombres_estandar["kpi"]]],
    kpi_type  = df_renombrada[[nombres_estandar["kpi_type"]]],
    media     = df_renombrada[[nombres_estandar["media"]]],
    type      = df_renombrada[[nombres_estandar["type"]]],
    baseline  = df_renombrada[[nombres_estandar["baseline"]]],
    potential = df_renombrada[[nombres_estandar["potential"]]],
    speed     = df_renombrada[[nombres_estandar["speed"]]]
  )
  
  # 6. Conversión de tipos numéricos
  columnas_numericas <- c("baseline", "potential", "speed")
  df_final <- df_final %>%
    mutate(across(all_of(columnas_numericas), ~ {
      val <- .
      if (formato == "europeo") {
        val <- stringr::str_remove_all(val, "%") %>% 
          stringr::str_replace_all(",", ".")
      }
      suppressWarnings(as.numeric(val))
    }))
  
  message("✅ KPIs (Tidy Format v7.0 - Estable) cargados y unificados correctamente.")
  return(df_final)
}

# ============================================================
# ---- BLOQUE FINAL. Validación del contenido de setup ----
# ============================================================

validar_setup <- function(setup) {
  if (is.null(setup$Tamaño_Audiencia_Estratégica) || is.na(setup$Tamaño_Audiencia_Estratégica)) {
    stop("⚠️ El campo 'Tamaño Audiencia Estratégica' no está definido o es inválido en la hoja 'setup'.")
  }
  
  # Validaciones opcionales de fechas
  if (!("Fecha_inicio_campaña" %in% names(setup)) || is.na(setup$Fecha_inicio_campaña)) {
    warning("⚠️ Fecha de inicio de campaña no definida.")
  }
  if (!("Fecha_fin_campaña" %in% names(setup)) || is.na(setup$Fecha_fin_campaña)) {
    warning("⚠️ Fecha de fin de campaña no definida.")
  }
}

convertir_a_fecha_segura <- function(valor) {
  # 1. Si viene como lista, data.frame o tibble, extraer escalar
  if (inherits(valor, "list") && length(valor) == 1) {
    valor <- valor[[1]]
  }
  if (inherits(valor, "data.frame") || inherits(valor, "tbl")) {
    valor <- valor[[1, 1]]
  }
  
  # 2. Si ya es Date, devolver
  if (inherits(valor, "Date")) return(valor)
  
  # 3. Si es NA, vacío o NULL → fallback
  if (is.null(valor) || length(valor) == 0 || is.na(valor)) return(Sys.Date())
  
  # 4. Si es numérico tipo Excel, convertir
  valor_num <- suppressWarnings(as.numeric(valor))
  if (!is.na(valor_num) && valor_num > 30000 && valor_num < 60000) {
    return(as.Date(valor_num, origin = "1899-12-30"))
  }
  
  # 5. Forzar a carácter escalar
  valor_chr <- suppressWarnings(as.character(valor))
  if (length(valor_chr) != 1 || is.na(valor_chr) || valor_chr == "") return(Sys.Date())
  
  # 6. Forzar conversión segura con formatos explícitos
  fecha <- NA
  formatos <- c("%Y-%m-%d", "%d-%m-%Y", "%d/%m/%Y", "%Y/%m/%d", "%d-%b-%y", "%d-%m-%y")
  for (fmt in formatos) {
    fecha <- suppressWarnings(as.Date(valor_chr, format = fmt))
    if (!is.na(fecha)) break
  }
  
  # 7. Si todo falla, fallback
  if (is.na(fecha)) return(Sys.Date())
  
  return(fecha)
}




# ============================================================
# FUNCIONES AUXILIARES PARA LA CARGA MODULAR (Capítulo 5)
# ============================================================

mostrar_modal_deteccion_formato <- function(archivo, dic, rv) {
  formato_detectado <- detectar_formato_numerico(archivo)
  rv$formato_detectado <- formato_detectado
  rv$modal_mostrado <- TRUE
  
  if (formato_detectado == "desconocido") {
    showNotification(dic$formato_desconocido_aviso, type = "warning", duration = 7)
    showModal(modalDialog(
      title = dic$titulo_modal_formato,
      p(dic$formato_desconocido_aviso),
      footer = tagList(
        actionButton("forzar_formato_europeo", dic$boton_formato_europeo),
        actionButton("forzar_formato_ingles",  dic$boton_formato_ingles),
        modalButton(dic$modal_cancelar)
      )
    ))
  } else {
    showModal(modalDialog(
      title = dic$titulo_modal_formato,
      p(switch(
        formato_detectado,
        "europeo" = dic$confirm_euro_format,
        "ingles"  = dic$confirm_eng_format
      )),
      footer = tagList(
        modalButton(dic$boton_no_formato),
        actionButton("confirmar_formato_modal_si", dic$btn_cargar_todo)
      )
    ))
  }
}

cargar_solo_curvas <- function(archivo, formato, rv) {
  rv$datos_cargados <- switch(
    formato,
    "europeo" = leer_template_europeo(archivo),
    "ingles"  = leer_template_ingles(archivo)
  )
  rv$datos_procesados <- procesar_datos_medio_mix(archivo)
  rv$datos_validos_por_medio <- preparar_datos_para_ajuste(rv$datos_procesados)
  
  if (is.null(rv$proyecto_actual())) {
    rv$proyecto_actual(crear_nuevo_proyecto(rv$credenciales$usuario))
  }
  
  showNotification(dic$mensaje_cuvas_cargadasOK, type = "message")
}

cargar_proyecto_completo <- function(archivo, formato, rv, session, idioma) {
  dic <- diccionario[[idioma]]
  
  data <- tryCatch({
    switch(formato,
           "europeo" = leer_template_europeo(archivo),
           "ingles"  = leer_template_ingles(archivo),
           stop("❌ Formato no reconocido.")
    )
  }, error = function(e) {
    showNotification(paste0("❌ Error al leer el archivo: ", e$message), type = "error")
    return(NULL)
  })
  
  req(!is.null(data$setup), !is.null(data$curvas))
  
  # Guardar datos en variables reactivas
  rv$datos_cargados <- data
  rv$datos_procesados <- procesar_datos_medio_mix(archivo)
  rv$datos_validos_por_medio <- preparar_datos_para_ajuste(rv$datos_procesados)
  
  if (is.null(rv$proyecto_actual())) {
    rv$proyecto_actual(crear_nuevo_proyecto(rv$credenciales$usuario))
  }
  
  # Volcar setup a la UI
  volcar_setup_en_ui(data$setup, session, formato)
  
  # Notificación
  showNotification(dic$mensaje_datos_cargados, type = "message")
}

