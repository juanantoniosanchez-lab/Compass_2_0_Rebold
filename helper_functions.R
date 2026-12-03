# ============================================================
# helper_functions.R - Funciones auxiliares para Compass 2.0
# ============================================================

# ---- 0. Cargar librerías necesarias ----
library(readxl)
library(dplyr)
library(stringr)
library(tibble)
library(minpack.lm)
library(tools)
library(DT)



# ============================================================
# 0. Asignación de colores a los medios. Tiene que ir en consonacia con el css. 25 posibles medios/canales
# ============================================================

asignar_colores_medios <- function(medios_unicos, ruta_json = "www/colores_medios.json") {
  
  # --- PASO 1: ORDENAR ALFABÉTICAMENTE LOS MEDIOS ---
  # Esta es la clave para la consistencia. Al ordenar siempre la lista de
  # medios activos, garantizamos que la asignación de colores de la paleta
  # sea siempre la misma para cada medio, sin importar el orden de entrada.
  medios_unicos_ordenados <- sort(unique(medios_unicos))
  
  # --- PASO 2: LEER LA PALETA DE COLORES ---
  if (!file.exists(ruta_json)) {
    stop("❌ No se encuentra el archivo de colores en la ruta especificada: ", ruta_json)
  }
  colores_paleta <- jsonlite::fromJSON(ruta_json)
  paleta_vector <- unname(unlist(colores_paleta))
  
  # --- PASO 3: ASIGNAR COLORES A LA LISTA ORDENADA ---
  # Se asigna un color de la paleta a cada medio de la lista ya ordenada.
  # `rep` recicla los colores de la paleta si hay más medios que colores.
  n_medios <- length(medios_unicos_ordenados)
  colores_asignados <- setNames(rep(paleta_vector, length.out = n_medios), medios_unicos_ordenados)
  
  # La función devuelve el vector completo de colores con nombres.
  # ggplot usará los nombres para encontrar el color correcto para cada medio en la leyenda.
  return(colores_asignados)
}




# ============================================================
# 1. Lectura genérica de archivos CSV o Excel
# ============================================================
read_data_file <- function(file_path) {
  file_extension <- tools::file_ext(file_path)
  if (file_extension == "csv") {
    data <- read.csv(file_path, stringsAsFactors = FALSE)
  } else if (file_extension %in% c("xls", "xlsx")) {
    data <- read_excel(file_path)
  } else {
    stop("Unsupported file type. Please provide a .csv or .xlsx file.")
  }
  return(data)
}

# ============================================================
# 2. Procesamiento de datos de medios (con cálculo en porcentaje)
# ============================================================
procesar_datos_medio_mix <- function(archivo) {
  # Leer datos del template europeo o inglés
  datos <- leer_template_europeo(archivo)
  setup <- datos$setup
  indicadores <- datos$indicadores
  curvas <- datos$curvas
  
  # ✅ Conversión robusta de Tamaño_Audiencia_Estratégica (elimina puntos si vienen en formato europeo)
  strategic_audience_size <- suppressWarnings(as.numeric(gsub("\\.", "", setup$Tamaño_Audiencia_Estratégica[1])))
  if (is.na(strategic_audience_size)) stop("❌ Error: 'Tamaño Audiencia Estratégica' no es numérico o está vacío en el setup.")
  
  # Renombrar columnas clave
  indicadores <- indicadores %>%
    rename(
      Medio = Media,
      CPM_BT = CPM,
      Buying_Target_Size = Potential_Audience_Size_per_Media,
      Strategic_Target_Max_Reach = Potential_Reach_per_Media_for_Strategic_Audience
    )
  
  curvas <- curvas %>%
    rename(
      Medio = Media,
      Spend = Spend,
      UU_Target_Compra = `Buying_Target_Unique_Users_(UU)`
    )
  
  # Unir curvas e indicadores por medio
  df <- left_join(curvas, indicadores, by = "Medio")
  
  # ✅ Forzar conversión numérica de columnas clave
  df$Buying_Target_Size <- suppressWarnings(as.numeric(df$Buying_Target_Size))
  df$Strategic_Target_Max_Reach <- suppressWarnings(as.numeric(df$Strategic_Target_Max_Reach))
  df$CPM_BT <- suppressWarnings(as.numeric(df$CPM_BT))
  df$UU_Target_Compra <- suppressWarnings(as.numeric(df$UU_Target_Compra))
  
  # Cálculos principales
  df <- df %>%
    mutate(
      Ratio_On_Target = (strategic_audience_size / Buying_Target_Size) * Strategic_Target_Max_Reach,
      Impresiones_BT = as.numeric(Spend / CPM_BT * 1000),
      Freq_BT = as.numeric(Impresiones_BT / UU_Target_Compra),
      UU_On_Target = as.numeric(UU_Target_Compra * Ratio_On_Target),
      Impresiones_On_Target = as.numeric(Impresiones_BT * Ratio_On_Target),
      Freq_On_Target = as.numeric(Impresiones_On_Target / UU_On_Target),
      CPM_On_Target = as.numeric(Spend / Impresiones_On_Target * 1000),
      Reach_On_Target = as.numeric(UU_On_Target / strategic_audience_size * 100),
      Cobertura_On_Target = UU_On_Target / strategic_audience_size
    )
  
  return(df)
}


# ============================================================
# 3. Estimación de curvas de rendimientos decrecientes
# ============================================================
estimate_curve_coefficients <- function(data, independent_var, dependent_var) {
  curve_model <- nlsLM(
    formula = as.formula(paste(dependent_var, "~ a * (1 - exp(-b *", independent_var, "))")),
    data = data,
    start = list(a = 1, b = 0.1),
    control = nls.lm.control(maxiter = 500)
  )
  coefficients <- coef(curve_model)
  return(data.frame(variable = dependent_var, a = coefficients["a"], b = coefficients["b"]))
}

# ============================================================
# 4. Normalización de datos
# ============================================================
normalize_data <- function(data) {
  return((data - min(data)) / (max(data) - min(data)))
}

# ============================================================
# 5. Ajuste de curva conjunta (Sainsbury)
# ============================================================
ajustar_curva <- function(resultados) {
  x <- resultados$Inversion
  y <- resultados$Cobertura
  
  if (length(x) == 0 || length(y) == 0 || all(is.na(x)) || all(is.na(y))) {
    stop("Datos insuficientes para ajustar la curva.")
  }
  
  # Normalizar
  x_max <- max(x, na.rm = TRUE)
  y_max <- max(y, na.rm = TRUE)
  if (x_max == 0 || y_max == 0) stop("Valores máximos nulos en x o y")
  
  x_norm <- x / x_max
  y_norm <- y / y_max
  
  df <- data.frame(x = x_norm, y = y_norm)
  
  # Estimaciones iniciales dinámicas
  a_start <- min(1, max(y_norm, na.rm = TRUE))
  b_start <- 0.5
  
  # Ajuste robusto con control de errores
  fit <- tryCatch({
    nlsLM(
      y ~ a * (1 - exp(-b * x)),
      data = df,
      start = list(a = a_start, b = b_start),
      control = nls.lm.control(maxiter = 500)
    )
  }, error = function(e) {
    stop("Error al ajustar la curva conjunta: ", e$message)
  })
  
  params <- coef(fit)
  a_fit <- params["a"]
  b_fit <- params["b"]
  
  # Desnormalización
  a_real <- a_fit * y_max
  b_real <- b_fit / x_max
  
  # Métricas de ajuste
  y_pred <- predict(fit)
  residuales <- y_norm - y_pred
  SSE <- sum(residuales^2)
  SST <- sum((y_norm - mean(y_norm))^2)
  R2 <- 1 - SSE / SST
  n <- length(y_norm)
  AIC <- AIC(fit)
  BIC <- BIC(fit)
  RMSE <- sqrt(mean(residuales^2))
  
  return(list(
    a = a_real,
    b = b_real,
    fit_curve = function(x_val) a_real * (1 - exp(-b_real * x_val)),
    metrica_ajuste = list(
      R2 = R2,
      AIC = AIC,
      BIC = BIC,
      RMSE = RMSE,
      Residuos = residuales
    )
  ))
}


# ============================================================
# 6. Generación de datos base con intervalos de inversión
# ============================================================
generate_base_data <- function(fit_results, max_investment = 50000000, step = 100) {
  investment_range <- seq(0, max_investment, by = step)
  base_data <- do.call(rbind, lapply(fit_results, function(result) {
    data.frame(
      Inversion = investment_range,
      Cobertura = result$fit_curve(investment_range),
      Medio = result$channel
    )
  }))
  rownames(base_data) <- NULL
  return(base_data)
}

# ============================================================
# 7. Cálculo de incrementos marginales
# ============================================================
calcular_incrementos <- function(data) {
  if (nrow(data) == 0) stop("Los datos están vacíos.")
  
  for (col in colnames(data)[-1]) {
    if (!is.numeric(data[[col]])) stop(paste("Columna no numérica:", col))
    data[[paste0("Inc_", col)]] <- c(0, diff(data[[col]]))
  }
  
  increment_columns <- grep("^Inc_", colnames(data), value = TRUE)
  if (length(increment_columns) == 0) stop("No se generaron columnas de incrementos.")
  
  return(data)
}

# ============================================================
# 7.1 Cálculo de curva acumulada a partir de incrementos diferenciales
# ============================================================
# acumular_resultado_incrementos <- function(df_iteraciones) {
#   # ✅ Validar input
#   columnas_requeridas <- c("Iteracion", "Canal", "Inversion_Asignada", "Cobertura_Total")
#   faltantes <- setdiff(columnas_requeridas, colnames(df_iteraciones))
#   
#   if (length(faltantes) > 0) {
#     stop(paste("❌ El input no contiene todas las columnas necesarias:", paste(faltantes, collapse = ", ")))
#   }
#   
#   # ✅ Eliminar filas con NA en columnas clave
#   df_iteraciones <- df_iteraciones %>%
#     dplyr::filter(!is.na(Iteracion), !is.na(Canal),
#                   !is.na(Inversion_Asignada), !is.na(Cobertura_Total)) %>%
#     dplyr::arrange(Iteracion)
#   
#   # ✅ Asegurar consistencia de tipos
#   df_iteraciones$Iteracion <- as.integer(df_iteraciones$Iteracion)
#   df_iteraciones$Inversion_Asignada <- as.numeric(df_iteraciones$Inversion_Asignada)
#   df_iteraciones$Cobertura_Total <- as.numeric(df_iteraciones$Cobertura_Total)
#   
#   # ✅ Calcular incrementos diferenciales
#   df_iteraciones <- df_iteraciones %>%
#     dplyr::mutate(
#       Paso = dplyr::row_number(),
#       Cobertura_Incremental = Cobertura_Total - dplyr::lag(Cobertura_Total, default = 0),
#       Inversion_Incremental = Inversion_Asignada - dplyr::lag(Inversion_Asignada, default = 0)
#     ) %>%
#     dplyr::mutate(
#       Inversion = cumsum(Inversion_Incremental),
#       Cobertura = cumsum(Cobertura_Incremental)
#     ) %>%
#     dplyr::select(Paso, Inversion, Cobertura)
#   
#   return(df_iteraciones)
# }


# ============================================================
# 8. Optimización por incrementos.Generar curva de cobertura total por inversión incremental
# ============================================================

# ============================================================
# Utilidad: Calcular cobertura total con fórmula de Sainsbury
# ============================================================
complemento_cobertura <- function(coberturas) {
  coberturas <- pmin(pmax(coberturas, 0), 1)  # Limitar entre 0 y 1
  return(1 - prod(1 - coberturas, na.rm = TRUE))
}

generar_curva_total_incremental <- function(data_incrementos, presupuesto_total, tramo = 100) {
  # Validar input
  medios <- grep("^Inc_", names(data_incrementos), value = TRUE) %>% gsub("^Inc_", "", .)
  if (length(medios) == 0) stop("❌ No se encontraron columnas de incremento por medio en los datos.")
  
  # Inicializar estructuras
  cobertura_acumulada <- setNames(rep(0, length(medios)), medios)
  inversion_acumulada <- setNames(rep(0, length(medios)), medios)
  
  pasos <- c()
  inversion_total_tramos <- c()
  cobertura_total_tramos <- c()
  
  max_iter <- floor(presupuesto_total / tramo)
  
  for (i in seq_len(max_iter)) {
    # Evaluar incremento por medio
    mejoras <- sapply(medios, function(m) {
      idx <- which.min(abs(data_incrementos$Inversion - (inversion_acumulada[m] + tramo)))
      col <- paste0("Inc_", m)
      if (length(idx) == 0 || is.na(data_incrementos[[col]][idx])) return(-Inf)
      data_incrementos[[col]][idx]
    })
    
    # Elegir mejor medio
    mejor_medio <- names(which.max(mejoras))
    if (mejoras[mejor_medio] <= 0) break
    
    # Actualizar inversiones y cobertura acumulada del medio
    inversion_acumulada[mejor_medio] <- inversion_acumulada[mejor_medio] + tramo
    idx <- which.min(abs(data_incrementos$Inversion - inversion_acumulada[mejor_medio]))
    col <- paste0("Inc_", mejor_medio)
    cobertura_acumulada[mejor_medio] <- sum(data_incrementos[[col]][1:idx], na.rm = TRUE)
    
    # Calcular cobertura total (Sainsbury)
    cobertura_total <- complemento_cobertura(cobertura_acumulada)
    
    # Registrar resultados
    pasos <- c(pasos, i)
    inversion_total_tramos <- c(inversion_total_tramos, sum(inversion_acumulada))
    cobertura_total_tramos <- c(cobertura_total_tramos, cobertura_total)
  }
  
  return(data.frame(
    Paso = pasos,
    Inversion = inversion_total_tramos,
    Cobertura = cobertura_total_tramos
  ))
}


# ============================================================
# 9. Optimización del media mix (tipo Solver)
# ============================================================
optimize_media_mix <- function(curves, total_investment, min_investment = NULL, max_investment = NULL) {
  n <- length(curves)
  investment <- rep(0, n)
  remaining <- total_investment
  
  if (is.null(min_investment)) min_investment <- rep(0, n)
  if (is.null(max_investment)) max_investment <- rep(total_investment, n)
  
  investment <- pmin(pmax(investment, min_investment), max_investment)
  remaining <- total_investment - sum(investment)
  
  if (remaining < 0) {
    warning("La suma de mínimos supera la inversión total")
    investment <- rep(total_investment / n, n)
    remaining <- 0
  }
  
  while (remaining > 0.01) {
    increments <- sapply(1:n, function(i) {
      current <- investment[i]
      if (current + 1000 > max_investment[i]) return(-Inf)
      before <- curves[[i]](current)
      after <- curves[[i]](current + 1000)
      (after - before) / 1000
    })
    
    i_best <- which.max(increments)
    if (increments[i_best] <= 0) break
    
    if (investment[i_best] + 1000 <= max_investment[i_best]) {
      investment[i_best] <- investment[i_best] + 1000
      remaining <- remaining - 1000
    } else break
  }
  
  individual_coverages <- mapply(function(f, x) f(x), curves, investment)
  total_coverage <- 1 - prod(1 - individual_coverages)
  
  return(list(
    investment_distribution = investment,
    individual_coverages = individual_coverages,
    total_coverage = total_coverage
  ))
}

# ============================================================
# 10. Resumen del ajuste de curvas por medio
# ============================================================
resumen_ajuste_curvas <- function(data, x_var = "Inversion", y_var = "Cobertura", grupo_var = "Medio") {
  medios <- unique(data[[grupo_var]])
  resumen <- data.frame()
  
  for (medio in medios) {
    df_medio <- data %>% filter(!!as.name(grupo_var) == medio)
    
    try({
      fit <- nlsLM(
        formula = as.formula(paste(y_var, "~ a * (1 - exp(-b *", x_var, "))")),
        data = df_medio,
        start = list(a = max(df_medio[[y_var]], na.rm = TRUE), b = 0.0001),
        control = nls.lm.control(maxiter = 500)
      )
      
      pred <- predict(fit)
      resid <- df_medio[[y_var]] - pred
      SSE <- sum(resid^2)
      SST <- sum((df_medio[[y_var]] - mean(df_medio[[y_var]]))^2)
      R2 <- 1 - SSE / SST
      RMSE <- sqrt(mean(resid^2))
      
      fila <- data.frame(
        Medio = medio,
        A = coef(fit)["a"],
        B = coef(fit)["b"],
        R2 = R2,
        AIC = AIC(fit),
        BIC = BIC(fit),
        RMSE = RMSE,
        stringsAsFactors = FALSE
      )
      resumen <- rbind(resumen, fila)
    }, silent = TRUE)
  }
  
  return(resumen)
}

# ============================================================
# 11. Graficar curvas ajustadas por medio
# ============================================================
graficar_curvas_ajustadas <- function(data, combinar = FALSE) {
  library(ggplot2)
  
  plot <- ggplot(data, aes(x = Inversion, y = Cobertura, color = Medio)) +
    geom_point(alpha = 0.6) +
    theme_minimal() +
    labs(x = "Inversión", y = "Cobertura", title = "Curvas de Medios") +
    scale_color_brewer(palette = "Set1")
  
  if (combinar) {
    plot <- plot +
      stat_smooth(method = "nlsLM", formula = y ~ a * (1 - exp(-b * x)),
                  method.args = list(start = list(a = 1, b = 0.0001)),
                  se = FALSE)
  } else {
    plot <- plot +
      stat_smooth(method = "nlsLM", formula = y ~ a * (1 - exp(-b * x)),
                  method.args = list(start = list(a = 1, b = 0.0001)),
                  se = FALSE, aes(group = Medio))
  }
  
  return(plot)
}

# ============================================================
# 12. Exportar resultados a Excel
# ============================================================
# ---- Función para exportar múltiples hojas con formato ISPD ----
exportar_resultados_excel <- function(lista, file, formato = "europeo", idioma = "ES") {
  require(openxlsx)
  
  wb <- createWorkbook()
  
  # Estilo cabecera
  estilo_header <- createStyle(
    fontSize = 11, fontColour = "#FFFFFF", halign = "center",
    fgFill = "#2645F5", textDecoration = "bold", border = "Bottom"
  )
  
  # Estilo general
  estilo_general <- createStyle(
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  )
  
  # Función auxiliar para formatear columnas numéricas
  formatear_columna <- function(sheet, col, tipo) {
    formato_num <- switch(
      tipo,
      "entero" = "#.##0",
      "porcentaje" = "0,00%",
      "decimal" = "#.##0,00",
      "#.##0,00"
    )
    addStyle(wb, sheet, createStyle(numFmt = formato_num), cols = col, rows = 2:1000, gridExpand = TRUE, stack = TRUE)
  }
  
  # Iterar por cada hoja
  for (nombre in names(lista)) {
    df <- lista[[nombre]]
    
    if (is.null(df)) df <- data.frame(Mensaje = "Sin datos")
    
    addWorksheet(wb, sheetName = substr(nombre, 1, 31))
    writeData(wb, sheet = nombre, x = df, withFilter = FALSE, headerStyle = estilo_header)
    addStyle(wb, nombre, estilo_general, rows = 1:(nrow(df)+1), cols = 1:ncol(df), gridExpand = TRUE)
    setColWidths(wb, sheet = nombre, cols = 1:ncol(df), widths = "auto")
    
    # Formatear columnas según tipo
    for (i in seq_along(df)) {
      if (is.numeric(df[[i]])) {
        tipo <- if (all(df[[i]] == round(df[[i]], 0), na.rm = TRUE)) "entero" else "decimal"
        if (grepl("%", names(df)[i], ignore.case = TRUE)) tipo <- "porcentaje"
        formatear_columna(nombre, i, tipo)
      }
    }
  }
  
  saveWorkbook(wb, file = file, overwrite = TRUE)
}


# ============================================================
# 13. Preparar datos con incrementos por canal
# ============================================================
preparar_datos_incrementos <- function(fit_results, max_inversion = 50000000, step = 100) {
  # Validar input
  if (length(fit_results) == 0 || !all(sapply(fit_results, function(x) "fit_curve" %in% names(x)))) {
    stop("❌ Los resultados del ajuste de curvas están vacíos o mal formateados.")
  }
  
  # Crear secuencia de inversión
  investment_seq <- seq(0, max_inversion, by = step)
  df <- data.frame(Inversion = investment_seq)
  
  # Añadir columnas Inc_<Medio>
  for (medio in names(fit_results)) {
    curva <- fit_results[[medio]]$fit_curve
    cobertura <- curva(investment_seq)
    
    # Si hay NAs en la curva, los reemplazamos por 0 para evitar errores
    cobertura[is.na(cobertura)] <- 0
    
    incrementales <- c(0, diff(cobertura))  # Incrementos marginales
    incrementales[incrementales < 0] <- 0   # Forzar no negativos
    
    df[[paste0("Inc_", medio)]] <- incrementales
  }
  
  return(df)
}

# ============================================================
# 14. Preparar datos validados para el ajuste de curvas
# ============================================================
preparar_datos_para_ajuste <- function(df_mix, columna_inversion = "Spend", columna_cobertura = "Cobertura_On_Target") {
  if (is.null(df_mix) || nrow(df_mix) == 0) stop("❌ El dataframe está vacío o no disponible.")
  
  medios <- unique(df_mix$Medio)
  datos_por_medio <- list()
  medios_sin_datos <- c()
  
  for (medio in medios) {
    df_medio <- df_mix %>% filter(Medio == medio)
    
    if (!all(c(columna_inversion, columna_cobertura) %in% colnames(df_medio))) {
      medios_sin_datos <- c(medios_sin_datos, medio)
      next
    }
    
    df_validado <- df_medio %>%
      select(all_of(c(columna_inversion, columna_cobertura))) %>%
      filter(!is.na(.data[[columna_inversion]]), !is.na(.data[[columna_cobertura]]), .data[[columna_inversion]] > 0) %>%
      rename(
        Inversion = all_of(columna_inversion),
        Cobertura = all_of(columna_cobertura)
      )
    
    if (nrow(df_validado) < 3) {
      medios_sin_datos <- c(medios_sin_datos, medio)
      next
    }
    
    df_validado$Medio <- medio
    datos_por_medio[[medio]] <- df_validado
  }
  
  if (length(medios_sin_datos) > 0) {
    message("⚠️ Medios excluidos por falta de datos válidos: ", paste(medios_sin_datos, collapse = ", "))
  }
  
  return(datos_por_medio)
}

# ============================================================
# 17. Formateo automático de tablas según columna y formato detectado
# ============================================================
formatear_tabla <- function(df, formato = "europeo", idioma = "ES") {
  # 1. Separadores por formato
  decimal_mark <- ifelse(formato == "ingles", ".", ",")
  thousands_sep <- ifelse(formato == "ingles", ",", ".")
  
  # 2. Copia de trabajo
  df_copy <- df
  columnas <- names(df_copy)
  
  # 3. Detectar grupos de columnas
  columnas_porcentaje     <- columnas[grepl("(?i)(%|porcentaje|reach|cobertura|pct|Reach|share|purchase|awareness|impression|current customer|consideration|customer)", columnas)]
  columnas_grp            <- columnas[grepl("(?i)grp", columnas)]
  columnas_score          <- columnas[grepl("(?i)(tofu|mofu|bofu|score)", columnas)]
  

  # Identificamos las columnas de inversión
  columnas_inversion_temp <- columnas[grepl("(?i)(inversion|spend|budget)", columnas)]
  # EXCLUIMOS las que ya son de porcentaje para evitar el conflicto
  columnas_inversion      <- setdiff(columnas_inversion_temp, columnas_porcentaje)
  
  
  # b. Excluimos los scores del grupo de enteros para evitar doble formato
  columnas_enteras_temp   <- columnas[grepl("(?i)(usuarios|audiencia|impresiones|size|UU_On_Target|UU_Target_Compra|sales|tickets|uu)", columnas)]
  columnas_enteras        <- setdiff(columnas_enteras_temp, columnas_score)
  # --- FIN DEL CAMBIO ---
  
  
  columnas_cpm            <- columnas[grepl("(?i)^cpm", columnas)]    #(?i)^cpm$
  columnas_cpm_target     <- columnas[grepl("(?i)cpm_on_target|cpm_target_estrategico", columnas)]
  columnas_a              <- columnas[grepl("^A$", columnas)]
  columnas_b              <- columnas[grepl("^B$", columnas)]
  columnas_rmse_aicbic    <- columnas[grepl("^(RMSE|AIC|BIC)$", columnas)]
  columnas_r2             <- columnas[grepl("^R2$", columnas)]
  # columnas_enteras        <- columnas[grepl("(?i)(usuarios|audiencia|impresiones|size|UU_On_Target|UU_Target_Compra|sales|tickets|uu)", columnas)]
  columnas_ots            <- columnas[grepl("(?i)freq|ots|frecuencia", columnas)]
  
  # 🔒 Evitar colisión entre porcentaje y OTS
  columnas_ots <- setdiff(columnas_ots, columnas_porcentaje)
  columnas_porcentaje <- setdiff(columnas_porcentaje, columnas_ots)

  
  # 4. Formatear porcentajes como texto
  if (length(columnas_porcentaje) > 0) {
    for (col in columnas_porcentaje) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      if (!all(is.na(x))) {
        df_copy[[col]] <- paste0(formatC(100 * x, digits = 1, format = "f",
                                         decimal.mark = decimal_mark,
                                         big.mark = thousands_sep), " %")
      }
    }
  }
  
  # 5. GRPs
  if (length(columnas_grp) > 0) {
    for (col in columnas_grp) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      if (!all(is.na(x))) {
        df_copy[[col]] <- formatC(x, digits = 2, format = "f",
                                  decimal.mark = decimal_mark,
                                  big.mark = thousands_sep)
      }
    }
  }
  
  # 6. Inversión
  if (length(columnas_inversion) > 0) {
    for (col in columnas_inversion) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      if (!all(is.na(x))) {
        df_copy[[col]] <- formatC(x, digits = 0, format = "f",
                                  decimal.mark = decimal_mark,
                                  big.mark = thousands_sep)
      }
    }
  }
  
  # 7. CPM
  if (length(columnas_cpm) > 0) {
    for (col in columnas_cpm) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      if (!all(is.na(x))) {
        df_copy[[col]] <- formatC(x, digits = 2, format = "f",
                                  decimal.mark = decimal_mark,
                                  big.mark = thousands_sep)
      }
    }
  }
  
  # 8. CPM On Target
  if (length(columnas_cpm_target) > 0) {
    for (col in columnas_cpm_target) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      if (!all(is.na(x))) {
        df_copy[[col]] <- formatC(x, digits = 2, format = "f",
                                  decimal.mark = decimal_mark,
                                  big.mark = thousands_sep)
      }
    }
  }
  # 9. Enteros
  if (length(columnas_enteras) > 0) {
    for (col in columnas_enteras) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      if (!all(is.na(x))) {
        df_copy[[col]] <- formatC(x, digits = 0, format = "f",
                                  big.mark = thousands_sep)
      }
    }
  }
  
  # 10. A (coef)
  if (length(columnas_a) > 0) {
    for (col in columnas_a) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      df_copy[[col]] <- formatC(x, digits = 4, format = "f",
                                decimal.mark = decimal_mark,
                                big.mark = thousands_sep)
    }
  }
  
  # 11. B (coef) científico
  if (length(columnas_b) > 0) {
    for (col in columnas_b) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      df_copy[[col]] <- formatC(x, format = "e", digits = 2)
    }
  }
  
  # 12. RMSE / AIC / BIC
  if (length(columnas_rmse_aicbic) > 0) {
    for (col in columnas_rmse_aicbic) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      df_copy[[col]] <- formatC(x, digits = 4, format = "f",
                                decimal.mark = decimal_mark,
                                big.mark = thousands_sep)
    }
  }
  
  # 13. R2 como %
  if (length(columnas_r2) > 0) {
    for (col in columnas_r2) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      df_copy[[col]] <- paste0(formatC(100 * x, digits = 1, format = "f",
                                       decimal.mark = decimal_mark,
                                       big.mark = thousands_sep), " %")
    }
  }
  
  # 14. OTS
  if (length(columnas_ots) > 0) {
    for (col in columnas_ots) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      df_copy[[col]] <- formatC(x, digits = 1, format = "f",
                                decimal.mark = decimal_mark,
                                big.mark = thousands_sep)
    }
  }
  
  # 15. Traducción de columnas (opcional por idioma)
  if (!is.null(diccionario[[idioma]]$nombres_columnas_indicadores)) {
    traducciones <- diccionario[[idioma]]$nombres_columnas_indicadores
    colnames(df_copy) <- ifelse(
      names(df_copy) %in% names(traducciones),
      traducciones[names(df_copy)],
      names(df_copy)
    )
  }
  
  # 16. Formatear Scores con 1 decimal
  if (length(columnas_score) > 0) {
    for (col in columnas_score) {
      x <- suppressWarnings(as.numeric(df_copy[[col]]))
      if (!all(is.na(x))) {
        df_copy[[col]] <- formatC(x, digits = 1, format = "f",
                                  decimal.mark = decimal_mark,
                                  big.mark = thousands_sep)
      }
    }
  }
  
  # 17. Devolver tabla
  DT::datatable(df_copy, options = list(pageLength = 25), rownames = FALSE)
}

# ============================================================
# 18. Extraer y preparar datos de un medio para análisis tabular
# ============================================================
extraer_info_medio <- function(df_proc, medio, strategic_audience_size) {
  # Filtrar el medio
  df <- df_proc %>% filter(Medio == medio)
  
  # Conversión robusta del tamaño estratégico
  strategic_audience_size <- suppressWarnings(as.numeric(gsub("\\.", "", strategic_audience_size)))
  if (is.na(strategic_audience_size)) strategic_audience_size <- 1  # fallback seguro
  
  # Forzar columnas clave a numérico
  columnas_numericas <- c("Buying_Target_Size", "Strategic_Target_Max_Reach", "CPM_BT", "UU_Target_Compra")
  for (col in columnas_numericas) {
    if (col %in% names(df)) {
      df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
    }
  }
  
  # Recalcular métricas específicas del medio
  df <- df %>%
    mutate(
      Ratio_On_Target = (strategic_audience_size / Buying_Target_Size) * Strategic_Target_Max_Reach,
      Impresiones_BT = Spend / CPM_BT * 1000,
      Freq_BT = Impresiones_BT / UU_Target_Compra,
      UU_On_Target = UU_Target_Compra * Ratio_On_Target,
      Impresiones_On_Target = Impresiones_BT * Ratio_On_Target,
      Freq_On_Target = Impresiones_On_Target / UU_On_Target,
      CPM_On_Target = Spend / Impresiones_On_Target * 1000,
      Reach_On_Target = UU_On_Target / strategic_audience_size,
      #Cobertura_On_Target = UU_On_Target / strategic_audience_size  # proporción
    )
  
  # Seleccionar columnas en orden
  columnas_ordenadas <- c(
    "Medio",
    "Spend",
    "Impresiones_BT", "UU_Target_Compra", "Freq_BT", "CPM_BT",
    "Impresiones_On_Target", "UU_On_Target", "Freq_On_Target", "CPM_On_Target",
    "Reach_On_Target" #, "Cobertura_On_Target" Si queremos incluir este campo#
  )
  
  columnas_existentes <- columnas_ordenadas[columnas_ordenadas %in% names(df)]
  df_final <- df[, columnas_existentes, drop = FALSE]
  
  return(df_final)
}


# ============================================================
# 19. Simulación de curva total con mínimos y máximos por canal
# ============================================================

simular_curva_total_con_limites <- function(fit_results,
                                            strategic_audience_size,
                                            presupuesto_total = 50000000,
                                            tramo = 1000,
                                            min_inversion = NULL,
                                            max_inversion = NULL) {
  # Validaciones
  if (length(fit_results) == 0) stop("❌ No se han proporcionado curvas.")
  canales <- names(fit_results)
  if (is.null(min_inversion)) min_inversion <- setNames(rep(0, length(canales)), canales)
  if (is.null(max_inversion)) max_inversion <- setNames(rep(presupuesto_total, length(canales)), canales)
  if (is.null(names(min_inversion))) names(min_inversion) <- canales
  if (is.null(names(max_inversion))) names(max_inversion) <- canales

  # Secuencia de inversión
  seq_inv <- seq(0, presupuesto_total, by = tramo)
  cobertura_marginal <- lapply(fit_results, function(fit) {
    curva <- fit$fit_curve
    c(0, diff(curva(seq_inv)))
  })

  # ✅ Inicializar con mínimos
  inversion_actual <- min_inversion
  presupuesto_restante <- presupuesto_total - sum(inversion_actual)

  if (presupuesto_restante < 0) {
    stop("❌ El presupuesto total es inferior a la suma de mínimos requeridos.")
  }

  # Inicializar cobertura acumulada a partir de mínimos
  complemento_cobertura <- setNames(rep(1, length(canales)), canales)
  for (canal in canales) {
    idx <- which(seq_inv == inversion_actual[canal])
    if (length(idx) > 0) {
      incremento_total <- sum(cobertura_marginal[[canal]][1:idx], na.rm = TRUE)
      complemento_cobertura[canal] <- 1 - incremento_total
    }
  }

  cobertura_total_acumulada <- c()
  iteraciones <- list()
  iter <- 1

  # 🔄 Asignación incremental del resto del presupuesto
  while (presupuesto_restante >= tramo) {
    posibles <- sapply(canales, function(canal) {
      idx <- which(seq_inv == inversion_actual[canal] + tramo)
      if (length(idx) == 0) return(-Inf)
      if ((inversion_actual[canal] + tramo) > max_inversion[canal]) return(-Inf)
      cobertura_marginal[[canal]][idx]
    })

    if (all(posibles == -Inf)) break
    mejor_canal <- names(posibles)[which.max(posibles)]
    incremento_cobertura <- max(posibles)

    # Actualizar inversiones y cobertura
    inversion_actual[mejor_canal] <- inversion_actual[mejor_canal] + tramo
    complemento_cobertura[mejor_canal] <- complemento_cobertura[mejor_canal] * (1 - incremento_cobertura)
    cobertura_acumulada <- 1 - prod(complemento_cobertura)

    # ✅ Añadir fila a iteraciones
    iteraciones[[iter]] <- data.frame(
      Iteracion = iter,
      Canal = mejor_canal,
      Inversion_Asignada = inversion_actual[mejor_canal],
      Cobertura_Total = cobertura_acumulada,
      stringsAsFactors = FALSE
    )

    presupuesto_restante <- presupuesto_total - sum(inversion_actual)
    iter <- iter + 1
  }

  resumen_iteraciones <- do.call(rbind, iteraciones)

  resumen_final <- data.frame(
    Canal = canales,
    Inversion_Final = inversion_actual,
    Cobertura_Individual = 1 - complemento_cobertura,
    Usuarios_Unicos = round((1 - complemento_cobertura) * strategic_audience_size),
    Reach_On_Target = round((1 - complemento_cobertura) * 100, 1),
    stringsAsFactors = FALSE
  )

  return(list(
    resumen_iteraciones = resumen_iteraciones,
    resumen_final = resumen_final,
    diagnostico_incrementos = resumen_iteraciones  # ✅ compatible con el flujo del server
  ))
}




# ============================================================
# 20. ALGORITMO DE INCREMENTABILIDAD --- CORE DEL PROGRAMA --- Simulación dinámica de incrementos por tramos con diagnóstico completo
# ============================================================

simular_incrementos_dinamicos <- function(curvas,
                                          max_inversion = 500000,
                                          tramo = 5000,
                                          strategic_audience_size = 1000000,
                                          min_inversion = NULL,
                                          max_inversion_por_medio = NULL) {
  
  canales <- names(curvas)
  
  if (is.null(min_inversion)) {
    min_inversion <- setNames(rep(0, length(canales)), canales)
  }
  if (is.null(max_inversion_por_medio)) {
    max_inversion_por_medio <- setNames(rep(max_inversion, length(canales)), canales)
  }
  
  # ✅ Validar presupuesto suficiente para cubrir mínimos
  suma_minimos <- sum(min_inversion)
  if (suma_minimos > max_inversion) {
    stop("❌ El presupuesto total es inferior a la suma de mínimos requeridos.")
  }
  
  # ✅ Estado inicial con mínimos ya asignados
  estado <- data.frame(
    Canal = canales,
    Tramo_Actual = floor(as.numeric(min_inversion[canales]) / tramo) + 1,
    Inversion_Acumulada = as.numeric(min_inversion[canales]),
    Cobertura_Acumulada = mapply(function(canal, inv) {
      curvas[[canal]]$fit_curve(inv)
    }, canal = canales, inv = min_inversion[canales]),
    stringsAsFactors = FALSE
  )
  
  resultados <- list()
  
  # ✅ Calcular presupuesto restante
  presupuesto_restante <- max_inversion - sum(estado$Inversion_Acumulada)
  max_tramos <- floor(presupuesto_restante / tramo)
  
  for (iter in 1:max_tramos) {
    candidatos <- lapply(1:nrow(estado), function(i) {
      canal <- estado$Canal[i]
      tramo_actual <- estado$Tramo_Actual[i]
      inv_ant <- (tramo_actual - 1) * tramo
      inv_nue <- tramo_actual * tramo
      
      if (inv_nue > max_inversion_por_medio[canal]) return(NULL)
      
      cov_ant <- curvas[[canal]]$fit_curve(inv_ant)
      cov_nue <- curvas[[canal]]$fit_curve(inv_nue)
      incremento <- cov_nue - cov_ant
      
      data.frame(
        Canal = canal,
        Tramo = tramo_actual,
        Inversion_Anterior = inv_ant,
        Inversion_Actual = inv_nue,
        Cobertura_Anterior = cov_ant,
        Cobertura_Actual = cov_nue,
        Incremento = incremento,
        stringsAsFactors = FALSE
      )
    })
    
    df_candidatos <- bind_rows(candidatos)
    if (nrow(df_candidatos) == 0) break
    
    ganador <- df_candidatos[which.max(df_candidatos$Incremento), ]
    
    estado$Tramo_Actual[estado$Canal == ganador$Canal] <- estado$Tramo_Actual[estado$Canal == ganador$Canal] + 1
    estado$Inversion_Acumulada[estado$Canal == ganador$Canal] <- ganador$Inversion_Actual
    estado$Cobertura_Acumulada[estado$Canal == ganador$Canal] <- ganador$Cobertura_Actual
    
    covs_acumuladas <- estado$Cobertura_Acumulada
    cobertura_total_sainsbury <- 1 - prod(1 - covs_acumuladas)
    
    fila <- cbind(
      ganador,
      Total_Inversion = sum(estado$Inversion_Acumulada),
      t(setNames(estado$Cobertura_Acumulada, paste0("Cov_", estado$Canal))),
      t(setNames(estado$Inversion_Acumulada, paste0("Inv_", estado$Canal))),
      Cobertura_Total_Sainsbury = cobertura_total_sainsbury
    )
    
    resultados[[iter]] <- fila
  }
  
  if (length(resultados) == 0) {
    # ⚠️ Caso sin resultados: devolver estructura vacía válida
    return(data.frame(
      Total_Inversion = numeric(0),
      Cobertura_Total_Sainsbury = numeric(0)
    ))
  }
  
  return(bind_rows(resultados))
}




# ============================================================
# 21. Generar y ajustar curva total a partir de iteraciones optimizadas
# ============================================================
generar_y_ajustar_curva_total <- function(df_diagnostico) {
  if (!all(c("Total_Inversion", "Cobertura_Total_Sainsbury") %in% names(df_diagnostico))) {
    stop("❌ Faltan columnas necesarias para ajustar la curva total.")
  }
  
  curva_total <- df_diagnostico %>%
    dplyr::select(Inversion = Total_Inversion, Cobertura = Cobertura_Total_Sainsbury) %>%
    dplyr::arrange(Inversion)
  
  ajuste <- ajustar_curva(curva_total)
  
  return(list(
    datos = curva_total,
    ajuste = ajuste
  ))
}


# ============================================================
# 22. Generar curva total base como spline ajustado exactamente a 100M
# ============================================================
generar_curva_total_spline <- function(curvas, strategic_audience_size, presupuesto_max = 100000000, tramo = 100) {
  diagnostico <- simular_incrementos_dinamicos(
    curvas,
    max_inversion = presupuesto_max,
    tramo = tramo,
    strategic_audience_size = strategic_audience_size
  )
  
  if (!all(c("Total_Inversion", "Cobertura_Total_Sainsbury") %in% names(diagnostico))) {
    stop("❌ Faltan columnas necesarias para generar la curva spline.")
  }
  
  curva_total <- diagnostico %>%
    dplyr::select(Inversion = Total_Inversion, Cobertura = Cobertura_Total_Sainsbury) %>%
    dplyr::arrange(Inversion)
  
  spline_fit <- stats::splinefun(x = curva_total$Inversion, y = curva_total$Cobertura, method = "monoH.FC")
  
  return(list(
    datos = curva_total,
    spline = spline_fit,
    strategic_audience_size = strategic_audience_size
  ))
}

# ============================================================
# 23. Función auxiliar para predecir cobertura total desde curva spline
# ============================================================
predecir_cobertura_total <- function(inversion, curva_base) {
  if (is.null(curva_base) || is.null(curva_base$spline)) return(NA)
  inversion <- pmin(inversion, max(curva_base$datos$Inversion, na.rm = TRUE))
  return(curva_base$spline(inversion))
}

# ============================================================
# 24. Generar Curva de Cobertura Total Base (presupuesto amplio)
# ============================================================
generar_curva_total_base <- function(curvas,
                                     strategic_audience_size,
                                     presupuesto_max = 100000000,
                                     tramo = 100) {
  # ---- Validaciones previas ----
  if (length(curvas) == 0 || !is.list(curvas)) stop("❌ Debe proporcionar una lista de curvas.")
  if (is.null(strategic_audience_size) || is.na(strategic_audience_size) || strategic_audience_size <= 0)
    stop("❌ Tamaño de audiencia estratégica inválido.")
  
  # ---- Paso 1: Simular diagnóstico completo paso a paso ----
  diagnostico <- simular_incrementos_dinamicos(
    curvas,
    max_inversion = presupuesto_max,
    tramo = tramo,
    strategic_audience_size = strategic_audience_size
  )
  
  if (!all(c("Total_Inversion", "Cobertura_Total_Sainsbury") %in% names(diagnostico))) {
    stop("❌ Faltan columnas necesarias para estimar la curva total.")
  }
  
  # ---- Paso 2: Extraer puntos de la curva ----
  curva_total <- diagnostico %>%
    dplyr::select(Inversion = Total_Inversion, Cobertura = Cobertura_Total_Sainsbury) %>%
    dplyr::arrange(Inversion)
  
  # ---- Paso 3: Ajustar con la fórmula estándar ----
  ajuste <- ajustar_curva(curva_total)
  
  # ---- Salida completa y estructurada ----
  return(list(
    diagnostico = diagnostico,
    datos = curva_total,
    ajuste = ajuste
  ))
}


# ============================================================
# 🧪 FUNCIÓN DE DEPURACIÓN: Estado de la curva total ajustada
# ============================================================
debug_curva_total <- function(rv) {
  cat("\n================== 🧪 DEBUG: Estado de la curva total ==================\n")
  
  # ---- 1. Comprobamos si el resumen de la curva total está disponible
  if (is.null(rv$resultado_incrementos$resumen_total_curve)) {
    cat("❌ resumen_total_curve está NULL\n")
  } else if (nrow(rv$resultado_incrementos$resumen_total_curve) == 0) {
    cat("⚠️ resumen_total_curve está vacío\n")
  } else {
    cat("✅ resumen_total_curve disponible:\n")
    print(rv$resultado_incrementos$resumen_total_curve)
  }
  
  # ---- 2. Comprobamos si existen los datos usados para la curva total
  cat("\n[DEBUG] --- Estado de datos_total_curve ---\n")
  if (is.null(rv$resultado_incrementos$datos_total_curve)) {
    cat("❌ datos_total_curve está NULL\n")
  } else {
    cat("✅ Primeras filas de datos_total_curve:\n")
    print(head(rv$resultado_incrementos$datos_total_curve))
  }
  
  # ---- 3. Comprobamos si el objeto ajuste_total_curve (fit) está definido
  cat("\n[DEBUG] --- Estado de ajuste_total_curve ---\n")
  if (is.null(rv$resultado_incrementos$ajuste_total_curve)) {
    cat("❌ ajuste_total_curve está NULL\n")
  } else {
    cat("✅ ajuste_total_curve (estructura):\n")
    print(str(rv$resultado_incrementos$ajuste_total_curve))
  }
  
  cat("======================================================================\n")
}


# 25 Fecha segura

# ---- Función para convertir fechas de forma segura ----
convertir_a_fecha_segura <- function(fecha_raw) {
  if (inherits(fecha_raw, "Date")) return(fecha_raw)
  if (is.null(fecha_raw) || is.na(fecha_raw) || fecha_raw == "") return(NA)
  
  formatos_posibles <- c("%d/%m/%Y", "%Y-%m-%d", "%d-%m-%Y", "%m/%d/%Y", "%d/%m/%y")
  
  for (fmt in formatos_posibles) {
    fecha <- suppressWarnings(as.Date(fecha_raw, format = fmt))
    if (!is.na(fecha)) return(fecha)
  }
  return(NA)
}



# =========================================================================
# ---- CAPÍTULO KPI: Funciones para Optimización y Resúmenes ----
# =========================================================================

# 1. Crea una función de curva INCREMENTAL a partir de sus parámetros.
#    Esta es la función que usaremos para los KPIs.
crear_funcion_curva_incremental <- function(potencial, speed) {
  force(potencial)
  force(speed)
  
  function(spend) {
    spend <- as.numeric(spend)
    spend[spend < 0] <- 0
    valor_incremental <- potencial * (1 - exp(-speed * spend))
    return(valor_incremental)
  }
}

# 2. Simulación incremental para KPIs.
#    Devuelve tanto el resultado final como los pasos intermedios.
simular_incrementos_kpi <- function(lista_curvas_incrementales,
                                    presupuesto_total,
                                    tramo = 100,
                                    min_inversion = NULL,
                                    max_inversion = NULL) {
  
  canales <- names(lista_curvas_incrementales)
  if (length(canales) == 0) stop("La lista de curvas incrementales está vacía.")
  
  if (is.null(min_inversion)) min_inversion <- setNames(rep(0, length(canales)), canales)
  if (is.null(max_inversion)) max_inversion <- setNames(rep(presupuesto_total, length(canales)), canales)
  
  if (sum(min_inversion, na.rm = TRUE) > presupuesto_total) {
    stop("El presupuesto total es inferior a la suma de las inversiones mínimas requeridas.")
  }
  
  inversion_actual <- min_inversion
  presupuesto_restante <- presupuesto_total - sum(inversion_actual, na.rm = TRUE)
  iteraciones <- list()
  iter <- 1
  
  while (presupuesto_restante >= tramo) {
    incrementos_marginales <- sapply(canales, function(canal) {
      inv_actual_canal <- inversion_actual[[canal]]
      if (inv_actual_canal >= max_inversion[[canal]]) return(-Inf)
      kpi_actual <- lista_curvas_incrementales[[canal]](inv_actual_canal)
      kpi_siguiente <- lista_curvas_incrementales[[canal]](inv_actual_canal + tramo)
      return(kpi_siguiente - kpi_actual)
    })
    
    if (max(incrementos_marginales, na.rm = TRUE) <= 0) break
    
    mejor_canal <- names(which.max(incrementos_marginales))
    inversion_actual[mejor_canal] <- inversion_actual[mejor_canal] + tramo
    presupuesto_restante <- presupuesto_restante - tramo
    
    kpi_incremental_iter <- sapply(canales, function(c) lista_curvas_incrementales[[c]](inversion_actual[c]))
    
    iteraciones[[iter]] <- data.frame(
      Inversion = sum(inversion_actual),
      Contribucion_Total = sum(kpi_incremental_iter)
    )
    iter <- iter + 1
  }
  
  kpi_incremental_final <- sapply(canales, function(c) lista_curvas_incrementales[[c]](inversion_actual[c]))
  
  resumen_final <- tibble::tibble(
    Canal = canales,
    Inversion = as.numeric(inversion_actual),
    KPI_Incremental = as.numeric(kpi_incremental_final)
  ) %>% mutate(
    Share_of_Investment = ifelse(sum(Inversion) > 0, Inversion / sum(Inversion), 0)
  )
  
  return(list(
    resumen_final = resumen_final,
    iteraciones = dplyr::bind_rows(iteraciones)
  ))
}

# =========================================================================
# ---- SECCIÓN REACH: Funciones Específicas para Resultados de Reach ----
# =========================================================================


# Crea la tabla de resultados detallada para una optimización de Reach.
# Versión CORREGIDA Y FINAL: Calcula bien el Share y los Totales.

generar_tabla_resumen_reach <- function(reach_opt_results, datos_procesados, datos_setup) {
  
  # --- Validaciones ---
  if (is.null(reach_opt_results) || is.null(datos_procesados) || is.null(datos_setup)) {
    return(tibble::tibble(Error = "Datos de entrada insuficientes."))
  }
  
  # --- Datos de Partida ---
  df_final <- reach_opt_results$resumen_final
  strategic_audience_size <- as.numeric(datos_setup$Tamaño_Audiencia_Estratégica[1])
  
  # --- 1. Unir CPM Target Estratégico desde los datos procesados ---
  cpm_lookup <- datos_procesados %>%
    dplyr::distinct(Medio, .keep_all = TRUE) %>%
    dplyr::select(Medio, CPM_On_Target)
  
  df_final <- df_final %>%
    dplyr::left_join(cpm_lookup, by = c("Canal" = "Medio"))
  
  # --- 2. Calcular Impresiones, Frecuencia y Share por canal ---
  # Aseguramos que la columna de inversión se llame Inversion_Final para los cálculos
  if("Inversion" %in% names(df_final) && !"Inversion_Final" %in% names(df_final)){
    df_final <- df_final %>% dplyr::rename(Inversion_Final = Inversion)
  }
  
  df_final <- df_final %>%
    dplyr::mutate(
      Usuarios_Unicos = Cobertura_Individual * strategic_audience_size,
      Impresiones_Estrategicas = ifelse(!is.na(CPM_On_Target) & CPM_On_Target > 0, Inversion_Final / CPM_On_Target * 1000, 0),
      Frecuencia_Media = ifelse(Usuarios_Unicos > 0, Impresiones_Estrategicas / Usuarios_Unicos, 0),
      Share_of_Investment = Inversion_Final / sum(Inversion_Final),
    )
  
  # --- 3. Calcular la fila de TOTALES ---
  inversion_total   <- sum(df_final$Inversion_Final, na.rm = TRUE)
  # La cobertura total es el último valor en la tabla de iteraciones del optimizador.
  cobertura_total <- if (!is.null(reach_opt_results$resumen_iteraciones) && nrow(reach_opt_results$resumen_iteraciones) > 0) {
    tail(reach_opt_results$resumen_iteraciones$Cobertura_Total, 1)
  } else {
    # Como fallback, si no hay iteraciones, la calculamos con la fórmula de Sainsbury
    1 - prod(1 - df_final$Cobertura_Individual)
  }
  usuarios_total    <- round(cobertura_total * strategic_audience_size)
  impresiones_total <- sum(df_final$Impresiones_Estrategicas, na.rm = TRUE)
  
  cpm_total <- ifelse(impresiones_total > 0, inversion_total / impresiones_total * 1000, 0)
  frecuencia_total <- ifelse(usuarios_total > 0, impresiones_total / usuarios_total, 0)
  
  # --- 4. Crear el data.frame de la fila TOTAL ---
  df_total <- tibble::tibble(
    Canal = "TOTAL",
    Inversion_Final = inversion_total,
    Cobertura_Individual = cobertura_total,
    Usuarios_Unicos = usuarios_total,
    CPM_On_Target = cpm_total,
    Impresiones_Estrategicas = impresiones_total,
    Frecuencia_Media = frecuencia_total,
    Share_of_Investment = 1.0,
    Reach_On_Target = cobertura_total * 100 
  )
  
  # --- 5. Unir y ordenar las columnas para asegurar la consistencia ---
  cols_order <- c("Canal", "Inversion_Final", "Cobertura_Individual", "Usuarios_Unicos", 
                  "Reach_On_Target", "CPM_On_Target", "Impresiones_Estrategicas", 
                  "Frecuencia_Media", "Share_of_Investment")
  
  # Reordenamos las columnas en ambas tablas para que coincidan antes de unir
  df_final_ordered <- df_final %>% select(any_of(cols_order))
  df_total_ordered <- df_total %>% select(any_of(cols_order))
  
  print("Tabla Reach")
  print(df_final_ordered)
  print ("Total")
  print(df_total_ordered)
  
  dplyr::bind_rows(df_final_ordered, df_total_ordered)
}

########## HASTA AQUÍ TODO BIEN -----



# =========================================================================
# ---- CAPÍTULO KPI: FUNCIONES PARA OPTIMIZACIÓN Y RESÚMENES (VERSIÓN FINAL CON TRAZABILIDAD) ----
# =========================================================================

# --- 1. FUNCIÓN BASE ---
crear_funcion_curva_incremental <- function(potencial, speed) {
  force(potencial); force(speed)
  function(spend) {
    spend <- as.numeric(spend); spend[spend < 0] <- 0
    return(potencial * (1 - exp(-speed * spend)))
  }
}

# --- 2. MOTORES DE CÁLCULO ---
#' Simulación para KPIs Bounded (Percentage y Reach).
#' @description Calcula el mix óptimo para KPIs no aditivos.
#' @return Una lista con 'resumen_iteraciones' y 'resumen_final'.
simular_kpi_bounded <- function(lista_curvas, presupuesto_total, tramo = 100, min_inversion = NULL, max_inversion = NULL) {
  
  cat("  [HELPER - MOTOR] -> Ejecutando 'simular_kpi_bounded'.\n")
  
  canales <- names(lista_curvas)
  if (is.null(min_inversion)) min_inversion <- setNames(rep(0, length(canales)), canales)
  if (is.null(max_inversion)) max_inversion <- setNames(rep(presupuesto_total, length(canales)), canales)
  
  inversion_actual <- min_inversion
  presupuesto_restante <- presupuesto_total - sum(inversion_actual, na.rm = TRUE)
  iteraciones <- list()
  
  iter <- 1
  while(presupuesto_restante >= tramo) {
    mejoras <- sapply(canales, function(canal) {
      inv_actual_canal <- inversion_actual[[canal]]
      if (inv_actual_canal >= max_inversion[[canal]]) return(-Inf)
      kpi_actual <- lista_curvas[[canal]](inv_actual_canal)
      kpi_siguiente <- lista_curvas[[canal]](inv_actual_canal + tramo)
      return(kpi_siguiente - kpi_actual)
    })
    
    if (max(mejoras, na.rm = TRUE) <= 0) break
    
    mejor_canal <- names(which.max(mejoras))
    inversion_actual[mejor_canal] <- inversion_actual[mejor_canal] + tramo
    presupuesto_restante <- presupuesto_restante - tramo
    
    contribuciones_actuales <- sapply(canales, function(c) lista_curvas[[c]](inversion_actual[c]))
    iteraciones[[iter]] <- data.frame(
      Inversion_Asignada = sum(inversion_actual),
      Cobertura_Total = 1 - prod(1 - contribuciones_actuales)
    )
    iter <- iter + 1
  }
  
  # CORRECCIÓN DEFINITIVA: Se calcula el valor final DESPUÉS del bucle.
  valor_incremental_final <- sapply(canales, function(c) lista_curvas[[c]](inversion_actual[c]))
  
  # Se construye la tabla de forma robusta para evitar errores de longitud.
  resumen_final <- tibble(Canal = names(inversion_actual), Inversion_Final = as.numeric(inversion_actual)) %>%
    left_join(
      tibble::enframe(valor_incremental_final, name = "Canal", value = "Valor_Incremental"),
      by = "Canal"
    )
  
  cat("    [HELPER - MOTOR] <- 'simular_kpi_bounded' completado. Tabla de resultados brutos generada:\n")
  print(head(resumen_final))
  
  return(list(
    resumen_iteraciones = dplyr::bind_rows(iteraciones),
    resumen_final = resumen_final
  ))
}

#' Simulación para KPIs aditivos (Business).
#' @description Calcula el mix óptimo para KPIs aditivos.
simular_kpi_business <- function(lista_curvas, presupuesto_total, tramo = 100, min_inversion = NULL, max_inversion = NULL) {
  
  cat("  [HELPER - MOTOR] -> Ejecutando 'simular_kpi_business'.\n")
  
  canales <- names(lista_curvas)
  if (is.null(min_inversion)) min_inversion <- setNames(rep(0, length(canales)), canales)
  if (is.null(max_inversion)) max_inversion <- setNames(rep(presupuesto_total, length(canales)), canales)
  
  inversion_actual <- min_inversion
  presupuesto_restante <- presupuesto_total - sum(inversion_actual, na.rm = TRUE)
  iteraciones <- list()
  
  iter <- 1
  while (presupuesto_restante >= tramo) {
    incrementos_marginales <- sapply(canales, function(canal) {
      if (inversion_actual[[canal]] >= max_inversion[[canal]]) return(-Inf)
      kpi_actual <- lista_curvas[[canal]](inversion_actual[[canal]])
      kpi_siguiente <- lista_curvas[[canal]](inversion_actual[[canal]] + tramo)
      return(kpi_siguiente - kpi_actual)
    })
    if (max(incrementos_marginales, na.rm = TRUE) <= 0) break
    
    mejor_canal <- names(which.max(incrementos_marginales))
    inversion_actual[mejor_canal] <- inversion_actual[mejor_canal] + tramo
    presupuesto_restante <- presupuesto_restante - tramo
    
    iteraciones[[iter]] <- data.frame(
      Inversion = sum(inversion_actual),
      Contribucion_Total = sum(sapply(canales, function(c) lista_curvas[[c]](inversion_actual[c])))
    )
    iter <- iter + 1
  }
  
  valor_incremental_final <- sapply(canales, function(c) lista_curvas[[c]](inversion_actual[c]))
  
  # CORRECCIÓN SHARE OF INVESTMENT: Se añade en la tabla final en server.R.
  # Esta función ahora solo devuelve los datos brutos.
  resumen_final <- tibble(Canal = names(inversion_actual), Inversion_Final = as.numeric(inversion_actual)) %>%
    left_join(tibble::enframe(valor_incremental_final, name = "Canal", value = "Valor_Incremental"), by = "Canal")
  
  cat("    [HELPER - MOTOR] <- 'simular_kpi_business' completado. Tabla de resultados brutos generada:\n")
  print(head(resumen_final))
  
  return(list(
    resumen_final = resumen_final,
    iteraciones = dplyr::bind_rows(iteraciones)
  ))
}


# --- 3. FUNCIÓN "WORKER" CENTRAL ---
# Orquesta el proceso: llama al motor Y AL FORMATEADOR correctos.

optimizar_y_formatear_kpi <- function(kpi_a_optimizar, df_kpis_completo, presupuesto, min_inv, max_inv) {
  
  cat("\n  [WORKER] -> Entrando en 'optimizar_y_formatear_kpi' para:", kpi_a_optimizar, "\n")
  
  df_kpi <- df_kpis_completo %>% filter(kpi == kpi_a_optimizar)
  if(nrow(df_kpi) == 0) { 
    cat("  [WORKER] <- ERROR: No se encontraron datos para este KPI.\n"); return(NULL) 
  }
  
  tipo_de_kpi <- df_kpi$kpi_type[1]
  baseline_kpi <- df_kpi$baseline[1]
  if(is.na(baseline_kpi)) { baseline_kpi <- 0 }
  
  cat(sprintf("    -> Datos leídos: Tipo='%s', Baseline='%s'\n", tipo_de_kpi, baseline_kpi))
  
  curvas_kpi <- list()
  for (i in 1:nrow(df_kpi)) {
    fila <- df_kpi[i, ]; curvas_kpi[[fila$media]] <- crear_funcion_curva_incremental(fila$potential, fila$speed)
  }
  
  canales_kpi <- names(curvas_kpi)
  min_inv_kpi <- min_inv[names(min_inv) %in% canales_kpi]
  max_inv_kpi <- max_inv[names(max_inv) %in% canales_kpi]
  
  resultado_bruto <- NULL
  
  # 1. Llamar al MOTOR de cálculo correcto
  if (tipo_de_kpi == "Business") {
    resultado_bruto <- simular_kpi_business(
      lista_curvas = curvas_kpi, presupuesto_total = presupuesto,
      min_inversion = min_inv_kpi, max_inversion = max_inv_kpi
    )
  } else if (tipo_de_kpi %in% c("Percentage", "Brand Health")) {
    resultado_bruto <- simular_kpi_bounded(
      lista_curvas = curvas_kpi, presupuesto_total = presupuesto,
      min_inversion = min_inv_kpi, max_inversion = max_inv_kpi
    )
  }
  
  if (is.null(resultado_bruto)) { 
    cat("  [WORKER] <- ERROR: El motor de cálculo no devolvió resultados.\n"); return(NULL) 
  }
  
  # 2. Llamar al FORMATEADOR de tabla universal
  cat("    -> Llamando a 'formatear_tabla_kpi_generica'...\n")
  tabla_final_formateada <- formatear_tabla_kpi_generica(
    raw_results = resultado_bruto, 
    kpi_name = kpi_a_optimizar,
    tipo = tipo_de_kpi, 
    baseline = baseline_kpi,
    presupuesto_total = presupuesto
  )
  
  cat("  [WORKER] <- Proceso completado. Devolviendo objeto final.\n")
  
  # 3. Devolver un objeto con una estructura consistente y la tabla final
  return(list(
    df_final = tabla_final_formateada, # La tabla final para la UI
    raw_results = resultado_bruto,     # Los resultados brutos para los gráficos
    curvas = curvas_kpi, 
    tipo = tipo_de_kpi, 
    baseline = baseline_kpi
  ))
}

#' Formateador Universal para KPIs genéricos (VERSIÓN FINAL Y CORREGIDA)
#' @description Crea una tabla estándar con la estructura: Baseline, Medios, Total.
#'              Calcula el Share of Investment sobre el presupuesto total.
formatear_tabla_kpi_generica <- function(raw_results, kpi_name, tipo, baseline, presupuesto_total) {
  resumen_bruto <- raw_results$resumen_final
  
  
  print("Datos sobre presupuesto total")
  print(presupuesto_total)
  print("Datos sobre los presupuestos asignados")
  print(resumen_bruto$Inversion_Final)
  
  print(resumen_bruto$Inversion_Final / presupuesto_total)
  
  
  
  
  # --- Filas para cada medio ---
  # Se calcula el Share of Investment usando el presupuesto_total
  df_medios <- resumen_bruto %>%
    mutate(
      Share_of_Investment = resumen_bruto$Inversion_Final / presupuesto_total
    ) %>%
    rename(!!kpi_name := Valor_Incremental) %>%
    select(Canal, Inversion_Final, Share_of_Investment, !!kpi_name)
  
  # --- Fila para el Baseline ---
  # Se crea con la misma estructura de columnas para que la unión sea perfecta
  df_baseline <- tibble(
    Canal = "Baseline",
    Inversion_Final = NA_real_,
    Share_of_Investment = NA_real_,
    !!kpi_name := baseline
  )
  
  # --- Fila de Totales ---
  inversion_total <- sum(df_medios$Inversion_Final, na.rm = TRUE)
  
  valor_total_kpi <- if (tipo == "Business") {
    baseline + sum(df_medios[[kpi_name]], na.rm = TRUE)
  } else { # Percentage
    incremental_total <- if (nrow(raw_results$resumen_iteraciones) > 0) { 
      tail(raw_results$resumen_iteraciones$Cobertura_Total, 1) 
    } else { 0 }
    baseline + incremental_total
  }
  
  df_total <- tibble(
    Canal = "TOTAL",
    Inversion_Final = inversion_total,
    Share_of_Investment = 1,
    !!kpi_name := valor_total_kpi
  )
  
  # --- Unión final en el orden correcto ---
  bind_rows(df_baseline, df_medios, df_total)
}



### ----- Hasta aquí, todo ok!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


########################################################
# CAPÍTULO 13. OPTIMIZACIÓN PONDERADA
########################################################


# Comenzamos el proceso de optimización ponderada
#' Unifica las curvas de Reach y KPIs en una única estructura de lista estandarizada.
#'
#' @param curvas_reach La lista de curvas ajustadas para Reach (de rv$ajustes_por_medio).
#' @param datos_kpis El data.frame de KPIs cargado del template (de rv$datos_cargados$kpis).
#' @return Un único objeto de lista con todas las curvas en un formato estándar.
preparar_curvas_unificadas <- function(curvas_reach, datos_kpis) {
  
  cat("\n--- DEBUG (helper): Iniciando 'preparar_curvas_unificadas' ---\n")
  
  curvas_unificadas <- list()
  
  # Añadir curvas de Reach
  if (!is.null(curvas_reach)) {
    curvas_unificadas$Reach <- curvas_reach
    cat("-> Curvas de Reach añadidas.\n")
  } else {
    curvas_unificadas$Reach <- list()
  }
  
  # Procesar y adaptar curvas de otros KPIs
  if (!is.null(datos_kpis)) {
    kpis_del_template <- unique(datos_kpis$kpi)
    
    for (kpi_actual in kpis_del_template) {
      cat(sprintf("-> Procesando y estandarizando curvas para el KPI: '%s'\n", kpi_actual))
      df_kpi <- datos_kpis %>% filter(kpi == kpi_actual)
      lista_curvas_kpi <- list()
      
      for (i in 1:nrow(df_kpi)) {
        fila <- df_kpi[i,]
        
        # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
        # --- CAMBIO CLAVE: Creamos una lista con 5 elementos ---
        # Se añaden 'metrica_ajuste = NULL' y 'channel' para igualar la estructura.
        lista_curvas_kpi[[fila$media]] <- list(
          a = fila$potential,
          b = fila$speed,
          fit_curve = crear_funcion_curva_incremental(fila$potential, fila$speed),
          metrica_ajuste = NULL, # Se añade como placeholder
          channel = fila$media   # Se añade para consistencia
        )
        # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
      }
      curvas_unificadas[[kpi_actual]] <- lista_curvas_kpi
    }
  }
  
  cat("--- DEBUG (helper): Proceso de unificación finalizado ---\n")
  cat("-> Verificando la ESTRUCTURA ESTANDARIZADA del objeto 'curvas_unificadas':\n")
  str(curvas_unificadas, max.level = 2)
  
  return(curvas_unificadas)
}

# En helper_functions.R

#' Crea y devuelve la función que calcula la puntuación ponderada total.
#'
#' @param curvas_unificadas La lista estandarizada de todas las curvas.
#' @param parametros_kpi El data.frame con baseline y potential_total por KPI.
#' @param pesos_norm Los pesos normalizados para cada KPI.
#' @return Una función que toma un vector de inversiones y devuelve una única puntuación.
crear_motor_puntuacion <- function(curvas_unificadas, parametros_kpi, pesos_norm) {
  
  cat("--- DEBUG (helper): Creando el motor de puntuación (v3, con lógica por kpi_type) ---\n")
  
  kpis_activos <- names(curvas_unificadas)
  
  return(function(inversiones) {
    puntuacion_final <- 0
    
    for (kpi_name in kpis_activos) {
      if (kpi_name %in% names(pesos_norm) && pesos_norm[kpi_name] > 0) {
        
        curvas_kpi <- curvas_unificadas[[kpi_name]]
        
        contribuciones_ind <- sapply(names(curvas_kpi), function(canal) {
          if(canal %in% names(inversiones) && is.function(curvas_kpi[[canal]]$fit_curve)) {
            return(curvas_kpi[[canal]]$fit_curve(inversiones[canal]))
          }
          return(0)
        })
        
        # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
        # --- LÓGICA DE NORMALIZACIÓN CORREGIDA POR TIPO DE KPI ---
        
        # Obtenemos los parámetros para el KPI actual
        param_kpi <- parametros_kpi %>% filter(kpi == kpi_name)
        
        # Si no hay parámetros, saltamos a la siguiente iteración
        if(nrow(param_kpi) == 0 && kpi_name != "Reach") next
        
        # Decidimos qué fórmula usar basándonos en el kpi_type
        tipo_de_kpi <- if(kpi_name == "Reach") "Percentage" else param_kpi$kpi_type
        
        
        if (tipo_de_kpi %in% c("Percentage", "Brand Health", "Influence")) {
          
          # 1. Normalizamos las contribuciones individuales ANTES de agregarlas
          contribuciones_normalizadas <- if (tipo_de_kpi == "Influence") {
            contribuciones_ind / 10000 # Normaliza el score absoluto (ej: 2457 -> 0.2457)
          } else {
            contribuciones_ind # Los porcentajes ya están en escala 0-1
          }
          
          # 2. Aplicamos Sainsbury a los valores ya normalizados (0-1)
          valor_agregado_normalizado <- 1 - prod(1 - contribuciones_normalizadas, na.rm = TRUE)
          
          # 3. El resultado ya está en la escala correcta (0-1) para la ponderación
          valor_normalizado <- valor_agregado_normalizado
        
        
        # if (tipo_de_kpi == "Percentage" || tipo_de_kpi == "Brand Health" || tipo_de_kpi == "Influence" ) {
        #   # Para KPIs NO ADITIVOS (acotados), usamos Sainsbury
        #   valor_agregado_incremental <- 1 - prod(1 - contribuciones_ind, na.rm = TRUE)
        #   # El resultado ya está normalizado (es un %)
        #   valor_normalizado <- valor_agregado_incremental
          
        } else { # Asumimos que el resto (ej: "Business") son ADITIVOS
          valor_agregado_incremental <- sum(contribuciones_ind, na.rm = TRUE)
          # Normalizamos dividiendo por el potencial total
          pot_total <- param_kpi$potential_total
          valor_normalizado <- ifelse(pot_total > 0, valor_agregado_incremental / pot_total, 0)
        }
        # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
        
        # Añadimos la contribución ponderada a la puntuación final
        puntuacion_final <- puntuacion_final + (pesos_norm[kpi_name] * valor_normalizado)
      }
    }
    
    #Control en consola........
    if(sample(1:500, 1) == 1){
      cat("--- DEBUG (motor_puntuacion): Puntuación calculada =", puntuacion_final, "---\n")
    }
    
    return(puntuacion_final)
  })
}

#' Ejecuta el algoritmo de optimización incremental genérico.
#'
#' @param canales_a_optimizar Vector con los nombres de los canales.
#' @param funcion_puntuacion La función creada por crear_motor_puntuacion.
#' @param presupuesto_total El presupuesto total.
#' @param min_inversion Vector de inversiones mínimas.
#' @param max_inversion Vector de inversiones máximas.
#' @param tramo El tamaño de cada bloque de inversión.
#' @return Un data.frame con la distribución óptima de la inversión.

# Reemplaza la función existente por esta versión completa. Es la definitiva.
ejecutar_optimizacion_incremental <- function(canales_a_optimizar, funcion_puntuacion, presupuesto_total, 
                                              min_inversion, max_inversion, tramo) {
  
  cat("--- DEBUG (helper): Iniciando 'ejecutar_optimizacion_incremental' v10 (con Fase 2 Proporcional)\n")
  
  # --- Estado inicial ---
  inversion_actual <- min_inversion[canales_a_optimizar]
  names(inversion_actual) <- canales_a_optimizar
  presupuesto_restante <- presupuesto_total - sum(inversion_actual, na.rm = TRUE)
  
  iter <- 0
  max_iter <- floor(presupuesto_restante / tramo) + 5
  
  # ===================================================================
  # ## FASE 1: BUCLE DE OPTIMIZACIÓN PRINCIPAL (ASIGNACIÓN EN BLOQUES)
  # ===================================================================
  while (presupuesto_restante >= tramo && iter < max_iter) {
    iter <- iter + 1
    puntuacion_actual <- funcion_puntuacion(inversion_actual)
    
    mejoras <- sapply(canales_a_optimizar, function(canal) {
      if (inversion_actual[canal] >= max_inversion[canal]) return(-Inf)
      inversion_simulada <- inversion_actual
      inversion_simulada[canal] <- inversion_simulada[canal] + tramo
      puntuacion_nueva <- funcion_puntuacion(inversion_simulada)
      return(puntuacion_nueva - puntuacion_actual)
    })
    names(mejoras) <- canales_a_optimizar
    
    mejor_mejora <- max(mejoras, na.rm = TRUE)
    mejor_canal_iter <- NULL
    
    if (mejor_mejora > 1e-9) {
      mejor_canal_iter <- names(mejoras)[which.max(mejoras)]
    } else {
      max_inv_filtrado <- max_inversion[names(inversion_actual)]
      canales_disponibles <- names(which(inversion_actual < max_inv_filtrado))
      if (length(canales_disponibles) > 0) {
        mejor_canal_iter <- canales_disponibles[1]
      } else {
        break
      }
    }
    
    if (!is.null(mejor_canal_iter)) {
      if (length(mejor_canal_iter) > 1) mejor_canal_iter <- mejor_canal_iter[1]
      inversion_actual[mejor_canal_iter] <- inversion_actual[mejor_canal_iter] + tramo
      presupuesto_restante <- presupuesto_restante - tramo
    } else {
      break
    }
  }
  
  # ======================================================================================
  # ## FASE 2: AJUSTE FINAL (DISTRIBUCIÓN PROPORCIONAL E ITERATIVA DEL REMANENTE)
  # ======================================================================================
  if (presupuesto_restante > 0) {
    cat(paste("-> FASE 2: Presupuesto restante a distribuir:", round(presupuesto_restante, 2), "\n"))
    
    presupuesto_a_distribuir <- presupuesto_restante
    
    # Bucle para distribuir el remanente de forma iterativa y segura
    safety_iter <- 0
    while(presupuesto_a_distribuir > 1e-6 && safety_iter < length(canales_a_optimizar) + 1) {
      safety_iter <- safety_iter + 1
      
      # 1. Identificar canales que AÚN pueden recibir inversión en ESTA iteración
      inversion_maxima_canales <- max_inversion[names(inversion_actual)]
      canales_disponibles <- names(which(inversion_actual < inversion_maxima_canales))
      
      if (length(canales_disponibles) == 0) break
      
      # 2. Calcular proporciones (SOI) SOLO de los canales aún disponibles
      inversion_en_disponibles <- inversion_actual[canales_disponibles]
      suma_inversion_disponibles <- sum(inversion_en_disponibles)
      
      proporciones <- if (suma_inversion_disponibles > 0) {
        inversion_en_disponibles / suma_inversion_disponibles
      } else {
        rep(1 / length(canales_disponibles), length(canales_disponibles))
      }
      
      # 3. Calcular la cantidad a añadir a cada canal disponible
      cantidad_propuesta <- presupuesto_a_distribuir * proporciones
      presupuesto_sobrante_iter <- 0
      
      # 4. Asignar inversión, respetando los límites de cada uno
      for (canal in canales_disponibles) {
        espacio_disponible <- inversion_maxima_canales[canal] - inversion_actual[canal]
        cantidad_real_a_anadir <- min(cantidad_propuesta[canal], espacio_disponible)
        
        inversion_actual[canal] <- inversion_actual[canal] + cantidad_real_a_anadir
        
        # Si no se pudo añadir todo lo propuesto, se acumula para redistribuirlo
        if (cantidad_propuesta[canal] > cantidad_real_a_anadir) {
          presupuesto_sobrante_iter <- presupuesto_sobrante_iter + (cantidad_propuesta[canal] - cantidad_real_a_anadir)
        }
      }
      
      # El presupuesto para la siguiente vuelta es el sobrante de esta
      presupuesto_a_distribuir <- presupuesto_sobrante_iter
    }
    cat(" -> Distribución proporcional completada.\n")
  }
  
  cat("-> Optimización finalizada.\n")
  df_resultado <- tibble::tibble(Canal = names(inversion_actual), Inversion_Final = as.numeric(inversion_actual))
  return(df_resultado)
}


# ejecutar_optimizacion_incremental <- function(canales_a_optimizar, funcion_puntuacion, presupuesto_total, 
#                                               min_inversion, max_inversion, tramo = 100000) {
#   
#   cat("--- DEBUG (helper): Iniciando 'ejecutar_optimizacion_incremental' v6 (FIX DEFINITIVO) ---\n")
#   
#   print(canales_a_optimizar)
#   print(str(funcion_puntuacion))
#   print(presupuesto_total)
#   
#   
#   
#   inversion_actual <- min_inversion[canales_a_optimizar]
#   names(inversion_actual) <- canales_a_optimizar
#   
#   presupuesto_restante <- presupuesto_total - sum(inversion_actual, na.rm = TRUE)
#   
#   iter <- 0
#   while (presupuesto_restante >= tramo) {
#     iter <- iter + 1
#     puntuacion_actual <- funcion_puntuacion(inversion_actual)
#     
#     mejoras <- sapply(canales_a_optimizar, function(canal) {
#       if (inversion_actual[canal] >= max_inversion[canal]) return(-Inf)
#       inversion_simulada <- inversion_actual
#       inversion_simulada[canal] <- inversion_simulada[canal] + tramo
#       puntuacion_nueva <- funcion_puntuacion(inversion_simulada)
#       return(puntuacion_nueva - puntuacion_actual)
#     })
#     
#     # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
#     # --- CORRECCIÓN FINAL: Forzamos los nombres correctos ---
#     # Esto asegura que el vector de mejoras tenga los nombres limpios,
#     # sin importar lo que devuelva sapply.
#     names(mejoras) <- canales_a_optimizar
#     # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
#     print("nombre de las mejoras....")
#     print(names(mejoras))
#     
#     
#     
# 
#     
#     # if (max(mejoras, na.rm = TRUE) <= 1e-25) {
#     #   cat("-> No se encontraron mejoras. Deteniendo optimización en iteración:", iter, "\n")
#     #   break
#     # }
#    
#     
#     # # OPCIONAL ---- Paramos si todas las mejoras posibles son -Inf (porque todos los canales están al máximo), detenemos.
#     # if (all(mejoras == -Inf)) {
#     #   cat("-> Todos los canales han alcanzado su inversión máxima. Deteniendo optimización.\n")
#     #   break
#     # }
#     
#     
#     
#     
#     
#     
#     
#     
#     
#     mejor_canal <- names(mejoras)[which.max(mejoras)]
#     if (length(mejor_canal) > 1) mejor_canal <- mejor_canal[1]
#     
#     inversion_actual[mejor_canal] <- inversion_actual[mejor_canal] + tramo
#     presupuesto_restante <- presupuesto_restante - tramo
#   }
#   
#   cat("-> Optimización finalizada tras", iter, "iteraciones.\n")
#   df_resultado <- tibble::tibble(Canal = names(inversion_actual), Inversion_Final = as.numeric(inversion_actual))
#   return(df_resultado)
# }





# ###################################################
# Funciones para la comparativa
# ###################################################

# ----------------- helper interno -----------------
# ─────────────────────────────────────────────────────────────
#  Cajas resumen de un escenario  (3 filas)
# ─────────────────────────────────────────────────────────────

build_resumen_escenario <- function(esc, dic) {
  
  df_tot <- esc$resultados %>% dplyr::filter(Canal == "TOTAL")
  
  # ➊ Identificar el idioma para el formato de número a partir del diccionario pasado
  idioma <- if (!is.null(dic$kpi_inversion) && dic$kpi_inversion == "Investment") "EN" else "ES"
  decimal_mark <- ifelse(idioma == "EN", ".", ",")
  
  # ➋ Funciones de formato actualizadas
  f_ent  <- function(x) formatC(x, digits = 0, format = "f", big.mark = ifelse(decimal_mark == ".", ",", "."))
  f_mill <- function(x) paste0(formatC(x/1e6, digits = 1, format = "f",
                                       big.mark = ifelse(decimal_mark == ".", ",", "."),
                                       decimal.mark = decimal_mark), ifelse(idioma=="EN","M"," M"))
  f_pct  <- function(x) sprintf("%.1f %%", 100*x)
  
  inv   <- f_ent(df_tot$Inversion_Final)
  reach <- f_pct(df_tot$Cobertura_Individual)
  impr  <- f_mill(df_tot$Impresiones)
  uu    <- f_ent(df_tot$Usuarios_Unicos)
  freq  <- round(df_tot$Frecuencia, 1)
  
  # ➌ KPIs adicionales
  kpi_cols <- setdiff(names(df_tot),
                      c("Canal","Inversion_Final","Cobertura_Individual",
                        "Usuarios_Unicos","Impresiones","Frecuencia",
                        "CPM_On_Target","Share_of_Investment", "Share"))
  
  kpi_boxes <- purrr::map(kpi_cols, \(k) {
    
    # Decidimos qué formato usar según el nombre del KPI
    valor_formateado <- dplyr::case_when(
      grepl("Awareness|Consideration|Purchase|Customer|%|porcentaje|Brand Health|Intent", k, ignore.case = TRUE) ~ f_pct(df_tot[[k]]),
      TRUE ~ f_ent(df_tot[[k]])
    )
    
    tags$div(class="shadow-box centered",
             tags$h5(k, style="margin:4px 0;font-weight:500;"),
             # --- ¡CORRECCIÓN AQUÍ! ---
             # Usamos la variable 'valor_formateado' en lugar de llamar a f_ent() de nuevo.
             tags$h4(valor_formateado, style="margin:0;font-weight:700;"))
  })
  
  fila <- function(...) tags$div(style="
      display:flex;justify-content:center;flex-wrap:wrap;gap:14px;margin-bottom: 10px;", ...)
  
  # ➍ Usar el diccionario (dic) para las etiquetas
  tagList(
    fila(
      tags$div(class="shadow-box centered", style = "margin: 1,5px;",
               tags$h5(dic$kpi_inversion %||% "Inversión"),
               tags$h4(paste(inv,"¤")))
    ),
    fila(
      tags$div(class="shadow-box centered", style = "margin: 1,5px;",
               tags$h5(dic$kpi_reach_total %||% "Reach"), tags$h4(reach)),
      kpi_boxes
    ),
    fila(
      tags$div(class="shadow-box centered", style = "margin: 1,5px;",
               tags$h5(dic$comp_impresiones %||% "Impresiones"), tags$h4(impr)),
      tags$div(class="shadow-box centered", style = "margin: 1,5px;",
               tags$h5(dic$comp_usuarios_unicos %||% "Usuarios"), tags$h4(uu)),
      tags$div(class="shadow-box centered", style = "margin: 1,5px;",
               tags$h5(dic$comp_frecuencia %||% "Frecuencia"), tags$h4(freq))
    )
  )
}


# build_resumen_escenario <- function(esc, dic) {
#   
#   df_tot <- esc$resultados %>% dplyr::filter(Canal == "TOTAL")
#   
#   # ➊ Identificar el idioma para el formato de número a partir del diccionario pasado
#   idioma <- if (!is.null(dic$kpi_inversion) && dic$kpi_inversion == "Investment") "EN" else "ES"
#   decimal_mark <- ifelse(idioma == "EN", ".", ",")
#   
#   # ➋ Funciones de formato actualizadas
#   f_ent  <- function(x) formatC(x, digits = 0, format = "f", big.mark = ifelse(decimal_mark == ".", ",", "."))
#   f_mill <- function(x) paste0(formatC(x/1e6, digits = 1, format = "f",
#                                        big.mark = ifelse(decimal_mark == ".", ",", "."),
#                                        decimal.mark = decimal_mark), ifelse(idioma=="EN","M"," M"))
#   f_pct  <- function(x) sprintf("%.1f %%", 100*x)
#   
#   inv   <- f_ent(df_tot$Inversion_Final)
#   reach <- f_pct(df_tot$Cobertura_Individual)
#   impr  <- f_mill(df_tot$Impresiones)
#   uu    <- f_ent(df_tot$Usuarios_Unicos)
#   freq  <- round(df_tot$Frecuencia, 1)
#   
#   # ➌ KPIs adicionales (sin cambios)
#   kpi_cols <- setdiff(names(df_tot),
#                       c("Canal","Inversion_Final","Cobertura_Individual",
#                         "Usuarios_Unicos","Impresiones","Frecuencia",
#                         "CPM_On_Target","Share_of_Investment", "Share"))
#   kpi_boxes <- purrr::map(kpi_cols, \(k) {
#     
#     # Decidimos qué formato usar según el nombre del KPI
#     valor_formateado <- dplyr::case_when(
#       grepl("Awareness|Consideration|Purchase|Customer|%|porcentaje|Brand Health|Intent", k, ignore.case = TRUE) ~ f_pct(df_tot[[k]]),
#       TRUE ~ f_ent(df_tot[[k]])
#     )
#     
#     tags$div(class="shadow-box centered",
#              tags$h5(k, style="margin:4px 0;font-weight:500;"),
#              tags$h4(f_ent(df_tot[[k]]), style="margin:0;font-weight:700;"))
#   })
#   
#   fila <- function(...) tags$div(style="
#         display:flex;justify-content:center;flex-wrap:wrap;gap:14px;margin-bottom: 10px;", ...)
#   
#   # ➍ Usar el diccionario (dic) para las etiquetas
#   tagList(
#     fila(
#       tags$div(class="shadow-box centered", style = "margin: 1,5px;",
#                tags$h5(dic$kpi_inversion %||% "Inversión"),
#                tags$h4(paste(inv,"¤")))
#     ),
#     fila(
#       tags$div(class="shadow-box centered", style = "margin: 1,5px;",
#                tags$h5(dic$kpi_reach_total %||% "Reach"), tags$h4(reach)),
#       kpi_boxes
#     ),
#     fila(
#       tags$div(class="shadow-box centered", style = "margin: 1,5px;",
#                tags$h5(dic$comp_impresiones %||% "Impresiones"), tags$h4(impr)),
#       tags$div(class="shadow-box centered", style = "margin: 1,5px;",
#                tags$h5(dic$comp_usuarios_unicos %||% "Usuarios"), tags$h4(uu)),
#       tags$div(class="shadow-box centered", style = "margin: 1,5px;",
#                tags$h5(dic$comp_frecuencia %||% "Frecuencia"), tags$h4(freq))
#     )
#   )
# }

crear_kpi_card <- function(titulo, valor, clase_extra = "") {
  # Devuelve un bloquecito HTML con estilo .kpi-card
  tags$div(class = paste("kpi-card", clase_extra),
           tags$h4(valor),
           tags$span(titulo))
}

render_tabla_escenario <- function(df, formato, idioma) {
  
  ## 1 · quitamos columnas que no interesan
  df <- df %>% dplyr::select(
    -tidyselect::any_of(c("CPM_On_Target", "Share", "Cobertura Individual"))
  )
  
  ## 2 · aplicamos el helper de formato (traduce los títulos)
  tbl <- formatear_tabla(df, formato = formato, idioma = idioma)
  
  # ——— NUEVO:  mostramos filtro + selector de “entries” ———
  tbl$x$options$dom <- 'lfrtip'  # (length, filter, table, information, pagination)
  
  ## 3 · ajustes de scroll
  tbl$x$options$scrollX     <- TRUE
  tbl$x$options$scrollY     <- "260px"
  tbl$x$options$pageLength  <- 7
  
  ## 4 · resaltamos la FILA cuyo valor en la 1.ª columna sea “TOTAL”
  primer_col <- names(tbl$x$data)[1]          # ya con el nombre traducido
  tbl <- tbl %>% DT::formatStyle(
    primer_col,
    target          = "row",
    fontWeight      = DT::styleEqual("TOTAL", "bold"),
    backgroundColor = DT::styleEqual("TOTAL", "#f4f4f4")
  )
  return(tbl)
}



## -------------------------------------------------
## Helper: separadores según idioma
## -------------------------------------------------
mark_conf <- function(idioma = "ES"){
  if (toupper(idioma) == "EN")
    list(dec = ".", thou = ",")        # English → 1,234.5
  else
    list(dec = ",", thou = ".")        # Español → 1.234,5
}

## -------------------------------------------------
## 1. Formato “millones”  (±1 decimal + sufijo M)
## -------------------------------------------------
fmt_m <- function(x, idioma = "ES"){
  cfg <- mark_conf(idioma)
  suf <- ifelse(toupper(idioma) == "EN", "M", " M")
  paste0(
    formatC(x / 1e6,
            digits       = 1,
            format       = "f",
            decimal.mark = cfg$dec,
            big.mark     = cfg$thou),
    suf
  )
}

## -------------------------------------------------
## 2. Formato porcentaje  (±1 decimal + %)
## -------------------------------------------------
fmt_pct <- function(x, idioma = "ES"){
  cfg <- mark_conf(idioma)
  paste0(
    formatC(100 * x,
            digits       = 1,
            format       = "f",
            decimal.mark = cfg$dec,
            big.mark     = cfg$thou),
    " %"
  )
}

fmt_valor <- function(x,
                      tipo = c("entero","miles","millones","porcentaje",
                               "frecuencia","moneda","dif_porc"),
                      idioma = "ES"){
  
  tipo <- match.arg(tipo)
  cfg  <- mark_conf(idioma)
  
  switch(tipo,
         entero       = formatC(x, digits = 0, format = "f",
                                big.mark = cfg$thou, decimal.mark = cfg$dec),
         
         miles        = formatC(x, digits = 1, format = "f",
                                big.mark = cfg$thou, decimal.mark = cfg$dec),
         
         millones     = paste0(formatC(x/1e6, digits = 1, format = "f",
                                       big.mark = cfg$thou, decimal.mark = cfg$dec),
                               ifelse(toupper(idioma)=="EN","M"," M")),
         
         porcentaje   = paste0(formatC(100*x, digits = 1, format = "f",
                                       big.mark = cfg$thou, decimal.mark = cfg$dec),
                               " %"),
         
         dif_porc           = paste0(formatC(x, digits = 1, format = "f",
                                       big.mark = cfg$thou, decimal.mark = cfg$dec),
                               " pp"),
         
         frecuencia   = formatC(x, digits = 1, format = "f",
                                big.mark = cfg$thou, decimal.mark = cfg$dec),
         
         moneda       = paste0(formatC(x, digits = 0, format = "f",
                                       big.mark = cfg$thou, decimal.mark = cfg$dec),
                               " ¤")
  )
}


# ###################################################
# FIN - Funciones para la comparativa
# ###################################################