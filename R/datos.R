# Lectura, validación y catálogos de los libros Indices Calculation.

presente <- function(x) !is.na(x) & nzchar(trimws(as.character(x)))
normalizar_quarter <- function(x) {
  # Conserva cualquier etiqueta de Quarter; solo unifica los Q tradicionales.
  etiqueta <- trimws(as.character(x))
  etiqueta[is.na(x) | !nzchar(etiqueta)] <- NA_character_
  compacto <- gsub("[[:space:]_\\-]", "", toupper(etiqueta))
  a <- !is.na(compacto) & grepl("^20[0-9]{2}Q[1-4]$", compacto)
  b <- !is.na(compacto) & grepl("^Q[1-4]20[0-9]{2}$", compacto)
  etiqueta[a] <- compacto[a]
  etiqueta[b] <- paste0(substr(compacto[b], 3, 6), substr(compacto[b], 1, 2))
  etiqueta
}
numero <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "#N/A", "#NUM!", "#DIV/0!", "#VALUE!")] <- NA_character_
  suppressWarnings(as.numeric(gsub(",", "", x, fixed = TRUE)))
}

dimensiones <- c("Format", "Platform", "Branding", "Tactic", "Initiative", "Device",
                "Browser", "OLV_Feature", "Influencer", "Branding_Tactic",
                "Branding_Platform_Device", "Platform_Initiative", "Branding_Platform",
                "Objective", "Event", "Objective_Tactic", "Objective_Platform")
metricas <- c("Cost", "Activity", "Split_Incremental", "Split_ROI", "CPMs",
              "perc_activity", "Effectiveness_index", "Efficiency_index")
columnas_base <- c("MainModelVariableName", "Quarter", "Cost", "Activity",
                  "Split_Incremental")
columnas_control <- c("MainModelVariableName", "Quarter", "Update",
                     "variable_original", "quarter_normalizado")

metricas_de <- function(d) {
  posibles <- setdiff(names(d), c(columnas_control, dimensiones))
  conocidas <- intersect(metricas, posibles)
  otras <- setdiff(posibles, conocidas)
  numericas <- otras[vapply(otras, function(campo) {
    valores <- d[[campo]]
    valores <- valores[presente(valores)]
    valores <- valores[!valores %in% c("NA", "#N/A", "#NUM!", "#DIV/0!", "#VALUE!")]
    length(valores) > 0L && all(!is.na(numero(valores)))
  }, logical(1))]
  c(conocidas, numericas)
}

dimensiones_de <- function(d) {
  posibles <- setdiff(names(d), c(columnas_control, metricas_de(d)))
  posibles[vapply(posibles, function(campo) {
    valores <- trimws(as.character(d[[campo]]))
    variable <- trimws(as.character(d$MainModelVariableName))
    any(presente(valores) & !(presente(variable) & valores == variable))
  }, logical(1))]
}

validar_configuracion <- function(config_trimestres, config_reportes) {
  if (nrow(config_trimestres) < 1L || nrow(config_trimestres) > 4L) {
    stop("Seleccione entre uno y cuatro periodos.", call. = FALSE)
  }
  config_trimestres$quarter <- normalizar_quarter(config_trimestres$quarter)
  if (anyNA(config_trimestres$quarter) || anyDuplicated(config_trimestres$quarter)) {
    stop("Los periodos deben tener una etiqueta no vacia y ser diferentes.", call. = FALSE)
  }
  if (any(!file.exists(config_trimestres$archivo))) {
    stop("Faltan archivos: ", paste(config_trimestres$archivo[!file.exists(config_trimestres$archivo)],
                                    collapse = "; "), call. = FALSE)
  }
  if (!nrow(config_reportes) || any(!presente(config_reportes$reporte)) ||
      any(!presente(config_reportes$variable))) {
    stop("config_reportes necesita al menos una fila con reporte y variable.", call. = FALSE)
  }
  validas <- unique(c("(filas)", unlist(lapply(seq_len(nrow(config_trimestres)), function(i) {
    d <- read_excel(config_trimestres$archivo[i], sheet = config_trimestres$hoja[i],
                    col_types = "text", .name_repair = "minimal")
    faltan <- setdiff(columnas_base, names(d))
    if (length(faltan)) {
      stop("Faltan columnas en ", basename(config_trimestres$archivo[i]), ": ",
           paste(faltan, collapse = ", "), call. = FALSE)
    }
    dimensiones_de(d)
  }))))
  if (any(!config_reportes$tabla %in% validas) ||
      any(presente(config_reportes$grafica) & !config_reportes$grafica %in% validas)) {
    stop("Granularidad no válida. Use una columna de corte del Excel o '(filas)' para tabla.", call. = FALSE)
  }
  if (anyDuplicated(paste(config_reportes$reporte, config_reportes$variable))) {
    stop("Una variable aparece dos veces dentro del mismo reporte.", call. = FALSE)
  }
  meta_cols <- c("actividad", "costo_unitario", "etiqueta_fila", "titulo_tabla")
  for (nom in unique(config_reportes$reporte)) {
    z <- config_reportes[config_reportes$reporte == nom, , drop = FALSE]
    if (any(vapply(z[meta_cols], function(v) length(unique(v)) != 1L || !presente(v[1]), logical(1)))) {
      stop(sprintf("Las etiquetas deben ser iguales y no vacías para el reporte '%s'.", nom), call. = FALSE)
    }
    if (length(unique(z$orden_filas)) != 1L) {
      stop(sprintf("orden_filas debe ser igual para el reporte '%s'.", nom), call. = FALSE)
    }
    if (length(unique(z$categorias_grafica)) != 1L) {
      stop(sprintf("categorias_grafica debe ser igual para el reporte '%s'.", nom), call. = FALSE)
    }
  }
  config_trimestres
}

cargar_datos <- function(config_trimestres, alias_variables) {
  cache <- new.env(parent = emptyenv())
  leer_hoja <- function(archivo, hoja) {
    clave <- paste(archivo, hoja, sep = "\r")
    if (exists(clave, envir = cache, inherits = FALSE)) return(get(clave, envir = cache))
    if (!hoja %in% excel_sheets(archivo)) {
      stop(sprintf("La hoja '%s' no existe en %s.", hoja, archivo), call. = FALSE)
    }
    d <- as.data.frame(read_excel(archivo, sheet = hoja, col_types = "text",
                                         .name_repair = "minimal"), stringsAsFactors = FALSE)
    faltan <- setdiff(columnas_base, names(d))
    if (length(faltan)) {
      stop(sprintf("Faltan columnas en %s / %s: %s", archivo, hoja,
                   paste(faltan, collapse = ", ")), call. = FALSE)
    }
    campos_numericos <- metricas_de(d)
    for (v in setdiff(c(dimensiones, metricas), names(d))) d[[v]] <- NA_character_
    d <- d[presente(d$MainModelVariableName) & d$MainModelVariableName != "MainModelVariableName", , drop = FALSE]
    d$variable_original <- d$MainModelVariableName
    coincidencias <- matrix(
      vapply(alias_variables$patron, function(p) grepl(p, d$variable_original),
             logical(nrow(d))), nrow = nrow(d), ncol = nrow(alias_variables))
    if (any(rowSums(coincidencias) > 1L)) {
      stop(sprintf("Los alias de variables se superponen en %s.", archivo), call. = FALSE)
    }
    for (j in seq_len(nrow(alias_variables))) {
      d$MainModelVariableName[coincidencias[, j]] <- alias_variables$canonico[j]
    }
    d$quarter_normalizado <- normalizar_quarter(d$Quarter)
    for (v in union(metricas, campos_numericos)) d[[v]] <- numero(d[[v]])
    assign(clave, d, envir = cache)
    d
  }
  datos <- lapply(seq_len(nrow(config_trimestres)), function(i) {
    d <- leer_hoja(config_trimestres$archivo[i], config_trimestres$hoja[i])
    q <- config_trimestres$quarter[i]
    d <- d[!is.na(d$quarter_normalizado) & d$quarter_normalizado == q, , drop = FALSE]
    if (!nrow(d)) stop(sprintf("El archivo/hoja de %s no tiene filas de ese Q.", q), call. = FALSE)
    d
  })
  adicionales <- unique(unlist(lapply(datos, function(d) setdiff(metricas_de(d), metricas))))
  if (length(adicionales)) for (i in seq_along(datos)) {
    for (campo in setdiff(adicionales, names(datos[[i]]))) datos[[i]][[campo]] <- NA_real_
  }
  names(datos) <- config_trimestres$quarter
  datos
}

escribir_catalogos <- function(datos, output_dir) {
  # Catálogo útil para agregar otras variables a config_reportes.
  catalogo <- do.call(rbind, lapply(names(datos), function(q) {
    z <- datos[[q]]
    c <- as.data.frame(table(variable = z$MainModelVariableName), stringsAsFactors = FALSE)
    c$quarter <- q
    c[, c("quarter", "variable", "Freq")]
  }))
  catalogo <- catalogo[catalogo$Freq > 0, , drop = FALSE]
  names(catalogo)[3] <- "filas"
  write.csv(catalogo, file.path(output_dir, "catalogo_variables.csv"), row.names = FALSE,
                   fileEncoding = "UTF-8")
  catalogo_cortes <- do.call(rbind, lapply(names(datos), function(q) {
    d <- datos[[q]]
    do.call(rbind, lapply(unique(d$MainModelVariableName), function(variable) {
      x <- d[d$MainModelVariableName == variable, , drop = FALSE]
      cortes <- dimensiones_de(x)
      data.frame(quarter = q, variable = variable, granularidad = cortes,
                 filas = vapply(cortes, function(dim) {
                   z <- x[presente(x[[dim]]), , drop = FALSE]
                   if (!nrow(z)) return(0L)
                   otros <- setdiff(cortes, dim)
                   if (!length(otros)) return(nrow(z))
                   sum(rowSums(do.call(cbind, lapply(z[otros], presente))) == 0L)
                 }, integer(1)), stringsAsFactors = FALSE)
    }))
  }))
  catalogo_cortes <- catalogo_cortes[catalogo_cortes$filas > 0, , drop = FALSE]
  write.csv(catalogo_cortes, file.path(output_dir, "catalogo_granularidades.csv"),
                   row.names = FALSE, fileEncoding = "UTF-8")
  invisible(NULL)
}
