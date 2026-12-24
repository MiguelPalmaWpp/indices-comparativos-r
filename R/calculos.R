# Selección de cortes y cálculo de los reportes.

validar_numeros <- function(x, campos, contexto) {
  if (anyNA(x[, campos, drop = FALSE])) {
    stop(sprintf("Valores vacíos o inválidos en %s: %s.", contexto,
                 paste(campos[colSums(is.na(x[, campos, drop = FALSE])) > 0], collapse = ", ")),
         call. = FALSE)
  }
}
contar_cortes <- function(x, cols) {
  if (!length(cols)) return(rep(0L, nrow(x)))
  rowSums(do.call(cbind, lapply(x[cols], presente)))
}
es_unknown <- function(x) grepl("^unknown($|[^[:alnum:]])", trimws(x),
                                 ignore.case = TRUE, perl = TRUE)
es_lead_gen <- function(x) grepl("(^|[^[:alnum:]])lead[[:space:]_-]*gen(eration)?($|[^[:alnum:]])",
                                 trimws(x), ignore.case = TRUE, perl = TRUE)

# Selecciona solo un corte a la vez. Para etiquetas repetidas conserva la fila
# con más métricas completas (en los Excel hay copias sin índices) y avisa si empatan.
seleccionar_corte <- function(d, variable, dimension, q, reporte,
                             para_grafica = FALSE, metricas_grafica = NULL) {
  x <- d[d$MainModelVariableName == variable, , drop = FALSE]
  if (!nrow(x)) return(NULL) # Variable ausente en este Q.
  if (dimension == "(filas)") {
    base <- x[contar_cortes(x, dimensiones_de(x)) == 0L, , drop = FALSE]
    if (!nrow(base)) return(NULL)
    validar_numeros(base, c("Cost", "Activity", "Split_Incremental"),
                    paste(reporte, variable, q))
    return(data.frame(categoria = variable, Cost = sum(base$Cost), Activity = sum(base$Activity),
                      Split_Incremental = sum(base$Split_Incremental),
                      Split_ROI = sum(base$Split_Incremental) / sum(base$Cost)))
  }
  if (!dimension %in% names(x)) return(NULL)
  x <- x[presente(x[[dimension]]), , drop = FALSE]
  if (!nrow(x)) return(NULL)
  x$categoria <- trimws(x[[dimension]])
  campos_puntaje <- unique(c(metricas, metricas_de(x)))
  elegidas <- lapply(split(x, x$categoria), function(z) {
    puntaje <- rowSums(!is.na(z[, campos_puntaje, drop = FALSE]))
    z <- z[puntaje == max(puntaje), , drop = FALSE]
    if (nrow(z) != 1L) {
      stop(sprintf("%s: '%s' tiene varias filas completas en %s / %s.",
                   reporte, z$categoria[1], variable, q), call. = FALSE)
    }
    z
  })
  x <- do.call(rbind, elegidas)
  # Algunas filas de coste cero traen #NUM! como ingreso; no aportan inversión
  # ni ingreso al total y se muestran con ROI vacío.
  cero_sin_ingreso <- is.na(x$Split_Incremental) & !is.na(x$Cost) & x$Cost == 0
  x$Split_Incremental[cero_sin_ingreso] <- 0
  # Los índices de algunas filas de corte no vienen calculados en el Excel.
  # Para la gráfica se conservan esas filas y se dejan vacías las barras faltantes.
  campos <- c("Cost", "Activity", "Split_Incremental")
  validar_numeros(x, campos, paste(reporte, variable, dimension, q))
  x
}

aplicar_nombres <- function(x, cfg, equivalencias) {
  if (presente(cfg$nombre_fijo)) {
    if (nrow(x) == 1L) x$categoria <- cfg$nombre_fijo
    else x$categoria <- paste(cfg$variable, x$categoria, sep = " - ")
  }
  m <- equivalencias[equivalencias$variable == cfg$variable, , drop = FALSE]
  for (i in seq_len(nrow(m))) x$categoria[x$categoria == m$original[i]] <- m$mostrar[i]
  if (cfg$variable == "Paid Search") {
    x$categoria <- gsub(" Bing (Desktop|Mobile)$", " Bing Ads \\1", x$categoria)
    x$categoria <- gsub(" Google (Desktop|Mobile)$", " Google AdWords \\1", x$categoria)
  }
  x
}

# Sustituye o agrega cifras de una referencia externa, con Q y reporte explícitos.
aplicar_ajustes_manuales <- function(tab, ajustes, nombre, trimestres) {
  if (is.null(ajustes) || !nrow(ajustes)) return(tab)
  campos <- c("quarter", "categoria", "inversion", "actividad", "ingreso", "roi")
  if (!all(campos %in% names(ajustes))) {
    stop(nombre, ": faltan columnas en ajustes_manuales.", call. = FALSE)
  }
  if (anyDuplicated(paste(ajustes$quarter, ajustes$categoria))) {
    stop(nombre, ": hay ajustes manuales duplicados.", call. = FALSE)
  }
  for (i in seq_len(nrow(ajustes))) {
    a <- ajustes[i, , drop = FALSE]
    if (!a$quarter %in% trimestres$quarter) next
    ix <- which(tab$quarter == a$quarter & tab$categoria == a$categoria)
    if (length(ix) > 1L) stop(nombre, ": categoría repetida antes del ajuste.", call. = FALSE)
    if (!length(ix)) {
      tab <- rbind(tab, data.frame(quarter = a$quarter, categoria = a$categoria,
                                   fuente = "Ajuste manual", inversion = a$inversion,
                                   actividad = a$actividad, ingreso = a$ingreso,
                                   roi = a$roi))
    } else {
      tab[ix, c("inversion", "actividad", "ingreso", "roi")] <-
        a[, c("inversion", "actividad", "ingreso", "roi")]
      tab$fuente[ix] <- "Ajuste manual"
    }
  }
  tab
}

extraer_reporte <- function(nombre, datos, config_reportes, config_trimestres,
                            equivalencias, estilo) {
  cfg <- config_reportes[config_reportes$reporte == nombre, , drop = FALSE]
  metricas_extra <- unique(unlist(lapply(datos, function(d) setdiff(metricas_de(d), metricas))))
  faltan_metricas <- setdiff(estilo$metricas, c(metricas, metricas_extra))
  if (!estilo$solo_tabla && length(faltan_metricas)) {
    stop("No se encontraron estas métricas en los Excel: ",
         paste(faltan_metricas, collapse = ", "), call. = FALSE)
  }
  tabla_lista <- list(); grafica_lista <- list()
  for (q in names(datos)) for (i in seq_len(nrow(cfg))) {
    fila <- cfg[i, , drop = FALSE]
    t <- seleccionar_corte(datos[[q]], fila$variable, fila$tabla, q, nombre)
    if (!is.null(t) && (estilo$excluir_unknown || estilo$excluir_lead_gen)) {
      quitar <- (estilo$excluir_unknown & es_unknown(t$categoria)) |
        (estilo$excluir_lead_gen & es_lead_gen(t$categoria))
      t <- t[!quitar, , drop = FALSE]
      if (!nrow(t)) t <- NULL
    }
    if (!is.null(t)) {
      if (!isTRUE(estilo$mantener_nombres_origen)) t <- aplicar_nombres(t, fila, equivalencias)
      if (length(estilo$renombrar_categorias)) {
        cambios <- match(t$categoria, names(estilo$renombrar_categorias))
        usar <- !is.na(cambios)
        t$categoria[usar] <- unname(estilo$renombrar_categorias[cambios[usar]])
      }
      if (length(estilo$excluir_categorias)) {
        t <- t[!tolower(t$categoria) %in% tolower(estilo$excluir_categorias), , drop = FALSE]
      }
      if (!nrow(t)) t <- NULL
    }
    if (!is.null(t)) {
      if (estilo$resumir_tabla) {
        t <- data.frame(categoria = fila$variable,
                        Cost = sum(t$Cost), Activity = sum(t$Activity),
                        Split_Incremental = sum(t$Split_Incremental))
      } else if (estilo$agrupar_tabla) {
        t$categoria <- paste(fila$variable, t$categoria, sep = " | ")
      }
      tabla_lista[[length(tabla_lista) + 1L]] <- data.frame(
        quarter = q, categoria = t$categoria, fuente = fila$variable,
        inversion = t$Cost, actividad = t$Activity, ingreso = t$Split_Incremental,
        roi = t$Split_Incremental / t$Cost, stringsAsFactors = FALSE)
    }
    if (!estilo$solo_tabla && presente(fila$grafica)) {
      g <- seleccionar_corte(datos[[q]], fila$variable, fila$grafica, q, nombre,
                             TRUE, estilo$metricas)
      if (!is.null(g) && (estilo$excluir_unknown || estilo$excluir_lead_gen)) {
        quitar <- (estilo$excluir_unknown & es_unknown(g$categoria)) |
          (estilo$excluir_lead_gen & es_lead_gen(g$categoria))
        g <- g[!quitar, , drop = FALSE]
        if (!nrow(g)) g <- NULL
      }
      if (!is.null(g)) {
        if (!isTRUE(estilo$mantener_nombres_origen)) g <- aplicar_nombres(g, fila, equivalencias)
        if (estilo$agrupacion_grafica == "fuente") {
          g$categoria <- paste(fila$variable, g$categoria, sep = " | ")
        }
        g$Split_ROI[is.na(g$Split_ROI)] <-
          g$Split_Incremental[is.na(g$Split_ROI)] / g$Cost[is.na(g$Split_ROI)]
        grafica_lista[[length(grafica_lista) + 1L]] <- data.frame(
          quarter = q, categoria = g$categoria, fuente = fila$variable,
          actividad = g$Activity, inversion = g$Cost,
          ingreso = g$Split_Incremental, porcentaje = g$perc_activity, cpm = g$CPMs,
          efectividad = g$Effectiveness_index, eficiencia = g$Efficiency_index,
          roi = g$Split_ROI, g[, metricas_extra, drop = FALSE],
          stringsAsFactors = FALSE, check.names = FALSE)
      }
    }
  }
  if (length(tabla_lista)) {
    tab <- do.call(rbind, tabla_lista)
    rownames(tab) <- NULL
  } else {
    tab <- data.frame(quarter = character(), categoria = character(),
                      fuente = character(), inversion = numeric(),
                      actividad = numeric(), ingreso = numeric(), roi = numeric())
  }
  if (estilo$sumar_categorias && nrow(tab)) {
    tab <- aggregate(cbind(inversion, actividad, ingreso) ~ quarter + categoria,
                     data = tab, FUN = sum)
    tab$fuente <- nombre
    tab$roi <- tab$ingreso / tab$inversion
    tab <- tab[, c("quarter", "categoria", "fuente", "inversion",
                   "actividad", "ingreso", "roi")]
  }
  tab <- aplicar_ajustes_manuales(tab, estilo$ajustes_manuales, nombre,
                                  config_trimestres)
  if (anyDuplicated(paste(tab$quarter, tab$categoria))) {
    stop(sprintf("Categorías repetidas en '%s'; cambie nombre_fijo o el desglose.", nombre), call. = FALSE)
  }
  gra <- if (length(grafica_lista)) do.call(rbind, grafica_lista) else NULL
  if (!is.null(gra) && estilo$porcentaje_conjunto) {
    for (q in unique(gra$quarter)) {
      ix <- gra$quarter == q
      total_actividad <- sum(gra$actividad[ix])
      gra$porcentaje[ix] <- if (total_actividad > 0) gra$actividad[ix] / total_actividad else NA_real_
    }
  }
  if (!is.null(gra) && presente(cfg$categorias_grafica[1])) {
    elegidas <- trimws(strsplit(cfg$categorias_grafica[1], "|", fixed = TRUE)[[1]])
    gra <- gra[gra$categoria %in% elegidas, , drop = FALSE]
  }
  if (!is.null(gra) && anyDuplicated(paste(gra$quarter, gra$categoria))) {
    stop(sprintf("Categorías de gráfica repetidas en '%s'.", nombre), call. = FALSE)
  }
  tot <- do.call(rbind, lapply(config_trimestres$quarter, function(q) {
    z <- tab[tab$quarter == q, , drop = FALSE]
    if (!nrow(z)) return(data.frame(quarter = q, inversion = NA_real_, actividad = NA_real_,
                                   ingreso = NA_real_, roi = NA_real_))
    data.frame(quarter = q, inversion = sum(z$inversion), actividad = sum(z$actividad),
               ingreso = sum(z$ingreso), roi = sum(z$ingreso) / sum(z$inversion))
  }))
  rownames(tot) <- NULL
  list(tabla = tab, grafica = gra, totales = tot, meta = cfg[1, , drop = FALSE])
}
