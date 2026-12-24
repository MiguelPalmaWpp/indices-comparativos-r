# Guarda los cambios de la tabla en la misma corrida y actualiza sus PNG.

recalcular_totales_editados <- function(tabla, trimestres) {
  do.call(rbind, lapply(trimestres$quarter, function(q) {
    z <- tabla[tabla$quarter == q, , drop = FALSE]
    inversion <- sum(z$inversion)
    actividad <- sum(z$actividad)
    ingreso <- sum(z$ingreso)
    data.frame(quarter = q, inversion = inversion, actividad = actividad,
               ingreso = ingreso,
               roi = if (inversion > 0) ingreso / inversion else NA_real_)
  }))
}

validar_tabla_editada <- function(tabla, trimestres) {
  if (!nrow(tabla)) stop("La tabla necesita al menos una fila.", call. = FALSE)
  if (any(!tabla$quarter %in% trimestres$quarter)) {
    stop("Hay un Q que no pertenece a esta corrida.", call. = FALSE)
  }
  if (any(!nzchar(trimws(tabla$categoria)))) {
    stop("Cada fila necesita una categoria.", call. = FALSE)
  }
  if (anyDuplicated(paste(tabla$quarter, tabla$categoria))) {
    stop("Hay categorias repetidas dentro de un mismo Q.", call. = FALSE)
  }
  if (any(!is.finite(as.matrix(tabla[c("inversion", "actividad", "ingreso")])))) {
    stop("Inversion, actividad e ingreso deben ser numeros validos.", call. = FALSE)
  }
  invisible(TRUE)
}

editar_celda_tabla <- function(tabla, info) {
  columnas <- c("quarter", "categoria", "inversion", "actividad", "ingreso", "roi")
  fila <- info$row
  columna <- info$col + 1L
  if (fila < 1L || fila > nrow(tabla) || columna < 2L || columna > 6L) {
    stop("Elige una celda editable.", call. = FALSE)
  }
  campo <- columnas[columna]
  if (campo == "categoria") {
    valor <- trimws(info$value)
    if (!nzchar(valor)) stop("La categoria no puede quedar vacia.", call. = FALSE)
  } else {
    valor <- if (!nzchar(trimws(info$value))) 0 else numero(info$value)
    if (is.na(valor) || !is.finite(valor)) {
      stop("Escribe un numero valido.", call. = FALSE)
    }
  }
  tabla[fila, campo] <- valor
  if (campo %in% c("inversion", "ingreso")) {
    tabla$roi[fila] <- if (tabla$inversion[fila] > 0)
      tabla$ingreso[fila] / tabla$inversion[fila] else NA_real_
  }
  tabla
}

columnas_grafica_editables <- function(grafica = NULL) {
  base <- c("quarter", "categoria", "actividad", "porcentaje", "inversion",
            "ingreso", "cpm", "efectividad", "eficiencia", "roi")
  if (is.null(grafica)) return(base)
  otras <- setdiff(names(grafica), c(base, "fuente"))
  c(base, otras[vapply(grafica[otras], is.numeric, logical(1))])
}

validar_grafica_editada <- function(grafica, trimestres) {
  if (is.null(grafica) || !nrow(grafica)) {
    stop("La grafica necesita al menos una fila.", call. = FALSE)
  }
  if (any(!grafica$quarter %in% trimestres$quarter)) {
    stop("Hay un Q que no pertenece a esta corrida.", call. = FALSE)
  }
  if (any(!nzchar(trimws(grafica$categoria)))) {
    stop("Cada fila de la grafica necesita una categoria.", call. = FALSE)
  }
  if (anyDuplicated(paste(grafica$quarter, grafica$categoria))) {
    stop("Hay categorias repetidas en un mismo Q de la grafica.", call. = FALSE)
  }
  campos <- setdiff(columnas_grafica_editables(grafica), c("quarter", "categoria"))
  if (any(is.infinite(as.matrix(grafica[campos])))) {
    stop("Los valores de la grafica deben ser finitos o vacios.", call. = FALSE)
  }
  invisible(TRUE)
}

editar_celda_grafica <- function(grafica, info) {
  columnas <- columnas_grafica_editables(grafica)
  fila <- info$row
  columna <- info$col + 1L
  if (fila < 1L || fila > nrow(grafica) || columna < 2L ||
      columna > length(columnas)) {
    stop("Elige una celda editable.", call. = FALSE)
  }
  campo <- columnas[columna]
  if (campo == "categoria") {
    valor <- trimws(info$value)
    if (!nzchar(valor)) stop("La categoria no puede quedar vacia.", call. = FALSE)
  } else {
    vacio <- !nzchar(trimws(info$value))
    valor <- if (vacio) NA_real_ else numero(info$value)
    if (!vacio && is.na(valor)) stop("Escribe un numero valido.", call. = FALSE)
    if (!is.na(valor) && !is.finite(valor)) {
      stop("Escribe un numero valido.", call. = FALSE)
    }
  }
  grafica[fila, campo] <- valor
  if (campo %in% c("inversion", "ingreso")) {
    grafica$roi[fila] <- if (is.finite(grafica$inversion[fila]) &&
                             grafica$inversion[fila] > 0 &&
                             is.finite(grafica$ingreso[fila]))
      grafica$ingreso[fila] / grafica$inversion[fila] else NA_real_
  }
  grafica
}

guardar_tabla_editada <- function(corrida, nombre, tabla) {
  validar_tabla_editada(tabla, corrida$trimestres)

  reporte <- corrida$detalle[[nombre]]
  reporte$tabla <- tabla
  reporte$totales <- recalcular_totales_editados(tabla, corrida$trimestres)
  fila <- corrida$indice[corrida$indice$reporte == nombre, , drop = FALSE]
  if (nrow(fila) != 1L) stop("El reporte no existe en esta corrida.", call. = FALSE)
  etiquetas <- sub("^(20[0-9]{2})Q([1-4])$", "Q\\2 \\1",
                   corrida$trimestres$quarter)

  dibujar_tabla(file.path(corrida$carpeta, fila$tabla_png), nombre,
                reporte, corrida$trimestres, etiquetas)
  write.csv(tabla, file.path(corrida$carpeta, fila$tabla_csv),
            row.names = FALSE, fileEncoding = "UTF-8")

  corrida$detalle[[nombre]] <- reporte
  ix <- corrida$resumen$reporte == nombre
  corrida$resumen[ix, ] <- data.frame(reporte = nombre, reporte$totales)
  write.csv(corrida$resumen, file.path(corrida$carpeta, "resumen_totales.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  corrida
}

guardar_grafica_editada <- function(corrida, nombre, grafica) {
  validar_grafica_editada(grafica, corrida$trimestres)
  fila <- corrida$indice[corrida$indice$reporte == nombre, , drop = FALSE]
  if (nrow(fila) != 1L || !nzchar(fila$grafica_png)) {
    stop("Este reporte no tiene grafica exportable.", call. = FALSE)
  }
  reporte <- corrida$detalle[[nombre]]
  reporte$grafica <- grafica
  etiquetas <- sub("^(20[0-9]{2})Q([1-4])$", "Q\\2 \\1",
                   corrida$trimestres$quarter)
  dibujar_grafica(file.path(corrida$carpeta, fila$grafica_png), nombre,
                  reporte, corrida$trimestres, etiquetas)
  write.csv(grafica, file.path(corrida$carpeta, fila$grafica_csv),
            row.names = FALSE, fileEncoding = "UTF-8")
  corrida$detalle[[nombre]] <- reporte
  corrida
}
