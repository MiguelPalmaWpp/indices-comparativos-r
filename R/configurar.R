# Traduce la configuración por canal a la tabla interna que usan los cálculos.

paleta_q <- function(color, n = 3L) {
  rgb_base <- as.numeric(col2rgb(color))
  hex <- function(v) rgb(v[1], v[2], v[3], maxColorValue = 255)
  claro <- hex(round(rgb_base * 0.55 + 255 * 0.45))
  oscuro <- hex(round(rgb_base * 0.58))
  muy_oscuro <- hex(round(rgb_base * 0.36))
  switch(as.character(n),
         "1" = color,
         "2" = c(claro, color),
         "3" = c(claro, color, oscuro),
         "4" = c(claro, color, oscuro, muy_oscuro))
}

validar_estilo <- function(x, nombre) {
  disponibles <- c("Cost", "Activity", "Split_Incremental", "Split_ROI",
                   "CPMs", "perc_activity", "Effectiveness_index", "Efficiency_index")
  if (length(x$metricas_grafica) != 3 || anyDuplicated(x$metricas_grafica) ||
      any(!x$metricas_grafica %in% disponibles)) {
    stop(nombre, ": metricas_grafica necesita tres métricas diferentes del Excel.", call. = FALSE)
  }
  if (length(x$color) != 1L || is.na(x$color) ||
      !grepl("^#[0-9A-Fa-f]{6}$", x$color)) {
    stop(nombre, ": color necesita un código hexadecimal válido.", call. = FALSE)
  }
}

armar_configuracion <- function(periodos, canales, combinaciones, reportes_a_generar) {
  if (!length(canales) || is.null(names(canales)) || any(!nzchar(names(canales)))) {
    stop("Asigne un nombre a cada canal.", call. = FALSE)
  }
  disponibles <- c(names(canales), names(combinaciones))
  if (anyDuplicated(disponibles)) stop("Un canal y una combinación tienen el mismo nombre.", call. = FALSE)
  if (!length(reportes_a_generar) || anyNA(reportes_a_generar) ||
      anyDuplicated(reportes_a_generar)) {
    stop("Elija uno o varios reportes diferentes en reportes_a_generar.", call. = FALSE)
  }
  desconocidos <- setdiff(reportes_a_generar, disponibles)
  if (length(desconocidos)) {
    stop("Reportes no definidos: ", paste(desconocidos, collapse = ", "), call. = FALSE)
  }

  filas <- list()
  estilos <- list()
  for (nombre in reportes_a_generar) {
    combinado <- nombre %in% names(combinaciones)
    vista <- if (combinado) combinaciones[[nombre]] else canales[[nombre]]
    miembros <- if (combinado) vista$sumar else nombre
    if (!length(miembros) || anyDuplicated(miembros) || any(!miembros %in% names(canales))) {
      stop(nombre, ": sumar debe contener canales existentes y diferentes.", call. = FALSE)
    }
    validar_estilo(vista, nombre)
    if (length(vista$carpeta) != 1L || is.na(vista$carpeta) ||
        !grepl("^[A-Za-z0-9_-]+$", vista$carpeta)) {
      stop(nombre, ": carpeta debe ser un nombre simple, sin rutas.", call. = FALSE)
    }
    estilos[[nombre]] <- list(
      carpeta = vista$carpeta,
      colores = paleta_q(vista$color, nrow(periodos)), metricas = vista$metricas_grafica,
      titulo_costo = if (is.null(vista$nombre_costo)) "CPM" else vista$nombre_costo,
      agrupacion_grafica = if (is.null(vista$agrupacion_grafica)) "" else vista$agrupacion_grafica,
      agrupar_tabla = isTRUE(vista$agrupar_tabla),
      resumir_tabla = isTRUE(vista$resumir_tabla),
      porcentaje_conjunto = isTRUE(vista$porcentaje_conjunto),
      excluir_unknown = isTRUE(vista$excluir_unknown),
      excluir_lead_gen = isTRUE(vista$excluir_lead_gen),
      excluir_categorias = vista$excluir_categorias,
      ajustes_manuales = vista$ajustes_manuales,
      sumar_categorias = isTRUE(vista$sumar_categorias),
      solo_tabla = isTRUE(vista$solo_tabla),
      renombrar_categorias = vista$renombrar_categorias
    )

    actividades <- vapply(canales[miembros], function(x) x$actividad, character(1))
    if (length(unique(actividades)) != 1L) {
      stop(nombre, ": no se pueden sumar actividades de distinto tipo.", call. = FALSE)
    }
    if (!is.null(vista$actividad) && vista$actividad != actividades[1]) {
      stop(nombre, ": actividad no coincide con la de sus canales.", call. = FALSE)
    }
    titulo <- vista$titulo
    etiqueta <- vista$etiqueta_fila
    if (is.null(titulo) || !nzchar(titulo) || is.null(etiqueta) || !nzchar(etiqueta)) {
      stop(nombre, ": defina titulo y etiqueta_fila.", call. = FALSE)
    }

    for (miembro in miembros) {
      canal <- canales[[miembro]]
      validar_estilo(canal, miembro)
      if (is.null(canal$variable) || is.null(canal$tabla) || is.null(canal$grafica)) {
        stop(miembro, ": defina variable, tabla y grafica (puede ser vacía).", call. = FALSE)
      }
      filas[[length(filas) + 1L]] <- data.frame(
        reporte = nombre, variable = canal$variable,
        tabla = canal$tabla, grafica = canal$grafica,
        nombre_fijo = if (is.null(canal$nombre_fijo)) "" else canal$nombre_fijo,
        actividad = actividades[1], costo_unitario = vista$metricas_grafica[1],
        etiqueta_fila = etiqueta, titulo_tabla = titulo,
        orden_filas = paste(vista$filas, collapse = "|"),
        categorias_grafica = paste(vista$categorias_grafica, collapse = "|"),
        stringsAsFactors = FALSE
      )
    }
  }
  list(trimestres = periodos, reportes = do.call(rbind, filas), estilos = estilos)
}
