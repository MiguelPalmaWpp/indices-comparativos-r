# Crea reportes propios sin cambiar las definiciones iniciales del proyecto.

validar_nombre_reporte <- function(nombre, disponibles) {
  nombre <- trimws(nombre)
  if (!nzchar(nombre)) stop("Escribe un nombre para el reporte.", call. = FALSE)
  if (nombre %in% disponibles) stop("Ese nombre ya existe. Elige otro.", call. = FALSE)
  nombre
}

validar_color_reporte <- function(color) {
  color <- trimws(color)
  if (!grepl("^#[0-9A-Fa-f]{6}$", color)) {
    stop("El color necesita formato #RRGGBB.", call. = FALSE)
  }
  color
}

crear_canal_personalizado <- function(base, nombre, titulo, color, tabla, grafica,
                                     metricas = NULL, bases = canales) {
  vista <- bases[[base]]
  if (is.null(vista)) stop("El canal de partida no existe.", call. = FALSE)
  if (!nzchar(tabla)) stop("Elige un corte para la tabla.", call. = FALSE)
  if (is.null(metricas)) metricas <- vista$metricas_grafica
  vista$carpeta <- paste0("personalizado_", slug(nombre))
  vista$titulo <- if (nzchar(trimws(titulo))) trimws(titulo) else nombre
  vista$etiqueta_fila <- if (tabla == "(filas)") "Channel" else tabla
  vista$color <- validar_color_reporte(color)
  vista$tabla <- tabla
  vista$grafica <- grafica
  vista$metricas_grafica <- metricas
  vista$filas <- NULL
  vista$categorias_grafica <- NULL
  vista$nombre_fijo <- ""
  vista$agrupacion_grafica <- switch(grafica,
                                    "Objective_Tactic" = "objective_tactic",
                                    "Branding_Platform_Device" = "search",
                                    "")
  if ("Objective_Tactic" %in% c(tabla, grafica)) {
    vista$excluir_unknown <- TRUE
    vista$excluir_lead_gen <- TRUE
    vista$porcentaje_conjunto <- TRUE
  }
  vista
}

crear_combinacion_personalizada <- function(nombre, titulo, color, miembros,
                                             canales_disponibles, metricas = NULL,
                                             solo_tabla = FALSE) {
  if (length(miembros) < 2L || anyDuplicated(miembros)) {
    stop("Elige al menos dos canales diferentes.", call. = FALSE)
  }
  if (any(!miembros %in% names(canales_disponibles))) {
    stop("Hay un canal que no existe.", call. = FALSE)
  }
  actividades <- vapply(canales_disponibles[miembros], function(x) x$actividad, character(1))
  if (length(unique(actividades)) != 1L) {
    stop("Solo se pueden sumar canales con la misma actividad.", call. = FALSE)
  }
  if (is.null(metricas)) metricas <- canales_disponibles[[miembros[1]]]$metricas_grafica
  combinacion(
    carpeta = paste0("personalizado_", slug(nombre)),
    sumar = miembros,
    titulo = if (nzchar(trimws(titulo))) trimws(titulo) else nombre,
    etiqueta_fila = "Category",
    actividad = actividades[1],
    color = validar_color_reporte(color),
    metricas_grafica = metricas,
    sumar_categorias = TRUE,
    agrupacion_grafica = if (solo_tabla) "" else "fuente",
    solo_tabla = solo_tabla,
    porcentaje_conjunto = TRUE
  )
}
