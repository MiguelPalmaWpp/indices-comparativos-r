# Lee los Q disponibles sin alterar el libro de entrada.

detectar_trimestres <- function(archivo, hoja) {
  if (!file.exists(archivo)) stop("No existe el Excel seleccionado.", call. = FALSE)
  hojas <- excel_sheets(archivo)
  if (!hoja %in% hojas) stop("La hoja seleccionada no existe en el Excel.", call. = FALSE)
  d <- as.data.frame(read_excel(archivo, sheet = hoja, col_types = "text",
                                .name_repair = "minimal"))
  if (!"Quarter" %in% names(d)) {
    stop("El Excel necesita una columna Quarter.", call. = FALSE)
  }
  if ("MainModelVariableName" %in% names(d)) {
    d <- d[presente(d$MainModelVariableName) &
             trimws(d$MainModelVariableName) != "MainModelVariableName", , drop = FALSE]
  }
  q <- unique(normalizar_quarter(d$Quarter))
  q <- q[!is.na(q)]
  if (!length(q)) stop("No se encontraron periodos en la columna Quarter.", call. = FALSE)
  q
}

detectar_hoja <- function(archivo) {
  hojas <- excel_sheets(archivo)
  for (hoja in hojas) {
    q <- tryCatch(detectar_trimestres(archivo, hoja),
                  error = function(e) character(0))
    if (length(q)) return(hoja)
  }
  if (length(hojas)) hojas[1] else ""
}

cortes_de_canal <- function(datos, variable) {
  filas <- lapply(datos, function(d) {
    d[d$MainModelVariableName == variable, , drop = FALSE]
  })
  filas <- Filter(function(d) nrow(d) > 0L, filas)
  if (!length(filas)) return(character(0))
  cortes <- unique(unlist(lapply(filas, function(d) {
    dims <- dimensiones_de(d)
    dims[vapply(dims, function(campo) any(presente(d[[campo]])), logical(1))]
  })))
  sin_desglose <- any(vapply(filas, function(d) {
    dims <- dimensiones_de(d)
    if (!length(dims)) return(TRUE)
    any(rowSums(do.call(cbind, lapply(d[dims], presente))) == 0L)
  }, logical(1)))
  if (sin_desglose) c("(filas)", cortes) else cortes
}

canales_del_excel <- function(datos) {
  if (is.null(datos)) return(list())
  variables <- unique(unlist(lapply(datos, function(d) d$MainModelVariableName)))
  variables <- variables[presente(variables)]
  setNames(lapply(variables, function(variable) {
    filas <- lapply(datos, function(d) d[d$MainModelVariableName == variable, , drop = FALSE])
    etiquetas <- unlist(lapply(filas, function(d) {
      if ("VariableName" %in% names(d)) d$VariableName else character(0)
    }))
    etiquetas <- etiquetas[presente(etiquetas)]
    etiquetas <- trimws(sub("^.*[[:space:]]", "", etiquetas))
    actividad <- if (length(etiquetas)) names(sort(table(etiquetas), decreasing = TRUE))[1]
      else {
        conocidos <- Filter(function(x) identical(x$variable, variable), canales)
        if (length(conocidos)) conocidos[[1]]$actividad else "Activity"
      }
    canal(carpeta = paste0("canal_", slug(variable)), variable = variable,
          tabla = "", grafica = "", actividad = actividad,
          color = "#414141", titulo = paste("Results for", variable),
          etiqueta_fila = "Category")
  }), variables)
}
