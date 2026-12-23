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
  q <- sort(unique(normalizar_quarter(d$Quarter)))
  q <- q[!is.na(q)]
  if (!length(q)) stop("No se detectaron Q validos en la columna Quarter.", call. = FALSE)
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
    d[d$MainModelVariableName == variable,
      c("MainModelVariableName", dimensiones), drop = FALSE]
  })
  filas <- Filter(function(d) nrow(d) > 0L, filas)
  if (!length(filas)) return(character(0))
  d <- do.call(rbind, filas)
  cortes <- dimensiones[vapply(dimensiones, function(campo) {
    any(presente(d[[campo]]))
  }, logical(1))]
  sin_desglose <- rowSums(vapply(d[dimensiones], presente,
                                    logical(nrow(d)))) == 0L
  if (any(sin_desglose)) cortes <- c("(filas)", cortes)
  cortes
}
