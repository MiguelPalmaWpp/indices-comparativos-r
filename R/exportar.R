# Ejecuta una corrida completa para el script y para la app Shiny.

ruta_outputs <- function() {
  ruta <- Sys.getenv("INDICES_OUTPUT_DIR", "")
  if (nzchar(ruta)) return(ruta)
  if (identical(Sys.getenv("POSIT_PRODUCT"), "CONNECT")) {
    return(file.path(tempdir(), "indices_outputs"))
  }
  here("outputs")
}

ejecutar_reportes <- function(periodos_config, canales_config,
                              combinaciones_config, nombres_reportes,
                              carpeta_salida = ruta_outputs()) {
  config <- armar_configuracion(periodos_config, canales_config,
                               combinaciones_config, nombres_reportes)
  config_reportes <- config$reportes
  config_trimestres <- validar_configuracion(config$trimestres, config_reportes)
  datos <- cargar_datos(config_trimestres, alias_variables)

  marca_tiempo <- format(Sys.time(), "%Y%m%d_%H%M%S")
  output_dir <- file.path(carpeta_salida, marca_tiempo)
  numero_carpeta <- 2L
  while (dir.exists(output_dir)) {
    output_dir <- file.path(carpeta_salida, paste0(marca_tiempo, "_", numero_carpeta))
    numero_carpeta <- numero_carpeta + 1L
  }
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  carpeta_inputs <- file.path(output_dir, "inputs")
  dir.create(carpeta_inputs, showWarnings = FALSE)
  fuentes <- config_trimestres
  fuentes$archivo_original <- fuentes$archivo
  fuentes$archivo <- file.path(carpeta_inputs,
                              paste0(seq_len(nrow(fuentes)), "_", slug(fuentes$quarter), ".xlsx"))
  copiados <- file.copy(config_trimestres$archivo, fuentes$archivo,
                        overwrite = TRUE)
  if (!all(copiados)) stop("No se pudieron guardar los Excel de la corrida.", call. = FALSE)
  write.csv(fuentes, file.path(output_dir, "fuentes.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  periodos_guardados <- fuentes[, c("quarter", "archivo", "hoja")]
  periodos_guardados$archivo <- file.path("inputs", basename(fuentes$archivo))
  saveRDS(list(periodos = periodos_guardados,
               canales = canales_config, combinaciones = combinaciones_config,
               reportes = nombres_reportes),
          file.path(output_dir, "configuracion_corrida.rds"))
  escribir_catalogos(datos, output_dir)

  ajustes_aplicados <- lapply(nombres_reportes, function(nombre) {
    a <- config$estilos[[nombre]]$ajustes_manuales
    if (is.null(a)) return(NULL)
    a <- a[a$quarter %in% config_trimestres$quarter, , drop = FALSE]
    if (!nrow(a)) return(NULL)
    data.frame(reporte = nombre, a)
  })
  ajustes_aplicados <- Filter(Negate(is.null), ajustes_aplicados)
  if (length(ajustes_aplicados)) {
    write.csv(do.call(rbind, ajustes_aplicados),
              file.path(output_dir, "ajustes_manuales.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")
  }

  etiquetas_periodos <- sub("^(20[0-9]{2})Q([1-4])$", "Q\\2 \\1",
                            config_trimestres$quarter)
  etiqueta_q <- paste(slug(config_trimestres$quarter), collapse = "_")
  resumen <- list()
  salidas <- list()
  detalle <- list()

  for (nombre in nombres_reportes) {
    reporte <- extraer_reporte(nombre, datos, config_reportes,
                              config_trimestres, equivalencias,
                              config$estilos[[nombre]])
    reporte$estilo <- config$estilos[[nombre]]

    base <- paste0(slug(nombre), "_", etiqueta_q)
    nombre_tabla <- paste0("tabla_", base, ".png")
    nombre_grafica <- paste0("grafica_", base, ".png")
    carpeta_canal <- config$estilos[[nombre]]$carpeta
    ruta_canal <- file.path(output_dir, carpeta_canal)
    dir.create(ruta_canal, showWarnings = FALSE)

    dibujar_tabla(file.path(ruta_canal, nombre_tabla), nombre,
                  reporte, config_trimestres, etiquetas_periodos)
    hay_grafica <- dibujar_grafica(file.path(ruta_canal, nombre_grafica),
                                  nombre, reporte, config_trimestres,
                                  etiquetas_periodos)
    nombre_datos <- paste0("datos_", base, ".csv")
    write.csv(reporte$tabla, file.path(ruta_canal, nombre_datos),
              row.names = FALSE, fileEncoding = "UTF-8")
    nombre_grafica_datos <- paste0("datos_grafica_", base, ".csv")
    if (hay_grafica) {
      write.csv(reporte$grafica, file.path(ruta_canal, nombre_grafica_datos),
                row.names = FALSE, fileEncoding = "UTF-8")
    }

    resumen[[nombre]] <- data.frame(reporte = nombre, reporte$totales)
    detalle[[nombre]] <- reporte
    salidas[[nombre]] <- data.frame(
      reporte = nombre, carpeta = carpeta_canal,
      tabla_png = paste(carpeta_canal, nombre_tabla, sep = "/"),
      grafica_png = if (hay_grafica) paste(carpeta_canal, nombre_grafica, sep = "/") else "",
      tabla_csv = paste(carpeta_canal, nombre_datos, sep = "/"),
      grafica_csv = if (hay_grafica)
        paste(carpeta_canal, nombre_grafica_datos, sep = "/") else ""
    )
  }

  resumen <- do.call(rbind, resumen)
  rownames(resumen) <- NULL
  indice <- do.call(rbind, salidas)
  rownames(indice) <- NULL
  write.csv(resumen, file.path(output_dir, "resumen_totales.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(indice, file.path(output_dir, "indice_salidas.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")

  list(carpeta = output_dir, indice = indice, resumen = resumen,
       trimestres = config_trimestres, detalle = detalle)
}
