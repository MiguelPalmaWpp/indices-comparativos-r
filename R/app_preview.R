# Calcula una vista previa sin crear una carpeta de exportacion.

calcular_previa <- function(periodos, nombre, canales_config,
                            combinaciones_config) {
  config <- armar_configuracion(periodos, canales_config,
                               combinaciones_config, nombre)
  trimestres <- validar_configuracion(config$trimestres, config$reportes)
  datos <- cargar_datos(trimestres, alias_variables)
  reporte <- extraer_reporte(nombre, datos, config$reportes, trimestres,
                             equivalencias, config$estilos[[nombre]])
  reporte$estilo <- config$estilos[[nombre]]
  etiquetas <- sub("^(20[0-9]{2})Q([1-4])$", "Q\\2 \\1",
                   trimestres$quarter)
  list(reporte = reporte, trimestres = trimestres, etiquetas = etiquetas)
}

