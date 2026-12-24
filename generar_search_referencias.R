#!/usr/bin/env Rscript
# Dos gráficas de Search con cifras históricas de las capturas y Q3 2026 del Excel corregido.
# Ejecutar desde el proyecto: source(here("generar_search_referencias.R"))

#### Dependencias ####
library(pacman)
p_load(here, readxl, ragg, grid, zip)

#### Módulos del proyecto ####
source(here("configuracion.R"))
source(here("R", "configurar.R"))
source(here("R", "equivalencias.R"))
source(here("R", "datos.R"))
source(here("R", "calculos.R"))
source(here("R", "graficos.R"))

#### Períodos y colores ####
archivo_actual <- here("data", "Search_2026Q3_Fixed.xlsx")
if (!file.exists(archivo_actual)) {
  stop("Copie el Excel 'Indices Calculation Update20 - Only Search_Fixed.xlsx' a data/Search_2026Q3_Fixed.xlsx.",
       call. = FALSE)
}
periodos_search <- data.frame(
  quarter = c("2025Q3", "2026Q2", "2026Q3"),
  etiqueta = c("Q3 2025", "Q2 2026", "Q3 2026"),
  color = c("#A56658", "#C0004B", "#4B001B"),
  fuente = c("Capturas Q4 2024 / Q3 2025 / Q4 2025",
             "Capturas Q2 2025 / Q1 2026 / Q2 2026",
             archivo_actual),
  stringsAsFactors = FALSE
)

#### Valores visibles en las capturas ####
# Los clicks están en miles. CPC, índices y ROI conservan el redondeo de las imágenes.
filas_captura <- function(quarter, categorias, clicks_k, participacion,
                          cpc, efectividad, eficiencia, roi) {
  actividad <- clicks_k * 1000
  inversion <- actividad * cpc
  data.frame(quarter, categoria = categorias, fuente = "Captura de referencia",
             actividad, inversion, ingreso = inversion * roi,
             porcentaje = participacion / 100, cpm = cpc,
             efectividad, eficiencia, roi, stringsAsFactors = FALSE)
}

device_2025 <- filas_captura(
  "2025Q3", c("Desktop", "Mobile"), c(3236, 1081), c(75.0, 25.0),
  c(0.9, 0.6), c(102, 95), c(91, 143), c(3.6, 5.7)
)
device_2026 <- filas_captura(
  "2026Q2", c("Desktop", "Mobile"), c(1823, 273), c(87.0, 13.0),
  c(1.5, 0.9), c(108, 49), c(102, 81), c(2.9, 2.3)
)

categorias_detalle <- c(
  "Generic Bing Ads Desktop", "Generic Bing Ads Mobile",
  "Generic Google AdWords Desktop", "Generic Google AdWords Mobile",
  "Competitive Bing Ads Desktop", "Competitive Bing Ads Mobile",
  "Competitive Google AdWords Desktop", "Competitive Google AdWords Mobile",
  "Brand Bing Ads Desktop", "Brand Bing Ads Mobile",
  "Brand Google AdWords Desktop", "Brand Google AdWords Mobile"
)
detalle_2025 <- filas_captura(
  "2025Q3", categorias_detalle[c(1:4, 9:12)],
  c(618, 17, 81, 106, 573, 20, 1965, 938),
  c(14.3, 0.4, 1.9, 2.5, 13.3, 0.5, 45.5, 21.7),
  c(1.4, 0.2, 7.7, 2.0, 0.8, 0.2, 0.6, 0.4),
  c(130, 68, 81, 107, 118, 109, 89, 94),
  c(79, 234, 9, 46, 128, 441, 132, 191),
  c(3.1, 9.3, 0.4, 1.8, 5.1, 17.5, 5.2, 7.6)
)
detalle_2026 <- filas_captura(
  "2026Q2", categorias_detalle,
  c(245, 13, 42, 53, 232, 11, 45, 9, 882, 26, 377, 161),
  c(11.7, 0.6, 2.0, 2.5, 11.1, 0.5, 2.1, 0.4, 42.1, 1.2, 18.0, 7.7),
  c(1.4, 0.2, 14.8, 2.3, 1.3, 0.3, 10.4, 2.7, 0.7, 0.2, 1.1, 0.5),
  c(110, 19, 1108, 152, 86, 21, 402, 105, 59, 18, 87, 22),
  c(111, 111, 106, 92, 95, 95, 55, 55, 123, 123, 114, 67),
  c(3.2, 3.2, 3.0, 2.6, 2.7, 2.7, 1.6, 1.6, 3.5, 3.5, 3.3, 1.9)
)

# CPC y ROI de cada fila están redondeados en la imagen. Estos ingresos auxiliares
# hacen que el subtotal dibujado coincida con el ROI de grupo visible en ella.
ajustar_roi_grupos <- function(datos, objetivos) {
  for (grupo in names(objetivos)) {
    ix <- startsWith(datos$categoria, paste0(grupo, " "))
    datos$ingreso[ix] <- datos$ingreso[ix] *
      (objetivos[[grupo]] * sum(datos$inversion[ix]) / sum(datos$ingreso[ix]))
  }
  datos
}
detalle_2025 <- ajustar_roi_grupos(detalle_2025, c(Generic = 2.0, Brand = 5.7))
detalle_2026 <- ajustar_roi_grupos(detalle_2026,
                                   c(Generic = 3.0, Competitive = 2.0, Brand = 3.3))

#### Q3 2026: Excel corregido ####
periodo_actual <- data.frame(quarter = "2026Q3", archivo = archivo_actual,
                             hoja = "Sheet 1")
nombres <- c("Paid Search por Device", "Paid Search por Branding_Platform_Device")
config <- armar_configuracion(periodo_actual, canales, combinaciones, nombres)
periodo_actual <- validar_configuracion(config$trimestres, config$reportes)
datos_actuales <- cargar_datos(periodo_actual, alias_variables)

leer_actual <- function(nombre) {
  estilo <- config$estilos[[nombre]]
  reporte <- extraer_reporte(nombre, datos_actuales, config$reportes,
                             periodo_actual, equivalencias, estilo)
  reporte$estilo <- estilo
  reporte
}
actual_device <- leer_actual(nombres[1])
actual_detalle <- leer_actual(nombres[2])

#### Comparación y exportación ####
columnas_grafica <- names(device_2025)
armar_grafica <- function(actual, historico, roi_historico) {
  actual$grafica <- actual$grafica[!grepl("(^| )Total Total$", actual$grafica$categoria), , drop = FALSE]
  actual$grafica <- rbind(historico, actual$grafica[, columnas_grafica])
  totales_historicos <- do.call(rbind, lapply(seq_along(roi_historico), function(i) {
    z <- historico[historico$quarter == periodos_search$quarter[i], , drop = FALSE]
    data.frame(quarter = periodos_search$quarter[i], inversion = sum(z$inversion),
               actividad = sum(z$actividad), ingreso = sum(z$ingreso),
               roi = roi_historico[i])
  }))
  actual$totales <- rbind(totales_historicos, actual$totales)
  actual$estilo$colores <- periodos_search$color
  # Un click expresado en K en la captura conserva esa precisión al mostrarse en M.
  actual$estilo$decimales_actividad <- 3
  actual
}

reporte_device <- armar_grafica(actual_device,
                                rbind(device_2025, device_2026), c(4.0, 2.9))
reporte_detalle <- armar_grafica(actual_detalle,
                                 rbind(detalle_2025, detalle_2026), c(4.0, 2.9))
reporte_detalle$estilo$escala_actividad <- 1e3
reporte_detalle$estilo$decimales_actividad <- 0

# El archivo histórico de Search incluye filas "Total" junto al detalle.
# La gráfica solo conserva las categorías desglosadas para evitar duplicarlas.
if (any(grepl("(^| )Total Total$", reporte_detalle$grafica$categoria))) {
  stop("El detalle de Search conserva una fila Total duplicada.", call. = FALSE)
}
actividad_actual <- sum(actual_detalle$grafica$actividad[
  !grepl("(^| )Total Total$", actual_detalle$grafica$categoria)])
if (!isTRUE(all.equal(actividad_actual, actual_device$totales$actividad[1]))) {
  stop("El desglose del Excel corregido no cuadra con Search por Device.", call. = FALSE)
}

marca_tiempo <- format(Sys.time(), "%Y%m%d_%H%M%S")
carpeta <- here("outputs", paste0("search_referencias_", marca_tiempo))
carpeta_search <- file.path(carpeta, "paid_search")
dir.create(carpeta_search, recursive = TRUE, showWarnings = FALSE)
write.csv(periodos_search, file.path(carpeta, "fuentes_y_colores.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

for (vista in list(
  list(nombre = "Search por Device", archivo = "search_por_device", reporte = reporte_device),
  list(nombre = "Search por Branding, Platform y Device",
       archivo = "search_por_branding_platform_device", reporte = reporte_detalle)
)) {
  ruta <- file.path(carpeta_search, paste0(vista$archivo, ".png"))
  listo <- dibujar_grafica(ruta, vista$nombre, vista$reporte,
                           periodos_search, periodos_search$etiqueta)
  if (!listo) stop("No se pudo dibujar ", vista$nombre, call. = FALSE)
  columnas_visibles <- c("quarter", "categoria", "fuente", "actividad",
                        "porcentaje", "cpm", "efectividad", "eficiencia", "roi")
  write.csv(vista$reporte$grafica[, columnas_visibles],
            file.path(carpeta_search, paste0(vista$archivo, "_datos.csv")),
            row.names = FALSE, fileEncoding = "UTF-8")
}
writeLines(c(
  "Search: comparación Q3 2025, Q2 2026 y Q3 2026",
  "Q3 2025 y Q2 2026: cifras transcritas de las capturas proporcionadas; tienen el redondeo visible allí.",
  "Q3 2026: Indices Calculation Update20 - Only Search_Fixed.xlsx, Sheet 1.",
  "Los ingresos e inversiones auxiliares de los trimestres históricos solo permiten dibujar subtotales de ROI; no son datos del Excel.",
  "Los CSV exportan exclusivamente las métricas visibles de cada gráfica."
), file.path(carpeta, "NOTAS.txt"), useBytes = TRUE)
archivos_zip <- c(file.path("paid_search", "search_por_device.png"),
                  file.path("paid_search", "search_por_branding_platform_device.png"),
                  file.path("paid_search", "search_por_device_datos.csv"),
                  file.path("paid_search", "search_por_branding_platform_device_datos.csv"),
                  "fuentes_y_colores.csv", "NOTAS.txt")
zipr(file.path(carpeta, "Search_graficas_y_datos.zip"),
     files = archivos_zip, root = carpeta)
message("Gráficas de Search: ", carpeta_search)
