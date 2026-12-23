# CONFIGURACIÓN
# Los Excel se cargan desde la app. Este archivo define las vistas.

#### 1. Períodos ####
# La app construye esta tabla al recibir entre uno y cuatro Q.
periodos <- data.frame(quarter = character(), archivo = character(),
                       hoja = character())

#### 2. Reportes que se exportan ####
# Quite o agregue nombres. Se pueden mezclar canales y combinaciones.
reportes_a_generar <- c(
  "Paid Social por Objective", "Paid Social por Format",
  "Paid Social por Brand Initiative",
  "Paid Search por Device", "Paid Search por Branding_Platform_Device",
  "Online Video por OLV_Feature", "Digital Banner por EMA y Tactic",
  "Display Banner por Initiative", "Display Banner And Native",
  "OLV", "Connected TV", "CTV por Tactic",
  "Paid Social + Influencer", "Paid Social + Influencer por Initiative",
  "Digital por Tactic", "Programatic", "Programmatic + Social"
)

#### 3. Colores y valores comunes ####
# El color base y sus tonos derivados se distribuyen entre los Q elegidos.
colores <- c(
  search = "#A80D3C", social = "#0070C0", banner = "#355723",
  ctv = "#8B4513", olv = "#00A6A6", digital_video = "#548235",
  digital_partnerships = "#F20D46", programmatic_social = "#414141"
)

# Impressions y estas tres barras son el punto de partida. Un canal puede
# cambiarlas dentro de su propia definición (Paid Search es el ejemplo).
metricas_base <- c("CPMs", "Effectiveness_index", "Efficiency_index")
valores_base <- list(actividad = "Impressions", metricas_grafica = metricas_base)

canal <- function(...) modifyList(valores_base, list(...))
combinacion <- function(...) modifyList(valores_base, list(...))
otra_vista <- function(base, ...) modifyList(canales[[base]], list(...))

#### 4. Canales ####
# Cada canal decide: carpeta de exportación, variable del Excel, cortes de
# tabla/gráfica, métrica de actividad, tres métricas de barras y color base.
# Consulte esos catálogos dentro de la última carpeta outputs/AAAAMMDD_HHMMSS/.
canales <- list(
  "Paid Social" = canal(
    carpeta = "paid_social",
    variable = "Paid Social",
    tabla = "Initiative", grafica = "Objective",
    color = colores[["social"]],
    titulo = "Results for Paid Social", etiqueta_fila = "Initiative",
    filas = c("ABM", "Always On", "Brand Reputation", "CSS",
              "Ground Shipping", "IAH", "Lead Gen", "Organic Social"),
    categorias_grafica = c("Energy", "Meaning", "Action")
  ),
  "Total Influencer" = canal(
    carpeta = "influencer",
    variable = "Total Influencer",
    tabla = "Influencer", grafica = "",
    nombre_fijo = "Business Trips",
    color = colores[["social"]],
    titulo = "Results for Total Influencer", etiqueta_fila = "Influencer"
  ),
  "Influencer" = canal(
    carpeta = "influencer",
    variable = "Influencer",
    tabla = "Initiative", grafica = "",
    nombre_fijo = "Influencer",
    color = colores[["social"]],
    titulo = "Results for Influencer", etiqueta_fila = "Initiative"
  ),
  "Connected TV" = canal(
    carpeta = "connected_tv",
    variable = "Connected TV",
    tabla = "Initiative", grafica = "Objective",
    color = colores[["ctv"]],
    titulo = "Results by Initiative for Connected TV",
    etiqueta_fila = "Initiative"
  ),
  "Paid Search" = canal(
    carpeta = "paid_search",
    variable = "Paid Search",
    tabla = "Platform", grafica = "Platform",
    actividad = "Clicks",
    nombre_costo = "CPC",
    color = colores[["search"]],
    titulo = "Results by Platform for Paid Search",
    etiqueta_fila = "Platform"
  ),
  "Display Banner And Native" = canal(
    carpeta = "display_banner",
    variable = "Display Banner And Native",
    tabla = "Tactic", grafica = "Tactic",
    color = colores[["banner"]],
    titulo = "Display Banner And Native by Tactic", etiqueta_fila = "Tactic"
  ),
  "OLV" = canal(
    carpeta = "olv",
    variable = "Online Video",
    tabla = "Tactic", grafica = "Tactic",
    color = colores[["olv"]],
    titulo = "Online Video by Tactic", etiqueta_fila = "Tactic"
  ),
  "CTV por Tactic" = canal(
    carpeta = "connected_tv",
    variable = "Connected TV",
    tabla = "Tactic", grafica = "Tactic",
    color = colores[["ctv"]],
    titulo = "Connected TV by Tactic", etiqueta_fila = "Tactic"
  )
)

#### 5. Vistas adicionales de un mismo canal ####
# Una vista hereda variable, color y métricas de su canal base.
canales[["Paid Social por Objective"]] <- otra_vista("Paid Social",
  tabla = "Objective", grafica = "Objective", titulo = "Paid Social by Objective",
  etiqueta_fila = "Objective", filas = NULL)
canales[["Paid Social por Brand Initiative"]] <- otra_vista("Paid Social",
  tabla = "Initiative", grafica = "",
  titulo = "Brand Initiative Results for Paid Social", etiqueta_fila = "Initiative",
  excluir_categorias = "Coco Gauff")
canales[["Paid Social por Initiative"]] <- otra_vista("Paid Social", grafica = "Initiative")
canales[["Total Influencer por Initiative"]] <- otra_vista("Total Influencer", grafica = "Influencer")
canales[["Influencer por Initiative"]] <- otra_vista("Influencer", grafica = "Initiative")
canales[["Paid Social por Format"]] <- otra_vista("Paid Social",
  tabla = "Format", grafica = "Format", titulo = "Paid Social by Format",
  etiqueta_fila = "Format", filas = NULL, categorias_grafica = NULL)
canales[["Paid Search por Device"]] <- otra_vista("Paid Search",
  tabla = "Device", grafica = "Device", titulo = "Paid Search by Device",
  etiqueta_fila = "Device")
canales[["Paid Search por Branding_Platform_Device"]] <- otra_vista("Paid Search",
  tabla = "Branding_Platform_Device", grafica = "Branding_Platform_Device",
  titulo = "Paid Search by Branding, Platform and Device",
  etiqueta_fila = "Branding / Platform / Device", agrupacion_grafica = "search")
canales[["Online Video por OLV_Feature"]] <- otra_vista("OLV",
  tabla = "OLV_Feature", grafica = "OLV_Feature",
  titulo = "Online Video by Subchannel", etiqueta_fila = "Subchannel",
  filas = c("YouTube", "PreRoll", "Native"),
  categorias_grafica = c("YouTube", "PreRoll", "Native"))
canales[["Digital Banner por EMA y Tactic"]] <- otra_vista("Display Banner And Native",
  tabla = "Objective_Tactic", grafica = "Objective_Tactic",
  titulo = "Digital Banner by EMA and Tactic", etiqueta_fila = "EMA / Tactic",
  agrupacion_grafica = "objective_tactic", excluir_unknown = TRUE,
  excluir_lead_gen = TRUE,
  porcentaje_conjunto = TRUE)
canales[["Display Banner por Initiative"]] <- otra_vista("Display Banner And Native",
  tabla = "Initiative", grafica = "",
  titulo = "Brand Initiative Results for Digital Banner",
  etiqueta_fila = "Brand Initiative",
  filas = c("Always On", "CSS", "Ground Shipping", "Lead Gen", "Masters", "Yahoo DSP"))
canales[["OLV por Initiative"]] <- otra_vista("OLV",
  tabla = "Initiative", grafica = "",
  titulo = "Online Video by Initiative", etiqueta_fila = "Initiative")

#### 6. Combinaciones ####
# Aquí se SUMAN las filas de los canales indicados. Cada canal conserva sus
# propios cortes; el reporte combinado define su propia carpeta, título y color.
combinaciones <- list(
  "Paid Social + Influencer" = combinacion(
    carpeta = "paid_social_influencer",
    sumar = c("Paid Social", "Total Influencer", "Influencer"),
    titulo = "Brand Initiative Results for Paid Social + Influencer",
    etiqueta_fila = "Initiative",
    color = colores[["social"]],
    excluir_categorias = c("Coco Gauff", "Total Influencer - Business Trips",
                           "Total Influencer - Coco Gauff"),
    filas = c("ABM", "Always On", "Brand Reputation", "Business Trips",
              "CSS", "Ground Shipping", "IAH", "Lead Gen",
              "Organic Social", "Influencer"),
    categorias_grafica = c("Energy", "Meaning", "Action")
  ),
  "Digital por Tactic" = combinacion(
    carpeta = "digital_video",
    sumar = c("OLV", "CTV por Tactic"),
    titulo = "Digital Video by Tactic", etiqueta_fila = "Channel / Tactic",
    color = colores[["digital_video"]], agrupacion_grafica = "fuente", agrupar_tabla = TRUE,
    porcentaje_conjunto = TRUE
  ),
  "Paid Social + Influencer por Initiative" = combinacion(
    carpeta = "paid_social_influencer",
    sumar = c("Paid Social por Initiative", "Total Influencer por Initiative",
              "Influencer por Initiative"),
    titulo = "Paid Social + Influencer by Initiative", etiqueta_fila = "Initiative",
    color = colores[["social"]],
    filas = c("ABM", "Always On", "Brand Reputation", "Business Trips",
              "CSS", "Ground Shipping", "IAH", "Lead Gen", "Organic Social", "Influencer")
  ),
  "Programatic" = combinacion(
    carpeta = "programatic",
    sumar = c("Display Banner And Native", "OLV", "CTV por Tactic"),
    titulo = "Programatic by Channel", etiqueta_fila = "Channel",
    color = colores[["banner"]],
    agrupacion_grafica = "fuente", resumir_tabla = TRUE,
    porcentaje_conjunto = TRUE
  ),
  "Programmatic + Social" = combinacion(
    carpeta = "programmatic_social",
    sumar = c("Paid Social", "Display Banner por Initiative",
              "OLV por Initiative", "Connected TV"),
    titulo = "Brand Initiative Results for Programmatic + Social",
    etiqueta_fila = "Initiative",
    color = colores[["programmatic_social"]],
    solo_tabla = TRUE, sumar_categorias = TRUE,
    excluir_categorias = c("Coco Gauff", "Css And Ground Shipping"),
    # Cifras de la tabla de referencia (Q2 2026), redondeadas como aparecen allí.
    ajustes_manuales = data.frame(
      quarter = c("2026Q2", "2026Q2"),
      categoria = c("March Madness", "Masters"),
      inversion = c(773000, 416000),
      actividad = c(115e6, 102.2e6),
      ingreso = c(5.7e6, 3.7e6),
      roi = c(7.4, 9.0)
    ),
    renombrar_categorias = c(
      "Performance" = "Always On", "Css" = "CSS",
      "Lead Generation 2025" = "Lead Gen", "Yahoo Dsp" = "Yahoo DSP"
    ),
    filas = c("ABM", "Always On", "Brand Reputation", "March Madness",
              "CSS", "Ground Shipping", "Lead Gen", "Masters", "Organic Social", "Yahoo DSP")
  )
)

