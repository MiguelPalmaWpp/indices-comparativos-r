# Etiquetas de las opciones que se descubren en los Excel.
etiquetar_metricas <- function(campos) {
  setNames(campos, paste(vapply(campos, titulo_metrica, character(1)), campos, sep = " \u00b7 "))
}
etiquetar_cortes <- function(cortes) {
  compuestos <- c("Branding_Tactic", "Branding_Platform",
                  "Platform_Initiative", "Objective_Tactic",
                  "Objective_Platform", "Branding_Platform_Device")
  etiquetas <- cortes
  dos <- cortes %in% compuestos & !cortes %in% "Branding_Platform_Device"
  tres <- cortes == "Branding_Platform_Device"
  etiquetas[dos] <- paste0("Dos niveles: ", gsub("_", " + ", cortes[dos], fixed = TRUE))
  etiquetas[tres] <- "Tres niveles: Branding + Platform + Device"
  etiquetas[cortes == "OLV_Feature"] <- "OLV Feature"
  etiquetas[cortes == "(filas)"] <- "Sin desglose"
  setNames(cortes, etiquetas)
}
