# Opciones visibles de la app. Los valores de partida vienen de configuracion.R.

opciones_cortes <- c("Sin desglose" = "(filas)", setNames(dimensiones, dimensiones))
opciones_grafica <- c("Sin grafica" = "", setNames(dimensiones, dimensiones))
opciones_metricas <- setNames(names(titulos_metricas),
                             paste(titulos_metricas, names(titulos_metricas), sep = " \u00b7 "))
canales_base <- names(canales)[!duplicated(vapply(canales, function(x) x$variable, character(1)))]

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
