#!/usr/bin/env Rscript
# Ejecutar desde el proyecto: source("reproducir_indices.R")
# Repite la ultima corrida guardada por la app, sin rutas de Excel fijas.

#### 1. Dependencias ####
library(pacman)
p_load(here, readxl, ragg, grid)

#### 2. Entorno y módulos ####
rm(list = ls())
source(here("configuracion.R"))
source(here("R", "configurar.R"))
source(here("R", "equivalencias.R"))
source(here("R", "datos.R"))
source(here("R", "calculos.R"))
source(here("R", "graficos.R"))
source(here("R", "exportar.R"))
source(here("R", "app_edicion.R"))

#### 3. Ejecutar ####
archivo_config <- Sys.getenv("INDICES_CONFIG", "")
if (!nzchar(archivo_config)) {
  configuraciones <- list.files(here("outputs"),
                                pattern = "^configuracion_corrida[.]rds$",
                                full.names = TRUE, recursive = TRUE)
  if (!length(configuraciones)) {
    stop("Primero genera una corrida en la app o define INDICES_CONFIG.",
         call. = FALSE)
  }
  archivo_config <- configuraciones[which.max(file.info(configuraciones)$mtime)]
}
if (!file.exists(archivo_config)) stop("No existe INDICES_CONFIG.", call. = FALSE)

guardada <- readRDS(archivo_config)
periodos <- guardada$periodos
periodos$archivo <- file.path(dirname(archivo_config), periodos$archivo)
canales <- guardada$canales
combinaciones <- guardada$combinaciones
reportes_a_generar <- guardada$reportes

resultado <- ejecutar_reportes(periodos, canales, combinaciones,
                               reportes_a_generar)
if (length(guardada$ediciones)) {
  for (nombre in intersect(reportes_a_generar, names(guardada$ediciones))) {
    cambio <- guardada$ediciones[[nombre]]
    if (is.data.frame(cambio)) cambio <- list(tabla = cambio)
    if (!is.null(cambio$tabla)) {
      resultado <- guardar_tabla_editada(resultado, nombre, cambio$tabla)
    }
    if (!is.null(cambio$grafica)) {
      resultado <- guardar_grafica_editada(resultado, nombre, cambio$grafica)
    }
  }
  ruta_nueva <- file.path(resultado$carpeta, "configuracion_corrida.rds")
  config_nueva <- readRDS(ruta_nueva)
  config_nueva$ediciones <- guardada$ediciones
  saveRDS(config_nueva, ruta_nueva)
}
message("Listo: ", length(reportes_a_generar), " reportes en ",
        resultado$carpeta)
