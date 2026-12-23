# Comprueba que el repositorio publico solo despliega la app.

#### Dependencias ####
library(pacman)
p_load(here, rsconnect, jsonlite)

#### Manifiesto ####
app <- source(here("app.R"))$value
stopifnot(inherits(app, "shiny.appobj"))

archivos_app <- listDeploymentFiles(here())
manifest <- fromJSON(here("manifest.json"))
stopifnot(identical(manifest$metadata$appmode, "shiny"))
stopifnot(setequal(names(manifest$files), archivos_app))
stopifnot(!any(startsWith(archivos_app, "data/")))
stopifnot(!any(startsWith(archivos_app, "outputs/")))
stopifnot(all(c("pacman", "here", "shiny", "readxl", "ragg", "zip", "DT") %in%
              names(manifest$packages)))

#### Salida en el servidor ####
producto_anterior <- Sys.getenv("POSIT_PRODUCT", unset = "")
Sys.setenv(POSIT_PRODUCT = "CONNECT")
stopifnot(startsWith(ruta_outputs(), tempdir()))
Sys.setenv(POSIT_PRODUCT = producto_anterior)

message("App, archivos y manifiesto de Posit Connect verificados.")
