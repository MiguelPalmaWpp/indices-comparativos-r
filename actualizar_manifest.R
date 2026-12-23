# Actualiza el manifiesto para publicar esta app desde Git en Posit Connect.

#### Dependencias ####
library(pacman)
p_load(here, rsconnect)

#### Archivos de la app ####
archivos_app <- listDeploymentFiles(here())
if (any(startsWith(archivos_app, "data/")) ||
    any(startsWith(archivos_app, "outputs/"))) {
  stop("El despliegue no debe incluir los Excel ni las corridas.", call. = FALSE)
}

#### Manifiesto ####
writeManifest(appDir = here(), appFiles = archivos_app, appMode = "shiny")
