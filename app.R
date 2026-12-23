# Inicia la app de índices comparativos desde este proyecto.

#### Dependencias ####
library(pacman)
p_load(shiny, here, readxl, ragg, grid, zip, DT)

#### Datos, cálculos y exportación ####
source(here("configuracion.R"))
source(here("R", "configurar.R"))
source(here("R", "equivalencias.R"))
source(here("R", "datos.R"))
source(here("R", "calculos.R"))
source(here("R", "graficos.R"))
source(here("R", "exportar.R"))
source(here("R", "app_inputs.R"))
source(here("R", "app_reportes.R"))
source(here("R", "app_preview.R"))
source(here("R", "app_edicion.R"))

#### Interfaz y servidor ####
source(here("R", "ui", "opciones.R"))
source(here("R", "ui", "periodos.R"))
source(here("R", "ui", "canales.R"))
source(here("R", "ui", "generar.R"))
source(here("R", "ui", "resultados.R"))
source(here("R", "ui", "app_ui.R"))
source(here("R", "app_server.R"))

shinyApp(crear_ui(), app_server, options = list(launch.browser = TRUE))
