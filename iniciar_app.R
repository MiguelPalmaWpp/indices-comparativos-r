# Abre la app en el navegador externo para poder descargar PNG, CSV y ZIP.

#### Dependencias ####
library(pacman)
p_load(shiny, here)

#### Iniciar la app ####
runApp(here(), launch.browser = TRUE)
