# Tercer paso: confirmar la selecci\u00f3n y generar una corrida.

generar_ui <- function() {
  tagList(
    h2(class = "indices-page-title", "Generar reportes"),
    p(class = "indices-page-intro", "Revisa los per\u00edodos y la cantidad de reportes antes de iniciar. Se crea una carpeta nueva con timestamp."),
    div(class = "indices-card",
        div(class = "indices-card-header", "Resumen de la corrida"),
        div(class = "indices-card-body",
            uiOutput("resumen_configuracion"),
            div(class = "indices-action-row",
                actionButton("generar", "Generar tablas y gr\u00e1ficas", class = "btn-primary"))))
  )
}
