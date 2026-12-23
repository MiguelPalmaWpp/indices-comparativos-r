# Estructura general con los recursos visuales de www.

crear_ui <- function() {
  fluidPage(
    tags$head(
      tags$title("Indices comparativos | WPP Media"),
      tags$link(rel = "stylesheet", type = "text/css", href = "splits-base.css?v=1"),
      tags$link(rel = "stylesheet", type = "text/css", href = "styles.css?v=12"),
      tags$script(src = "color-picker.js?v=1"),
      tags$script(src = "report-view.js?v=5")
    ),
    tags$header(class = "wpp-app-header",
                tags$div(class = "wpp-header-brand",
                         tags$img(src = "img/logo.png", alt = "WPP Media")),
                tags$div(class = "navbar-center-block",
                         tags$span("REPORT BUILDER", class = "app-eyebrow"),
                         tags$span("\u00cdndices comparativos", class = "app-main-title"),
                         tags$span("Configura fuentes, dise\u00f1a vistas y exporta resultados", class = "app-subtitle")),
                tags$div(class = "app-header-mark", "R")),
    div(class = "app-context-strip",
        div(class = "app-context-inner",
            tags$span(class = "context-dot"),
            tags$span("Proyecto de reportes"),
            tags$span(class = "context-separator", "/"),
            tags$span(class = "context-current", "Espacio de trabajo"),
            tags$span(class = "context-right", "1 a 4 periodos  \u00b7  Reportes a medida"))),
    tags$main(class = "app-workspace",
      div(class = "app-flow-title",
          tags$span("01", class = "app-flow-number"), "Archivos y trimestres",
          tags$span("\u2192", class = "app-flow-arrow"),
          tags$span("02", class = "app-flow-number"), "Dise\u00f1o y vista previa",
          tags$span("\u2192", class = "app-flow-arrow"),
          tags$span("03", class = "app-flow-number"), "Exportar"),
      tags$section(class = "app-section", periodos_ui()),
      tags$section(class = "app-section", canales_ui()),
      tags$section(class = "app-section", generar_ui()),
      tags$section(class = "app-section", resultados_ui()))
  )
}
