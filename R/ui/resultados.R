# Edicion y descargas del reporte generado.

editor_reporte_ui <- function() {
  tagList(
    p(class = "indices-help",
      "Elige un reporte. La tabla y la grafica se muestran a ancho completo. Edita las cifras abajo; el PNG, el CSV y los totales se actualizan en esta misma vista."),
    uiOutput("selector_vista"),
    div(class = "app-preview-panel app-preview-full",
        h3("Tabla exportable"),
        imageOutput("tabla", width = "100%", height = "auto"),
        div(class = "indices-action-row", uiOutput("boton_tabla_png"))),
    tags$details(class = "app-edit-details",
        tags$summary("\u00bfNecesitas editar algo? ", tags$span("Tabla")),
        div(class = "app-edit-details-body indices-table-wrap",
            p(class = "indices-help", "Haz doble clic en una celda para editarla. El Q queda fijo."),
            DTOutput("datos_tabla"),
            div(class = "indices-action-row",
                actionButton("abrir_agregar", "Agregar fila"),
                actionButton("eliminar_fila", "Eliminar fila seleccionada"),
                actionButton("restaurar_tabla", "Restaurar tabla"),
                uiOutput("boton_tabla_csv")))),
    uiOutput("panel_grafica"),
    div(class = "app-preview-panel app-preview-full indices-table-wrap",
        h3("Totales del reporte"), tableOutput("totales"))
  )
}

resultados_ui <- function() {
  tagList(
    h2(class = "indices-page-title", "Resultados"),
    p(class = "indices-page-intro", "Guarda la corrida completa. Revisa y edita cada reporte en Vista previa y reportes guardados."),
    uiOutput("estado"),
    conditionalPanel("output.corrida_lista",
    div(class = "indices-action-row", uiOutput("boton_zip"), uiOutput("boton_carpeta")),
    br(),
    p(class = "indices-help", "La tabla, la grafica y sus editores siguen visibles en el reporte guardado de arriba."))
  )
}
