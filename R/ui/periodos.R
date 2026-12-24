# Archivos cargados por el usuario y Q detectados en cada hoja.

entrada_periodo <- function(i, opciones, elegido, hojas, hoja, qs, q) {
  div(class = "indices-card",
      div(class = "indices-card-header",
          tags$span(class = "period-badge", paste("Periodo", i)),
          tags$span(style = "margin-left:9px;", "Fuente de datos")),
      div(class = "indices-card-body",
          selectInput(paste0("origen_", i), "Archivo subido",
                      choices = opciones, selected = as.character(elegido)),
          selectInput(paste0("hoja_", i), "Hoja del Excel",
                      choices = hojas, selected = hoja),
          selectInput(paste0("quarter_", i), "Valor de Quarter",
                      choices = qs, selected = q),
          textOutput(paste0("estado_q_", i), container = tags$p)
      ))
}

periodos_ui <- function() {
  tagList(
    h2(class = "indices-page-title", "Periodos e inputs"),
    p(class = "indices-page-intro",
      "Sube entre uno y cuatro Excel. La app acepta cualquier valor no vacio de Quarter. El orden de las tarjetas define el orden de la comparacion; puedes elegir archivo, hoja y periodo en cada una."),
    div(class = "indices-card",
        div(class = "indices-card-header", "Cargar archivos"),
        div(class = "indices-card-body",
            fileInput("archivos", "Libros Indices Calculation (.xlsx)",
                      accept = ".xlsx", multiple = TRUE),
            p(class = "indices-help",
              "Puedes usar un mismo libro en varios periodos. Sube el libro y pulsa Agregar periodo para repetirlo."),
            div(class = "indices-action-row",
                actionButton("agregar_periodo", "Agregar periodo de un archivo subido"),
                actionButton("quitar_periodo", "Quitar ultimo periodo")))),
    uiOutput("periodos_cargados"),
    textOutput("estado_datos")
  )
}

