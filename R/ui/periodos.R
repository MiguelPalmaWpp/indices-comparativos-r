# Archivos cargados por el usuario y Q detectados en cada hoja.

entrada_periodo <- function(i, opciones, elegido, hojas, hoja, qs, q) {
  div(class = "indices-card",
      div(class = "indices-card-header",
          tags$span(class = "period-badge", paste("Q", i)),
          tags$span(style = "margin-left:9px;", "Fuente de datos")),
      div(class = "indices-card-body",
          selectInput(paste0("origen_", i), "Archivo subido",
                      choices = opciones, selected = as.character(elegido)),
          selectInput(paste0("hoja_", i), "Hoja del Excel",
                      choices = hojas, selected = hoja),
          selectInput(paste0("quarter_", i), "Trimestre detectado",
                      choices = qs, selected = q),
          textOutput(paste0("estado_q_", i), container = tags$p)
      ))
}

periodos_ui <- function() {
  tagList(
    h2(class = "indices-page-title", "Periodos e inputs"),
    p(class = "indices-page-intro",
      "Sube entre uno y cuatro Excel. La app lee la columna Quarter y crea una comparacion por cada Q seleccionado, en el orden de las tarjetas."),
    div(class = "indices-card",
        div(class = "indices-card-header", "Cargar archivos"),
        div(class = "indices-card-body",
            fileInput("archivos", "Libros Indices Calculation (.xlsx)",
                      accept = ".xlsx", multiple = TRUE),
            p(class = "indices-help",
              "Puedes usar un mismo libro en varios Q. Sube el libro y pulsa Agregar Q para repetirlo."),
            div(class = "indices-action-row",
                actionButton("agregar_periodo", "Agregar Q de un archivo subido"),
                actionButton("quitar_periodo", "Quitar ultimo Q")))),
    uiOutput("periodos_cargados")
  )
}

