# Servidor de la app; usa los m\u00f3dulos de c\u00e1lculo existentes.

app_server <- function(input, output, session) {
  creados_canales <- reactiveVal(list())
  creadas_combinaciones <- reactiveVal(list())
  edicion_previa <- reactiveVal(NULL)
  ediciones_reportes <- reactiveVal(list())
  firmas_reportes <- reactiveVal(list())
  vista_deseada <- reactiveVal(NULL)
  activa <- reactiveVal(NULL)
  error_generacion <- reactiveVal(NULL)
  fuentes <- reactiveVal(NULL)
  error_datos <- reactiveVal(NULL)
  slots <- reactiveVal(integer(0))
  selecciones <- reactiveVal(list())
  bases_app <- reactive(canales_del_excel(catalogo_inputs()))
  canales_base_app <- reactive(names(bases_app()))
  canales_disponibles <- reactive(c(bases_app(), creados_canales()))
  combinaciones_disponibles <- reactive(creadas_combinaciones())

  ruta_periodo <- function(i) {
    f <- req(fuentes())
    id <- req(input[[paste0("origen_", i)]])
    ruta <- f$ruta[f$id == as.integer(id)]
    req(length(ruta) == 1L)
    ruta
  }

  observeEvent(input$archivos, {
    archivos <- req(input$archivos)
    if (nrow(archivos) > 4L) {
      showNotification("Sube como maximo cuatro archivos.", type = "error")
      return()
    }
    rutas <- vapply(seq_len(nrow(archivos)), function(i) {
      ruta <- tempfile(fileext = ".xlsx")
      if (!file.copy(archivos$datapath[i], ruta)) {
        stop(paste("No se pudo copiar", archivos$name[i]), call. = FALSE)
      }
      ruta
    }, character(1))
    fuentes(data.frame(id = seq_len(nrow(archivos)),
                       nombre = archivos$name, ruta = rutas))
    selecciones(list())
    slots(seq_len(nrow(archivos)))
    creados_canales(list())
    creadas_combinaciones(list())
    ediciones_reportes(list())
    firmas_reportes(list())
    edicion_previa(NULL)
    updateSelectizeInput(session, "reportes", choices = character(0),
                         selected = character(0))
  })

  guardar_selecciones <- function() {
    lapply(seq_along(slots()), function(i) {
      list(origen = input[[paste0("origen_", i)]],
           hoja = input[[paste0("hoja_", i)]],
           quarter = input[[paste0("quarter_", i)]])
    })
  }

  observeEvent(input$agregar_periodo, {
    actuales <- slots()
    if (!length(actuales)) {
      showNotification("Primero sube un Excel.", type = "error")
      return()
    }
    if (length(actuales) >= 4L) {
      showNotification("El limite es cuatro periodos.", type = "error")
      return()
    }
    guardadas <- guardar_selecciones()
    selecciones(guardadas)
    actuales <- vapply(seq_along(actuales), function(i) {
      x <- guardadas[[i]]$origen
      if (is.null(x)) actuales[i] else as.integer(x)
    }, integer(1))
    slots(c(actuales, tail(actuales, 1)))
  })

  observeEvent(input$quitar_periodo, {
    actuales <- slots()
    if (!length(actuales)) return()
    selecciones(guardar_selecciones())
    slots(head(actuales, -1))
  })

  output$periodos_cargados <- renderUI({
    f <- fuentes(); elegidos <- slots()
    if (is.null(f) || !length(elegidos)) {
      return(div(class = "indices-empty", "Sube un Excel para comenzar."))
    }
    opciones <- setNames(as.character(f$id),
                         paste0(f$id, ". ", f$nombre))
    guardadas <- selecciones()
    div(class = "indices-grid", lapply(seq_along(elegidos), function(i) {
      anterior <- if (length(guardadas) >= i) guardadas[[i]] else NULL
      elegido <- if (!is.null(anterior$origen) &&
                     as.integer(anterior$origen) %in% f$id) {
        as.integer(anterior$origen)
      } else elegidos[i]
      ruta <- f$ruta[f$id == elegido]
      hojas <- tryCatch(excel_sheets(ruta), error = function(e) character(0))
      hoja <- if (!is.null(anterior$hoja) && anterior$hoja %in% hojas) {
        anterior$hoja
      } else detectar_hoja(ruta)
      qs <- if (nzchar(hoja)) tryCatch(detectar_trimestres(ruta, hoja),
                                      error = function(e) character(0)) else character(0)
      q <- if (!is.null(anterior$quarter) && anterior$quarter %in% qs) {
        anterior$quarter
      } else if (length(qs)) qs[1] else ""
      entrada_periodo(i, opciones, elegido, hojas, hoja, qs, q)
    }))
  })

  for (i in seq_len(4)) local({
    j <- i
    id_origen <- paste0("origen_", j)
    id_hoja <- paste0("hoja_", j)
    id_q <- paste0("quarter_", j)
    id_estado <- paste0("estado_q_", j)

    observeEvent(ruta_periodo(j), {
      hojas <- tryCatch(excel_sheets(ruta_periodo(j)), error = function(e) character(0))
      if (!length(hojas)) {
        showNotification(paste("No se detectaron hojas en el Excel del Q", j), type = "error")
        return()
      }
      actual <- input[[id_hoja]]
      validos <- if (length(actual) == 1L && actual %in% hojas) {
        tryCatch(detectar_trimestres(ruta_periodo(j), actual),
                 error = function(e) character(0))
      } else character(0)
      updateSelectInput(session, id_hoja, choices = hojas,
                        selected = if (length(validos)) actual else detectar_hoja(ruta_periodo(j)))
    })

    observeEvent(list(input[[id_origen]], input[[id_hoja]]), {
      hoja <- req(input[[id_hoja]])
      q <- tryCatch(detectar_trimestres(ruta_periodo(j), hoja),
                    error = function(e) {
                      output[[id_estado]] <- renderText(conditionMessage(e))
                      character(0)
                    })
      if (!length(q)) return()
      actual <- input[[id_q]]
      updateSelectInput(session, id_q, choices = q,
                        selected = if (length(actual) == 1L && actual %in% q) actual else q[1])
      output[[id_estado]] <- renderText(paste("Periodos disponibles:", paste(q, collapse = ", ")))
    })
  })

  catalogo_inputs <- reactive({
    tryCatch({
      datos <- cargar_datos(configuracion_periodos(), alias_variables)
      error_datos(NULL)
      datos
    }, error = function(e) {
      error_datos(conditionMessage(e))
      NULL
    })
  })

  output$estado_datos <- renderText({
    if (is.null(fuentes())) return("")
    catalogo_inputs()
    mensaje <- error_datos()
    if (is.null(mensaje)) "" else paste("No se pudieron leer los datos:", mensaje)
  })

  observe({
    datos <- catalogo_inputs()
    variables <- if (is.null(datos)) character(0) else
      unique(unlist(lapply(datos, function(d) d$MainModelVariableName)))
    bases <- bases_app()
    elegibles <- canales_base_app()[vapply(bases[canales_base_app()], function(x) {
      x$variable %in% variables
    }, logical(1))]
    elegido <- input$nuevo_base
    updateSelectInput(session, "nuevo_base",
                      choices = c("Selecciona un canal" = "",
                                  setNames(elegibles, elegibles)),
                      selected = if (!is.null(elegido) && elegido %in% elegibles) elegido else "")
    seleccion <- intersect(input$combo_canales, elegibles)
    if (length(seleccion)) {
      actividad <- bases[[seleccion[1]]]$actividad
      elegibles <- elegibles[vapply(bases[elegibles], function(x) {
        identical(x$actividad, actividad)
      }, logical(1))]
      seleccion <- intersect(seleccion, elegibles)
    }
    updateSelectizeInput(session, "combo_canales",
                         choices = elegibles, selected = seleccion)
  })

  cortes_actuales <- reactive({
    base <- input$nuevo_base
    datos <- catalogo_inputs()
    if (is.null(base) || !nzchar(base) || is.null(datos) ||
        is.null(bases_app()[[base]])) return(character(0))
    cortes_de_canal(datos, bases_app()[[base]]$variable)
  })

  observe({
    cortes <- cortes_actuales()
    tabla <- c("Selecciona un corte" = "", etiquetar_cortes(cortes))
    grafica <- c("Selecciona un corte" = "", "Sin grafica" = "sin_grafica",
                 etiquetar_cortes(setdiff(cortes, "(filas)")))
    updateSelectInput(session, "nuevo_tabla", choices = tabla,
                      selected = if (!is.null(input$nuevo_tabla) &&
                                    input$nuevo_tabla %in% cortes) input$nuevo_tabla else "")
    updateSelectInput(session, "nuevo_grafica", choices = grafica,
                      selected = if (!is.null(input$nuevo_grafica) &&
                                    input$nuevo_grafica %in% unname(grafica)) input$nuevo_grafica else "")
  })

  output$ayuda_cortes <- renderText({
    cortes <- cortes_actuales()
    if (!length(cortes)) "Sube los Excel y elige un canal para ver sus cortes disponibles."
    else paste(length(cortes), "cortes encontrados en los Excel cargados.")
  })

  metricas_actuales <- reactive({
    datos <- catalogo_inputs()
    if (is.null(datos)) return(character(0))
    tipo <- input$nuevo_tipo
    nombres <- switch(tipo,
      canal = input$nuevo_base,
      suma_canales = input$combo_canales,
      combinacion = input$nuevo_miembros,
      character(0))
    nombres <- nombres[presente(nombres)]
    bases <- canales_disponibles()
    nombres <- intersect(nombres, names(bases))
    if (!length(nombres)) return(character(0))
    variables <- unique(vapply(bases[nombres], function(x) x$variable, character(1)))
    por_variable <- lapply(variables, function(variable) {
      filas <- lapply(datos, function(d) d[d$MainModelVariableName == variable, , drop = FALSE])
      filas <- Filter(function(d) nrow(d) > 0L, filas)
      if (!length(filas)) return(character(0))
      campos <- unique(unlist(lapply(filas, metricas_de)))
      campos[vapply(campos, function(campo) {
        any(vapply(filas, function(d) {
          campo %in% names(d) && any(is.finite(d[[campo]]))
        }, logical(1)))
      }, logical(1))]
    })
    if (!length(por_variable)) character(0) else Reduce(intersect, por_variable)
  })

  observe({
    campos <- metricas_actuales()
    opciones <- c("Selecciona" = "", etiquetar_metricas(campos))
    for (i in seq_len(3)) {
      id <- paste0("nueva_metrica_", i)
      actual <- input[[id]]
      updateSelectInput(session, id, choices = opciones,
                        selected = if (!is.null(actual) && actual %in% campos) actual else "")
    }
  })

  output$combo_cortes <- renderUI({
    miembros <- input$combo_canales
    datos <- catalogo_inputs()
    if (!length(miembros) || is.null(datos)) return(NULL)
    tagList(lapply(seq_along(miembros), function(i) {
      base <- miembros[i]
      cortes <- cortes_de_canal(datos, bases_app()[[base]]$variable)
      id_tabla <- paste0("combo_tabla_", i)
      id_grafica <- paste0("combo_grafica_", i)
      tabla_anterior <- isolate(input[[id_tabla]])
      grafica_anterior <- isolate(input[[id_grafica]])
      div(class = "combo-member-card",
          strong(paste(i, base, sep = ". ")),
          div(class = "indices-grid two",
              selectInput(id_tabla, "Tabla por",
                          choices = c("Selecciona" = "", etiquetar_cortes(cortes)),
                          selected = if (isTRUE(tabla_anterior %in% cortes)) tabla_anterior else ""),
              if (!identical(input$combo_directa_grafica, "sin_grafica"))
                selectInput(id_grafica, "Grafica por",
                            choices = c("Selecciona" = "",
                                        etiquetar_cortes(setdiff(cortes, "(filas)"))),
                            selected = if (isTRUE(grafica_anterior %in% cortes)) grafica_anterior else "")))
    }))
  })

  construir_suma_directa <- function(nombre, titulo, color, metricas, sin_grafica) {
    bases <- input$combo_canales
    if (length(bases) < 2L || anyDuplicated(bases)) {
      stop("Elige al menos dos canales diferentes.", call. = FALSE)
    }
    datos <- catalogo_inputs()
    if (is.null(datos)) stop("Sube los Excel primero.", call. = FALSE)
    if (any(!bases %in% canales_base_app())) stop("Hay un canal no disponible.", call. = FALSE)
    hijos <- list()
    for (i in seq_along(bases)) {
      base <- bases[i]
      cortes <- cortes_de_canal(datos, bases_app()[[base]]$variable)
      tabla <- input[[paste0("combo_tabla_", i)]]
      grafica <- input[[paste0("combo_grafica_", i)]]
      if (is.null(tabla) || !tabla %in% cortes) {
        stop(paste("Elige el corte de tabla de", base), call. = FALSE)
      }
      if (!sin_grafica && (is.null(grafica) || !grafica %in% setdiff(cortes, "(filas)"))) {
        stop(paste("Elige el corte de grafica de", base), call. = FALSE)
      }
      id <- paste0(".suma_", slug(nombre), "_", i)
      hijos[[id]] <- crear_canal_personalizado(base, id, base, color,
                                                tabla, if (sin_grafica) "" else grafica,
                                                metricas, bases_app())
    }
    combo <- crear_combinacion_personalizada(nombre, titulo, color,
                                             names(hijos), c(canales_disponibles(), hijos),
                                             metricas, solo_tabla = sin_grafica)
    # La tabla suma iniciativas iguales; el canal sigue visible en la grafica.
    combo$agrupar_tabla <- FALSE
    combo$sumar_categorias <- TRUE
    cortes_tabla <- vapply(seq_along(bases), function(i) {
      input[[paste0("combo_tabla_", i)]]
    }, character(1))
    if (length(unique(cortes_tabla)) == 1L && cortes_tabla[1] != "(filas)") {
      combo$etiqueta_fila <- cortes_tabla[1]
    }
    list(hijos = hijos, combo = combo)
  }

  agregar_reporte_actual <- function(notificar = TRUE) {
      disponibles <- c(names(canales_disponibles()), names(combinaciones_disponibles()))
      nombre <- validar_nombre_reporte(input$nuevo_nombre, disponibles)
      titulo <- input$nuevo_titulo
      tipo <- input$nuevo_tipo
      if (is.null(tipo) || !tipo %in% c("canal", "combinacion", "suma_canales")) {
        stop("Elige si quieres un canal o una suma.", call. = FALSE)
      }
      grafica <- switch(tipo, canal = input$nuevo_grafica,
                        combinacion = input$nuevo_combo_grafica,
                        suma_canales = input$combo_directa_grafica)
      if (is.null(grafica) || !nzchar(grafica)) {
        stop("Elige como quieres hacer la grafica.", call. = FALSE)
      }
      metricas <- c(input$nueva_metrica_1, input$nueva_metrica_2,
                    input$nueva_metrica_3)
      sin_grafica <- identical(grafica, "sin_grafica")
      if (!sin_grafica && (length(metricas) != 3L ||
                          any(!nzchar(metricas)) || anyDuplicated(metricas))) {
        stop("Elige tres metricas distintas para las barras.", call. = FALSE)
      }
      if (sin_grafica) metricas <- NULL
      if (identical(input$nuevo_tipo, "canal")) {
        base <- input$nuevo_base
        if (is.null(base) || !base %in% canales_base_app()) {
          stop("Elige un canal de los Excel cargados.", call. = FALSE)
        }
        cortes <- cortes_actuales()
        if (is.null(input$nuevo_tabla) || !input$nuevo_tabla %in% cortes) {
          stop("Elige un corte de tabla disponible para ese canal.", call. = FALSE)
        }
        if (!sin_grafica && !grafica %in% setdiff(cortes, "(filas)")) {
          stop("Elige un corte de grafica disponible para ese canal.", call. = FALSE)
        }
        nuevo <- crear_canal_personalizado(input$nuevo_base, nombre, titulo,
                                           input$nuevo_color, input$nuevo_tabla,
                                           if (sin_grafica) "" else grafica,
                                           metricas, bases_app())
        x <- creados_canales()
        x[[nombre]] <- nuevo
        creados_canales(x)
      } else if (tipo == "suma_canales") {
        suma <- construir_suma_directa(nombre, titulo, input$nuevo_color,
                                       metricas, sin_grafica)
        creados_canales(c(creados_canales(), suma$hijos))
        x <- creadas_combinaciones()
        x[[nombre]] <- suma$combo
        creadas_combinaciones(x)
      } else {
        if (any(!input$nuevo_miembros %in% names(creados_canales()))) {
          stop("La suma solo puede usar reportes de canal creados aqui.", call. = FALSE)
        }
        nuevo <- crear_combinacion_personalizada(
          nombre, titulo, input$nuevo_color,
          input$nuevo_miembros, canales_disponibles(), metricas,
          solo_tabla = sin_grafica)
        x <- creadas_combinaciones()
        x[[nombre]] <- nuevo
        creadas_combinaciones(x)
      }
      creados <- as.character(c(names(creados_canales()), names(creadas_combinaciones())))
      creados <- creados[!startsWith(creados, ".suma_")]
      previa <- vista_previa()
      cambio <- edicion_previa()
      if (is.null(previa$error) && !is.null(cambio) &&
          identical(cambio$firma, previa$firma)) {
        editados <- ediciones_reportes()
        editados[[nombre]] <- list(tabla = cambio$tabla,
                                   grafica = cambio$grafica)
        ediciones_reportes(editados)
      }
      firmas <- firmas_reportes()
      firmas[[nombre]] <- previa$firma
      firmas_reportes(firmas)
      updateSelectizeInput(session, "reportes",
                           choices = creados,
                           selected = unique(c(input$reportes, nombre)))
      visibles <- as.character(names(creados_canales()))
      updateSelectizeInput(session, "nuevo_miembros",
                           choices = visibles[!startsWith(visibles, ".suma_")])
      if (notificar) showNotification(paste("Reporte agregado:", nombre), type = "message")
      nombre
  }

  observeEvent(input$agregar_reporte, {
    tryCatch({
      agregar_reporte_actual()
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  output$reportes_creados <- renderUI({
    nombres <- as.character(c(names(creados_canales()), names(creadas_combinaciones())))
    nombres <- nombres[!startsWith(nombres, ".suma_")]
    if (!length(nombres)) return(NULL)
    div(class = "indices-help", strong("Creados en esta sesion: "),
        paste(nombres, collapse = ", "))
  })

  configuracion_periodos <- function() {
    n <- length(slots())
    if (n < 1L || n > 4L) stop("Selecciona entre uno y cuatro periodos.", call. = FALSE)
    valores <- lapply(seq_len(n), function(i) {
      q <- input[[paste0("quarter_", i)]]
      hoja <- input[[paste0("hoja_", i)]]
      origen <- input[[paste0("origen_", i)]]
      if (is.null(q) || is.null(hoja) || is.null(origen) ||
          !nzchar(q) || !nzchar(hoja)) {
        stop(paste("Completa el archivo, hoja y periodo de la tarjeta", i), call. = FALSE)
      }
      data.frame(quarter = trimws(q), archivo = ruta_periodo(i),
                 hoja = trimws(hoja))
    })
    do.call(rbind, valores)
  }

  vista_previa <- debounce(reactive({
    tryCatch({
      periodos <- configuracion_periodos()
      tipo <- input$nuevo_tipo
      if (is.null(tipo) || !tipo %in% c("canal", "combinacion", "suma_canales")) {
        stop("Elige el tipo de reporte para comenzar la vista previa.", call. = FALSE)
      }
      nombre <- "Vista previa"
      titulo <- input$nuevo_titulo
      color <- input$nuevo_color
      if (is.null(color) || !grepl("^#[0-9A-Fa-f]{6}$", color)) {
        stop("Elige el color para ver la tabla y la grafica.", call. = FALSE)
      }
      grafica <- switch(tipo, canal = input$nuevo_grafica,
                        combinacion = input$nuevo_combo_grafica,
                        suma_canales = input$combo_directa_grafica)
      if (is.null(grafica) || !nzchar(grafica)) {
        stop("Elige el corte de grafica o Solo tabla.", call. = FALSE)
      }
      sin_grafica <- identical(grafica, "sin_grafica")
      metricas <- c(input$nueva_metrica_1, input$nueva_metrica_2,
                    input$nueva_metrica_3)
      if (!sin_grafica && (length(metricas) != 3L ||
                          any(!nzchar(metricas)) || anyDuplicated(metricas))) {
        stop("Elige las tres metricas de barras para la vista previa.", call. = FALSE)
      }
      if (sin_grafica) metricas <- NULL
      canales_app <- canales_disponibles()
      combinaciones_app <- combinaciones_disponibles()
      if (tipo == "canal") {
        base <- input$nuevo_base
        if (is.null(base) || !base %in% canales_base_app()) {
          stop("Elige un canal presente en los Excel.", call. = FALSE)
        }
        cortes <- cortes_actuales()
        if (is.null(input$nuevo_tabla) || !input$nuevo_tabla %in% cortes) {
          stop("Elige el corte de la tabla.", call. = FALSE)
        }
        if (!sin_grafica && !grafica %in% setdiff(cortes, "(filas)")) {
          stop("Elige un corte de grafica disponible.", call. = FALSE)
        }
        canales_app[[nombre]] <- crear_canal_personalizado(
          base, nombre, titulo, color, input$nuevo_tabla,
          if (sin_grafica) "" else grafica, metricas, bases_app())
      } else if (tipo == "suma_canales") {
        suma <- construir_suma_directa(nombre, titulo, color, metricas,
                                       sin_grafica)
        canales_app <- c(canales_app, suma$hijos)
        combinaciones_app[[nombre]] <- suma$combo
      } else {
        miembros <- input$nuevo_miembros
        if (length(miembros) < 2L || any(!miembros %in% names(creados_canales()))) {
          stop("Selecciona al menos dos reportes de canal creados en esta sesion.",
               call. = FALSE)
        }
        combinaciones_app[[nombre]] <- crear_combinacion_personalizada(
          nombre, titulo, color, miembros, canales_app, metricas,
          solo_tabla = sin_grafica)
      }
      previa <- calcular_previa(periodos, nombre, canales_app, combinaciones_app)
      cortes_suma <- lapply(seq_along(input$combo_canales), function(i) {
        c(input[[paste0("combo_tabla_", i)]],
          input[[paste0("combo_grafica_", i)]])
      })
      previa$firma <- serialize(list(periodos, tipo, input$nuevo_base,
        input$nuevo_miembros, input$combo_canales, cortes_suma,
        input$nuevo_tabla, grafica, metricas,
        input$nuevo_color, input$nuevo_nombre, input$nuevo_titulo), NULL)
      previa
    }, error = function(e) list(error = conditionMessage(e)))
  }), 350)

  previa_editada <- reactive({
    previa <- vista_previa()
    if (!is.null(previa$error)) return(previa)
    cambio <- edicion_previa()
    if (!is.null(cambio) && identical(cambio$firma, previa$firma)) {
      if (!is.null(cambio$tabla)) {
        previa$reporte$tabla <- cambio$tabla
        previa$reporte$totales <- recalcular_totales_editados(
          cambio$tabla, previa$trimestres)
      }
      if (!is.null(cambio$grafica)) previa$reporte$grafica <- cambio$grafica
    }
    previa
  })

  output$preview_ui <- renderUI({
    previa <- vista_previa()
    if (!is.null(previa$error)) {
      return(div(class = "indices-empty", previa$error))
    }
    div(
      p(class = "indices-help",
        "Se actualiza al cambiar Q, canal, cortes, metricas o color. La exportacion se crea al pulsar Generar."),
      div(class = "app-preview-stack",
        div(class = "app-preview-panel app-preview-full",
            h3("Tabla"), imageOutput("preview_tabla", width = "100%", height = "auto")),
        tags$details(class = "app-edit-details",
            tags$summary("\u00bfNecesitas editar algo? ", tags$span("Tabla")),
            div(class = "app-edit-details-body indices-table-wrap",
                p(class = "indices-help", "Haz doble clic para cambiar una cifra o categoria. Selecciona una fila y pulsa Quitar fila para excluirla del reporte."),
                DTOutput("preview_datos"),
                div(class = "indices-action-row",
                    actionButton("preview_quitar", "Quitar fila seleccionada"),
                    actionButton("preview_restaurar", "Restaurar tabla")))),
        div(class = "app-preview-panel app-preview-full",
            h3("Grafica"),
            if (is.null(previa$reporte$grafica) ||
                !nrow(previa$reporte$grafica)) {
              div(class = "indices-empty", "Este reporte es solo tabla.")
            } else tagList(
              imageOutput("preview_grafica", width = "100%", height = "auto"),
              tags$details(class = "app-edit-details",
                tags$summary("\u00bfNecesitas editar algo? ", tags$span("Grafica")),
                div(class = "app-edit-details-body indices-table-wrap",
                    p(class = "indices-help", "Haz doble clic para cambiar un valor o categoria. Selecciona una fila para quitarla solo de la grafica."),
                    DTOutput("preview_grafica_datos"),
                    div(class = "indices-action-row",
                        actionButton("preview_grafica_quitar", "Quitar fila seleccionada"),
                        actionButton("preview_grafica_restaurar", "Restaurar grafica"))))) )
      )
    )
  })

  output$preview_tabla <- renderImage({
    previa <- previa_editada()
    req(is.null(previa$error))
    ruta <- tempfile(fileext = ".png")
    dibujar_tabla(ruta, "Vista previa", previa$reporte,
                  previa$trimestres, previa$etiquetas)
    list(src = ruta, contentType = "image/png", alt = "Vista previa de tabla")
  }, deleteFile = TRUE)

  output$preview_grafica <- renderImage({
    previa <- previa_editada()
    req(is.null(previa$error), !is.null(previa$reporte$grafica))
    ruta <- tempfile(fileext = ".png")
    req(dibujar_grafica(ruta, "Vista previa", previa$reporte,
                       previa$trimestres, previa$etiquetas))
    list(src = ruta, contentType = "image/png", alt = "Vista previa de grafica")
  }, deleteFile = TRUE)

  output$preview_datos <- renderDT({
    previa <- previa_editada()
    req(is.null(previa$error))
    columnas <- c("quarter", "categoria", "inversion", "actividad", "ingreso", "roi")
    datatable(previa$reporte$tabla[, columnas], rownames = FALSE,
              selection = "single",
              editable = list(target = "cell", disable = list(columns = 0)),
              options = list(pageLength = 12, scrollX = TRUE, dom = "tip"))
  })

  output$preview_grafica_datos <- renderDT({
    previa <- previa_editada()
    req(is.null(previa$error), !is.null(previa$reporte$grafica))
    columnas <- columnas_grafica_editables(previa$reporte$grafica)
    datatable(previa$reporte$grafica[, columnas], rownames = FALSE,
              selection = "single",
              editable = list(target = "cell", disable = list(columns = 0)),
              options = list(pageLength = 10, scrollX = TRUE, dom = "tip"))
  })

  guardar_edicion_previa <- function(campo, datos) {
    previa <- req(vista_previa())
    tryCatch({
      if (campo == "tabla") validar_tabla_editada(datos, previa$trimestres)
      else validar_grafica_editada(datos, previa$trimestres)
      cambio <- edicion_previa()
      if (is.null(cambio) || !identical(cambio$firma, previa$firma)) {
        cambio <- list(firma = previa$firma, tabla = NULL, grafica = NULL)
      }
      cambio[[campo]] <- datos
      edicion_previa(cambio)
      nombre <- trimws(input$nuevo_nombre)
      firmas <- firmas_reportes()
      if (nzchar(nombre) && !is.null(firmas[[nombre]]) &&
          identical(firmas[[nombre]], previa$firma)) {
        editados <- ediciones_reportes()
        editados[[nombre]] <- list(tabla = cambio$tabla,
                                   grafica = cambio$grafica)
        ediciones_reportes(editados)
      }
      TRUE
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error")
      FALSE
    })
  }

  observeEvent(input$preview_datos_cell_edit, {
    previa <- req(previa_editada())
    tabla <- previa$reporte$tabla
    tabla <- tryCatch(editar_celda_tabla(tabla, input$preview_datos_cell_edit),
                      error = function(e) {
                        showNotification(conditionMessage(e), type = "error")
                        NULL
                      })
    if (!is.null(tabla)) guardar_edicion_previa("tabla", tabla)
  })

  observeEvent(input$preview_quitar, {
    previa <- req(previa_editada())
    fila <- input$preview_datos_rows_selected
    if (length(fila) != 1L) {
      showNotification("Selecciona una fila de la tabla.", type = "error")
      return()
    }
    tabla <- previa$reporte$tabla
    guardar_edicion_previa("tabla", tabla[-fila, , drop = FALSE])
  })

  restaurar_edicion_previa <- function(campo) {
    previa <- vista_previa()
    cambio <- edicion_previa()
    if (is.null(cambio) || !identical(cambio$firma, previa$firma)) return()
    cambio[[campo]] <- NULL
    if (is.null(cambio$tabla) && is.null(cambio$grafica)) {
      edicion_previa(NULL)
    } else edicion_previa(cambio)
    nombre <- trimws(input$nuevo_nombre)
    firmas <- firmas_reportes()
    if (nzchar(nombre) && !is.null(firmas[[nombre]]) &&
        identical(firmas[[nombre]], previa$firma)) {
      editados <- ediciones_reportes()
      if (is.null(cambio$tabla) && is.null(cambio$grafica)) {
        editados[[nombre]] <- NULL
      } else editados[[nombre]] <- list(tabla = cambio$tabla,
                                      grafica = cambio$grafica)
      ediciones_reportes(editados)
    }
  }

  observeEvent(input$preview_restaurar, {
    restaurar_edicion_previa("tabla")
  })

  observeEvent(input$preview_grafica_datos_cell_edit, {
    previa <- req(previa_editada())
    grafica <- req(previa$reporte$grafica)
    grafica <- tryCatch(editar_celda_grafica(
      grafica, input$preview_grafica_datos_cell_edit),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error")
        NULL
      })
    if (!is.null(grafica)) guardar_edicion_previa("grafica", grafica)
  })

  observeEvent(input$preview_grafica_quitar, {
    previa <- req(previa_editada())
    fila <- input$preview_grafica_datos_rows_selected
    if (length(fila) != 1L) {
      showNotification("Selecciona una fila de la grafica.", type = "error")
      return()
    }
    grafica <- req(previa$reporte$grafica)
    guardar_edicion_previa("grafica", grafica[-fila, , drop = FALSE])
  })

  observeEvent(input$preview_grafica_restaurar, {
    restaurar_edicion_previa("grafica")
  })

  corrida <- eventReactive(input$generar, {
    tryCatch({
      error_generacion(NULL)
      elegidos <- input$reportes
      if (isTRUE(nzchar(trimws(input$nuevo_nombre)))) {
        nombre_actual <- trimws(input$nuevo_nombre)
        creados <- c(names(creados_canales()), names(creadas_combinaciones()))
        if (!nombre_actual %in% creados) {
          nombre_actual <- agregar_reporte_actual(notificar = FALSE)
          elegidos <- unique(c(elegidos, nombre_actual))
        }
      }
      if (!length(elegidos)) stop("Elige al menos un reporte.", call. = FALSE)
      creados <- c(names(creados_canales()), names(creadas_combinaciones()))
      if (any(!elegidos %in% creados)) {
        stop("Agrega los reportes desde el constructor antes de generar.", call. = FALSE)
      }
      canales_app <- canales_disponibles()
      withProgress(message = "Generando tablas y gr\u00e1ficas", value = 0.2, {
        resultado <- ejecutar_reportes(configuracion_periodos(), canales_app,
                                       combinaciones_disponibles(), elegidos)
        editados <- ediciones_reportes()
        for (nombre in intersect(elegidos, names(editados))) {
          cambio <- editados[[nombre]]
          if (!is.null(cambio$tabla)) {
            resultado <- guardar_tabla_editada(resultado, nombre, cambio$tabla)
          }
          if (!is.null(cambio$grafica)) {
            resultado <- guardar_grafica_editada(resultado, nombre, cambio$grafica)
          }
        }
        ruta_config <- file.path(resultado$carpeta, "configuracion_corrida.rds")
        config_guardada <- readRDS(ruta_config)
        config_guardada$ediciones <- editados[intersect(elegidos, names(editados))]
        saveRDS(config_guardada, ruta_config)
        incProgress(0.8)
        resultado
      })
    }, error = function(e) {
      error_generacion(conditionMessage(e))
      showNotification(conditionMessage(e), type = "error", duration = NULL)
      NULL
    })
  })

  output$resumen_configuracion <- renderUI({
    qs <- vapply(seq_along(slots()), function(i) {
      valor <- input[[paste0("quarter_", i)]]
      if (is.null(valor)) "\u2014" else valor
    }, character(1))
    n <- length(input$reportes)
    tagList(
      p(strong("Per\u00edodos: "), if (length(qs)) paste(qs, collapse = "  \u2192  ") else "Sube los Excel en el primer paso"),
      p(strong("Reportes seleccionados: "), n),
      p(class = "indices-help", "Las fuentes elegidas se leen al pulsar Generar. Los ajustes manuales definidos en configuracion.R se registran en la carpeta de salida.")
    )
  })

  reiniciar_constructor <- function() {
    updateSelectInput(session, "nuevo_tipo", selected = "")
    updateSelectInput(session, "nuevo_base", selected = "")
    updateSelectInput(session, "nuevo_tabla", selected = "")
    updateSelectInput(session, "nuevo_grafica", selected = "")
    updateSelectInput(session, "nuevo_combo_grafica", selected = "")
    updateSelectizeInput(session, "combo_canales", selected = character(0))
    updateSelectInput(session, "combo_directa_grafica", selected = "fuente")
    updateSelectizeInput(session, "nuevo_miembros", selected = character(0))
    updateTextInput(session, "nuevo_nombre", value = "")
    updateTextInput(session, "nuevo_titulo", value = "")
    updateTextInput(session, "nuevo_color", value = "")
    for (i in seq_len(3)) {
      updateSelectInput(session, paste0("nueva_metrica_", i), selected = "")
    }
    edicion_previa(NULL)
    session$sendCustomMessage("reiniciar_color", list())
  }

  observeEvent(input$generar, {
    z <- corrida()
    if (!is.null(z)) {
      activa(z)
      vista_deseada(tail(z$indice$reporte, 1))
      reiniciar_constructor()
      updateSelectizeInput(session, "reportes", selected = character(0))
      session$sendCustomMessage("mostrar_reporte", list())
    }
  })

  observeEvent(input$nuevo_reporte, {
    reiniciar_constructor()
    session$sendCustomMessage("mostrar_constructor", list())
  })

  output$estado <- renderUI({
    if (is.null(input$generar) || input$generar < 1) {
      return(div(class = "indices-empty", "Genera una corrida para ver las tablas y gr\u00e1ficas."))
    }
    z <- activa()
    if (is.null(z)) {
      mensaje <- error_generacion()
      if (is.null(mensaje)) mensaje <- "La corrida no termino. Revisa la configuracion y vuelve a generar."
      return(div(class = "indices-empty", mensaje))
    }
    div(class = "indices-status", strong(nrow(z$indice), " reportes generados"),
        tags$br(), "Carpeta: ", tags$code(z$carpeta))
  })

  output$selector_vista <- renderUI({
    z <- req(activa())
    nombres <- z$indice$reporte
    elegido <- vista_deseada()
    if (is.null(elegido) || !elegido %in% nombres) elegido <- tail(nombres, 1)
    selectInput("vista", "Reporte guardado", choices = nombres,
                selected = elegido)
  })

  observeEvent(input$vista, {
    vista_deseada(input$vista)
  })

  fila_vista <- reactive({
    z <- req(activa())
    nombre <- req(input$vista)
    fila <- z$indice[z$indice$reporte == nombre, , drop = FALSE]
    req(nrow(fila) == 1L)
    fila
  })

  output$datos_tabla <- renderDT({
    z <- req(activa())
    nombre <- req(input$vista)
    x <- z$detalle[[nombre]]$tabla
    columnas <- c("quarter", "categoria", "inversion", "actividad", "ingreso", "roi")
    datatable(x[, columnas], rownames = FALSE, selection = "single",
              editable = list(target = "cell", disable = list(columns = 0)),
              options = list(pageLength = 12, scrollX = TRUE, dom = "tip"))
  })

  guardar_edicion_config <- function(carpeta, nombre, campo, datos) {
    ruta <- file.path(carpeta, "configuracion_corrida.rds")
    config_guardada <- readRDS(ruta)
    cambio <- config_guardada$ediciones[[nombre]]
    if (is.data.frame(cambio)) cambio <- list(tabla = cambio)
    if (is.null(cambio)) cambio <- list()
    cambio[[campo]] <- datos
    config_guardada$ediciones[[nombre]] <- cambio
    saveRDS(config_guardada, ruta)
  }

  aplicar_tabla <- function(nombre, tabla) {
    tryCatch({
      z <- guardar_tabla_editada(req(activa()), nombre, tabla)
      guardar_edicion_config(z$carpeta, nombre, "tabla", tabla)
      activa(z)
      TRUE
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error")
      FALSE
    })
  }

  observeEvent(input$datos_tabla_cell_edit, {
    info <- input$datos_tabla_cell_edit
    nombre <- req(input$vista)
    tabla <- req(activa())$detalle[[nombre]]$tabla
    columnas <- c("quarter", "categoria", "inversion", "actividad", "ingreso", "roi")
    fila <- info$row
    columna <- info$col + 1L
    if (fila < 1L || fila > nrow(tabla) || columna < 2L || columna > 6L) return()
    campo <- columnas[columna]
    if (campo == "categoria") {
      valor <- trimws(info$value)
      if (!nzchar(valor)) {
        showNotification("La categoria no puede quedar vacia.", type = "error")
        return()
      }
    } else {
      valor <- if (!nzchar(trimws(info$value))) 0 else numero(info$value)
      if (is.na(valor) || !is.finite(valor)) {
        showNotification("Escribe un numero valido.", type = "error")
        return()
      }
    }
    tabla[fila, campo] <- valor
    if (campo %in% c("inversion", "ingreso")) {
      tabla$roi[fila] <- if (tabla$inversion[fila] > 0)
        tabla$ingreso[fila] / tabla$inversion[fila] else NA_real_
    }
    aplicar_tabla(nombre, tabla)
  })

  observeEvent(input$abrir_agregar, {
    z <- req(activa())
    showModal(modalDialog(
      title = "Agregar fila a la tabla",
      selectInput("fila_q", "Periodo", choices = z$trimestres$quarter),
      textInput("fila_categoria", "Categoria"),
      numericInput("fila_inversion", "Inversion", value = 0, min = 0),
      numericInput("fila_actividad", "Actividad", value = 0, min = 0),
      numericInput("fila_ingreso", "Ingreso incremental", value = 0),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_fila", "Agregar", class = "btn-primary"))
    ))
  })

  observeEvent(input$confirmar_fila, {
    nombre <- req(input$vista)
    tabla <- req(activa())$detalle[[nombre]]$tabla
    categoria <- trimws(input$fila_categoria)
    if (!nzchar(categoria)) {
      showNotification("Escribe una categoria.", type = "error")
      return()
    }
    if (any(tabla$quarter == input$fila_q & tabla$categoria == categoria)) {
      showNotification("Esa categoria ya existe en el Q elegido.", type = "error")
      return()
    }
    inversion <- input$fila_inversion
    actividad <- input$fila_actividad
    ingreso <- input$fila_ingreso
    if (any(!is.finite(c(inversion, actividad, ingreso)))) {
      showNotification("Escribe cifras validas.", type = "error")
      return()
    }
    nueva <- data.frame(quarter = input$fila_q, categoria = categoria,
                        fuente = "Edicion app", inversion = inversion,
                        actividad = actividad, ingreso = ingreso,
                        roi = if (inversion > 0) ingreso / inversion else NA_real_)
    if (aplicar_tabla(nombre, rbind(tabla, nueva))) removeModal()
  })

  observeEvent(input$eliminar_fila, {
    nombre <- req(input$vista)
    fila <- input$datos_tabla_rows_selected
    if (length(fila) != 1L) {
      showNotification("Selecciona una fila de la tabla.", type = "error")
      return()
    }
    tabla <- req(activa())$detalle[[nombre]]$tabla
    aplicar_tabla(nombre, tabla[-fila, , drop = FALSE])
  })

  observeEvent(input$restaurar_tabla, {
    nombre <- req(input$vista)
    aplicar_tabla(nombre, req(corrida())$detalle[[nombre]]$tabla)
  })

  output$tabla <- renderImage({
    z <- req(activa()); fila <- fila_vista()
    list(src = file.path(z$carpeta, fila$tabla_png), contentType = "image/png",
         alt = paste("Tabla", fila$reporte))
  }, deleteFile = FALSE)

  output$panel_grafica <- renderUI({
    fila <- req(fila_vista())
    if (!nzchar(fila$grafica_png)) return(NULL)
    div(class = "app-preview-panel app-preview-full",
        h3("Grafica exportable"),
        imageOutput("grafica", width = "100%", height = "auto"),
        div(class = "indices-action-row", uiOutput("boton_grafica_png")),
        tags$details(class = "app-edit-details",
            tags$summary("\u00bfNecesitas editar algo? ", tags$span("Grafica")),
            div(class = "app-edit-details-body indices-table-wrap",
                p(class = "indices-help", "Haz doble clic para cambiar valores o categorias de la grafica."),
                DTOutput("datos_grafica"),
                div(class = "indices-action-row",
                    actionButton("eliminar_grafica_fila", "Quitar fila seleccionada"),
                    actionButton("restaurar_grafica", "Restaurar grafica"),
                    uiOutput("boton_grafica_csv")))))
  })

  output$grafica <- renderImage({
    z <- req(activa()); fila <- fila_vista()
    req(nzchar(fila$grafica_png))
    list(src = file.path(z$carpeta, fila$grafica_png), contentType = "image/png",
         alt = paste("Gr\u00e1fica", fila$reporte))
  }, deleteFile = FALSE)

  output$datos_grafica <- renderDT({
    z <- req(activa())
    nombre <- req(input$vista)
    grafica <- req(z$detalle[[nombre]]$grafica)
    columnas <- columnas_grafica_editables(grafica)
    datatable(grafica[, columnas], rownames = FALSE, selection = "single",
              editable = list(target = "cell", disable = list(columns = 0)),
              options = list(pageLength = 10, scrollX = TRUE, dom = "tip"))
  })

  aplicar_grafica <- function(nombre, grafica) {
    tryCatch({
      z <- guardar_grafica_editada(req(activa()), nombre, grafica)
      guardar_edicion_config(z$carpeta, nombre, "grafica", grafica)
      activa(z)
      TRUE
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error")
      FALSE
    })
  }

  observeEvent(input$datos_grafica_cell_edit, {
    nombre <- req(input$vista)
    grafica <- req(activa())$detalle[[nombre]]$grafica
    grafica <- tryCatch(editar_celda_grafica(
      grafica, input$datos_grafica_cell_edit), error = function(e) {
        showNotification(conditionMessage(e), type = "error")
        NULL
      })
    if (!is.null(grafica)) aplicar_grafica(nombre, grafica)
  })

  observeEvent(input$eliminar_grafica_fila, {
    nombre <- req(input$vista)
    fila <- input$datos_grafica_rows_selected
    if (length(fila) != 1L) {
      showNotification("Selecciona una fila de la grafica.", type = "error")
      return()
    }
    grafica <- req(activa())$detalle[[nombre]]$grafica
    aplicar_grafica(nombre, grafica[-fila, , drop = FALSE])
  })

  observeEvent(input$restaurar_grafica, {
    nombre <- req(input$vista)
    aplicar_grafica(nombre, req(corrida())$detalle[[nombre]]$grafica)
  })

  output$totales <- renderTable({
    z <- req(activa()); nombre <- req(input$vista)
    z$resumen[z$resumen$reporte == nombre, c("quarter", "inversion", "actividad", "ingreso", "roi")]
  }, digits = 2, striped = TRUE, bordered = TRUE)

  output$corrida_lista <- reactive(!is.null(activa()))
  outputOptions(output, "corrida_lista", suspendWhenHidden = FALSE)

  es_local <- reactive({
    servidor <- session$clientData$url_hostname
    !is.null(servidor) && servidor %in% c("127.0.0.1", "localhost", "::1")
  })

  boton_archivo <- function(local_id, descarga_id, etiqueta) {
    if (es_local()) actionButton(local_id, paste("Guardar", etiqueta, "en Descargas"))
    else downloadButton(descarga_id, paste("Descargar", etiqueta))
  }

  output$boton_tabla_png <- renderUI(boton_archivo("guardar_tabla_png", "descargar_tabla", "tabla PNG"))
  output$boton_tabla_csv <- renderUI(boton_archivo("guardar_tabla_csv", "descargar_csv", "datos CSV"))
  output$boton_grafica_png <- renderUI(boton_archivo("guardar_grafica_png", "descargar_grafica", "grafica PNG"))
  output$boton_grafica_csv <- renderUI(boton_archivo("guardar_grafica_csv", "descargar_grafica_csv", "datos de grafica CSV"))
  output$boton_zip <- renderUI(boton_archivo("guardar_corrida_zip", "descargar_zip", "corrida ZIP"))
  output$boton_carpeta <- renderUI({
    if (es_local()) actionButton("abrir_carpeta", "Abrir carpeta de archivos")
  })

  guardar_en_descargas <- function(ruta, nombre = basename(ruta)) {
    if (!file.exists(ruta) || file.info(ruta)$size < 1) {
      stop("El archivo solicitado no existe o esta vacio.", call. = FALSE)
    }
    perfil <- Sys.getenv("USERPROFILE")
    destino_dir <- if (nzchar(perfil)) file.path(perfil, "Downloads")
                   else file.path(path.expand("~"), "Downloads")
    if (!dir.exists(destino_dir)) {
      stop("No se encontro la carpeta Descargas de este equipo.", call. = FALSE)
    }
    destino <- file.path(destino_dir, nombre)
    if (file.exists(destino)) {
      base <- sub("\\.[^.]*$", "", nombre)
      extension <- if (grepl("\\.", nombre)) sub("^.*\\.", "", nombre) else ""
      sufijo <- format(Sys.time(), "%Y%m%d_%H%M%S")
      numero <- 1L
      repeat {
        extra <- if (numero == 1L) "" else paste0("_", numero)
        destino <- file.path(destino_dir, paste0(base, "_", sufijo, extra,
                           if (nzchar(extension)) paste0(".", extension) else ""))
        if (!file.exists(destino)) break
        numero <- numero + 1L
      }
    }
    if (!file.copy(ruta, destino, overwrite = FALSE)) {
      stop("No se pudo guardar el archivo en Descargas.", call. = FALSE)
    }
    showNotification(paste("Guardado en", destino), type = "message", duration = 12)
    invisible(destino)
  }

  guardar_vista <- function(campo) {
    tryCatch({
      fila <- fila_vista()
      ruta_relativa <- fila[[campo]]
      if (length(ruta_relativa) != 1L || is.na(ruta_relativa) || !nzchar(ruta_relativa)) {
        stop("Este reporte no tiene el archivo solicitado.", call. = FALSE)
      }
      guardar_en_descargas(file.path(req(activa())$carpeta, ruta_relativa))
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = NULL))
  }

  observeEvent(input$abrir_carpeta, {
    carpeta <- req(activa())$carpeta
    if (.Platform$OS.type == "windows") shell.exec(normalizePath(carpeta))
    else browseURL(carpeta)
  })

  observeEvent(input$guardar_tabla_png, guardar_vista("tabla_png"))
  observeEvent(input$guardar_tabla_csv, guardar_vista("tabla_csv"))
  observeEvent(input$guardar_grafica_png, guardar_vista("grafica_png"))
  observeEvent(input$guardar_grafica_csv, guardar_vista("grafica_csv"))
  observeEvent(input$guardar_corrida_zip, {
    tryCatch({
      carpeta <- req(activa())$carpeta
      ruta_zip <- tempfile(fileext = ".zip")
      on.exit(unlink(ruta_zip), add = TRUE)
      zipr(ruta_zip, files = basename(carpeta), root = dirname(carpeta))
      guardar_en_descargas(ruta_zip, paste0(basename(carpeta), "_indices.zip"))
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = NULL))
  })

  copiar_descarga <- function(ruta, destino) {
    if (!file.exists(ruta) || file.info(ruta)$size < 1) {
      stop("El archivo solicitado no existe o esta vacio.", call. = FALSE)
    }
    if (!file.copy(ruta, destino, overwrite = TRUE)) {
      stop("No se pudo preparar la descarga.", call. = FALSE)
    }
  }

  ruta_vista <- function(campo) {
    valor <- fila_vista()[[campo]]
    req(length(valor) == 1L, !is.na(valor), nzchar(valor))
    file.path(req(activa())$carpeta, valor)
  }

  output$descargar_tabla <- downloadHandler(
    filename = function() basename(ruta_vista("tabla_png")),
    content = function(file) copiar_descarga(ruta_vista("tabla_png"), file),
    contentType = "image/png"
  )
  output$descargar_csv <- downloadHandler(
    filename = function() basename(ruta_vista("tabla_csv")),
    content = function(file) copiar_descarga(ruta_vista("tabla_csv"), file),
    contentType = "text/csv"
  )
  output$descargar_grafica <- downloadHandler(
    filename = function() basename(ruta_vista("grafica_png")),
    content = function(file) copiar_descarga(ruta_vista("grafica_png"), file),
    contentType = "image/png"
  )
  output$descargar_grafica_csv <- downloadHandler(
    filename = function() basename(ruta_vista("grafica_csv")),
    content = function(file) copiar_descarga(ruta_vista("grafica_csv"), file),
    contentType = "text/csv"
  )
  output$descargar_zip <- downloadHandler(
    filename = function() paste0(basename(req(activa())$carpeta), "_indices.zip"),
    content = function(file) {
      carpeta <- req(activa())$carpeta
      zipr(file, files = basename(carpeta), root = dirname(carpeta))
      if (!file.exists(file) || file.info(file)$size < 1) {
        stop("No se pudo preparar el ZIP.", call. = FALSE)
      }
    },
    contentType = "application/zip"
  )
  for (id in c("descargar_tabla", "descargar_csv", "descargar_grafica",
               "descargar_grafica_csv", "descargar_zip")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
}

