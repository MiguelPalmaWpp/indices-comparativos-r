# Formatos y dibujo de PNG. Las funciones no leen archivos Excel.

formatear_valores <- function(x, formato) {
  vapply(x, function(valor) {
    if (!is.finite(valor) || valor == 0) return("")
    formato(valor)
  }, character(1))
}
numero_corto <- function(x, cifras = 3) {
  formatC(x, format = "fg", digits = cifras, big.mark = ",")
}
elegir_escala <- function(valores) {
  valores <- abs(valores[is.finite(valores)])
  if (!length(valores)) return(1)
  if (max(valores) >= 1e6) return(1e6)
  if (max(valores) >= 1e3) return(1e3)
  1
}
escalas_reporte <- function(r) {
  campos <- c("inversion", "actividad", "ingreso")
  escalas <- vapply(campos, function(campo) {
    valores <- unlist(lapply(list(r$tabla, r$grafica, r$totales), function(datos) {
      if (is.null(datos) || !campo %in% names(datos)) return(numeric(0))
      datos[[campo]]
    }), use.names = FALSE)
    elegir_escala(valores)
  }, numeric(1))
  if (!is.null(r$estilo$escala_actividad)) {
    escalas["actividad"] <- r$estilo$escala_actividad
  }
  escalas
}
numero_escalado <- function(valor, escala, decimales = 1) {
  numero <- valor / escala
  if (escala == 1) return(numero_corto(numero))
  while (decimales < 6 && round(numero, decimales) == 0) {
    decimales <- decimales + 1
  }
  sufijo <- if (escala == 1e6) "M" else "K"
  if (round(numero, decimales) == 0) return(paste0(numero_corto(numero), sufijo))
  paste0(formatC(numero, format = "f", digits = decimales, big.mark = ","), sufijo)
}
fmt_k <- function(x, escala = elegir_escala(x)) formatear_valores(x, function(valor) {
  paste0("$", numero_escalado(valor, escala, if (escala == 1e3) 0 else 1))
})
fmt_m <- function(x, escala = elegir_escala(x), decimales = 1) formatear_valores(x, function(valor) {
  numero_escalado(valor, escala, decimales)
})
fmt_dinero_m <- function(x, escala = elegir_escala(x)) {
  etiqueta <- fmt_m(x, escala)
  ifelse(nzchar(etiqueta), paste0("$", etiqueta), "")
}
fmt_roi <- function(x) formatear_valores(x, function(valor) {
  if (abs(valor) >= 0.05) sprintf("$%.1f", valor)
  else paste0("$", numero_corto(valor, 2))
})
fmt_cpm <- function(x) formatear_valores(x, function(valor) {
  if (abs(valor) >= 1) sprintf("$%.1f", valor)
  else if (abs(valor) >= 0.005) sprintf("$%.2f", valor)
  else paste0("$", numero_corto(valor, 2))
})
fmt_indice <- function(x) formatear_valores(x, function(valor) {
  if (abs(valor) >= 0.5) sprintf("%.0f", valor) else numero_corto(valor, 2)
})
fmt_porcentaje <- function(x) formatear_valores(x, function(valor) {
  porcentaje <- 100 * valor
  if (abs(porcentaje) >= 0.05) sprintf("(%.1f%%)", porcentaje)
  else paste0("(", numero_corto(porcentaje, 2), "%)")
})
valor_grafica <- function(x) {
  x[!is.finite(x)] <- 0
  x
}
gris_celda <- "#E5E5E5"; gris_linea <- "#B9B9B9"
columnas_metricas <- c(Cost = "inversion", Activity = "actividad",
  Split_Incremental = "ingreso", Split_ROI = "roi", CPMs = "cpm",
  perc_activity = "porcentaje", Effectiveness_index = "efectividad",
  Efficiency_index = "eficiencia")
titulos_metricas <- c(Cost = "Investment", Activity = "Activity",
  Split_Incremental = "Incremental Revenue", Split_ROI = "Revenue ROI",
  CPMs = "CPM", perc_activity = "Activity Share",
  Effectiveness_index = "Effectiveness", Efficiency_index = "Efficiency")
columna_metrica <- function(campo) {
  if (campo %in% names(columnas_metricas)) unname(columnas_metricas[campo]) else campo
}
titulo_metrica <- function(campo) {
  if (campo %in% names(titulos_metricas)) unname(titulos_metricas[campo])
  else gsub("_", " ", campo, fixed = TRUE)
}
formato_metrica <- function(campo, valor, escalas = NULL, decimales_actividad = 1) {
  if (is.null(escalas)) escalas <- c(inversion = elegir_escala(valor),
                                    actividad = elegir_escala(valor),
                                    ingreso = elegir_escala(valor))
  switch(campo, Cost = fmt_k(valor, escalas["inversion"]),
    Activity = fmt_m(valor, escalas["actividad"], decimales_actividad),
    Split_Incremental = fmt_dinero_m(valor, escalas["ingreso"]), Split_ROI = fmt_roi(valor),
    CPMs = fmt_cpm(valor), perc_activity = fmt_porcentaje(valor),
    Effectiveness_index = fmt_indice(valor), Efficiency_index = fmt_indice(valor),
    formatear_valores(valor, numero_corto))
}
# Los PNG tienen aproximadamente el doble de píxeles que las referencias.
# Esta escala conserva el tamaño aparente de la tipografía al insertarlos en diapositivas.
escala_fuente <- 0.65
rect <- function(x0, x1, y0, y1, fill, line = gris_linea, lwd = 0.65) {
  grid.rect(x = (x0 + x1) / 2, y = (y0 + y1) / 2, width = x1 - x0,
                  height = y1 - y0, gp = gpar(fill = fill, col = line, lwd = lwd))
}
txt <- function(label, x, y, size = 14, color = "#242424", font = "Arial",
                face = "plain", just = "center", rot = 0) {
  grid.text(label, x = x, y = y, just = just, rot = rot,
                  gp = gpar(fontfamily = font, fontface = face,
                                  fontsize = size * escala_fuente, col = color))
}
medir_texto_px <- function(etiquetas, tamanos, res = 170) {
  ruta <- tempfile(fileext = ".png")
  agg_png(ruta, width = 120, height = 120, res = res)
  on.exit({ dev.off(); unlink(ruta) }, add = TRUE)
  grid.newpage()
  tamanos <- rep(tamanos, length.out = length(etiquetas))
  vapply(seq_along(etiquetas), function(i) {
    lineas <- strsplit(etiquetas[i], "\n", fixed = TRUE)[[1]]
    if (!length(lineas)) return(0)
    max(vapply(lineas, function(linea) {
      texto <- textGrob(linea, gp = gpar(fontfamily = "Arial", fontface = "bold",
                                        fontsize = tamanos[i] * escala_fuente))
      convertWidth(grobWidth(texto), "inches", valueOnly = TRUE) * res
    }, numeric(1)))
  }, numeric(1))
}
slug <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^A-Za-z0-9]+", "_", x))
  gsub("^_|_$", "", x)
}

ordenar_grupos <- function(categorias, modo) {
  if (modo == "search") {
    grupo <- sub(" .*", "", categorias)
    detalle <- sub("^[^ ]+ ", "", categorias)
    detalle <- gsub(" Bing Ads ", " Bing ", paste(" ", detalle, " ", sep = ""), fixed = TRUE)
    detalle <- trimws(gsub("Google AdWords", "Google", detalle, fixed = TRUE))
    detalle <- trimws(detalle)
    niveles <- c("Generic", "Competitive", "Brand")
    orden_detalle <- match(detalle, c("Bing Desktop", "Bing Mobile",
                                    "Google Desktop", "Google Mobile"))
  } else if (modo == "objective_tactic") {
    detalle <- sub("^.* (Contextual|Lookalike|Prospecting|Retargeting)$", "\\1", categorias)
    grupo <- trimws(sub(" (Contextual|Lookalike|Prospecting|Retargeting)$", "", categorias))
    niveles <- c("Meaning", "Action", "Lead Gen", "Unknown")
    orden_detalle <- match(detalle, c("Contextual", "Lookalike", "Prospecting", "Retargeting"))
  } else {
    partes <- strsplit(categorias, " | ", fixed = TRUE)
    grupo <- vapply(partes, function(x) x[1], character(1))
    detalle <- vapply(partes, function(x) paste(x[-1], collapse = " | "), character(1))
    niveles <- c("Connected TV", "Online Video", "Display Banner And Native")
    orden_detalle <- seq_along(detalle)
  }
  ord <- order(match(grupo, niveles), orden_detalle, detalle)
  data.frame(categoria = categorias[ord], grupo = grupo[ord], detalle = detalle[ord])
}

partir_etiqueta <- function(x, ancho = 24) {
  lineas <- strwrap(x, width = ancho)
  lineas <- unlist(lapply(lineas, function(linea) {
    if (nchar(linea) <= ancho) return(linea)
    inicio <- seq(1, nchar(linea), by = ancho)
    substring(linea, inicio, pmin(inicio + ancho - 1, nchar(linea)))
  }))
  paste(lineas, collapse = "\n")
}

# Calcula el lienzo a partir de las etiquetas y del número de filas.
# Las coordenadas se devuelven como fracciones para que grid dibuje igual en cada PNG.
medidas_grafica <- function(mapa, gra, metricas_panel, estilo, periodos,
                            actividad, escalas) {
  n <- nrow(mapa)
  modo <- estilo$agrupacion_grafica
  subtotales <- modo %in% c("search", "objective_tactic")

  etiquetas <- vapply(mapa$detalle, partir_etiqueta, character(1), ancho = 23)
  lineas <- unlist(strsplit(etiquetas, "\n", fixed = TRUE))
  n_lineas <- lengths(strsplit(etiquetas, "\n", fixed = TRUE))

  decimales_actividad <- if (is.null(estilo$decimales_actividad)) 1 else estilo$decimales_actividad
  valores_lado <- c(fmt_m(gra$actividad, escalas["actividad"], decimales_actividad),
                    fmt_porcentaje(gra$porcentaje),
                    fmt_roi(gra$roi))
  ancho_periodo <- max(108, medir_texto_px(periodos, 12.5) + 24,
                       medir_texto_px(valores_lado, 17) + 24)
  lado_px <- max(length(periodos) * ancho_periodo,
                 medir_texto_px(c(actividad, "Revenue ROI"), 20) + 36)
  grupo_px <- if (nzchar(modo)) 34 else 0
  detalle_px <- max(145, min(240, 10 * max(nchar(lineas))))

  titulos <- vapply(metricas_panel, titulo_metrica, character(1))
  if (metricas_panel[1] == "CPMs") titulos[1] <- estilo$titulo_costo
  ancho_valor <- vapply(metricas_panel, function(campo) {
    valores <- formato_metrica(campo, gra[[columna_metrica(campo)]],
                              escalas, decimales_actividad)
    max(medir_texto_px(valores, 13))
  }, numeric(1))
  panel_px <- pmax(250, medir_texto_px(titulos, 20) + 36,
                   150 + ancho_valor)
  ancho_leyenda <- max(medir_texto_px(periodos, 13)) + 35
  falta_leyenda <- max(0, length(periodos) * ancho_leyenda -
                           (panel_px[1] + panel_px[2] + 14))
  panel_px[1:2] <- panel_px[1:2] + falta_leyenda / 2

  margen <- 18
  imp <- c(margen, margen + lado_px)
  cpm <- c(imp[2] + 12 + grupo_px + detalle_px,
           imp[2] + 12 + grupo_px + detalle_px + panel_px[1])
  efect <- c(cpm[2] + 14, cpm[2] + 14 + panel_px[2])
  efic <- c(efect[2] + 14, efect[2] + 14 + panel_px[3])
  roi <- c(efic[2] + 22, efic[2] + 22 + lado_px)
  ancho <- roi[2] + margen

  alto_fila <- max(76, min(112, 122 - 4 * n))
  altos_fila <- pmax(alto_fila, 25 * n_lineas + 26)
  alto_grupo <- if (subtotales) 30 else 0
  alto <- 250 + sum(altos_fila) + alto_grupo * length(unique(mapa$grupo))

  list(ancho = ancho, alto = alto, altos_fila = altos_fila,
       imp = imp / ancho, cpm = cpm / ancho, efect = efect / ancho,
       efic = efic / ancho, roi = roi / ancho,
       x_categorias = (cpm[1] - 9) / ancho,
       x_grupo = (imp[2] + 12 + grupo_px / 2) / ancho,
       margen_texto = pmax(65, ancho_valor + 14), etiquetas = etiquetas)
}

dibujar_tabla <- function(ruta, nombre, r, config_trimestres, periodos) {
  tab <- r$tabla; tot <- r$totales; meta <- r$meta
  escalas <- escalas_reporte(r)
  n_q <- nrow(config_trimestres)
  azul <- r$estilo$colores[min(2L, n_q)]
  azul_oscuro <- r$estilo$colores[n_q]
  categorias <- unique(tab$categoria)
  categorias <- categorias[vapply(categorias, function(categoria) {
    z <- tab[tab$categoria == categoria, , drop = FALSE]
    any(nzchar(c(fmt_k(z$inversion, escalas["inversion"]),
                 fmt_m(z$actividad, escalas["actividad"]),
                 fmt_dinero_m(z$ingreso, escalas["ingreso"]), fmt_roi(z$roi))))
  }, logical(1))]
  preferidos <- if (presente(meta$orden_filas)) {
    trimws(strsplit(meta$orden_filas, "|", fixed = TRUE)[[1]])
  } else character(0)
  filas <- c(preferidos[preferidos %in% categorias], sort(setdiff(categorias, preferidos)))
  etiquetas <- vapply(filas, partir_etiqueta, character(1), ancho = 30)
  lineas <- unlist(strsplit(etiquetas, "\n", fixed = TRUE))
  altos_fila <- pmax(55, 24 * lengths(strsplit(etiquetas, "\n", fixed = TRUE)) + 12)
  ancho_etiqueta <- if (length(lineas)) max(250, min(360, 10 * max(nchar(lineas)))) else 250
  grupos <- c("Investment", meta$actividad, "Incremental Revenue", "Revenue ROI")
  etiquetas_grupo <- vapply(grupos, partir_etiqueta, character(1), ancho = 24)
  lineas_grupo <- strsplit(etiquetas_grupo, "\n", fixed = TRUE)
  ancho_texto <- vapply(lineas_grupo, function(x) max(nchar(x)), numeric(1))
  tamanos_grupo <- ifelse(ancho_texto > 18, 14, 16)
  ancho_celda <- max(128, medir_texto_px(periodos, 15) + 24)
  anchos_grupo <- pmax(n_q * ancho_celda,
                       medir_texto_px(etiquetas_grupo, tamanos_grupo) + 36)
  minimo_titulo <- medir_texto_px(meta$titulo_tabla, 23) + 36
  faltante <- max(0, minimo_titulo - (36 + ancho_etiqueta + sum(anchos_grupo)))
  anchos_grupo <- anchos_grupo + faltante / 4
  anchos_celda <- rep(anchos_grupo / n_q, each = n_q)
  alto_grupo <- max(42, 28 * max(lengths(lineas_grupo)))
  ancho <- 36 + ancho_etiqueta + sum(anchos_grupo)
  # La altura crece por fila; el ancho deja espacio para las etiquetas y los Q.
  alto <- 194 + (alto_grupo - 42) + sum(altos_fila) + 55
  agg_png(ruta, width = ancho, height = alto, res = 170, background = "white")
  on.exit(dev.off(), add = TRUE)
  grid.newpage()
  txt(meta$titulo_tabla, 0.5, 1 - 35 / alto, 23, font = "Arial", face = "bold")
  xs <- c(18, 18 + ancho_etiqueta,
          18 + ancho_etiqueta + cumsum(anchos_celda)) / ancho
  y_top <- 1 - 70 / alto; y_group <- 1 - (70 + alto_grupo) / alto
  y_sub <- 1 - (112 + alto_grupo) / alto
  rect(xs[1], xs[2], y_sub, y_top, azul_oscuro, line = "white")
  txt(meta$etiqueta_fila, (xs[1] + xs[2]) / 2, (y_top + y_sub) / 2, 15, "white", "Arial", "bold")
  colores_header <- c(azul, azul_oscuro, azul, azul_oscuro)
  for (g in seq_len(4)) {
    c0 <- 2 + (g - 1) * n_q
    rect(xs[c0], xs[c0 + n_q], y_group, y_top, colores_header[g], line = "white")
    txt(etiquetas_grupo[g], (xs[c0] + xs[c0 + n_q]) / 2, (y_top + y_group) / 2,
        tamanos_grupo[g], "white", "Arial", "bold")
    for (j in seq_len(n_q)) {
      k <- c0 + j - 1
      rect(xs[k], xs[k + 1], y_sub, y_group, colores_header[g], line = "white")
      txt(periodos[j], (xs[k] + xs[k + 1]) / 2, (y_group + y_sub) / 2,
          15, "white", "Arial", "bold")
    }
  }
  cursor <- y_sub
  for (i in seq_along(filas)) {
    y1 <- cursor; y0 <- y1 - altos_fila[i] / alto; cursor <- y0
    rect(xs[1], xs[2], y0, y1, "white")
    txt(etiquetas[i], xs[1] + 0.005, (y0 + y1) / 2, if (nchar(filas[i]) > 25) 10.5 else 13,
        just = "left")
    for (g in seq_len(4)) for (j in seq_len(n_q)) {
      k <- 2 + (g - 1) * n_q + j - 1
      rect(xs[k], xs[k + 1], y0, y1, if (g %in% c(2, 4)) gris_celda else "white")
      z <- tab[tab$quarter == config_trimestres$quarter[j] & tab$categoria == filas[i], , drop = FALSE]
      val <- if (!nrow(z)) NA_real_ else z[[c("inversion", "actividad", "ingreso", "roi")[g]]]
      lab <- switch(g, fmt_k(val, escalas["inversion"]),
                    fmt_m(val, escalas["actividad"]),
                    fmt_dinero_m(val, escalas["ingreso"]), fmt_roi(val))
      txt(lab, (xs[k] + xs[k + 1]) / 2, (y0 + y1) / 2, 12.5, "#666666")
    }
  }
  y1 <- cursor; y0 <- y1 - 55 / alto
  rect(xs[1], xs[2], y0, y1, azul_oscuro, line = "white")
  txt("TOTAL", (xs[1] + xs[2]) / 2, (y0 + y1) / 2, 14, "white", "Arial", "bold")
  for (g in seq_len(4)) for (j in seq_len(n_q)) {
    k <- 2 + (g - 1) * n_q + j - 1
    rect(xs[k], xs[k + 1], y0, y1, azul, line = "white")
    val <- tot[[c("inversion", "actividad", "ingreso", "roi")[g]]][j]
    lab <- switch(g, fmt_k(val, escalas["inversion"]),
                  fmt_m(val, escalas["actividad"]),
                  fmt_dinero_m(val, escalas["ingreso"]), fmt_roi(val))
    txt(lab, (xs[k] + xs[k + 1]) / 2, (y0 + y1) / 2, 13.2, "white", face = "bold")
  }
}

dibujar_grafica <- function(ruta, nombre, r, config_trimestres, periodos) {
  gra <- r$grafica; tot <- r$totales; meta <- r$meta
  escalas <- escalas_reporte(r)
  decimales_actividad <- if (is.null(r$estilo$decimales_actividad)) 1 else r$estilo$decimales_actividad
  n_q <- nrow(config_trimestres)
  colores_q <- r$estilo$colores
  metricas_panel <- r$estilo$metricas
  if (is.null(gra) || !nrow(gra)) return(FALSE)
  categorias <- unique(gra$categoria)
  categorias <- categorias[vapply(categorias, function(categoria) {
    z <- gra[gra$categoria == categoria, , drop = FALSE]
    etiquetas <- c(fmt_m(z$actividad, escalas["actividad"], decimales_actividad),
                   fmt_porcentaje(z$porcentaje), fmt_roi(z$roi))
    for (campo in metricas_panel) {
      etiquetas <- c(etiquetas, formato_metrica(campo, z[[columna_metrica(campo)]],
                                               escalas, decimales_actividad))
    }
    any(nzchar(etiquetas))
  }, logical(1))]
  if (!length(categorias)) return(FALSE)
  gra <- gra[gra$categoria %in% categorias, , drop = FALSE]
  preferidas <- if (presente(meta$categorias_grafica)) {
    trimws(strsplit(meta$categorias_grafica, "|", fixed = TRUE)[[1]])
  } else character(0)
  categorias <- c(preferidas[preferidas %in% categorias], sort(setdiff(categorias, preferidas)))
  modo <- r$estilo$agrupacion_grafica
  mapa <- if (nzchar(modo)) ordenar_grupos(categorias, modo) else
    data.frame(categoria = categorias, grupo = "", detalle = categorias)
  categorias <- mapa$categoria
  denso <- length(categorias) >= 7
  grupos <- unique(mapa$grupo)
  subtotales_grupo <- modo %in% c("search", "objective_tactic")
  medidas <- medidas_grafica(mapa, gra, metricas_panel, r$estilo, periodos,
                            meta$actividad, escalas)
  ancho <- medidas$ancho; alto <- medidas$alto
  agg_png(ruta, width = ancho, height = alto, res = 170, background = "white")
  on.exit(dev.off(), add = TRUE)
  grid.newpage()
  imp <- medidas$imp; cpm <- medidas$cpm; efect <- medidas$efect
  efic <- medidas$efic; roi <- medidas$roi
  izq_centro <- imp[2] + 10 / ancho; der_centro <- roi[1] - 12 / ancho
  x_categorias <- medidas$x_categorias; x_grupo <- medidas$x_grupo
  gris_header <- "#414141"
  y_top <- 1 - 27 / alto; y_head <- 1 - 70 / alto
  y_body <- 1 - 102 / alto
  y_titulo <- (y_top + y_head) / 2
  tam_titulo_panel <- 20
  cabecera <- if (subtotales_grupo) 30 / alto else 0
  y_fila_arriba <- y_fila_abajo <- numeric(length(categorias))
  y_grupo_arriba <- y_grupo_abajo <- rep(NA_real_, length(categorias))
  cursor <- y_body
  for (i in seq_along(categorias)) {
    if (subtotales_grupo && !duplicated(mapa$grupo)[i]) {
      y_grupo_arriba[i] <- cursor
      cursor <- cursor - cabecera
      y_grupo_abajo[i] <- cursor
    }
    y_fila_arriba[i] <- cursor
    cursor <- cursor - medidas$altos_fila[i] / alto
    y_fila_abajo[i] <- cursor
  }
  for (b in list(imp, roi)) {
    rect(b[1], b[2], y_head, y_top, gris_header, line = "white")
  }
  txt(meta$actividad, mean(imp), y_titulo, tam_titulo_panel,
      "white", "Arial", "bold")
  txt("Revenue ROI", mean(roi), y_titulo, tam_titulo_panel,
      "white", "Arial", "bold")
  for (j in seq_len(n_q)) for (b in list(imp, roi)) {
    x0 <- b[1] + (j - 1) * diff(b) / n_q; x1 <- b[1] + j * diff(b) / n_q
    rect(x0, x1, y_body, y_head, gris_header, line = "white")
    txt(periodos[j], (x0 + x1) / 2, (y_head + y_body) / 2,
        12.5, "white", "Arial", "bold")
  }
  paneles <- list(cpm, efect, efic)
  for (p in seq_len(3)) {
    b <- paneles[[p]]
    titulo <- if (metricas_panel[p] == "CPMs") r$estilo$titulo_costo else
      titulo_metrica(metricas_panel[p])
    txt(titulo, mean(b), y_titulo, tam_titulo_panel,
        "#444444", "Arial", "bold")
  }
  for (j in seq_len(n_q)) {
    # La leyenda usa dos paneles para mantener separación también en gráficas densas.
    x <- cpm[1] + (j - 1) * (efect[2] - cpm[1]) / n_q + 0.004
    rect(x, x + 0.008, 1 - 90 / alto, 1 - 78 / alto, colores_q[j], line = NA)
    txt(periodos[j], x + 0.011, 1 - 84 / alto, 13,
        "#444444", just = "left")
  }
  referencia <- fmt_roi(tot$roi[n_q])
  if (nzchar(referencia)) txt(paste("100 =", referencia),
                             mean(efic), 1 - 85 / alto, 12.5, "#444444")
  grid.lines(x = c(izq_centro, der_centro), y = c(y_body, y_body),
                   gp = gpar(col = gris_linea, lwd = 0.7))
  maximos <- vapply(metricas_panel, function(campo) {
    z <- gra[[columna_metrica(campo)]]
    if (all(!is.finite(z))) 1 else max(z[is.finite(z)])
  }, numeric(1))
  maximos[!is.finite(maximos) | maximos <= 0] <- 1
  if (subtotales_grupo) {
    for (grupo in grupos) {
      i <- which(mapa$grupo == grupo)[1]
      y1 <- y_grupo_arriba[i]; y0 <- y_grupo_abajo[i]
      txt(paste("Total", grupo), roi[1] - 0.01, (y0 + y1) / 2,
          10, "#555555", face = "bold", just = "right")
      for (j in seq_len(n_q)) {
        q <- config_trimestres$quarter[j]
        z <- gra[gra$quarter == q & gra$categoria %in% mapa$categoria[mapa$grupo == grupo], ]
        ix0 <- imp[1] + (j - 1) * diff(imp) / n_q; ix1 <- imp[1] + j * diff(imp) / n_q
        rx0 <- roi[1] + (j - 1) * diff(roi) / n_q; rx1 <- roi[1] + j * diff(roi) / n_q
        rect(ix0, ix1, y0, y1, "#F1F1F1")
        rect(rx0, rx1, y0, y1, "#F1F1F1")
        actividad <- sum(valor_grafica(z$actividad))
        inversion <- sum(valor_grafica(z$inversion))
        ingreso <- sum(valor_grafica(z$ingreso))
        subtotal <- if (inversion > 0) ingreso / inversion else 0
        txt(fmt_m(actividad, escalas["actividad"], decimales_actividad),
            (ix0 + ix1) / 2, (y0 + y1) / 2, 10, "#555555")
        txt(fmt_roi(subtotal), (rx0 + rx1) / 2, (y0 + y1) / 2, 12, "#555555", face = "bold")
      }
    }
  }
  for (i in seq_along(categorias)) {
    y1 <- y_fila_arriba[i]; y0 <- y_fila_abajo[i]
    banda <- y1 - y0
    for (j in seq_len(n_q)) {
      z <- gra[gra$quarter == config_trimestres$quarter[j] & gra$categoria == categorias[i], , drop = FALSE]
      ix0 <- imp[1] + (j - 1) * diff(imp) / n_q; ix1 <- imp[1] + j * diff(imp) / n_q
      rx0 <- roi[1] + (j - 1) * diff(roi) / n_q; rx1 <- roi[1] + j * diff(roi) / n_q
      shade <- if (i %% 2 == 0) "#E3E3E3" else "white"
      rect(ix0, ix1, y0, y1, shade); rect(rx0, rx1, y0, y1, shade)
      actividad <- if (nrow(z)) valor_grafica(z$actividad[1]) else 0
      porcentaje <- if (nrow(z)) valor_grafica(z$porcentaje[1]) else 0
      retorno <- if (nrow(z)) valor_grafica(z$roi[1]) else 0
      txt(fmt_m(actividad, escalas["actividad"], decimales_actividad),
          mean(c(ix0, ix1)), y1 - 0.25 * banda, 13, "#555555")
      txt(fmt_porcentaje(porcentaje), mean(c(ix0, ix1)), y0 + 0.23 * banda, 13, "#666666")
      txt(fmt_roi(retorno), mean(c(rx0, rx1)), (y0 + y1) / 2, 17, "#555555")
    }
    etiqueta <- medidas$etiquetas[i]
    txt(etiqueta, x_categorias, (y0 + y1) / 2,
        if (nchar(mapa$detalle[i]) > 12) 10.5 else if (denso) 11.5 else 13,
        "#444444", just = "right")
    for (p in seq_len(3)) {
      campo <- metricas_panel[p]
      met <- columna_metrica(campo)
      b <- paneles[[p]]
      for (j in seq_len(n_q)) {
        z <- gra[gra$quarter == config_trimestres$quarter[j] & gra$categoria == categorias[i], , drop = FALSE]
        value <- if (nrow(z)) valor_grafica(z[[met]][1]) else 0
        bar_y <- y1 - (j - 0.5) * banda / n_q
        bar_h <- banda / n_q * 0.92
        ancho_barras <- diff(b) - (medidas$margen_texto[p] + 16) / ancho
        width <- max(0, value) / maximos[p] * ancho_barras
        if (value > 0) width <- max(width, 1 / ancho)
        if (width > 0) {
          rect(b[1], b[1] + width, bar_y - bar_h / 2, bar_y + bar_h / 2,
               colores_q[j], line = NA)
        }
        lab <- formato_metrica(campo, value, escalas, decimales_actividad)
        txt(lab, b[1] + width + 6 / ancho, bar_y,
            if (denso) 10.5 else 12.5, "#222222", just = "left")
      }
    }
    grid.lines(x = c(izq_centro, der_centro), y = c(y0, y0),
                     gp = gpar(col = gris_linea, lwd = 0.7))
  }
  if (nzchar(modo)) {
    for (grupo in unique(mapa$grupo)) {
      ix <- which(mapa$grupo == grupo)
      y1 <- y_fila_arriba[min(ix)]
      y0 <- y_fila_abajo[max(ix)]
      rotulo <- switch(grupo, "Connected TV" = "CTV", "Online Video" = "OLV",
                       "Display Banner And Native" = "DISPLAY", toupper(grupo))
      txt(rotulo, x_grupo, (y0 + y1) / 2, 11, "#555555", face = "bold", rot = 90)
      grid.lines(x = c(izq_centro, der_centro), y = c(y1, y1),
                 gp = gpar(col = "#999999", lwd = 1.3))
    }
  }
  txt("Total", roi[1] - 0.014, 77 / alto, 14, "#444444", face = "bold", just = "right")
  for (j in seq_len(n_q)) {
    x0 <- roi[1] + (j - 1) * diff(roi) / n_q; x1 <- roi[1] + j * diff(roi) / n_q
    rect(x0, x1, 38 / alto, 116 / alto, "#C1C1C1")
    txt(fmt_roi(valor_grafica(tot$roi[j])), (x0 + x1) / 2, 77 / alto, 16, "#333333", face = "bold")
  }
  TRUE
}
