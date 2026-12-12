# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Formato compartido por la suite y el proyecto de reproducción.

allqu_tabla_correlacion_dos <- function(r) {
  coef <- r$matriz[1, 2]
  p <- r$pmat[1, 2]
  tabla <- data.frame(
    Variables = paste(r$etiquetas[1], "y", r$etiquetas[2]),
    n = r$n,
    gl = r$n - 2,
    coef = formato_num_apa(coef, 2),
    p = formatear_p_tabla(p),
    check.names = FALSE
  )
  # v1.2.0: el encabezado usa el símbolo del coeficiente (r o rs).
  names(tabla)[names(tabla) == "coef"] <- if (identical(r$metodo, "spearman")) "rs" else "r"
  stats::setNames(list(tabla), paste("Correlación entre", r$etiquetas[1], "y", r$etiquetas[2]))
}

allqu_figura_correlacion_dos <- function(r, mostrar_ecuacion = FALSE) {
  fuente <- function(estilo) {
    system.file("fonts", "liberation-fonts", paste0("LiberationSans-", estilo, ".ttf"),
                package = "fontLiberation", mustWork = TRUE)
  }
  familia <- "Allqu Liberation Sans"
  systemfonts::register_font(familia, plain = fuente("Regular"), bold = fuente("Bold"),
                             italic = fuente("Italic"), bolditalic = fuente("BoldItalic"))
  df <- data.frame(
    x = as.numeric(r$datos[[r$variables[1]]]),
    y = as.numeric(r$datos[[r$variables[2]]])
  )
  df <- df[stats::complete.cases(df), , drop = FALSE]
  # v1.2.0: con escalas tipo Likert muchas personas comparten el mismo par
  # de valores y los puntos se encimaban. En ese caso el tamaño del punto
  # muestra cuántos casos hay en cada posición (sin azar: reproducible en R).
  pares_repetidos <- nrow(df) > 0 && nrow(unique(df)) < 0.6 * nrow(df)
  p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y))
  if (pares_repetidos) {
    p <- p + ggplot2::geom_count(alpha = .75, color = "#6FA0B8") +
      ggplot2::scale_size_area(max_size = 9, name = "Casos")
  } else {
    p <- p + ggplot2::geom_point(alpha = .70, size = 2.6, color = "#6FA0B8")
  }
  if (identical(r$metodo, "pearson")) {
    p <- p + ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                                  linewidth = 1.15, color = "#203F59", fill = "#BFD7E2", alpha = .28)
    if (isTRUE(mostrar_ecuacion)) {
      modelo_lineal <- stats::lm(y ~ x, data = df)
      coefs <- stats::coef(modelo_lineal)
      p <- p + ggplot2::annotate(
        "label", x = Inf, y = -Inf, hjust = 1.05, vjust = -0.5,
        label = paste0("ŷ = ", round(coefs[1], 2), " + ", round(coefs[2], 2), "x"),
        size = 4.3, family = familia
      )
    }
  } else if (nrow(df) >= 10L && length(unique(df$x)) >= 4L) {
    p <- p + ggplot2::geom_smooth(method = "loess", se = TRUE,
                                  linewidth = 1.15, color = "#147D6B", fill = "#CFE9E3", alpha = .28)
  }
  p +
    ggplot2::labs(
      title = paste(r$etiquetas[1], "y", r$etiquetas[2]),
      subtitle = paste0(if (r$metodo == "pearson") "Correlación de Pearson" else "Correlación de Spearman",
                        ": ", formato_num_apa(r$matriz[1, 2], 2), " · n = ", r$n),
      x = r$etiquetas[1], y = r$etiquetas[2]
    ) + tema_allqu_grafico() +
    ggplot2::theme(text = ggplot2::element_text(family = familia),
                   plot.title = ggplot2::element_text(face = "bold", size = 18),
                   plot.subtitle = ggplot2::element_text(size = 13),
                   axis.title = ggplot2::element_text(face = "bold"),
                   panel.grid.minor = ggplot2::element_blank())
}

allqu_word_correlaciones <- function(file, tablas, metodo) {
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    stop("Para exportar a Word instala officer y flextable.")
  }
  doc <- officer::read_docx()
  simbolo <- if (identical(metodo, "pearson")) "r = coeficiente de correlación de Pearson" else "rs = coeficiente de correlación de Spearman"
  numero <- 0L
  for (titulo in names(tablas)) {
    numero <- numero + 1L
    tabla <- tablas[[titulo]]
    names(tabla) <- allqu_columnas_apa(names(tabla))
    con_asteriscos <- any(grepl("[*]", unlist(tabla)))
    con_raya <- any(vapply(tabla, function(x) any(x == "—"), logical(1)))
    nota <- paste0(simbolo, ".", if (con_raya) " — = no se informa: la dimensión forma parte del puntaje total (correlación parte-todo)." else "",
                   if (con_asteriscos) " * p < .05. ** p < .01. *** p < .001." else "")
    if (numero > 1L) doc <- officer::body_add_par(doc, "", style = "Normal")
    doc <- allqu_word_tabla_apa(doc, tabla, numero = numero, titulo = titulo, nota = nota)
  }
  id_cor <- if (identical(metodo, "pearson")) "pearson" else "spearman"
  doc <- allqu_agregar_referencias_word(doc, c(id_cor, "shapiro_wilk"))
  print(doc, target = file)
}

allqu_png_correlaciones <- function(file, grafico) {
  ragg::agg_png(file, width = 3000, height = 2100, units = "px", res = 300, background = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(allqu_figura_publicable(grafico))
}

# Correlación parte-todo: un puntaje total contiene a sus propias dimensiones,
# por lo que su correlación está inflada por construcción y no es un hallazgo.
# Devuelve los pares (total, dimensión) del mismo constructo entre `variables`.
allqu_pares_parte_todo <- function(variables, meta) {
  if (exists("ayllu_pares_parte_todo", mode = "function")) {
    return(lapply(ayllu_pares_parte_todo(variables, meta), unname))
  }
  if (is.null(meta) || !nrow(meta) || !all(c("Variable", "Rol", "Constructo") %in% names(meta))) return(list())
  m <- meta[meta$Variable %in% variables, , drop = FALSE]
  rol <- trimws(as.character(m$Rol)); con <- trimws(as.character(m$Constructo))
  totales <- which(rol == "Puntaje total" & nzchar(con)); dims <- which(rol == "Dimensión" & nzchar(con))
  pares <- list()
  for (i in totales) for (j in dims) if (identical(con[i], con[j])) pares[[length(pares) + 1L]] <- c(m$Variable[i], m$Variable[j])
  pares
}

allqu_es_parte_todo <- function(a, b, pares) {
  any(vapply(pares, function(x) setequal(x, c(a, b)), logical(1)))
}

allqu_tabla_correlacion_triangular <- function(vars, r) {
  vars <- vars[vars %in% r$variables]
  etiquetas_map <- stats::setNames(r$etiquetas, r$variables)
  k <- length(vars)
  salida <- data.frame(
    Variable = paste0(seq_len(k), ". ", unname(etiquetas_map[vars])),
    check.names = FALSE
  )
  for (j in seq_len(k)) {
    col <- rep("", k)
    for (i in seq_len(k)) {
      if (i == j) col[i] <- ""
      if (i > j && length(r$parte_todo) && allqu_es_parte_todo(vars[i], vars[j], r$parte_todo)) {
        col[i] <- "—"
      } else if (i > j) {
        coef <- r$matriz[vars[i], vars[j]]
        p <- r$pmat[vars[i], vars[j]]
        sig <- if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
        col[i] <- paste0(formato_num_apa(coef, 2), sig)
      }
    }
    salida[[as.character(j)]] <- col
  }
  salida
}

allqu_tabla_correlacion_constructos <- function(constructo_filas, constructo_columnas, r) {
  meta <- r$metadata_estructurada
  if (is.null(meta)) stop("No se encontró la metadata de los constructos seleccionados.")

  vars_filas <- meta$Variable[meta$Constructo == constructo_filas]
  vars_columnas <- meta$Variable[meta$Constructo == constructo_columnas]
  vars_filas <- vars_filas[vars_filas %in% r$variables]
  vars_columnas <- vars_columnas[vars_columnas %in% r$variables]

  # Puntaje total primero y luego dimensiones, conservando el orden de la base.
  ordenar_bloque <- function(vars) {
    sub <- meta[match(vars, meta$Variable), , drop = FALSE]
    orden <- ifelse(sub$Rol == "Puntaje total", 0, 1)
    vars[order(orden, match(vars, meta$Variable))]
  }
  vars_filas <- ordenar_bloque(vars_filas)
  vars_columnas <- ordenar_bloque(vars_columnas)

  etiquetas_map <- stats::setNames(r$etiquetas, r$variables)
  salida <- data.frame(
    Variable = unname(etiquetas_map[vars_filas]),
    check.names = FALSE
  )
  for (vcol in vars_columnas) {
    valores <- vapply(vars_filas, function(vfila) {
      coef <- r$matriz[vfila, vcol]
      p <- r$pmat[vfila, vcol]
      sig <- if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
      paste0(formato_num_apa(coef, 2), sig)
    }, character(1))
    salida[[unname(etiquetas_map[vcol])]] <- valores
  }
  salida
}

allqu_tablas_correlaciones <- function(r) {

  if (r$modo == "dos") {
    return(allqu_tabla_correlacion_dos(r))
  }

  if (r$modo == "matriz") {
    return(list("Correlaciones entre las variables seleccionadas" =
                  allqu_tabla_correlacion_triangular(r$variables, r)))
  }

  tablas <- list()
  if (r$nivel_estructurado == "totales") {
    vars_t <- r$variables_totales[r$variables_totales %in% r$variables]
    if (length(vars_t) >= 2) {
      tablas[["Correlaciones entre puntajes totales"]] <- allqu_tabla_correlacion_triangular(vars_t, r)
    }
    return(tablas)
  }

  if (r$nivel_estructurado == "dimensiones") {
    vars_d <- r$variables_dimensiones[r$variables_dimensiones %in% r$variables]
    if (length(vars_d) >= 2) {
      tablas[["Correlaciones entre dimensiones"]] <- allqu_tabla_correlacion_triangular(vars_d, r)
    }
    return(tablas)
  }

  # Ambos niveles: conservar todas las relaciones entre constructos distintos.
  # Se excluyen únicamente total a dimensiones del mismo constructo, porque
  # cada tabla cruza constructos diferentes.
  vars_t <- r$variables_totales[r$variables_totales %in% r$variables]
  if (length(vars_t) >= 2) {
    tablas[["Correlaciones entre puntajes totales"]] <- allqu_tabla_correlacion_triangular(vars_t, r)
  }

  cons <- r$constructos
  if (length(cons) == 2) {
    titulo <- paste0("Correlaciones entre ", cons[1], " y ", cons[2])
    tablas[[titulo]] <- allqu_tabla_correlacion_constructos(cons[1], cons[2], r)
  } else if (length(cons) >= 3) {
    pares <- utils::combn(cons, 2, simplify = FALSE)
    for (par in pares) {
      titulo <- paste0("Correlaciones entre ", par[1], " y ", par[2])
      tablas[[titulo]] <- allqu_tabla_correlacion_constructos(par[1], par[2], r)
    }
  }
  tablas
}

allqu_variables_mapa_correlacion <- function(r) {
  if (r$modo != "estructurada") return(r$variables)
  if (r$nivel_estructurado == "totales") return(r$variables_totales)
  if (r$nivel_estructurado == "dimensiones") return(r$variables_dimensiones)
  if (length(r$variables_dimensiones) >= 2) r$variables_dimensiones else r$variables_totales
}

allqu_figura_correlaciones <- function(r, mostrar_ecuacion = FALSE) {
  if (identical(r$modo, "dos")) return(allqu_figura_correlacion_dos(r, mostrar_ecuacion))
  vars_g <- intersect(allqu_variables_mapa_correlacion(r), r$variables)
  if (length(vars_g) < 2L) return(NULL)
  m <- r$matriz[vars_g, vars_g, drop = FALSE]
  etiquetas_map <- stats::setNames(r$etiquetas, r$variables)
  etiquetas_g <- unname(etiquetas_map[vars_g])
  df <- expand.grid(Fila = seq_len(nrow(m)), Columna = seq_len(ncol(m)))
  df$valor <- as.vector(m)
  titulo_g <- if (r$modo == "estructurada" && r$nivel_estructurado == "ambos") "Matriz de correlaciones entre dimensiones" else "Matriz de correlaciones"
  ggplot2::ggplot(df, ggplot2::aes(x = Columna, y = Fila, fill = valor)) +
    ggplot2::geom_tile(colour = "white", linewidth = .75) +
    ggplot2::geom_text(ggplot2::aes(label = formato_num_apa(valor, 2), colour = abs(valor) < .48), fontface = "bold", size = 4.8) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#203F59", `FALSE` = "white"), guide = "none") +
    ggplot2::scale_x_continuous(breaks = seq_along(etiquetas_g), labels = etiquetas_g) +
    ggplot2::scale_y_continuous(breaks = seq_along(etiquetas_g), labels = etiquetas_g) +
    ggplot2::scale_fill_gradient2(low = "#203F59", mid = "#F7FAFC", high = "#147D6B", midpoint = 0, limits = c(-1,1)) +
    ggplot2::labs(title = titulo_g, x = NULL, y = NULL, fill = "Coeficiente") + tema_allqu_grafico() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1), legend.key.width = grid::unit(2.8, "cm"))
}

allqu_detalle_correlacion <- function(r) {
  detalles <- list()
  if (identical(r$metodo, "pearson")) {
    for (i in seq_along(r$normas)) {
      nrm <- r$normas[[i]]; est_p <- estado_por_p(nrm$p,.05,"mayor_igual")
      forma_razonable <- is.finite(nrm$skew) && is.finite(nrm$kurtosis) && abs(nrm$skew) <= 1 && abs(nrm$kurtosis) <= 1
      est <- if (est_p == "verde") "verde" else if (forma_razonable && is.finite(r$n) && r$n >= 50) "amarillo" else est_p
      detalles[[length(detalles)+1]] <- detalle_normalidad(
        supuesto=paste0("Distribución e influencia: ",r$etiquetas[i]), prueba="Shapiro-Wilk y evidencia descriptiva",
        evidencia=paste0("W = ",round(nrm$W,3),"; ", p_texto_apa(nrm$p),"; asimetría = ",round(nrm$skew,2),"; curtosis = ",round(nrm$kurtosis,2)),
        criterio="Integrar valor p, tamaño muestral, forma, Q-Q y casos influyentes; no existe una regla Shapiro → Spearman.", estado=est,
        interpretacion=if(est=="verde") "Esta evidencia no activa una alerta importante." else "Revise conjuntamente la forma de la distribución y posibles observaciones influyentes.",
        efecto="Las desviaciones y observaciones influyentes pueden afectar especialmente la inferencia de Pearson; la elección de Spearman exige además considerar monotonicidad y nivel de medición."
      )
    }
    if (r$modo=="dos") detalles[[length(detalles)+1]] <- detalle_linealidad(
      supuesto="Linealidad", prueba="Diagrama de dispersión", evidencia="Inspección visual de la forma de la relación",
      criterio="La relación que se resume con Pearson debe ser aproximadamente lineal.", estado="amarillo",
      interpretacion="Revise si una recta representa razonablemente el patrón.",
      efecto="Una relación curvilínea puede producir un Pearson bajo aunque exista una relación sistemática."
    )
  } else {
    detalles[[1]] <- detalle_linealidad(
      supuesto="Monotonicidad", prueba="Diagrama de dispersión", evidencia="Inspección visual de dirección consistente",
      criterio="Cuando X aumenta, Y debería tender a aumentar o disminuir consistentemente, aunque la relación no sea lineal.", estado="amarillo",
      interpretacion="Spearman resume orden monotónico. Una forma en U no cumple esta condición.",
      efecto="Sin monotonicidad, rho puede ser pequeño incluso ante una relación sistemática fuerte."
    )
  }
  detalles
}

allqu_word_supuestos_correlacion <- function(file, r, incluir_graficos = FALSE) {
  graficos <- list()
  if (identical(r$modo,"dos") && length(r$variables)==2) {
    df <- data.frame(x=as.numeric(r$datos[[r$variables[1]]]),y=as.numeric(r$datos[[r$variables[2]]]))
    df <- df[stats::complete.cases(df),,drop=FALSE]
    g1 <- ggplot(df,aes(x=x,y=y)) + geom_point(alpha=.70,color="#6FA0B8") + geom_smooth(method="lm",formula=y~x,se=TRUE,color="#203F59",fill="#BFD7E2",alpha=.28) +
      labs(title=paste(r$etiquetas[1],"y",r$etiquetas[2]),x=r$etiquetas[1],y=r$etiquetas[2]) + tema_allqu_grafico()
    graficos <- list(list(titulo="Diagrama de dispersión y tendencia lineal",plot=g1))
  }
  exportar_informe_diagnostico_word(
    allqu_detalle_correlacion(r), file, analisis="Correlación", variables=paste(r$etiquetas,collapse=", "),
    decision=paste0("Se ejecutó una correlación de ",if(r$metodo=="pearson") "Pearson" else "Spearman"," según la configuración y la evidencia disponible."),
    graficos=graficos, incluir_graficos=isTRUE(incluir_graficos)
  )
}
