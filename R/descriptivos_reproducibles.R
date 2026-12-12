# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Cálculos y salidas compartidos por Allqu y el proyecto descargable.
tabla_cuantitativa_vertical <- function(r) {
  d <- r$descriptivos
  data.frame(
    Estadístico = c("n", "Media", "Desviación estándar", "Mediana", "Q1 (25 %)", "Q3 (75 %)", "RIC", "Mínimo", "Máximo", "Asimetría", "Curtosis (exceso)", "Posibles atípicos"),
    # v1.2.0: n y atípicos como enteros; el resto con dos decimales (APA).
    Valor = c(format(d$n), allqu_num_apa(c(d$mean, d$sd, d$median, r$q1, r$q3, r$ric, d$min, d$max, d$skew, d$kurtosis), 2), format(r$atipicos)),
    check.names = FALSE
  )
}

tabla_categorica_con_total <- function(tabla, total, perdidos = 0L) {
  if (is.null(tabla)) return(NULL)
  salida <- tabla
  total_row <- data.frame(
    Categoría = "Total",
    Frecuencia = sum(salida$Frecuencia, na.rm = TRUE),
    Porcentaje = round(sum(salida$Frecuencia, na.rm = TRUE) / max(1,total) * 100, 1),
    `% válido` = 100,
    check.names = FALSE
  )
  rbind(salida, total_row)
}

allqu_calcular_descriptivos <- function(datos, configuracion, validar = function(ok, mensaje) {
  if (!isTRUE(ok)) stop(mensaje, call. = FALSE)
}) {
  original <- datos[[configuracion$variable]]
  numerica <- suppressWarnings(convertir_numerica(original))
  nombre <- configuracion$nombre
  grupo_var <- configuracion$grupo
  grupo_nombre <- configuracion$grupo_nombre
  agrupada <- !is.null(grupo_var)
  grupo_original <- if (agrupada) datos[[grupo_var]]
  es_cuantitativa <- configuracion$cuantitativa
  if (es_cuantitativa) {
    total <- length(numerica)
    validos <- numerica[!is.na(numerica) & is.finite(numerica)]
    validar(length(validos) >= 2, "Se necesitan al menos dos casos válidos.")
    validar(length(unique(validos)) >= 2, "Todos los valores son iguales.")
    d <- psych::describe(validos)
    q1 <- unname(stats::quantile(validos, .25))
    q3 <- unname(stats::quantile(validos, .75))
    ric <- stats::IQR(validos)
    atipicos <- sum(validos < q1 - 1.5 * ric | validos > q3 + 1.5 * ric)

    tabla_grupos <- NULL
    datos_grafico <- data.frame(variable = numerica)
    resumen_grupos <- NULL
    if (agrupada) {
      grupo_chr <- as.character(grupo_original)
      grupo_ok <- !is.na(grupo_chr) & nzchar(trimws(grupo_chr))
      pares <- grupo_ok & !is.na(numerica) & is.finite(numerica)
      datos_grafico <- data.frame(variable = numerica[pares], grupo = grupo_chr[pares], stringsAsFactors = FALSE)
      niveles_grupo <- unique(grupo_chr[grupo_ok])
      resumen_lista <- lapply(niveles_grupo, function(g) {
        idx_total <- grupo_ok & grupo_chr == g
        xg <- numerica[idx_total]
        xg <- xg[!is.na(xg) & is.finite(xg)]
        n_total_g <- sum(idx_total)
        n_val_g <- length(xg)
        if (n_val_g == 0) {
          return(data.frame(Grupo=g, n=0, Media=NA_real_, `Desv. estándar`=NA_real_, Mediana=NA_real_, Q1=NA_real_, Q3=NA_real_, RIC=NA_real_, Mínimo=NA_real_, Máximo=NA_real_, Perdidos=n_total_g, `% perdido`=100, check.names=FALSE))
        }
        data.frame(
          Grupo = g,
          n = n_val_g,
          Media = round(mean(xg), 2),
          `Desv. estándar` = round(if (n_val_g > 1) stats::sd(xg) else NA_real_, 2),
          Mediana = round(stats::median(xg), 2),
          Q1 = round(unname(stats::quantile(xg, .25)), 2),
          Q3 = round(unname(stats::quantile(xg, .75)), 2),
          RIC = round(stats::IQR(xg), 2),
          Mínimo = round(min(xg), 2),
          Máximo = round(max(xg), 2),
          Perdidos = n_total_g - n_val_g,
          `% perdido` = round((n_total_g - n_val_g) / n_total_g * 100, 1),
          check.names = FALSE
        )
      })
      tabla_grupos <- do.call(rbind, resumen_lista)
      resumen_grupos <- data.frame(
        Grupo = niveles_grupo,
        `Casos del grupo` = vapply(niveles_grupo, function(g) sum(grupo_ok & grupo_chr == g), numeric(1)),
        check.names = FALSE
      )
      tablas_por_grupo <- setNames(lapply(niveles_grupo, function(g) {
        fila <- tabla_grupos[tabla_grupos$Grupo == g, , drop = FALSE]
        data.frame(
          Estadístico = c("n", "Media", "Desviación estándar", "Mediana", "Q1 (25 %)", "Q3 (75 %)", "RIC", "Mínimo", "Máximo", "Perdidos", "% perdido"),
          Valor = c(fila$n, fila$Media, fila$`Desv. estándar`, fila$Mediana, fila$Q1, fila$Q3, fila$RIC, fila$Mínimo, fila$Máximo, fila$Perdidos, fila$`% perdido`),
          check.names = FALSE
        )
      }), niveles_grupo)
    } else {
      niveles_grupo <- character(0)
      tablas_por_grupo <- NULL
    }

    list(
      tipo = "cuantitativa",
      nombre = nombre,
      variable = validos,
      total = total,
      validos = length(validos),
      perdidos = total - length(validos),
      descriptivos = d,
      q1 = q1,
      q3 = q3,
      ric = ric,
      atipicos = atipicos,
      agrupada = agrupada,
      grupo_variable = grupo_var,
      grupo_nombre = grupo_nombre,
      tabla_grupos = tabla_grupos,
      resumen_grupos = resumen_grupos,
      grupos_orden = niveles_grupo,
      tablas_por_grupo = tablas_por_grupo,
      datos_grafico = datos_grafico
    )
  } else {
    factor_var <- as.character(original)
    total <- length(factor_var)
    valido_y <- !is.na(factor_var) & nzchar(trimws(factor_var))
    validos <- factor_var[valido_y]
    validar(length(validos) >= 1, "No se encontraron casos válidos.")
    frecuencias <- sort(table(validos), decreasing = TRUE)
    tabla <- data.frame(
      Categoría = names(frecuencias),
      Frecuencia = as.integer(frecuencias),
      Porcentaje = round(as.integer(frecuencias) / total * 100, 1),
      `% válido` = round(as.integer(frecuencias) / sum(frecuencias) * 100, 1),
      check.names = FALSE
    )

    tabla_grupos <- NULL
    resumen_grupos <- NULL
    datos_grafico <- data.frame(categoria = validos, stringsAsFactors = FALSE)
    if (agrupada) {
      grupo_chr <- as.character(grupo_original)
      grupo_ok <- !is.na(grupo_chr) & nzchar(trimws(grupo_chr))
      pares <- grupo_ok & valido_y
      datos_grafico <- data.frame(categoria = factor_var[pares], grupo = grupo_chr[pares], stringsAsFactors = FALSE)
      niveles_grupo <- unique(grupo_chr[grupo_ok])
      niveles_cat <- unique(factor_var[valido_y])
      tab <- table(
        factor(grupo_chr[pares], levels = niveles_grupo),
        factor(factor_var[pares], levels = niveles_cat)
      )
      long <- as.data.frame(tab, stringsAsFactors = FALSE)
      names(long) <- c("Grupo", "Categoría", "Frecuencia")
      long$Grupo <- as.character(long$Grupo)
      long$Categoría <- as.character(long$Categoría)
      tot_validos_grupo <- rowsum(long$Frecuencia, long$Grupo, reorder = FALSE)
      denom <- setNames(as.numeric(tot_validos_grupo[,1]), rownames(tot_validos_grupo))
      long$`% dentro del grupo` <- ifelse(denom[long$Grupo] > 0, round(long$Frecuencia / denom[long$Grupo] * 100, 1), NA_real_)
      tabla_grupos <- long[long$Frecuencia > 0, , drop = FALSE]
      resumen_grupos <- do.call(rbind, lapply(niveles_grupo, function(g) {
        idx_total <- grupo_ok & grupo_chr == g
        n_total_g <- sum(idx_total)
        n_val_g <- sum(idx_total & valido_y)
        data.frame(
          Grupo = g,
          `Casos del grupo` = n_total_g,
          `Casos válidos` = n_val_g,
          Perdidos = n_total_g - n_val_g,
          `% perdido` = round((n_total_g - n_val_g) / n_total_g * 100, 1),
          check.names = FALSE
        )
      }))
      tablas_por_grupo <- setNames(lapply(niveles_grupo, function(g) {
        idx_total <- grupo_ok & grupo_chr == g
        n_total_g <- sum(idx_total)
        xg <- factor_var[idx_total]
        valido_g <- !is.na(xg) & nzchar(trimws(xg))
        frec <- sort(table(xg[valido_g]), decreasing = TRUE)
        tg <- data.frame(
          Categoría = names(frec),
          Frecuencia = as.integer(frec),
          Porcentaje = round(as.integer(frec) / max(1,n_total_g) * 100, 1),
          `% válido` = if (sum(frec) > 0) round(as.integer(frec) / sum(frec) * 100, 1) else NA_real_,
          check.names = FALSE
        )
        tabla_categorica_con_total(tg, n_total_g, n_total_g - sum(valido_g))
      }), niveles_grupo)
    } else {
      niveles_grupo <- character(0)
      tablas_por_grupo <- NULL
    }

    list(
      tipo = "categorica",
      nombre = nombre,
      total = total,
      validos = length(validos),
      perdidos = total - length(validos),
      tabla = tabla,
      agrupada = agrupada,
      grupo_variable = grupo_var,
      grupo_nombre = grupo_nombre,
      tabla_grupos = tabla_grupos,
      resumen_grupos = resumen_grupos,
      grupos_orden = niveles_grupo,
      tablas_por_grupo = tablas_por_grupo,
      datos_grafico = datos_grafico
    )
  }
}

allqu_referencia_descriptivos <- function(r) {
  r[intersect(c("total", "validos", "perdidos", "descriptivos", "q1", "q3", "ric",
                "atipicos", "tabla", "tabla_grupos", "resumen_grupos", "tablas_por_grupo"), names(r))]
}

allqu_grafico_descriptivos <- function(r) {
  if (r$tipo == "cuantitativa") {
    if (isTRUE(r$agrupada)) {
      df <- r$datos_grafico
      ggplot(df, aes(variable)) +
        geom_histogram(bins = 12, fill = "#BFD7E2", color = "#6FA0B8", linewidth = .35, alpha = .92) +
        facet_wrap(~grupo, scales = "free_y") +
        labs(title = paste("Distribución de", r$nombre, "por", r$grupo_nombre), x = r$nombre, y = "Frecuencia") +
        tema_allqu_grafico()
    } else {
      df <- data.frame(variable = r$variable)
      mu <- mean(df$variable, na.rm = TRUE)
      sig <- stats::sd(df$variable, na.rm = TRUE)
      p <- ggplot(df, aes(variable)) +
        geom_histogram(aes(y = after_stat(density)), bins = 12, fill = "#BFD7E2", color = "#6FA0B8", linewidth = .35, alpha = .92) +
        labs(title = paste("Histograma de", r$nombre), x = r$nombre, y = "Densidad") +
        tema_allqu_grafico()
      if (is.finite(sig) && sig > 0) p <- p + stat_function(fun = stats::dnorm, args = list(mean = mu, sd = sig), linewidth = .9, color = "#203F59")
      p
    }
  } else {
    df <- r$datos_grafico
    if (isTRUE(r$agrupada)) {
      # v1.0.12: se conservan las barras apiladas al 100%; solo cambia la paleta.
      # La paleta usa los colores institucionales de Allqu Ayllu (azul -> turquesa).
      tabg <- as.data.frame(table(df$grupo, df$categoria), stringsAsFactors = FALSE)
      names(tabg) <- c("grupo", "categoria", "n")
      tabg <- tabg[tabg$n > 0, , drop = FALSE]
      ncat <- length(unique(tabg$categoria))
      pal_allqu <- paleta_allqu_categorias(ncat)
      ggplot(tabg, aes(x = grupo, y = n, fill = categoria)) +
        geom_col(position = "fill", width = .68, colour = NA) +
        scale_y_continuous(labels = function(x) paste0(round(100 * x), "%")) +
        scale_fill_manual(values = pal_allqu) +
        labs(title = paste("Distribución de", r$nombre, "por", r$grupo_nombre), x = r$grupo_nombre, y = "Porcentaje dentro del grupo", fill = r$nombre) +
        tema_barras_allqu() +
        theme(axis.text.x = element_text(angle = 35, hjust = 1))
    } else {
      tab <- r$tabla
      tab$Categoría <- factor(tab$Categoría, levels = tab$Categoría)
      ncat <- nrow(tab)
      pal_allqu <- paleta_allqu_categorias(ncat)
      pal_allqu <- stats::setNames(pal_allqu, levels(tab$Categoría))
      ggplot(tab, aes(x = factor("Distribución"), y = `% válido`, fill = Categoría)) +
        geom_col(width = .68, colour = NA) +
        geom_text(aes(label = ifelse(`% válido` >= 5, paste0(round(`% válido`,1), "%"), "")), position = position_stack(vjust = .5), color = "#203F59", fontface = "bold", size = 3.7) +
        coord_flip() +
        scale_y_continuous(limits = c(0,100), breaks = seq(0,100,25), labels = function(x) paste0(x, "%"), expand = c(0,0)) +
        scale_fill_manual(values = pal_allqu) +
        labs(title = paste("Distribución de", r$nombre), x = NULL, y = "Porcentaje válido", fill = r$nombre) +
        tema_barras_allqu() +
        theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
    }
  }
}

allqu_caja_descriptivos <- function(r) {
  if (isTRUE(r$agrupada)) {
    df <- r$datos_grafico
    ggplot(df, aes(x = grupo, y = variable)) +
      geom_boxplot(fill = "#BFD7E2", color = "#6FA0B8", linewidth = .55) +
      labs(title = paste("Diagrama de caja de", r$nombre, "por", r$grupo_nombre), x = r$grupo_nombre, y = r$nombre) +
      tema_allqu_grafico() +
      theme(axis.text.x = element_text(angle = 35, hjust = 1))
  } else {
    df <- data.frame(variable = r$variable)
    ggplot(df, aes(y = variable)) +
      geom_boxplot(fill = "#BFD7E2", color = "#6FA0B8", linewidth = .55) +
      labs(title = paste("Diagrama de caja de", r$nombre), x = NULL, y = r$nombre) +
      tema_allqu_grafico()
  }
}

allqu_word_descriptivos <- function(file, r) {
  if (!isTRUE(r$agrupada) || !length(r$grupos_orden)) {
    tab <- if (identical(r$tipo,"cuantitativa")) tabla_cuantitativa_vertical(r) else tabla_categorica_con_total(r$tabla, r$total, r$perdidos)
    return(exportar_tabla_word(tabla=tab, titulo=paste0("Descriptivos de ", r$nombre), nota="", archivo=file))
  }
  if (!requireNamespace("officer", quietly=TRUE) || !requireNamespace("flextable", quietly=TRUE)) stop("Para exportar a Word instala officer y flextable.")
  doc <- officer::read_docx()
  numero <- 0L
  for (g in r$grupos_orden) {
    numero <- numero + 1L
    if (numero > 1L) doc <- officer::body_add_par(doc, "", style = "Normal")
    doc <- allqu_word_tabla_apa(doc, r$tablas_por_grupo[[g]], numero = numero,
                                titulo = paste0("Descriptivos de ", r$nombre, " en el grupo ", g))
  }
  print(doc, target=file)
}
