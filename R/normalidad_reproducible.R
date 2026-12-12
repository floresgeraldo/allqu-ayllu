# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Diagnóstico y salidas compartidas entre la app y el proyecto en R.
allqu_calcular_normalidad <- function(datos, configuracion, validar = function(ok, mensaje) {
  if (!isTRUE(ok)) stop(mensaje, call. = FALSE)
}) {
  variable_completa <- convertir_numerica(datos[[configuracion$variable]])
  grupo_completo <- if (!is.null(configuracion$grupo)) {
    as.character(datos[[configuracion$grupo]])
  } else {
    rep("Muestra completa", length(variable_completa))
  }
  validos_base <- !is.na(variable_completa) & is.finite(variable_completa) & !is.na(grupo_completo)
  variable <- variable_completa[validos_base]
  grupo <- grupo_completo[validos_base]

  validar(length(variable) >= 3, "Se necesitan al menos 3 casos válidos.")
  validar(length(variable) <= 5000, "Shapiro-Wilk admite hasta 5000 casos.")
  validar(length(unique(variable)) >= 2, "Todos los valores son iguales.")

  descriptivos <- psych::describe(variable)
  shapiro <- shapiro.test(variable)

  niveles <- unique(grupo)
  pruebas_grupos <- setNames(lapply(niveles, function(g) {
    xg <- variable[grupo == g]
    if (length(xg) < 3 || length(xg) > 5000 || length(unique(xg)) < 2) return(NULL)
    shapiro.test(xg)
  }), niveles)
  resumen_grupos <- do.call(rbind, lapply(niveles, function(g) {
    xg <- variable[grupo == g]
    if (length(xg) < 3 || length(xg) > 5000 || length(unique(xg)) < 2) {
      return(data.frame(Grupo = g, n = length(xg), Media = NA, Mediana = NA,
                        `Desv. estándar` = NA, Asimetría = NA, Curtosis = NA,
                        `Shapiro-Wilk (W)` = NA, `p-valor` = NA, Atípicos = NA,
                        check.names = FALSE))
    }
    dg <- psych::describe(xg)
    sg <- pruebas_grupos[[match(g, niveles)]]
    q1g <- quantile(xg, .25); q3g <- quantile(xg, .75); ricg <- IQR(xg)
    atg <- sum(xg < q1g - 1.5 * ricg | xg > q3g + 1.5 * ricg)
    data.frame(Grupo = g, n = length(xg), Media = round(dg$mean, 2),
               Mediana = round(dg$median, 2), `Desv. estándar` = round(dg$sd, 2),
               Asimetría = round(dg$skew, 2), Curtosis = round(dg$kurtosis, 2),
               `Shapiro-Wilk (W)` = round(unname(sg$statistic), 3),
               `p-valor` = allqu_p_apa(sg$p.value),
               Atípicos = atg, check.names = FALSE)
  }))


  list(
      nombre = configuracion$nombre,
      nombre_grupo = configuracion$nombre_grupo,
      grupo = grupo,
      resumen_grupos = resumen_grupos,
      variable = variable,
      descriptivos = descriptivos,
      shapiro = shapiro,
      pruebas_grupos = pruebas_grupos,
      tipo = clasificar_tipo_variable(variable),
      evidencias = crear_evidencias_normalidad(
        variable,
        descriptivos,
        shapiro
      )
  )
}

allqu_referencia_normalidad <- function(r) {
  r[c("descriptivos", "shapiro", "pruebas_grupos", "resumen_grupos", "evidencias", "tipo")]
}

allqu_tabla_normalidad <- function(r) {
  tabla <- r$resumen_grupos
  if (is.null(r$nombre_grupo)) tabla$Grupo <- NULL
  if (is.null(r$nombre_grupo)) tabla <- cbind(Variable = r$nombre, tabla)
  tabla
}

allqu_word_normalidad <- function(file, r) {
  exportar_tabla_word(tabla = allqu_tabla_normalidad(r), titulo = "Diagnóstico de normalidad",
                      nota = "", archivo = file, referencias = c("shapiro_wilk", "tukey_outliers"))
}

allqu_histograma_normalidad <- function(r) {
  variable <- r$variable

  df <- data.frame(variable = variable, grupo = r$grupo)

  media <- mean(variable)
  mediana <- median(variable)
  desviacion <- sd(variable)

  ggplot(df, aes(x = variable)) +

    geom_histogram(
      aes(y = after_stat(density)),
      bins = 12,
      fill = "#A7E5D9",
      color = "#315C7D",
      linewidth = .35,
      alpha = .88
    ) +

    geom_density(linewidth = 1, color = "#203F59") +

    stat_function(
      fun = dnorm,
      args = list(
        mean = media,
        sd = desviacion
      ),
      linetype = "dashed",
      linewidth = 1,
      color = "#20B89A"
    ) +

    geom_vline(
      xintercept = media,
      linetype = "solid",
      linewidth = 0.8,
      color = "#315C7D"
    ) +

    geom_vline(
      xintercept = mediana,
      linetype = "dotted",
      linewidth = 0.8,
      color = "#20B89A"
    ) +

    labs(
      title = paste(
        "Histograma guiado de",
        r$nombre
      ),

      subtitle = paste0(
        "Media = ", round(media, 2),
        " | Mediana = ", round(mediana, 2),
        " | Asimetría = ",
        round(r$descriptivos$skew, 2),
        " | Curtosis = ",
        round(r$descriptivos$kurtosis, 2)
      ),

      caption = paste0(
        "Línea continua: media | ",
        "Línea punteada: mediana | ",
        "Curva discontinua: normal teórica"
      ),

      x = r$nombre,
      y = "Densidad"
    ) +

    {if (!is.null(r$nombre_grupo)) facet_wrap(~ grupo, scales = "free_y") else NULL} +
    tema_allqu_grafico()
}

allqu_qq_normalidad <- function(r) {
  df <- data.frame(variable = r$variable, grupo = r$grupo)

  grafico <- ggplot(df, aes(sample = variable)) +
    stat_qq(size = 2.2) +
    stat_qq_line(linewidth = 1) +
    labs(
      title = paste("Gráfico Q-Q de", r$nombre),
      subtitle = if (is.null(r$nombre_grupo)) {
        paste0("Correlación Q-Q = ", allqu_num_apa(r$evidencias$correlacion_qq, 3, sin_cero = TRUE))
      } else {
        paste("Distribuciones separadas según", r$nombre_grupo)
      },
      x = "Cuantiles teóricos",
      y = "Cuantiles observados",
      caption = "Una alineación cercana a la diagonal aporta evidencia compatible con la normalidad."
    ) +
    tema_allqu_grafico()

  if (!is.null(r$nombre_grupo)) {
    grafico <- grafico + facet_wrap(~ grupo, scales = "free")
  }
  grafico
}

allqu_detalle_normalidad <- function(r) {
  tabla <- r$resumen_grupos
  detalles <- list()
  for (i in seq_len(nrow(tabla))) {
    pv <- suppressWarnings(as.numeric(gsub("<", "", tabla$`p-valor`[i])))
    est <- if (is.na(pv)) "amarillo" else estado_por_p(pv,.05,"mayor_igual")
    detalles[[i]] <- detalle_normalidad(
      supuesto=paste0("Normalidad: ",tabla$Grupo[i]), prueba="Shapiro a Wilk y evidencia descriptiva",
      evidencia=paste0("W = ",tabla$`Shapiro-Wilk (W)`[i],"; ",if (grepl("^<", tabla$`p-valor`[i])) paste0("p ", tabla$`p-valor`[i]) else paste0("p = ", tabla$`p-valor`[i]),"; asimetría = ",tabla$Asimetría[i],"; curtosis = ",tabla$Curtosis[i],"; atípicos = ",tabla$Atípicos[i]),
      criterio="Shapiro a Wilk p ≥ .05; asimetría y curtosis cercanas a 0; puntos del Q-Q próximos a la línea; ausencia de atípicos severos.",
      estado=est,
      interpretacion=if(est=="verde") "No se detectó una desviación estadísticamente significativa en este grupo." else "La distribución requiere una revisión conjunta de las evidencias numéricas y visuales.",
      efecto="La normalidad relevante depende del análisis posterior: puede referirse a la variable, a las diferencias o a los residuos.",
      datos_complementarios=tabla[i,,drop=FALSE]
    )
  }
  detalles
}

allqu_word_supuestos_normalidad <- function(file, r, incluir_graficos = FALSE) {
  df <- data.frame(variable = r$variable, grupo = r$grupo)
  media <- mean(r$variable); desviacion <- stats::sd(r$variable)
  g_hist <- ggplot(df, aes(x = variable)) +
    geom_histogram(aes(y = after_stat(density)), bins = 12, fill = "#BFD7E2", color = "#6FA0B8", linewidth = .35) +
    geom_density(linewidth = 1, color = "#203F59") +
    stat_function(fun = dnorm, args = list(mean = media, sd = desviacion), linetype = "dashed", color = "#20B89A") +
    {if (!is.null(r$nombre_grupo)) facet_wrap(~ grupo, scales = "free_y") else NULL} +
    labs(title = paste("Histograma de", r$nombre), x = r$nombre, y = "Densidad") + tema_allqu_grafico()
  g_qq <- ggplot(df, aes(sample = variable)) + stat_qq(color="#6FA0B8") + stat_qq_line(color="#20B89A") +
    {if (!is.null(r$nombre_grupo)) facet_wrap(~ grupo, scales = "free") else NULL} +
    labs(title = paste("Gráfico Q-Q de", r$nombre), x = "Cuantiles teóricos", y = "Cuantiles observados") + tema_allqu_grafico()
  exportar_informe_diagnostico_word(
    allqu_detalle_normalidad(r), file,
    analisis = "Diagnóstico de normalidad", variables = r$nombre,
    decision = "La normalidad se interpretó mediante evidencia numérica y visual; ninguna prueba aislada se utilizó como criterio único.",
    graficos = list(list(titulo="Distribución observada y curva normal de referencia",plot=g_hist), list(titulo="Gráfico Q-Q de la variable analizada",plot=g_qq)),
    incluir_graficos = isTRUE(incluir_graficos)
  )
}
