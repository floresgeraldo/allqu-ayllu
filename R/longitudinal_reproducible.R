# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Ajuste y salidas compartidas del análisis longitudinal.
hatun_calcular_longitudinal <- function(d, configuracion, validar = function(...) {
  errores <- unlist(list(...))
  if (length(errores)) stop(paste(errores, collapse = "\n"), call. = FALSE)
}) {
  condicion <- function(ok, mensaje) if (!isTRUE(ok)) mensaje
  validar(condicion(nzchar(configuracion$id %||% "") && nzchar(configuracion$tiempo %||% "") && nzchar(configuracion$resultado %||% ""), "Seleccione identificador, tiempo y resultado."))
  validar(condicion(!nzchar(configuracion$grupo %||% "") || configuracion$grupo != configuracion$tiempo, "La variable de tiempo no puede utilizarse simultáneamente como grupo de comparación."))
  validar(condicion(requireNamespace("lme4", quietly = TRUE) && requireNamespace("lmerTest", quietly = TRUE), "Instale los paquetes lme4 y lmerTest."))
  vars <- unique(c(configuracion$id, configuracion$tiempo, configuracion$resultado, configuracion$grupo)); vars <- vars[nzchar(vars)]
  base <- d[, vars, drop = FALSE]; base <- base[complete.cases(base), , drop = FALSE]
  validar(condicion(nrow(base) >= 30, "Se requieren al menos 30 observaciones completas."))
  validar(condicion(length(unique(base[[configuracion$tiempo]])) >= 2, "La variable temporal debe contener al menos dos momentos o valores."))
  repeticiones <- table(base[[configuracion$id]])
  validar(condicion(sum(repeticiones >= 2) >= 2, "Se requieren al menos dos participantes con mediciones repetidas."))
  clave <- paste(base[[configuracion$id]], base[[configuracion$tiempo]], sep="\r")
  validar(condicion(!anyDuplicated(clave), "Hay combinaciones participante × tiempo duplicadas. Revise la estructura longitudinal."))
  base[[configuracion$id]] <- factor(base[[configuracion$id]])
  tipo_tiempo <- configuracion$tipo_tiempo
  forma <- configuracion$forma_tiempo %||% "auto"
  tiempo_num <- if (forma == "continuo") TRUE else if (forma == "momentos") FALSE else !tipo_tiempo %in% c("Categórica nominal","Categórica dicotómica","Ordinal")
  transformacion_tiempo <- if (!tiempo_num) "factor" else "ninguna"
  if (tiempo_num && inherits(base[[configuracion$tiempo]], c("Date","POSIXct","POSIXt"))) {
    transformacion_tiempo <- "fecha_a_transcurrido"
    base[[configuracion$tiempo]] <- as.numeric(base[[configuracion$tiempo]] - min(base[[configuracion$tiempo]], na.rm=TRUE))
  }
  if (tiempo_num && !is.numeric(base[[configuracion$tiempo]])) {
    transformacion_tiempo <- "texto_a_numerico"
    conv <- suppressWarnings(as.numeric(as.character(base[[configuracion$tiempo]])))
    validar(condicion(!all(is.na(conv)), "Para modelar el tiempo como continuo debe poder representarse numéricamente."))
    base[[configuracion$tiempo]] <- conv
  }
  if (!tiempo_num) base[[configuracion$tiempo]] <- factor(base[[configuracion$tiempo]])
  if (nzchar(configuracion$grupo)) base[[configuracion$grupo]] <- factor(base[[configuracion$grupo]])
  fijo <- paste0("`", configuracion$tiempo, "`")
  if (nzchar(configuracion$grupo)) fijo <- paste0(fijo, " * `", configuracion$grupo, "`")
  aleatorio <- if (isTRUE(configuracion$pendiente) && tiempo_num) paste0("(1 + `", configuracion$tiempo, "` | `", configuracion$id, "`)") else paste0("(1 | `", configuracion$id, "`)")
  form <- as.formula(paste0("`", configuracion$resultado, "` ~ ", fijo, " + ", aleatorio))
  modelo <- lmerTest::lmer(form, data = base, REML = TRUE, control = lme4::lmerControl(optimizer = "bobyqa"))
  co <- as.data.frame(summary(modelo)$coefficients); co$Termino <- rownames(co); rownames(co) <- NULL
  names(co)[1:5] <- c("B","EE","gl","t","p"); co <- co[,c("Termino","B","EE","gl","t","p")]
  list(base=base, modelo=modelo, formula=form, tabla=co, tiempo_num=tiempo_num,
       resultado_var=configuracion$resultado, tiempo_var=configuracion$tiempo, id_var=configuracion$id,
       grupo_var=configuracion$grupo %||% "", pendiente=isTRUE(configuracion$pendiente),
       transformacion_tiempo=transformacion_tiempo)
}

hatun_figura_longitudinal <- function(r, configuracion) {
  b <- r$base
  aes_base <- ggplot2::aes(x=.data[[configuracion$tiempo]], y=.data[[configuracion$resultado]], group=.data[[configuracion$id]])
  p <- ggplot2::ggplot(b, aes_base) +
    ggplot2::geom_line(alpha=.28, color="#D7E7EE", linewidth=.45) +
    ggplot2::geom_point(alpha=.22, color="#BFD7E2", size=1.25)
  if (nzchar(configuracion$grupo)) {
    g <- as.factor(b[[configuracion$grupo]])
    ngrp <- nlevels(droplevels(g))
    p <- p +
      ggplot2::stat_summary(ggplot2::aes(group=.data[[configuracion$grupo]], linetype=.data[[configuracion$grupo]], color=.data[[configuracion$grupo]]), fun=mean, geom="line", linewidth=1.25) +
      escala_color_series_allqu(max(3L, ngrp))
    if (ngrp <= 3L) {
      temp <- data.frame(tiempo=b[[configuracion$tiempo]], grupo=g, valor=b[[configuracion$resultado]])
      resumen <- stats::aggregate(valor ~ tiempo + grupo, data=temp, FUN=function(x) mean(x, na.rm=TRUE))
      ultimo <- tail(unique(resumen$tiempo), 1)
      etiquetas <- resumen[resumen$tiempo == ultimo, , drop=FALSE]
      p <- p +
        ggplot2::geom_text(data=etiquetas, ggplot2::aes(x=tiempo, y=valor, label=grupo, color=grupo), inherit.aes=FALSE, hjust=-.12, fontface="bold", size=3.7, show.legend=FALSE, check_overlap=TRUE) +
        ggplot2::coord_cartesian(clip="off") +
        ggplot2::theme(legend.position="none", plot.margin=ggplot2::margin(22,72,22,22))
    }
  } else {
    p <- p + ggplot2::stat_summary(ggplot2::aes(group=1), fun=mean, geom="line", linewidth=1.35, color="#203F59")
  }
  p + ggplot2::labs(title="Trayectorias individuales y promedio", subtitle="Las líneas claras muestran el contexto individual; la línea destacada resume la trayectoria promedio", x=configuracion$tiempo, y=configuracion$resultado) + tema_hatun_grafico()
}

hatun_qq_longitudinal <- function(r) {
  qq_residuos_hatun(stats::residuals(r$modelo), "Q-Q de residuos del modelo longitudinal")
}

hatun_word_longitudinal <- function(file, r) {
  hatun_exportar_word(r$tabla, file, "Análisis longitudinal",
                      referencias = c("mixed_lme4", "lmertest"), paquetes = c("lme4", "lmerTest"))
}

hatun_referencia_longitudinal <- function(r) {
  residuos <- stats::residuals(r$modelo)
  list(coeficientes = r$tabla, n = stats::nobs(r$modelo),
       varianzas = as.data.frame(lme4::VarCorr(r$modelo)),
       log_verosimilitud = as.numeric(stats::logLik(r$modelo)),
       predichos = stats::fitted(r$modelo), residuos = residuos,
       asimetria = asimetria_hatun(residuos), curtosis = curtosis_hatun(residuos),
       convergencia = r$modelo@optinfo$conv$lme4$messages, singular = lme4::isSingular(r$modelo))
}
