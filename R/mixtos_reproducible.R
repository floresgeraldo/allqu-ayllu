# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Ajuste y salidas compartidas del análisis de modelos mixtos.
hatun_calcular_mixtos <- function(d, configuracion, validar = function(...) {
  errores <- unlist(list(...))
  if (length(errores)) stop(paste(errores, collapse = "\n"), call. = FALSE)
}) {
  condicion <- function(ok, mensaje) if (!isTRUE(ok)) mensaje
  validar(condicion(nzchar(configuracion$resultado %||% "") && nzchar(configuracion$participante %||% ""), "Seleccione un resultado y el identificador del participante."))
  validar(condicion(requireNamespace("lme4", quietly = TRUE) && requireNamespace("lmerTest", quietly = TRUE), "Instale los paquetes lme4 y lmerTest."))
  fijos <- configuracion$fijos %||% character(0)
  validar(condicion(length(fijos) >= 1, "Seleccione al menos una variable explicativa."))
  validar(condicion(!nzchar(configuracion$pendiente %||% "") || configuracion$pendiente %in% fijos, "La pendiente aleatoria debe corresponder a un efecto fijo seleccionado."))
  agrupadores <- c(configuracion$participante, configuracion$grupo, configuracion$item); agrupadores <- agrupadores[nzchar(agrupadores)]
  validar(condicion(length(unique(agrupadores)) == length(agrupadores), "Participante, grupo e ítem/estímulo deben ser variables distintas."))
  vars <- unique(c(configuracion$resultado, configuracion$participante, fijos, configuracion$grupo, configuracion$item))
  vars <- vars[nzchar(vars)]
  base <- d[, vars, drop = FALSE]
  base <- base[stats::complete.cases(base), , drop = FALSE]
  validar(condicion(nrow(base) >= 20, "El modelo conserva menos de 20 observaciones completas."))
  base[[configuracion$participante]] <- factor(base[[configuracion$participante]])
  if (nzchar(configuracion$grupo)) base[[configuracion$grupo]] <- factor(base[[configuracion$grupo]])
  if (nzchar(configuracion$item)) base[[configuracion$item]] <- factor(base[[configuracion$item]])
  aleatorios <- character(0)
  if (nzchar(configuracion$pendiente) && configuracion$pendiente %in% fijos) {
    aleatorios <- c(aleatorios, paste0("(1 + `", configuracion$pendiente, "` | `", configuracion$participante, "`)"))
  } else {
    aleatorios <- c(aleatorios, paste0("(1 | `", configuracion$participante, "`)"))
  }
  if (nzchar(configuracion$grupo) && configuracion$grupo != configuracion$participante) aleatorios <- c(aleatorios, paste0("(1 | `", configuracion$grupo, "`)"))
  if (nzchar(configuracion$item) && configuracion$item != configuracion$participante) aleatorios <- c(aleatorios, paste0("(1 | `", configuracion$item, "`)"))
  fijo_txt <- paste(sprintf("`%s`", fijos), collapse = " + ")
  form <- stats::as.formula(paste0("`", configuracion$resultado, "` ~ ", fijo_txt, " + ", paste(aleatorios, collapse = " + ")))
  modelo <- lmerTest::lmer(form, data = base, REML = TRUE, control = lme4::lmerControl(optimizer = "bobyqa"))
  residuos <- stats::residuals(modelo)
  ajustados <- stats::fitted(modelo)
  fijo <- as.data.frame(summary(modelo)$coefficients)
  fijo$Termino <- rownames(fijo); rownames(fijo) <- NULL
  names(fijo)[1:5] <- c("B", "EE", "gl", "t", "p")
  fijo <- fijo[, c("Termino", "B", "EE", "gl", "t", "p")]
  vc <- as.data.frame(lme4::VarCorr(modelo))
  list(base = base, modelo = modelo, formula = form, residuos = residuos, ajustados = ajustados, fijo = fijo, vc = vc)
}

hatun_figura_mixtos <- function(r) {
  ggplot2::ggplot(data.frame(Ajustado = r$ajustados, Residuo = r$residuos), ggplot2::aes(Ajustado, Residuo)) +
    ggplot2::geom_point(alpha = .52, color="#6FA0B8") + ggplot2::geom_hline(yintercept = 0, linetype = 2, color="#203F59") +
    ggplot2::labs(title = "Residuos frente a valores ajustados", subtitle = "Se espera una nube sin forma sistemática y con dispersión aproximadamente constante", x = "Valor ajustado", y = "Residuo") +
    tema_hatun_grafico()
}

hatun_qq_mixtos <- function(r) {
  qq_residuos_hatun(r$residuos, "Q-Q de residuos del modelo mixto")
}

hatun_word_mixtos <- function(file, r) {
  hatun_exportar_word(r$fijo, file, "Modelo mixto",
                      referencias = c("mixed_lme4", "lmertest"), paquetes = c("lme4", "lmerTest"))
}

hatun_referencia_mixtos <- function(r) {
  list(coeficientes = r$fijo, n = stats::nobs(r$modelo), varianzas = r$vc,
       log_verosimilitud = as.numeric(stats::logLik(r$modelo)),
       ajustados = r$ajustados, residuos = r$residuos,
       asimetria = asimetria_hatun(r$residuos), curtosis = curtosis_hatun(r$residuos),
       convergencia = r$modelo@optinfo$conv$lme4$messages, singular = lme4::isSingular(r$modelo))
}
