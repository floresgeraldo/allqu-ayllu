# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Perfiles y salidas compartidos por Hatun y el proyecto descargable.
hatun_calcular_perfiles <- function(d, configuracion, validar = function(...) {
  errores <- unlist(list(...))
  if (length(errores)) stop(paste(errores, collapse = "\n"), call. = FALSE)
}) {
  condicion <- function(ok, mensaje) if (!isTRUE(ok)) mensaje
  validar(condicion(requireNamespace("mclust", quietly = TRUE), "Instale el paquete mclust."))
  vars <- configuracion$indicadores
  validar(condicion(length(vars) >= 2, "Seleccione al menos dos indicadores."))
  validar(condicion(configuracion$min_k <= configuracion$max_k, "El mínimo no puede ser mayor que el máximo."))
  x0 <- d[, vars, drop = FALSE]
  idx_completos <- which(stats::complete.cases(x0))
  x <- x0[idx_completos, , drop = FALSE]
  validar(condicion(nrow(x) >= 100, "La versión inicial requiere al menos 100 casos completos para explorar perfiles."))
  validar(condicion(all(vapply(x, function(z) stats::sd(z) > 0, logical(1))), "Todos los indicadores deben presentar variabilidad."))
  x_modelo <- if (isTRUE(configuracion$estandarizar)) scale(x) else as.matrix(x)
  # mclust::Mclust() evalúa internamente una llamada a mclustBIC() en
  # el entorno llamador. La referencia local evita depender de library(mclust).
  mclustBIC <- getExportedValue("mclust", "mclustBIC")
  ajustes_obj <- withr::with_seed(configuracion$semilla, lapply(seq.int(configuracion$min_k, configuracion$max_k), function(k) {
    bic <- mclustBIC(x_modelo, G = k, modelNames = c("EEI", "VVV"), verbose = FALSE)
    fit <- mclust::Mclust(x_modelo, x = bic, verbose = FALSE)
    probs <- fit$z
    ent <- if (is.null(probs)) NA_real_ else 1 + sum(probs * log(pmax(probs, 1e-12))) / (nrow(probs) * log(k))
    clases <- table(fit$classification)
    fila <- data.frame(k = k, Modelo = fit$modelName, logLik = as.numeric(fit$loglik), AIC = -2 * fit$loglik + 2 * fit$df, BIC = fit$bic * -1, ICL = mclust::icl(fit), Entropia = ent, Perfil_minimo = min(clases), Porcentaje_minimo = 100 * min(clases) / sum(clases), stringsAsFactors = FALSE)
    list(fila = fila, fit = fit, bic = bic)
  }), .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection")
  comp <- do.call(rbind, lapply(ajustes_obj, `[[`, "fila"))
  mejor_idx <- which.min(comp$BIC)
  mejor_k <- comp$k[mejor_idx]
  mejor <- ajustes_obj[[mejor_idx]]$fit
  clase <- factor(mejor$classification)
  perfiles <- aggregate(x, list(Perfil = clase), mean)

  # v1.0.25: aprovechar las probabilidades posteriores que mclust ya calcula.
  # No cambia el modelo ni la regla de selección; solo hace visible la calidad
  # de la clasificación caso a caso y por perfil.
  probs <- mejor$z
  prob_max <- if (is.null(probs)) rep(NA_real_, nrow(x)) else apply(probs, 1, max)
  incertidumbre <- if (is.null(probs)) rep(NA_real_, nrow(x)) else 1 - prob_max
  resumen_clase <- data.frame(
    Perfil = levels(clase),
    N = as.integer(table(clase)),
    Porcentaje = 100 * as.integer(table(clase)) / length(clase),
    Prob_media_asignacion = vapply(levels(clase), function(g) mean(prob_max[clase == g], na.rm = TRUE), numeric(1)),
    Incertidumbre_media = vapply(levels(clase), function(g) mean(incertidumbre[clase == g], na.rm = TRUE), numeric(1)),
    stringsAsFactors = FALSE
  )
  list(comparacion = comp, mejor = mejor, mejor_k = mejor_k, x = x, perfiles = perfiles, clase = clase, vars = vars, idx_completos = idx_completos, base_original = d,
       prob_max = prob_max, incertidumbre = incertidumbre, resumen_clase = resumen_clase,
       min_k = configuracion$min_k, max_k = configuracion$max_k, estandarizar = isTRUE(configuracion$estandarizar))
}

hatun_figura_perfiles <- function(r) {
  largo <- tidyr::pivot_longer(r$perfiles, -Perfil, names_to = "Indicador", values_to = "Media")
  nper <- length(unique(largo$Perfil))
  p <- ggplot2::ggplot(largo, ggplot2::aes(Indicador, Media, group = Perfil, linetype = Perfil, color = Perfil)) +
    ggplot2::geom_line(linewidth = 1.0) +
    ggplot2::geom_point(size = 2.1) +
    escala_color_series_allqu(max(3L, nper)) +
    ggplot2::labs(title = paste("Solución de", r$mejor_k, "perfiles"), subtitle = "Observe la forma general, la separación y el sentido sustantivo de cada configuración", x = NULL, y = "Media del indicador") +
    tema_hatun_grafico() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 25, hjust = 1))
  if (nper <= 3L) {
    ultimo <- tail(unique(largo$Indicador), 1)
    etiquetas <- largo[largo$Indicador == ultimo, , drop = FALSE]
    p <- p +
      ggplot2::geom_text(data = etiquetas, ggplot2::aes(label = Perfil), hjust = -.45, fontface = "bold", size = 3.8, show.legend = FALSE, check_overlap = TRUE) +
      ggplot2::scale_x_discrete(expand = ggplot2::expansion(add = c(.35, 1.45))) +
      ggplot2::coord_cartesian(clip = "off") +
      ggplot2::theme(legend.position = "none", plot.margin = ggplot2::margin(22, 72, 22, 22))
  }
  p
}

hatun_bic_perfiles <- function(r) {
  ggplot2::ggplot(r$comparacion, ggplot2::aes(x=k, y=BIC)) +
    ggplot2::geom_line(linewidth=1.1,color="#203F59") + ggplot2::geom_point(size=2.8,color="#20B89A") +
    ggplot2::geom_point(data=r$comparacion[r$comparacion$k==r$mejor_k,,drop=FALSE],size=4,shape=21,fill="#BFD7E2",color="#203F59") +
    ggplot2::labs(title="Comparación de soluciones por BIC",subtitle="En esta implementación se selecciona el menor BIC entre las soluciones evaluadas",x="Número de perfiles",y="BIC") +
    ggplot2::scale_x_continuous(breaks = sort(unique(r$comparacion$k))) +  # v1.2.0: solo enteros
    tema_hatun_grafico()
}

hatun_word_perfiles <- function(file, r) {
  hatun_exportar_word(r$comparacion, file, "Perfiles", referencias = "mclust", paquetes = "mclust")
}

hatun_referencia_perfiles <- function(r) {
  list(comparacion = r$comparacion, perfiles = r$perfiles, mejor_k = r$mejor_k,
       clasificacion = r$clase, probabilidades = r$mejor$z, incertidumbre = r$incertidumbre,
       tamanos = r$resumen_clase, modelo = r$mejor$modelName)
}
