# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Cálculos y salidas compartidos de mediación y moderación.
hatun_calcular_mecanismos <- function(d, configuracion, validar = function(...) {
  errores <- unlist(list(...))
  if (length(errores)) stop(paste(errores, collapse = "\n"), call. = FALSE)
}) {
  condicion <- function(ok, mensaje) if (!isTRUE(ok)) mensaje
  v <- configuracion
  validar(condicion(nzchar(v$x) && nzchar(v$m) && nzchar(v$y), "Seleccione X, M/W y Y."))
  validar(condicion(length(unique(c(v$x, v$m, v$y))) == 3, "Seleccione tres variables distintas."))
  base <- d[, c(v$x, v$m, v$y), drop = FALSE]
  base <- base[stats::complete.cases(base), , drop = FALSE]
  validar(condicion(nrow(base) >= 50, "La versión inicial requiere al menos 50 casos completos."))
  names(base) <- c("X", "M", "Y")
  tipo <- v$tipo
  if (identical(tipo, "mediacion")) {
    ma <- stats::lm(M ~ X, data = base)
    mb <- stats::lm(Y ~ X + M, data = base)
    total <- stats::lm(Y ~ X, data = base)
    a <- coef(ma)["X"]; b <- coef(mb)["M"]; directo <- coef(mb)["X"]; total_c <- coef(total)["X"]
    boots <- withr::with_seed(v$semilla, replicate(v$boot, {
      idx <- sample.int(nrow(base), replace = TRUE)
      z <- base[idx, , drop = FALSE]
      coef(stats::lm(M ~ X, data = z))["X"] * coef(stats::lm(Y ~ X + M, data = z))["M"]
    }), .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection")
    ic <- stats::quantile(boots, c(.025, .975), na.rm = TRUE)
    tab <- data.frame(Efecto = c("a: X → M", "b: M → Y controlando X", "Directo: X → Y controlando M", "Indirecto: a × b", "Total: X → Y"), B = c(a, b, directo, a * b, total_c), `IC 95% inferior` = c(confint(ma)["X",1], confint(mb)["M",1], confint(mb)["X",1], ic[1], confint(total)["X",1]), `IC 95% superior` = c(confint(ma)["X",2], confint(mb)["M",2], confint(mb)["X",2], ic[2], confint(total)["X",2]), check.names = FALSE)
    list(tipo = "mediacion", base = base, ma = ma, mb = mb, total = total, indirecto = a*b, ic = ic, tabla = tab, boots = boots,
         x_var=v$x, m_var=v$m, y_var=v$y,
         x_label=v$x_label, m_label=v$m_label, y_label=v$y_label, boot=v$boot)
  } else {
    base$Xc <- as.numeric(scale(base$X, scale = FALSE))
    base$Mc <- as.numeric(scale(base$M, scale = FALSE))
    modelo <- stats::lm(Y ~ Xc * Mc, data = base)
    co <- summary(modelo)$coefficients
    sd_m <- stats::sd(base$Mc)
    niveles <- c(-sd_m, 0, sd_m)
    pendientes <- data.frame(Nivel = c("Bajo (-1 DE)", "Promedio", "Alto (+1 DE)"), Moderador = niveles, Pendiente = co["Xc","Estimate"] + niveles * co["Xc:Mc","Estimate"])
    tab <- data.frame(Termino = rownames(co), B = co[,1], EE = co[,2], t = co[,3], p = co[,4], row.names = NULL, check.names = FALSE)
    list(tipo = "moderacion", base = base, modelo = modelo, tabla = tab, pendientes = pendientes,
         x_var=v$x, m_var=v$m, y_var=v$y,
         x_label=v$x_label, m_label=v$m_label, y_label=v$y_label)
  }
}

hatun_figura_mecanismos <- function(r) {
  if (r$tipo == "mediacion") {
    a <- stats::coef(r$ma)["X"]; b <- stats::coef(r$mb)["M"]; directo <- stats::coef(r$mb)["X"]
    fmt_coef <- function(x) { z <- sprintf("%.2f", x); z <- sub("^0\\.", ".", z); sub("^-0\\.", "-.", z) }
    df0 <- data.frame(x=0, y=0)
    ggplot2::ggplot(df0) +
      ggplot2::annotate("rect", xmin=.6, xmax=2.8, ymin=3.3, ymax=4.3, fill="#BFD7E2", colour="#6FA0B8", linewidth=.8) +
      ggplot2::annotate("rect", xmin=7.2, xmax=9.4, ymin=3.3, ymax=4.3, fill="#BFD7E2", colour="#6FA0B8", linewidth=.8) +
      ggplot2::annotate("rect", xmin=3.9, xmax=6.1, ymin=1.1, ymax=2.1, fill="#BFD7E2", colour="#6FA0B8", linewidth=.8) +
      ggplot2::annotate("segment", x=2.85, y=3.8, xend=7.1, yend=3.8, linewidth=.8, colour="#20B89A", arrow=grid::arrow(length=grid::unit(.28,"cm"), type="closed")) +
      ggplot2::annotate("segment", x=2.55, y=3.25, xend=4.05, yend=2.15, linewidth=.8, colour="#20B89A", arrow=grid::arrow(length=grid::unit(.28,"cm"), type="closed")) +
      ggplot2::annotate("segment", x=5.95, y=2.15, xend=7.45, yend=3.25, linewidth=.8, colour="#20B89A", arrow=grid::arrow(length=grid::unit(.28,"cm"), type="closed")) +
      ggplot2::annotate("text", x=1.7, y=3.8, label=paste0(r$x_label,"\n(X)"), fontface="bold", size=5, colour="#203F59") +
      ggplot2::annotate("text", x=8.3, y=3.8, label=paste0(r$y_label,"\n(Y)"), fontface="bold", size=5, colour="#203F59") +
      ggplot2::annotate("text", x=5.0, y=1.6, label=paste0(r$m_label,"\n(M)"), fontface="bold", size=5, colour="#203F59") +
      ggplot2::annotate("label", x=5.0, y=4.2, label=paste0("c′ = ", fmt_coef(directo)), fontface="bold", size=4.6, colour="#203F59", fill="white", linewidth=0) +
      ggplot2::annotate("label", x=2.65, y=2.6, label=paste0("a = ", fmt_coef(a)), fontface="bold", size=4.6, colour="#203F59", fill="white", linewidth=0) +
      ggplot2::annotate("label", x=7.35, y=2.6, label=paste0("b = ", fmt_coef(b)), fontface="bold", size=4.6, colour="#203F59", fill="white", linewidth=0) +
      ggplot2::annotate("text", x=5.0, y=.45, label=paste0("Efecto indirecto: B = ", fmt_coef(r$indirecto), "; IC 95 % [", fmt_coef(r$ic[1]), ", ", fmt_coef(r$ic[2]), "]"), fontface="bold", size=4.4, colour="#147D6B") +
      ggplot2::coord_cartesian(xlim=c(0,10), ylim=c(0,5), clip="off") +
      ggplot2::labs(title="Modelo de mediación", subtitle=paste(r$x_label,"→",r$m_label,"→",r$y_label)) +
      ggplot2::theme_void() + ggplot2::theme(plot.title=ggplot2::element_text(face="bold", hjust=.5, size=15), plot.subtitle=ggplot2::element_text(hjust=.5, size=11), plot.margin=ggplot2::margin(15,20,15,20))
  } else {
    mvals <- c(mean(r$base$Mc) - sd(r$base$Mc), mean(r$base$Mc), mean(r$base$Mc) + sd(r$base$Mc))
    rango <- seq(min(r$base$Xc), max(r$base$Xc), length.out = 80)
    grid <- expand.grid(Xc = rango, Mc = mvals)
    grid$Y <- predict(r$modelo, newdata = grid)
    grid$Nivel <- factor(grid$Mc, labels = c("Bajo", "Promedio", "Alto"))
    ggplot2::ggplot(grid, ggplot2::aes(Xc, Y, linetype = Nivel, color = Nivel)) + ggplot2::geom_line(linewidth = 1) + escala_color_series_allqu() + ggplot2::labs(title = "Relación predicha según el moderador", subtitle = "Líneas con pendientes distintas indican que la relación cambia según el nivel del moderador", x = r$x_label, y = r$y_label) + tema_hatun_grafico()
  }
}

hatun_bootstrap_mecanismos <- function(r) {
  dens <- data.frame(Indirecto = r$boots)
  ggplot2::ggplot(dens, ggplot2::aes(Indirecto)) +
    ggplot2::geom_histogram(bins=30, fill="#BFD7E2", color="#6FA0B8", linewidth=.35) + ggplot2::geom_vline(xintercept=0, linetype=2, color="#20B89A") +
    ggplot2::labs(title="Distribución bootstrap del efecto indirecto", subtitle="La posición del intervalo respecto de cero orienta la lectura del efecto indirecto", x="a × b", y="Frecuencia") +
    tema_hatun_grafico()
}

hatun_qq_mecanismos <- function(file, r, cual) {
  modelos <- list(a = r$ma, b = r$mb, total = r$total, mod = r$modelo)
  titulos <- c(a = "Q-Q: ruta a (M ~ X)", b = "Q-Q: modelo de Y (Y ~ X + M)",
               total = "Q-Q: efecto total (Y ~ X)", mod = "Q-Q de residuos del modelo de moderación")
  p <- qq_residuos_hatun(stats::residuals(modelos[[cual]]), titulos[[cual]])
  if (cual == "mod") allqu_guardar_png_r(file, p, 8, 5.5)
  else allqu_guardar_png_r(file, p, 7, 5)
}

hatun_referencia_mecanismos <- function(r) {
  modelos <- if (r$tipo == "mediacion") list(a = r$ma, b = r$mb, total = r$total) else list(mod = r$modelo)
  diagnosticos <- lapply(modelos, function(m) {
    res <- stats::residuals(m)
    ajustados <- stats::fitted(m)
    list(coeficientes = summary(m)$coefficients, residuos = res, ajustados = ajustados,
         asimetria = asimetria_hatun(res), curtosis = curtosis_hatun(res),
         variabilidad = suppressWarnings(stats::cor(abs(res), ajustados)))
  })
  list(tabla = r$tabla, n = nrow(r$base), diagnosticos = diagnosticos,
       indirecto = r$indirecto, intervalo = r$ic, remuestras = r$boots, pendientes = r$pendientes)
}

hatun_word_mecanismos <- function(file, r) {
  hatun_exportar_word(r$tabla, file, "Mecanismos y condiciones",
                      referencias = if (r$tipo == "mediacion") c("mediation", "bootstrap") else "moderation")
}
