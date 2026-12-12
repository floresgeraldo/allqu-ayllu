# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Cálculo y salidas de asociaciones compartidos con el proyecto descargable.
allqu_calcular_asociacion <- function(datos, configuracion, validar = function(ok, mensaje) {
  if (!isTRUE(ok)) stop(mensaje, call. = FALSE)
}) {
  a <- as.factor(datos[[configuracion$filas]])
  b <- as.factor(datos[[configuracion$columnas]])
  ok <- complete.cases(a, b)
  a <- droplevels(a[ok]); b <- droplevels(b[ok])
  tab <- table(a, b)

  validar(sum(tab) >= 10, "Se necesitan al menos 10 casos completos.")
  validar(nrow(tab) >= 2 && ncol(tab) >= 2, "Cada variable necesita al menos dos categorías con casos.")

  chi <- suppressWarnings(chisq.test(tab, correct = FALSE))
  esperadas <- chi$expected
  proporcion_menor_5 <- mean(esperadas < 5)
  alguna_menor_1 <- any(esperadas < 1)

  usar_fisher <- alguna_menor_1 || proporcion_menor_5 > .20
  fisher <- NULL

  if (usar_fisher) {
    fisher <- tryCatch(
      if (length(tab) > 4L) {
        withr::with_seed(configuracion$semilla, stats::fisher.test(tab, simulate.p.value = TRUE, B = 20000),
                         .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion",
                         .rng_sample_kind = "Rejection")
      } else stats::fisher.test(tab),
      error = function(e) NULL
    )
  }

  n <- sum(tab)
  k <- min(nrow(tab) - 1, ncol(tab) - 1)
  v <- sqrt(unname(chi$statistic) / (n * k))

  residuos <- chi$stdres

  list(
    tab = tab,
    chi = chi,
    fisher = fisher,
    usar_fisher = usar_fisher,
    prop_menor_5 = proporcion_menor_5,
    alguna_menor_1 = alguna_menor_1,
    v = v,
    residuos = residuos,
    n = n,
    nombre_filas = configuracion$nombre_filas,
    nombre_columnas = configuracion$nombre_columnas
  )
}

allqu_referencia_asociacion <- function(r) {
  r[c("tab", "chi", "fisher", "usar_fisher", "prop_menor_5", "alguna_menor_1", "v", "residuos", "n")]
}

allqu_prueba_asociacion <- function(r) {
  if (r$usar_fisher && !is.null(r$fisher)) {
    list(
      nombre = "Prueba exacta de Fisher",
      estadistico = NA_real_,
      gl = NA_real_,
      p = r$fisher$p.value
    )
  } else {
    list(
      nombre = "χ² de independencia",
      estadistico = unname(r$chi$statistic),
      gl = unname(r$chi$parameter),
      p = r$chi$p.value
    )
  }
}

allqu_tabla_asociacion <- function(r) {
  p <- allqu_prueba_asociacion(r)
  data.frame(
    Asociación = paste(r$nombre_filas, "×", r$nombre_columnas),
    Prueba = p$nombre,
    N = sum(r$tab),
    Estadístico = ifelse(is.na(p$estadistico), "", allqu_num_apa(p$estadistico, 2)),
    gl = ifelse(is.na(p$gl), "", round(p$gl, 0)),
    p = formatear_p_tabla(p$p),
    V = allqu_num_apa(r$v, 2, sin_cero = TRUE),
    check.names = FALSE
  )
}

# v1.2.0: barras de porcentajes por fila en lugar del mosaico (rótulos
# legibles, porcentajes visibles y leyenda). Misma función en la app y en R.
allqu_mosaico_asociacion <- function(r, imprimir = TRUE) {
  tab <- as.table(r$tab)
  df <- as.data.frame(tab, stringsAsFactors = FALSE)
  names(df) <- c("fila", "columna", "n")
  totales <- stats::aggregate(n ~ fila, data = df, FUN = sum)
  df$pct <- 100 * df$n / totales$n[match(df$fila, totales$fila)]
  df$fila <- factor(df$fila, levels = rownames(tab))
  df$columna <- factor(df$columna, levels = colnames(tab))
  colores <- rep(c("#315C7D", "#20B89A", "#8FB3C9", "#C58A16", "#5E6F7B", "#9BD8CB"), length.out = nlevels(df$columna))
  g <- ggplot2::ggplot(df, ggplot2::aes(x = fila, y = pct, fill = columna)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = .8), width = .75, color = "white") +
    ggplot2::geom_text(ggplot2::aes(label = paste0(formatC(pct, format = "f", digits = 1), " %")),
                       position = ggplot2::position_dodge(width = .8), vjust = -.4, size = 4.4, color = "#203F59") +
    ggplot2::scale_fill_manual(values = colores, name = r$nombre_columnas) +
    ggplot2::scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25),
                                labels = function(x) paste0(x, " %"), expand = c(0, 0)) +
    ggplot2::labs(title = paste("Asociación entre", r$nombre_filas, "y", r$nombre_columnas),
                  subtitle = paste0("Porcentaje de cada categoría de ", r$nombre_columnas, " dentro de cada ", r$nombre_filas),
                  x = r$nombre_filas, y = "Porcentaje dentro de la fila") +
    tema_allqu_grafico() +
    ggplot2::theme(legend.position = "bottom")
  if (isTRUE(imprimir)) print(g)
  invisible(g)
}

allqu_word_asociacion <- function(file, r) {
  exportar_tabla_word(tabla = allqu_tabla_asociacion(r), titulo = paste("Asociación entre", r$nombre_filas, "y", r$nombre_columnas),
                      nota = "V = V de Cramér, que expresa la magnitud de la asociación; gl = grados de libertad.", archivo = file,
                      referencias = c("chi_square", "cramer_v", if (isTRUE(r$usar_fisher)) "fisher_exact"))
}

allqu_png_asociacion <- function(file, r) {
  ragg::agg_png(file, width = 3000, height = 2000, units = "px", res = 300, background = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(allqu_figura_publicable(allqu_mosaico_asociacion(r, imprimir = FALSE)))
}
