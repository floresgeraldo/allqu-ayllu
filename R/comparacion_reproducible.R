# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Pruebas y salidas compartidas por Allqu y el guion de comparación.
allqu_cmp_normalidad_vector <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3 || length(unique(x)) < 2) {
    return(list(ok = FALSE, p = NA_real_, skew = NA_real_, kurtosis = NA_real_))
  }
  normalidad_simple(x)
}

allqu_cmp_prueba_brown_forsythe <- function(y, g) {
  med <- ave(y, g, FUN = median)
  z <- abs(y - med)
  ajuste <- stats::lm(z ~ g)
  tabla <- stats::anova(ajuste)
  list(
    estadistico = unname(tabla$`F value`[1]),
    gl1 = unname(tabla$Df[1]),
    gl2 = unname(tabla$Df[2]),
    p = unname(tabla$`Pr(>F)`[1])
  )
}

allqu_cmp_d_independiente <- function(y, g) {
  niveles <- levels(g)
  x1 <- y[g == niveles[1]]
  x2 <- y[g == niveles[2]]
  n1 <- length(x1); n2 <- length(x2)
  sp <- sqrt(((n1 - 1) * var(x1) + (n2 - 1) * var(x2)) / (n1 + n2 - 2))
  if (!is.finite(sp) || sp == 0) return(NA_real_)
  (mean(x2) - mean(x1)) / sp
}

allqu_cmp_d_pareada <- function(x1, x2) {
  dif <- x2 - x1
  if (sd(dif) == 0) return(NA_real_)
  mean(dif) / sd(dif)
}

allqu_cmp_r_desde_p <- function(p, n, signo = 1) {
  if (!is.finite(p) || p <= 0 || p >= 1 || n <= 0) return(NA_real_)
  signo * abs(qnorm(p / 2)) / sqrt(n)
}

allqu_cmp_anova_rm_manual <- function(mat) {
  n <- nrow(mat)
  k <- ncol(mat)
  media_general <- mean(mat)
  medias_sujeto <- rowMeans(mat)
  medias_momento <- colMeans(mat)

  ss_total <- sum((mat - media_general)^2)
  ss_sujeto <- k * sum((medias_sujeto - media_general)^2)
  ss_momento <- n * sum((medias_momento - media_general)^2)
  ss_error <- ss_total - ss_sujeto - ss_momento

  gl_momento <- k - 1
  gl_error <- (n - 1) * (k - 1)
  f <- (ss_momento / gl_momento) / (ss_error / gl_error)

  s <- stats::cov(mat)
  cmat <- diag(k) - matrix(1 / k, k, k)
  sc <- cmat %*% s %*% cmat
  tr1 <- sum(diag(sc))
  tr2 <- sum(diag(sc %*% sc))
  epsilon_gg <- if (tr2 > 0) (tr1^2) / ((k - 1) * tr2) else 1
  epsilon_gg <- max(1 / (k - 1), min(1, epsilon_gg))

  gl1_gg <- epsilon_gg * gl_momento
  gl2_gg <- epsilon_gg * gl_error
  p_gg <- stats::pf(f, gl1_gg, gl2_gg, lower.tail = FALSE)
  eta_p <- ss_momento / (ss_momento + ss_error)

  list(
    F = f,
    gl1 = gl_momento,
    gl2 = gl_error,
    epsilon_gg = epsilon_gg,
    gl1_gg = gl1_gg,
    gl2_gg = gl2_gg,
    p = p_gg,
    eta_p = eta_p
  )
}

allqu_cmp_extraer_anova_mixta <- function(modelo) {
  sm <- summary(modelo)
  buscar_fila <- function(nombre_estrato, termino) {
    estrato <- sm[[nombre_estrato]]
    if (is.null(estrato) || length(estrato) == 0) return(NULL)
    tab <- as.data.frame(estrato[[1]])
    rn <- trimws(rownames(tab))
    i <- match(termino, rn)
    if (is.na(i)) return(NULL)
    data.frame(
      Efecto = termino,
      F = unname(tab$`F value`[i]),
      gl1 = unname(tab$Df[i]),
      gl2 = unname(tab$Df[nrow(tab)]),
      p = unname(tab$`Pr(>F)`[i]),
      stringsAsFactors = FALSE
    )
  }
  filas <- list(
    buscar_fila("Error: sujeto", "grupo"),
    buscar_fila("Error: sujeto:momento", "momento"),
    buscar_fila("Error: sujeto:momento", "grupo:momento")
  )
  filas <- filas[!vapply(filas, is.null, logical(1))]
  if (length(filas) == 0) return(data.frame())
  do.call(rbind, filas)
}

allqu_cmp_resumen_independiente <- function(y, g) {
  do.call(
    rbind,
    lapply(levels(g), function(nivel) {
      z <- y[g == nivel]
      data.frame(
        Grupo = nivel,
        n = length(z),
        M = mean(z),
        DE = sd(z),
        Mediana = median(z),
        RIC = IQR(z),
        stringsAsFactors = FALSE
      )
    })
  )
}

allqu_cmp_resumen_relacionado <- function(mat, nombres) {
  data.frame(
    Medicion = nombres,
    n = nrow(mat),
    M = colMeans(mat),
    DE = apply(mat, 2, sd),
    Mediana = apply(mat, 2, median),
    RIC = apply(mat, 2, IQR),
    stringsAsFactors = FALSE
  )
}
allqu_cmp_ic_d_independiente <- function(d, n1, n2) {
  if (!is.finite(d) || n1 < 2 || n2 < 2) return(c(NA_real_, NA_real_))
  se <- sqrt((n1+n2)/(n1*n2) + d^2/(2*(n1+n2-2)))
  d + c(-1,1) * 1.96 * se
}
allqu_cmp_ic_d_pareada <- function(d, n) {
  if (!is.finite(d) || n < 3) return(c(NA_real_, NA_real_))
  se <- sqrt(1/n + d^2/(2*n))
  d + c(-1,1) * 1.96 * se
}
allqu_cmp_ic_r_fisher <- function(r, n) {
  if (!is.finite(r) || n <= 3 || abs(r) >= 1) return(c(NA_real_, NA_real_))
  z <- atanh(r); se <- 1/sqrt(n-3); tanh(z + c(-1,1) * 1.96 * se)
}

allqu_calcular_comparacion <- function(datos, configuracion, validar = function(...) {
  errores <- unlist(list(...))
  if (length(errores)) stop(paste(errores, collapse = "\n"), call. = FALSE)
}) {
  condicion <- function(ok, mensaje) if (!isTRUE(ok)) mensaje
  if (identical(configuracion$tipo, "independientes")) {


    y <- convertir_numerica(datos[[configuracion$variable]])
    g <- convertir_factor(datos[[configuracion$grupo]])

    completos <- complete.cases(y, g) & is.finite(y)
    y <- y[completos]
    g <- droplevels(g[completos])
    k <- nlevels(g)

    validar(
      condicion(length(y) >= 6, "Se necesitan al menos seis casos válidos."),
      condicion(k >= 2, "Se necesitan al menos dos grupos."),
      condicion(k <= 8, "Esta ruta admite hasta ocho grupos."),
      condicion(all(table(g) >= 2), "Cada grupo debe tener al menos dos casos.")
    )

    normas <- lapply(split(y, g), allqu_cmp_normalidad_vector)
    normalidad_ok <- all(vapply(normas, function(z) z$ok, logical(1)))
    bf <- allqu_cmp_prueba_brown_forsythe(y, g)
    varianzas_ok <- is.finite(bf$p) && bf$p >= .05
    resumen <- allqu_cmp_resumen_independiente(y, g)

    pruebas <- list()

    if (k == 2) {
      pruebas$student <- t.test(y ~ g, var.equal = TRUE)
      pruebas$welch <- t.test(y ~ g, var.equal = FALSE)
      pruebas$mann <- suppressWarnings(wilcox.test(y ~ g, exact = FALSE))

      # v1.1.0: la normalidad no determina automáticamente una prueba por rangos.
      # Para comparación de medias, la sugerencia distingue Student/Welch por heterogeneidad;
      # Mann-Whitney queda disponible cuando la pregunta o el nivel de medición justifican rangos.
      recomendada <- if (varianzas_ok) "student" else "welch"

      opciones <- c(
        "t de Student" = "student",
        "t de Welch" = "welch",
        "U de Mann-Whitney" = "mann"
      )

    } else {
      mod_aov <- aov(y ~ g)
      pruebas$anova <- mod_aov
      pruebas$welch_anova <- oneway.test(y ~ g, var.equal = FALSE)
      pruebas$kruskal <- kruskal.test(y ~ g)

      # v1.1.0: la falta de normalidad aislada no obliga a Kruskal-Wallis.
      recomendada <- if (varianzas_ok) "anova" else "welch_anova"

      opciones <- c(
        "ANOVA clásico" = "anova",
        "ANOVA de Welch" = "welch_anova",
        "H de Kruskal-Wallis" = "kruskal"
      )
    }

    list(
      tipo = "independientes",
      nombre_y = configuracion$nombre_y,
      nombre_g = configuracion$nombre_g,
      y = y,
      g = g,
      k = k,
      resumen = resumen,
      normas = normas,
      normalidad_ok = normalidad_ok,
      bf = bf,
      varianzas_ok = varianzas_ok,
      pruebas = pruebas,
      recomendada = recomendada,
      opciones = opciones
    )

  } else if (identical(configuracion$tipo, "relacionadas")) {

    variables <- configuracion$mediciones

    validar(
      condicion(length(variables) >= 2, "Selecciona al menos dos mediciones.")
    )

    mat <- as.data.frame(
      lapply(
        datos[, variables, drop = FALSE],
        convertir_numerica
      )
    )

    mat <- as.matrix(mat[complete.cases(mat), , drop = FALSE])

    validar(
      condicion(nrow(mat) >= 5, "Se necesitan al menos cinco participantes con datos completos."),
      condicion(all(apply(mat, 2, function(x) length(unique(x)) >= 2)),
           "Todas las mediciones deben presentar variabilidad.")
    )

    k <- ncol(mat)
    resumen <- allqu_cmp_resumen_relacionado(mat, variables)
    resumen$Medicion <- configuracion$nombres_mediciones
    pruebas <- list()

    if (k == 2) {
      dif <- mat[, 2] - mat[, 1]
      normalidad_dif <- allqu_cmp_normalidad_vector(dif)

      pruebas$t_pareada <- t.test(mat[, 1], mat[, 2], paired = TRUE)
      pruebas$wilcoxon <- suppressWarnings(
        wilcox.test(mat[, 1], mat[, 2], paired = TRUE, exact = FALSE)
      )

      recomendada <- "t_pareada"

      opciones <- c(
        "t para muestras relacionadas" = "t_pareada",
        "Prueba de rangos con signo de Wilcoxon" = "wilcoxon"
      )

      diagnostico <- list(
        normalidad_ok = normalidad_dif$ok,
        normalidad = normalidad_dif
      )

    } else {
      long <- data.frame(
        sujeto = factor(rep(seq_len(nrow(mat)), times = k)),
        momento = factor(rep(variables, each = nrow(mat)), levels = variables),
        resultado = as.vector(mat)
      )

      ajuste_rm <- aov(resultado ~ momento + Error(sujeto / momento), data = long)
      rm_calc <- allqu_cmp_anova_rm_manual(mat)
      friedman <- friedman.test(mat)

      residuos_aprox <- as.vector(
        sweep(
          sweep(mat, 1, rowMeans(mat), "-"),
          2,
          colMeans(mat) - mean(mat),
          "-"
        )
      )
      normalidad_res <- allqu_cmp_normalidad_vector(residuos_aprox)

      pruebas$anova_rm <- list(modelo = ajuste_rm, calculo = rm_calc)
      pruebas$friedman <- friedman

      recomendada <- "anova_rm"

      opciones <- c(
        "ANOVA de medidas repetidas con corrección GG" = "anova_rm",
        "Prueba de Friedman" = "friedman"
      )

      diagnostico <- list(
        normalidad_ok = normalidad_res$ok,
        normalidad = normalidad_res,
        epsilon_gg = rm_calc$epsilon_gg
      )
    }

    list(
      tipo = "relacionadas",
      variables = configuracion$nombres_mediciones,
      variables_internas = variables,
      mat = mat,
      k = k,
      resumen = resumen,
      pruebas = pruebas,
      diagnostico = diagnostico,
      recomendada = recomendada,
      opciones = opciones
    )
  } else {
    variables <- configuracion$mediciones
    validar(condicion(length(variables) >= 2, "Selecciona al menos dos mediciones."))

    base <- as.data.frame(lapply(
      datos[, c(variables, configuracion$grupo), drop = FALSE],
      function(x) x
    ))
    for (v in variables) base[[v]] <- convertir_numerica(base[[v]])
    base[[configuracion$grupo]] <- convertir_factor(base[[configuracion$grupo]])
    completos <- complete.cases(base[, c(variables, configuracion$grupo), drop = FALSE])
    base <- base[completos, , drop = FALSE]
    g <- droplevels(base[[configuracion$grupo]])
    mat <- as.matrix(base[, variables, drop = FALSE])
    validar(
      condicion(nrow(mat) >= 8, "Se necesitan al menos ocho participantes con datos completos."),
      condicion(nlevels(g) >= 2, "La variable de agrupación requiere al menos dos grupos."),
      condicion(all(table(g) >= 3), "Cada grupo debe tener al menos tres participantes."),
      condicion(all(apply(mat, 2, function(x) length(unique(x)) >= 2)),
           "Todas las mediciones deben presentar variabilidad.")
    )
    k <- ncol(mat)
    long <- data.frame(
      sujeto = factor(rep(seq_len(nrow(mat)), times = k)),
      grupo = factor(rep(g, times = k)),
      momento = factor(rep(variables, each = nrow(mat)), levels = variables),
      resultado = as.vector(mat)
    )
    modelo_mixto <- stats::aov(resultado ~ grupo * momento + Error(sujeto / momento), data = long)
    efectos <- allqu_cmp_extraer_anova_mixta(modelo_mixto)
    resumen <- do.call(rbind, lapply(levels(g), function(ng) {
      idxg <- which(g == ng)
      data.frame(
        Grupo = ng,
        Medicion = configuracion$nombres_mediciones,
        n = length(idxg),
        M = colMeans(mat[idxg, , drop = FALSE]),
        DE = apply(mat[idxg, , drop = FALSE], 2, sd),
        stringsAsFactors = FALSE
      )
    }))
    residuos_aprox <- as.vector(
      sweep(
        sweep(mat, 1, rowMeans(mat), "-"),
        2, colMeans(mat) - mean(mat), "-"
      )
    )
    normalidad_res <- allqu_cmp_normalidad_vector(residuos_aprox)
    bf_por_momento <- lapply(seq_len(k), function(j) allqu_cmp_prueba_brown_forsythe(mat[, j], g))
    epsilon <- if (k > 2) allqu_cmp_anova_rm_manual(mat)$epsilon_gg else 1

    list(
      tipo = "mixto",
      variables = configuracion$nombres_mediciones,
      variables_internas = variables,
      nombre_g = configuracion$nombre_g,
      mat = mat, g = g, k = k,
      resumen = resumen, modelo_mixto = modelo_mixto, efectos = efectos,
      diagnostico = list(normalidad = normalidad_res, bf = bf_por_momento, epsilon_gg = epsilon),
      recomendada = "anova_mixta",
      opciones = c("ANOVA mixto" = "anova_mixta")
    )
  }
}

allqu_comparacion_prueba <- function(r, psel) {

  if (r$tipo == "mixto") {
    inter <- r$efectos[grepl("grupo:momento", r$efectos$Efecto, fixed = TRUE), , drop = FALSE]
    if (nrow(inter) == 0) inter <- r$efectos[nrow(r$efectos), , drop = FALSE]
    return(list(
      nombre = "ANOVA mixto",
      estadistico = inter$F[1],
      gl1 = inter$gl1[1],
      gl2 = inter$gl2[1],
      p = inter$p[1],
      efecto = NA_real_,
      efecto_nombre = "",
      estrategia = "Paramétrica"
    ))
  }

  if (r$tipo == "independientes" && r$k == 2) {
    niveles <- levels(r$g)
    d <- allqu_cmp_d_independiente(r$y, r$g)

    if (psel == "student") {
      obj <- r$pruebas$student
      list(
        nombre = "t de Student",
        estadistico = unname(obj$statistic),
        gl1 = unname(obj$parameter),
        p = obj$p.value,
        efecto = d,
        efecto_nombre = "d",
        efecto_ic = allqu_cmp_ic_d_independiente(d, sum(r$g==niveles[1]), sum(r$g==niveles[2])),
        estrategia = "Paramétrica"
      )
    } else if (psel == "welch") {
      obj <- r$pruebas$welch
      list(
        nombre = "t de Welch",
        estadistico = unname(obj$statistic),
        gl1 = unname(obj$parameter),
        p = obj$p.value,
        efecto = d,
        efecto_nombre = "d",
        efecto_ic = allqu_cmp_ic_d_independiente(d, sum(r$g==niveles[1]), sum(r$g==niveles[2])),
        estrategia = "Paramétrica"
      )
    } else {
      obj <- r$pruebas$mann
      signo <- sign(median(r$y[r$g == niveles[2]]) -
                    median(r$y[r$g == niveles[1]]))
      list(
        nombre = "U de Mann-Whitney",
        estadistico = unname(obj$statistic),
        gl1 = NA_real_,
        p = obj$p.value,
        efecto = allqu_cmp_r_desde_p(obj$p.value, length(r$y), signo),
        efecto_nombre = "r",
        efecto_ic = allqu_cmp_ic_r_fisher(allqu_cmp_r_desde_p(obj$p.value, length(r$y), signo), length(r$y)),
        estrategia = "No paramétrica"
      )
    }

  } else if (r$tipo == "independientes" && r$k > 2) {

    if (psel == "anova") {
      tabla <- summary(r$pruebas$anova)[[1]]
      f <- unname(tabla$`F value`[1])
      p <- unname(tabla$`Pr(>F)`[1])
      gl1 <- unname(tabla$Df[1])
      gl2 <- unname(tabla$Df[2])

      ss <- tabla$`Sum Sq`
      eta <- ss[1] / sum(ss)

      list(
        nombre = "ANOVA clásico",
        estadistico = f,
        gl1 = gl1,
        gl2 = gl2,
        p = p,
        efecto = eta,
        efecto_nombre = "η²",
        estrategia = "Paramétrica"
      )

    } else if (psel == "welch_anova") {
      obj <- r$pruebas$welch_anova
      list(
        nombre = "ANOVA de Welch",
        estadistico = unname(obj$statistic),
        gl1 = unname(obj$parameter[1]),
        gl2 = unname(obj$parameter[2]),
        p = obj$p.value,
        efecto = NA_real_,
        efecto_nombre = "",
        estrategia = "Paramétrica"
      )

    } else {
      obj <- r$pruebas$kruskal
      n <- length(r$y)
      eps2 <- (unname(obj$statistic) - r$k + 1) / (n - r$k)

      list(
        nombre = "H de Kruskal-Wallis",
        estadistico = unname(obj$statistic),
        gl1 = unname(obj$parameter),
        gl2 = NA_real_,
        p = obj$p.value,
        efecto = eps2,
        efecto_nombre = "ε²",
        estrategia = "No paramétrica"
      )
    }

  } else if (r$tipo == "relacionadas" && r$k == 2) {

    if (psel == "t_pareada") {
      obj <- r$pruebas$t_pareada
      list(
        nombre = "t para muestras relacionadas",
        estadistico = unname(obj$statistic),
        gl1 = unname(obj$parameter),
        p = obj$p.value,
        efecto = allqu_cmp_d_pareada(r$mat[, 1], r$mat[, 2]),
        efecto_nombre = "dᶻ",
        efecto_ic = allqu_cmp_ic_d_pareada(allqu_cmp_d_pareada(r$mat[, 1], r$mat[, 2]), nrow(r$mat)),
        estrategia = "Paramétrica"
      )
    } else {
      obj <- r$pruebas$wilcoxon
      signo <- sign(median(r$mat[, 2] - r$mat[, 1]))
      list(
        nombre = "Rangos con signo de Wilcoxon",
        estadistico = unname(obj$statistic),
        gl1 = NA_real_,
        p = obj$p.value,
        efecto = allqu_cmp_r_desde_p(obj$p.value, nrow(r$mat), signo),
        efecto_nombre = "r",
        efecto_ic = allqu_cmp_ic_r_fisher(allqu_cmp_r_desde_p(obj$p.value, nrow(r$mat), signo), nrow(r$mat)),
        estrategia = "No paramétrica"
      )
    }

  } else {

    if (psel == "anova_rm") {
      obj <- r$pruebas$anova_rm$calculo
      list(
        nombre = "ANOVA de medidas repetidas (GG)",
        estadistico = obj$F,
        gl1 = obj$gl1_gg,
        gl2 = obj$gl2_gg,
        p = obj$p,
        efecto = obj$eta_p,
        efecto_nombre = "η²p",
        estrategia = "Paramétrica"
      )
    } else {
      obj <- r$pruebas$friedman
      w <- unname(obj$statistic) /
        (nrow(r$mat) * (r$k - 1))

      list(
        nombre = "Prueba de Friedman",
        estadistico = unname(obj$statistic),
        gl1 = unname(obj$parameter),
        gl2 = NA_real_,
        p = obj$p.value,
        efecto = w,
        efecto_nombre = "W",
        estrategia = "No paramétrica"
      )
    }
  }
}

allqu_tabla_comparacion <- function(r, s) {

  if (r$tipo == "mixto") {
    ef <- r$efectos
    if (nrow(ef) == 0) {
      return(data.frame(Mensaje = "No fue posible extraer los efectos del ANOVA mixto."))
    }
    nombres_ef <- c(
      grupo = "Grupo",
      momento = "Medición",
      `grupo:momento` = "Grupo × Medición"
    )
    data.frame(
      Efecto = unname(nombres_ef[ef$Efecto]),
      F = allqu_num_apa(ef$F, 2),
      gl1 = round(ef$gl1, 2),
      gl2 = round(ef$gl2, 2),
      p = vapply(ef$p, formatear_p_tabla, character(1)),
      check.names = FALSE
    )
  } else if (r$tipo == "independientes") {
    tab <- r$resumen

    if (s$estrategia == "Paramétrica") {
      filas <- list()
      for (i in seq_len(nrow(tab))) {
        filas[[paste0(tab$Grupo[i], "\n(n = ", tab$n[i], ")")]] <-
          paste0(allqu_num_apa(tab$M[i], 2), " (", allqu_num_apa(tab$DE[i], 2), ")")
      }
    } else {
      filas <- list()
      for (i in seq_len(nrow(tab))) {
        filas[[paste0(tab$Grupo[i], "\n(n = ", tab$n[i], ")")]] <-
          paste0(allqu_num_apa(tab$Mediana[i], 2), " (", allqu_num_apa(tab$RIC[i], 2), ")")
      }
    }

    estadistico <- if (s$nombre %in% c("t de Student", "t de Welch")) {
      paste0("t(", round(s$gl1, 2), ")")
    } else if (s$nombre %in% c("ANOVA clásico", "ANOVA de Welch")) {
      paste0("F(", round(s$gl1, 2), ", ", round(s$gl2, 2), ")")
    } else if (s$nombre == "U de Mann-Whitney") {
      "U"
    } else {
      paste0("H(", round(s$gl1, 0), ")")
    }

    salida <- data.frame(
      Variable = r$nombre_y,
      check.names = FALSE
    )
    for (nm in names(filas)) salida[[nm]] <- filas[[nm]]
    salida[[estadistico]] <- allqu_num_apa(s$estadistico, 2)
    salida[["p"]] <- formatear_p_tabla(s$p)
    salida[[s$efecto_nombre]] <- ifelse(is.na(s$efecto), "", allqu_num_apa(s$efecto, 2))
    ic <- s$efecto_ic %||% c(NA_real_, NA_real_)
    salida[["IC 95 % del efecto"]] <- if (length(ic)==2 && all(is.finite(ic))) paste0("[",allqu_num_apa(ic[1],2),", ",allqu_num_apa(ic[2],2),"]") else ""
    salida

  } else {
    tab <- r$resumen

    if (s$estrategia == "Paramétrica") {
      valores <- paste0(allqu_num_apa(tab$M, 2), " (", allqu_num_apa(tab$DE, 2), ")")
    } else {
      valores <- paste0(allqu_num_apa(tab$Mediana, 2), " (", allqu_num_apa(tab$RIC, 2), ")")
    }

    estadistico <- if (s$nombre == "t para muestras relacionadas") {
      paste0("t(", round(s$gl1, 2), ")")
    } else if (s$nombre == "Rangos con signo de Wilcoxon") {
      "V"
    } else if (s$nombre == "ANOVA de medidas repetidas (GG)") {
      paste0("F(", round(s$gl1, 2), ", ", round(s$gl2, 2), ")")
    } else {
      paste0("χ²(", round(s$gl1, 0), ")")
    }

    salida <- data.frame(
      Variable = "Puntaje",
      check.names = FALSE
    )
    for (i in seq_along(r$variables)) {
      salida[[paste0(r$variables[i], "\n(n = ", nrow(r$mat), ")")]] <- valores[i]
    }
    salida[[estadistico]] <- allqu_num_apa(s$estadistico, 2)
    salida[["p"]] <- formatear_p_tabla(s$p)
    salida[[s$efecto_nombre]] <- ifelse(is.na(s$efecto), "", allqu_num_apa(s$efecto, 2))
    ic <- s$efecto_ic %||% c(NA_real_, NA_real_)
    salida[["IC 95 % del efecto"]] <- if (length(ic)==2 && all(is.finite(ic))) paste0("[",allqu_num_apa(ic[1],2),", ",allqu_num_apa(ic[2],2),"]") else ""
    salida
  }
}

allqu_posthoc_comparacion <- function(r, psel, s) {
  if (is.na(s$p) || s$p >= .05) return(NULL)

  # Grupos independientes
  if (r$tipo == "independientes" && r$k > 2) {
    df <- data.frame(resultado = r$y, grupo = r$g)

    if (psel == "anova") {
      tk <- stats::TukeyHSD(stats::aov(resultado ~ grupo, data = df))$grupo
      salida <- data.frame(
        Comparacion = rownames(tk),
        DM = round(tk[, "diff"], 2),
        `p ajustada` = vapply(tk[, "p adj"], formatear_p, character(1)),
        check.names = FALSE, row.names = NULL
      )
      attr(salida, "metodo") <- "Tukey HSD"
      attr(salida, "sin_redondear") <- tk
      return(salida)
    }

    if (psel == "welch_anova" && requireNamespace("rstatix", quietly = TRUE)) {
      gh <- rstatix::games_howell_test(df, resultado ~ grupo)
      salida <- data.frame(
        Comparacion = paste(gh$group1, "a", gh$group2),
        DM = round(gh$estimate, 2),
        `p ajustada` = vapply(gh$p.adj, formatear_p, character(1)),
        check.names = FALSE
      )
      attr(salida, "metodo") <- "Games-Howell"
      attr(salida, "sin_redondear") <- as.data.frame(gh)[, c("estimate", "conf.low", "conf.high", "p.adj")]
      return(salida)
    }

    if (psel == "kruskal" && requireNamespace("rstatix", quietly = TRUE)) {
      dn <- rstatix::dunn_test(df, resultado ~ grupo, p.adjust.method = "holm")
      salida <- data.frame(
        Comparacion = paste(dn$group1, "a", dn$group2),
        z = round(dn$statistic, 2),
        `p ajustada` = vapply(dn$p.adj, formatear_p, character(1)),
        check.names = FALSE
      )
      attr(salida, "metodo") <- "Dunn con ajuste de Holm"
      attr(salida, "sin_redondear") <- as.data.frame(dn)[, c("statistic", "p", "p.adj")]
      return(salida)
    }
  }

  # Medidas relacionadas: comparaciones pareadas con control familiar Holm.
  if (r$tipo == "relacionadas" && r$k > 2) {
    pares <- utils::combn(seq_len(r$k), 2, simplify = FALSE)
    if (psel == "anova_rm") {
      raw <- lapply(pares, function(ix) {
        tt <- tryCatch(stats::t.test(r$mat[, ix[1]], r$mat[, ix[2]], paired = TRUE), error=function(e) NULL)
        if (is.null(tt)) return(NULL)
        data.frame(
          Comparacion = paste(r$variables[ix[1]], "a", r$variables[ix[2]]),
          DM = mean(r$mat[, ix[2]] - r$mat[, ix[1]]),
          Estadistico = unname(tt$statistic), p_raw = tt$p.value,
          stringsAsFactors = FALSE
        )
      })
      raw <- raw[!vapply(raw, is.null, logical(1))]
      if (!length(raw)) return(NULL)
      salida <- do.call(rbind, raw)
      sin_redondear <- transform(salida, p_ajustada = stats::p.adjust(p_raw, method = "holm"))
      salida$DM <- round(salida$DM, 2)
      salida$t <- round(salida$Estadistico, 2)
      salida$`p ajustada` <- vapply(stats::p.adjust(salida$p_raw, method="holm"), formatear_p, character(1))
      salida <- salida[, c("Comparacion","DM","t","p ajustada"), drop=FALSE]
      attr(salida, "metodo") <- "t pareadas con ajuste de Holm"
      attr(salida, "sin_redondear") <- sin_redondear
      return(salida)
    }
    if (psel == "friedman") {
      raw <- lapply(pares, function(ix) {
        wt <- tryCatch(suppressWarnings(stats::wilcox.test(r$mat[, ix[1]], r$mat[, ix[2]], paired=TRUE, exact=FALSE)), error=function(e) NULL)
        if (is.null(wt)) return(NULL)
        data.frame(
          Comparacion = paste(r$variables[ix[1]], "a", r$variables[ix[2]]),
          V = unname(wt$statistic), p_raw = wt$p.value,
          stringsAsFactors = FALSE
        )
      })
      raw <- raw[!vapply(raw, is.null, logical(1))]
      if (!length(raw)) return(NULL)
      salida <- do.call(rbind, raw)
      sin_redondear <- transform(salida, p_ajustada = stats::p.adjust(p_raw, method = "holm"))
      salida$V <- round(salida$V, 2)
      salida$`p ajustada` <- vapply(stats::p.adjust(salida$p_raw, method="holm"), formatear_p, character(1))
      salida <- salida[, c("Comparacion","V","p ajustada"), drop=FALSE]
      attr(salida, "metodo") <- "Wilcoxon pareadas con ajuste de Holm"
      attr(salida, "sin_redondear") <- sin_redondear
      return(salida)
    }
  }

  # Diseño mixto: si la interacción es significativa se muestran contrastes
  # simples de seguimiento. No sustituyen la prueba global de interacción.
  if (r$tipo == "mixto") {
    inter <- r$efectos[grepl("grupo:momento", r$efectos$Efecto, fixed=TRUE), , drop=FALSE]
    if (!nrow(inter) || is.na(inter$p[1]) || inter$p[1] >= .05) return(NULL)
    filas <- list(); idx <- 1L
    # Grupos dentro de cada medición: Welch pareado por pares de grupos.
    niveles <- levels(r$g)
    if (length(niveles) >= 2) {
      pares_g <- utils::combn(niveles, 2, simplify=FALSE)
      for (j in seq_len(r$k)) for (pg in pares_g) {
        x1 <- r$mat[r$g == pg[1], j]; x2 <- r$mat[r$g == pg[2], j]
        tt <- tryCatch(stats::t.test(x1, x2, var.equal=FALSE), error=function(e) NULL)
        if (is.null(tt)) next
        filas[[idx]] <- data.frame(
          Familia="Grupos dentro de medición",
          Comparacion=paste0(r$variables[j], ": ", pg[1], " a ", pg[2]),
          Estadistico=unname(tt$statistic), p_raw=tt$p.value,
          stringsAsFactors=FALSE); idx <- idx + 1L
      }
    }
    # Mediciones dentro de cada grupo: t pareadas.
    if (r$k >= 2) {
      pares_m <- utils::combn(seq_len(r$k), 2, simplify=FALSE)
      for (ng in niveles) for (pm in pares_m) {
        ii <- which(r$g == ng)
        tt <- tryCatch(stats::t.test(r$mat[ii, pm[1]], r$mat[ii, pm[2]], paired=TRUE), error=function(e) NULL)
        if (is.null(tt)) next
        filas[[idx]] <- data.frame(
          Familia="Mediciones dentro de grupo",
          Comparacion=paste0(ng, ": ", r$variables[pm[1]], " a ", r$variables[pm[2]]),
          Estadistico=unname(tt$statistic), p_raw=tt$p.value,
          stringsAsFactors=FALSE); idx <- idx + 1L
      }
    }
    if (!length(filas)) return(NULL)
    salida <- do.call(rbind, filas)
    # Holm se aplica dentro de cada familia de contrastes.
    salida$p_adj <- ave(salida$p_raw, salida$Familia, FUN=function(x) stats::p.adjust(x, method="holm"))
    sin_redondear <- salida
    salida$t <- round(salida$Estadistico, 2)
    salida$`p ajustada` <- vapply(salida$p_adj, formatear_p, character(1))
    salida <- salida[, c("Familia","Comparacion","t","p ajustada"), drop=FALSE]
    attr(salida, "metodo") <- "efectos simples de seguimiento con ajuste de Holm"
    attr(salida, "sin_redondear") <- sin_redondear
    return(salida)
  }

  NULL
}

allqu_figura_comparacion <- function(r) {

  if (r$tipo == "independientes") {
    df <- data.frame(y = r$y, g = r$g)

    ggplot(df, aes(x = g, y = y)) +
      geom_boxplot(outlier.shape = NA, fill="#BFD7E2", color="#6FA0B8", linewidth=.55) +
      geom_jitter(position = ggplot2::position_jitter(width = 0.12, seed = 11221L), alpha = 0.55, color="#6FA0B8") +
      stat_summary(fun = mean, geom = "point", shape = 18, size = 3.2, color="#20B89A") +
      labs(
        title = paste(r$nombre_y, "según", r$nombre_g),
        subtitle = "Rombo: media | Línea central de la caja: mediana",
        x = r$nombre_g,
        y = r$nombre_y
      ) +
      tema_allqu_grafico()

  } else if (r$tipo == "relacionadas") {
    df <- data.frame(
      sujeto = rep(seq_len(nrow(r$mat)), times = r$k),
      momento = factor(rep(r$variables, each = nrow(r$mat)), levels = r$variables),
      valor = as.vector(r$mat)
    )

    resumen <- aggregate(valor ~ momento, df, function(x) {
      c(media = mean(x), se = sd(x) / sqrt(length(x)))
    })
    resumen <- data.frame(
      momento = resumen$momento,
      media = resumen$valor[, "media"],
      se = resumen$valor[, "se"]
    )

    ggplot(df, aes(x = momento, y = valor, group = sujeto)) +
      geom_line(alpha = 0.10) +
      geom_point(alpha = 0.12) +
      geom_line(
        data = resumen,
        aes(x = momento, y = media, group = 1),
        inherit.aes = FALSE,
        linewidth = 1.2
      ) +
      geom_point(
        data = resumen,
        aes(x = momento, y = media),
        inherit.aes = FALSE,
        size = 3
      ) +
      geom_errorbar(
        data = resumen,
        aes(x = momento, ymin = media - se, ymax = media + se),
        inherit.aes = FALSE,
        width = 0.12
      ) +
      labs(
        title = "Evolución de las mediciones",
        subtitle = "Líneas finas: participantes | Línea destacada: media",
        x = "Medición",
        y = "Puntaje"
      ) +
      tema_allqu_grafico()
  } else {
    df <- data.frame(
      sujeto = rep(seq_len(nrow(r$mat)), times = r$k),
      grupo = factor(rep(r$g, times = r$k)),
      momento = factor(rep(r$variables, each = nrow(r$mat)), levels = r$variables),
      valor = as.vector(r$mat)
    )
    resumen <- aggregate(valor ~ grupo + momento, df, function(x) {
      c(media = mean(x), se = sd(x) / sqrt(length(x)))
    })
    resumen <- data.frame(
      grupo = resumen$grupo,
      momento = resumen$momento,
      media = resumen$valor[, "media"],
      se = resumen$valor[, "se"]
    )
    ggplot(resumen, aes(x = momento, y = media, group = grupo, linetype = grupo, shape = grupo, color = grupo)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      geom_errorbar(aes(ymin = media - se, ymax = media + se), width = .10) +
      escala_color_series_allqu() +
      labs(
        title = paste("Cambios entre mediciones según", r$nombre_g),
        subtitle = "Líneas no paralelas sugieren que los grupos podrían cambiar de manera diferente",
        x = "Medición", y = "Media", linetype = r$nombre_g, shape = r$nombre_g
      ) +
      tema_allqu_grafico()
  }
}

allqu_referencias_comparacion <- function(pr) {
  ids <- switch(pr,
    student = c("student_t", "effect_size", "shapiro_wilk", "brown_forsythe"),
    t_pareada = c("student_t", "effect_size", "shapiro_wilk"),
    welch = c("welch_t", "effect_size", "brown_forsythe"),
    mann = c("mann_whitney", "effect_size"),
    wilcoxon = c("wilcoxon", "effect_size"),
    anova = c("anova", "tukey_hsd", "effect_size", "shapiro_wilk", "brown_forsythe"),
    welch_anova = c("welch_anova", "games_howell", "effect_size", "brown_forsythe"),
    kruskal = c("kruskal_wallis", "dunn", "holm", "effect_size"),
    friedman = c("friedman", "kendall_w", "holm"),
    anova_rm = c("anova", "greenhouse_geisser", "student_t", "holm", "effect_size"),
    anova_mixta = c("anova", "greenhouse_geisser", "brown_forsythe", "student_t", "holm", "effect_size"),
    character()
  )
  unique(ids)
}

allqu_referencia_comparacion <- function(r, prueba) {
  salida <- allqu_comparacion_prueba(r, prueba)
  list(prueba = salida, posthoc = allqu_posthoc_comparacion(r, prueba, salida),
       resumen = r$resumen, diagnostico = r$diagnostico, normas = r$normas,
       varianzas = r$bf, efectos = r$efectos, tabla = allqu_tabla_comparacion(r, salida))
}

allqu_word_comparacion <- function(file, r, prueba) {
  titulo <- if (r$tipo == "independientes") {
    paste("Diferencias en", r$nombre_y, "según", r$nombre_g)
  } else if (r$tipo == "relacionadas") {
    "Diferencias entre las mediciones seleccionadas"
  } else {
    paste("Cambios entre mediciones según", r$nombre_g)
  }
  exportar_tabla_word(allqu_tabla_comparacion(r, allqu_comparacion_prueba(r, prueba)), titulo,
                      "Nota. Se presentan los estadísticos descriptivos y el tamaño del efecto correspondientes a la estrategia ejecutada.",
                      file, referencias = allqu_referencias_comparacion(prueba))
}

allqu_detalle_comparacion <- function(r) {
  detalles <- list()
  if (r$tipo == "independientes") {
    nms <- names(r$normas); if (is.null(nms) || any(!nzchar(nms))) nms <- levels(r$g)
    for (i in seq_along(r$normas)) {
      nrm <- r$normas[[i]]; est <- estado_por_p(nrm$p, .05, "mayor_igual")
      detalles[[length(detalles)+1]] <- detalle_normalidad(
        supuesto = paste0("Normalidad: ", nms[i]), prueba = "Shapiro a Wilk",
        evidencia = paste0("W = ", round(nrm$W,3), "; ", p_texto_apa(nrm$p), "; asimetría = ", round(nrm$skew,2), "; curtosis = ", round(nrm$kurtosis,2)),
        criterio = "p ≥ .05; asimetría y curtosis deben revisarse junto con histogramas y gráficos Q-Q.", estado = est,
        interpretacion = if (est == "verde") "No se detectó una desviación estadísticamente significativa de la normalidad en este grupo." else "La distribución requiere revisión; el valor p no debe interpretarse de forma aislada.",
        efecto = "Puede influir en la conveniencia de procedimientos paramétricos, especialmente con muestras pequeñas o valores atípicos."
      )
    }
    est <- estado_por_p(r$bf$p,.05,"mayor_igual")
    descriptivos <- data.frame(
      Grupo = levels(r$g), n = as.numeric(table(r$g)),
      Media = round(as.numeric(tapply(r$y,r$g,mean)),2),
      DE = round(as.numeric(tapply(r$y,r$g,sd)),2),
      Mediana = round(as.numeric(tapply(r$y,r$g,median)),2),
      Varianza = round(as.numeric(tapply(r$y,r$g,var)),2), check.names=FALSE
    )
    detalles[[length(detalles)+1]] <- detalle_homogeneidad(
      supuesto="Homogeneidad de varianzas", prueba="Brown a Forsythe",
      evidencia=paste0("F(",r$bf$gl1,", ",r$bf$gl2,") = ",round(r$bf$estadistico,2),"; ", p_texto_apa(r$bf$p)),
      criterio="p ≥ .05", estado=est,
      interpretacion=if(est=="verde") "No se encontró evidencia suficiente de diferencias importantes entre las varianzas grupales." else "La variabilidad de los puntajes no es similar entre los grupos.",
      efecto=if(est=="verde") "La evidencia es compatible con pruebas que suponen varianzas iguales, siempre que los demás requisitos sean adecuados." else "Las pruebas que suponen varianzas iguales requieren atención; Welch puede ser una alternativa, según el objetivo y los demás diagnósticos.",
      datos_complementarios=descriptivos
    )
  } else {
    nrm <- r$diagnostico$normalidad; est <- estado_por_p(nrm$p,.05,"mayor_igual")
    detalles[[1]] <- detalle_residuos(
      supuesto=if(r$tipo=="relacionadas" && r$k==2) "Normalidad de las diferencias" else "Normalidad de los residuos",
      prueba="Shapiro a Wilk", evidencia=paste0("W = ",round(nrm$W,3),"; ", p_texto_apa(nrm$p)),
      criterio="p ≥ .05", estado=est,
      interpretacion=if(est=="verde") "El resultado se encuentra dentro del criterio esperado." else "La distribución de las diferencias o residuos requiere revisión.",
      efecto="Puede afectar la precisión de pruebas paramétricas; revise también los gráficos y la presencia de observaciones extremas."
    )
    if (!is.null(r$diagnostico$bf)) {
      for (j in seq_along(r$diagnostico$bf)) {
        bf <- r$diagnostico$bf[[j]]; estbf <- estado_por_p(bf$p,.05,"mayor_igual")
        detalles[[length(detalles)+1]] <- detalle_homogeneidad(
          supuesto=paste0("Homogeneidad en ",r$variables[j]), prueba="Brown a Forsythe",
          evidencia=paste0("F(",bf$gl1,", ",bf$gl2,") = ",round(bf$estadistico,2),"; ", p_texto_apa(bf$p)),
          criterio="p ≥ .05", estado=estbf,
          interpretacion=if(estbf=="verde") "La dispersión es aproximadamente similar entre los grupos en esta medición." else "La dispersión difiere entre grupos en esta medición.",
          efecto="Puede influir en la interpretación de los efectos entre grupos y de la interacción."
        )
      }
    }
    if (r$k > 2) {
      eps <- r$diagnostico$epsilon_gg; estep <- if(is.na(eps)) "amarillo" else if(eps>=.75) "verde" else "amarillo"
      detalles[[length(detalles)+1]] <- detalle_esfericidad(
        supuesto="Esfericidad / corrección", prueba="Epsilon de Greenhouse a Geisser",
        evidencia=paste0("ε = ",round(eps,3)), criterio="Valores cercanos a 1 indican menor desviación; ε < .75 requiere una corrección más importante.",
        estado=estep, interpretacion="El epsilon informa cuánto deben ajustarse los grados de libertad cuando la esfericidad no es plenamente defendible.",
        efecto="La corrección modifica los grados de libertad y el valor p del efecto intraindividual y, cuando corresponde, de su interacción."
      )
    }
  }
  detalles
}

allqu_word_supuestos_comparacion <- function(file, r, incluir_graficos = FALSE) {
  graficos <- list()
  variables_txt <- if (r$tipo == "independientes") paste(r$nombre_y, "según", r$nombre_g) else paste(r$variables, collapse = ", ")
  if (r$tipo == "independientes") {
    df <- data.frame(y=r$y,g=r$g)
    g1 <- ggplot(df,aes(x=g,y=y)) + geom_boxplot(outlier.shape=NA,fill="#BFD7E2",color="#6FA0B8",linewidth=.55) + geom_jitter(position=ggplot2::position_jitter(width=.12,seed=11221L),alpha=.5,color="#6FA0B8") +
      labs(title=paste(r$nombre_y,"según",r$nombre_g),x=r$nombre_g,y=r$nombre_y) + tema_allqu_grafico()
    graficos <- list(list(titulo="Distribución de los puntajes por grupo",plot=g1))
  } else {
    df <- data.frame(sujeto=rep(seq_len(nrow(r$mat)),times=r$k), momento=factor(rep(r$variables,each=nrow(r$mat)),levels=r$variables), valor=as.vector(r$mat))
    g1 <- ggplot(df,aes(x=momento,y=valor,group=sujeto)) + geom_line(alpha=.12,color="#8FB7C9") + geom_point(alpha=.15,color="#6FA0B8") +
      stat_summary(aes(group=1),fun=mean,geom="line",linewidth=1.1) + stat_summary(fun=mean,geom="point",size=2.8) +
      labs(title="Trayectorias de las mediciones",x="Medición",y="Puntaje") + tema_allqu_grafico()
    graficos <- list(list(titulo="Trayectorias individuales y tendencia promedio",plot=g1))
  }
  exportar_informe_diagnostico_word(
    allqu_detalle_comparacion(r), file, analisis="Comparación", variables=variables_txt,
    decision="El procedimiento ejecutado se seleccionó considerando el diseño, los supuestos evaluados y la configuración elegida por el usuario.",
    graficos=graficos, incluir_graficos=isTRUE(incluir_graficos)
  )
}

allqu_valores_qq_comparacion <- function(r) {
  if (r$tipo == "relacionadas") {
    if (r$k == 2) return(as.numeric(r$mat[,2] - r$mat[,1]))
    mat <- r$mat
    return(as.vector(sweep(sweep(mat, 1, rowMeans(mat), "-"), 2, colMeans(mat) - mean(mat), "-")))
  }
  if (r$tipo == "mixto") {
    mat <- r$mat
    return(as.vector(sweep(sweep(mat, 1, rowMeans(mat), "-"), 2, colMeans(mat) - mean(mat), "-")))
  }
  NULL
}

allqu_qq_comparacion <- function(r) {
  vals <- allqu_valores_qq_comparacion(r)
  vals <- vals[is.finite(vals)]
  if (length(vals) < 3L) return(NULL)
  lab <- { if (r$tipo == "relacionadas" && r$k == 2) "diferencias" else "residuos" }
  ggplot2::ggplot(data.frame(valor=vals), ggplot2::aes(sample=valor)) +
    ggplot2::stat_qq(size=2) + ggplot2::stat_qq_line(linewidth=.9) +
    ggplot2::labs(title=paste("Gráfico Q-Q de", lab), x="Cuantiles teóricos", y="Cuantiles observados") +
    tema_allqu_grafico()
}
