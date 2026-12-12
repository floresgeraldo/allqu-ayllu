# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU · Tablas para la tesis (v1.2.0)
# 1) Características de la muestra (tabla 1 típica de una tesis).
# 2) Descriptivos de varias variables con IC 95 %, asimetría y curtosis
#    con sus errores estándar, y confiabilidad (α y ω) de cada puntaje.
# Funciones puras: no dependen de Shiny, para poder reproducirlas en R.
# ============================================================

tt_fmt <- function(x, d = 2) ifelse(is.finite(x), formatC(round(x, d), format = "f", digits = d), "—")
# Sin cero inicial para coeficientes acotados en [-1, 1] (APA).
tt_fmt0 <- function(x, d = 2) sub("^(-?)0[.]", "\\1.", tt_fmt(x, d))

tt_etiqueta <- function(v, meta) {
  if (is.null(meta) || !nrow(meta) || !"Etiqueta" %in% names(meta)) return(v)
  e <- meta$Etiqueta[match(v, meta$Variable)]
  ifelse(is.na(e) | !nzchar(trimws(e)), v, e)
}

tt_es_categorica <- function(x, tipo = "") {
  tipo <- normalizar_tipo_ayllu(tipo %||% "")
  if (nzchar(tipo) && tipo_es_categorico_ayllu(tipo)) return(TRUE)
  # Códigos numéricos con pocos valores (p. ej., sexo 1/2) se describen como categorías.
  if (is.numeric(x)) {
    u <- unique(x[!is.na(x)])
    if (length(u) <= 7 && all(u == round(u)) && sum(!is.na(x)) >= 2 * length(u)) return(TRUE)
  }
  if (nzchar(tipo)) return(FALSE)
  is.factor(x) || is.character(x) || is.logical(x) || length(unique(x[!is.na(x)])) <= 7
}

# ---------- 1. Características de la muestra ----------
tabla_caracteristicas_muestra <- function(datos, variables, meta = NULL) {
  filas <- list()
  N <- nrow(datos)
  for (v in variables) {
    x <- datos[[v]]
    tipo <- if (!is.null(meta) && nrow(meta)) meta$Tipo[match(v, meta$Variable)] else ""
    et <- tt_etiqueta(v, meta)
    if (tt_es_categorica(x, tipo)) {
      tab <- table(x, useNA = "no")
      if (is.factor(x)) tab <- tab[levels(x)]
      filas[[length(filas) + 1]] <- data.frame(Característica = et, n = "", `%` = "", check.names = FALSE)
      for (k in names(tab)) {
        filas[[length(filas) + 1]] <- data.frame(Característica = paste0(strrep("\u00a0", 4), k), n = as.character(tab[[k]]),
                                                 `%` = tt_fmt(100 * tab[[k]] / N, 1), check.names = FALSE)
      }
      perd <- sum(is.na(x))
      if (perd) filas[[length(filas) + 1]] <- data.frame(Característica = paste0(strrep("\u00a0", 4), "Sin dato"), n = as.character(perd),
                                                         `%` = tt_fmt(100 * perd / N, 1), check.names = FALSE)
    } else {
      z <- suppressWarnings(as.numeric(x))
      filas[[length(filas) + 1]] <- data.frame(
        Característica = paste0(et, ", M (DE)"),
        n = as.character(sum(!is.na(z))),
        `%` = paste0(tt_fmt(mean(z, na.rm = TRUE)), " (", tt_fmt(stats::sd(z, na.rm = TRUE)), ")"),
        check.names = FALSE)
    }
  }
  out <- do.call(rbind, filas)
  names(out)[3] <- "%"
  out
}

# ---------- 2. Confiabilidad de un puntaje ----------
# Busca los ítems del puntaje en la caracterización: un total usa todos los
# ítems de su constructo; una dimensión, solo los de esa dimensión.
tt_items_de_puntaje <- function(v, meta) {
  if (is.null(meta) || !nrow(meta)) return(NULL)
  f <- meta[meta$Variable == v, , drop = FALSE]
  if (!nrow(f)) return(NULL)
  rep_v <- normalizar_representa_ayllu(f$Representa[[1]])
  con <- trimws(f$Constructo[[1]] %||% "")
  if (!nzchar(con)) return(NULL)
  it <- meta[normalizar_representa_ayllu(meta$Representa) == "Ítem" & trimws(meta$Constructo) == con, , drop = FALSE]
  if (identical(rep_v, "Dimensión/puntaje")) {
    dim_v <- trimws(f$Dimension[[1]] %||% "")
    if (!nzchar(dim_v)) return(NULL)
    it <- it[trimws(it$Dimension) == dim_v, , drop = FALSE]
  } else if (!identical(rep_v, "Constructo/puntaje")) return(NULL)
  if (nrow(it) < 2) return(NULL)
  it
}

tt_confiabilidad <- function(datos, items_meta) {
  d <- preparar_items_puntaje_allqucha(datos, items_meta)
  d <- d[stats::complete.cases(d), , drop = FALSE]
  if (ncol(d) < 2 || nrow(d) < 10) return(c(alfa = NA, omega = NA, dims = NA))
  k <- ncol(d); S <- stats::cov(d)
  alfa <- (k / (k - 1)) * (1 - sum(diag(S)) / sum(S))
  ndims <- length(unique(trimws(items_meta$Dimension[nzchar(trimws(items_meta$Dimension))])))
  omega <- NA_real_
  # ω total de un factor: solo cuando el puntaje es unidimensional.
  if (ndims <= 1 && k >= 3) {
    fa1 <- tryCatch(suppressWarnings(suppressMessages(psych::fa(d, nfactors = 1, fm = "ml"))), error = function(e) NULL)
    if (!is.null(fa1)) {
      l <- as.numeric(fa1$loadings[, 1])
      omega <- sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
    }
  }
  c(alfa = alfa, omega = omega, dims = ndims)
}

# ---------- 3. Descriptivos de varias variables ----------
tabla_descriptivos_varias <- function(datos, variables, meta = NULL) {
  filas <- lapply(variables, function(v) {
    z <- suppressWarnings(as.numeric(datos[[v]]))
    z <- z[!is.na(z)]
    n <- length(z); m <- mean(z); s <- stats::sd(z)
    ic <- if (n > 1) m + c(-1, 1) * stats::qt(.975, n - 1) * s / sqrt(n) else c(NA, NA)
    # Asimetría y curtosis (exceso) con el método de SPSS (G1, G2) y sus errores estándar.
    g1 <- if (n > 2) psych::skew(z, type = 2) else NA
    g2 <- if (n > 3) psych::kurtosi(z, type = 2) else NA
    ee_g1 <- if (n > 2) sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3))) else NA
    ee_g2 <- if (n > 3) 2 * ee_g1 * sqrt((n^2 - 1) / ((n - 3) * (n + 5))) else NA
    it <- tt_items_de_puntaje(v, meta)
    rel <- if (!is.null(it)) tt_confiabilidad(datos, it) else c(alfa = NA, omega = NA, dims = NA)
    data.frame(
      Variable = tt_etiqueta(v, meta), n = n, M = tt_fmt(m), DE = tt_fmt(s),
      `IC 95 %` = paste0("[", tt_fmt(ic[1]), ", ", tt_fmt(ic[2]), "]"),
      `Mín.` = tt_fmt(min(z)), `Máx.` = tt_fmt(max(z)),
      `Asimetría (EE)` = paste0(tt_fmt(g1), " (", tt_fmt(ee_g1), ")"),
      `Curtosis (EE)` = paste0(tt_fmt(g2), " (", tt_fmt(ee_g2), ")"),
      `α` = tt_fmt0(rel[["alfa"]]), `ω` = tt_fmt0(rel[["omega"]]),
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  do.call(rbind, filas)
}

nota_descriptivos_varias <- function() {
  paste0("IC 95 % = intervalo de confianza al 95 % de la media. Asimetría y curtosis (exceso) calculadas ",
         "con el método de SPSS (G1 y G2), con su error estándar (EE) entre paréntesis. ",
         "α = alfa de Cronbach; ω = omega total de un factor, calculada solo para puntajes unidimensionales ",
         "(dimensiones o instrumentos sin dimensiones). Los ítems inversos se recodificaron antes de calcularlas. ",
         "— = no corresponde.")
}

# Código R que reproduce ambas tablas (para «Reproducir en R»).
codigo_tablas_tesis <- function(tipo, variables) {
  vs <- paste0('c(', paste0('"', variables, '"', collapse = ", "), ')')
  c("# Requiere: source('R/contrato_allqu_ayllu.R'); source('R/tablas_tesis.R')",
    "# datos <- readRDS('datos_allqu.rds'); meta <- normalizar_contrato_allqu_ayllu(readRDS('metadatos_allqu.rds'), datos)",
    if (identical(tipo, "muestra"))
      paste0("tabla <- tabla_caracteristicas_muestra(datos, ", vs, ", meta)")
    else paste0("tabla <- tabla_descriptivos_varias(datos, ", vs, ", meta)"),
    "print(tabla)")
}
