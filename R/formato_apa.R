# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU v1.2.0 · FORMATO APA 7 COMÚN
# ------------------------------------------------------------
# Una sola fuente para valores p, decimales, nombres de términos,
# rótulos de tabla, notas y referencias. La usan Allqu, Hatun y los
# guiones de «Reproducir en R», de modo que la app y R producen el
# mismo Word.
# ============================================================

ALLQU_FUENTE_APA <- "Times New Roman"

# --- Números -------------------------------------------------

# Parte numérica de p en estilo APA: "< .001" o ".023" (sin cero inicial).
allqu_p_apa <- function(p) {
  vapply(p, function(v) {
    if (length(v) == 0 || is.na(v) || !is.finite(v)) return("")
    if (v < .001) return("< .001")
    sub("^0", "", formatC(v, format = "f", digits = 3))
  }, character(1), USE.NAMES = FALSE)
}

# Texto completo: "p < .001" o "p = .023".
p_texto_apa <- function(p) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) return("p no disponible")
  if (p < .001) return("p < .001")
  paste0("p = ", allqu_p_apa(p))
}

# Número con decimales fijos. sin_cero = TRUE para valores que no pueden
# superar 1 en valor absoluto (r, β, proporciones, V de Cramér).
allqu_num_apa <- function(x, digitos = 2, sin_cero = FALSE) {
  vapply(x, function(v) {
    if (length(v) == 0 || is.na(v) || !is.finite(v)) return("")
    z <- formatC(v, format = "f", digits = digitos)
    if (sin_cero && abs(v) < 1) z <- sub("^(-?)0[.]", "\\1.", z)
    z
  }, character(1), USE.NAMES = FALSE)
}

# --- Nombres ----------------------------------------------------

# Términos de modelos tal como los escribe R -> español legible.
allqu_terminos_apa <- function(x) {
  x <- as.character(x)
  x[x %in% c("(Intercept)", "Intercept")] <- "Intercepto"
  x <- gsub("(?<=\\S):(?=\\S)", " × ", x, perl = TRUE)  # solo interacciones de R (a:b)
  x
}

# Encabezados de columna habituales -> rótulos APA en español.
allqu_columnas_apa <- function(nombres) {
  mapa <- c(
    Termino = "Término", Term = "Término", term = "Término", Estimate = "B", Estimacion = "B",
    `Std. Error` = "EE", SE = "EE", df = "gl", `t value` = "t", `Pr(>|t|)` = "p", p.value = "p",
    `p-valor` = "p", p_valor = "p", logLik = "Log-verosimilitud", Entropia = "Entropía",
    Perfil_minimo = "Perfil más pequeño (n)", Porcentaje_minimo = "Perfil más pequeño (%)",
    Modelo = "Modelo", Perfiles = "Perfiles", Efecto = "Efecto",
    `IC 95% inferior` = "IC 95 % inferior", `IC 95% superior` = "IC 95 % superior",
    `Desv. estándar` = "DE", `Shapiro-Wilk (W)` = "W"
  )
  out <- ifelse(nombres %in% names(mapa), mapa[nombres], nombres)
  out <- gsub("_", " ", out, fixed = TRUE)
  unname(out)
}

# Símbolos estadísticos que APA escribe en cursiva (las letras griegas,
# EE, IC y DE como abreviaturas de palabras no van en cursiva... salvo
# M y DE/SD, que APA sí pone en cursiva).
allqu_es_simbolo_cursiva <- function(x) {
  grepl("^(n|N|M|DE|SD|Mdn|p|t|F|r|rs|B|b|z|W|d|g|gl|df|V|U|H|R²|R2|AIC|BIC)( ?\\(.*\\))?$", x)
}

# Nota con las abreviaturas presentes en la tabla.
allqu_nota_abreviaturas <- function(nombres) {
  def <- c(
    B = "B = coeficiente no estandarizado", EE = "EE = error estándar",
    gl = "gl = grados de libertad", t = "t = estadístico t", p = "p = probabilidad asociada",
    `IC 95 % inferior` = "IC = intervalo de confianza", `IC 95 % superior` = "IC = intervalo de confianza",
    AIC = "AIC = criterio de información de Akaike", BIC = "BIC = criterio de información bayesiano",
    ICL = "ICL = criterio de verosimilitud completada integrada", DE = "DE = desviación estándar",
    M = "M = media", n = "n = número de casos"
  )
  usadas <- unique(unname(def[intersect(names(def), nombres)]))
  if (!length(usadas)) return("")
  paste0(paste(usadas, collapse = "; "), ".")
}

# --- Word ------------------------------------------------------

allqu_fp_texto <- function(bold = FALSE, italic = FALSE, size = 12) {
  officer::fp_text(font.family = ALLQU_FUENTE_APA, font.size = size, bold = bold, italic = italic)
}

# Párrafo con cursivas marcadas como _texto_ o *texto* (como las devuelve
# citation() de R). Así las referencias no muestran guiones bajos ni
# asteriscos sueltos.
# Limpia citas generadas por citation(): DOI duplicado, comillas del título
# y enlaces entre < >.
allqu_ref_limpiar <- function(texto) {
  texto <- gsub("\\s+", " ", texto)
  texto <- gsub("doi:\\S+\\s*<(https://doi[.]org/[^>]+)>", "\\1", texto)
  texto <- gsub("<(https?://[^>]+)>", "\\1", texto)
  texto <- gsub("[\u201c\u201d]", "", texto)
  texto <- gsub("(https://doi[.]org/\\S+?)[.] (https?://\\S+?)[.]?$", "\\1", texto)
  trimws(texto)
}

allqu_fpar_con_cursivas <- function(texto, size = 12, fp_p = officer::fp_par()) {
  texto <- allqu_ref_limpiar(texto)
  partes <- regmatches(texto, gregexpr("\\*[^*]+\\*|[^*]+|[*]", texto))[[1]]
  runs <- lapply(partes, function(z) {
    if (grepl("^\\*[^*]+\\*$", z)) {
      officer::ftext(substr(z, 2, nchar(z) - 1), allqu_fp_texto(italic = TRUE, size = size))
    } else {
      officer::ftext(z, allqu_fp_texto(size = size))
    }
  })
  do.call(officer::fpar, c(runs, list(fp_p = fp_p)))
}

# Nota APA: «Nota.» en cursiva seguido del texto.
allqu_word_nota <- function(doc, nota) {
  if (is.null(nota) || !nzchar(nota)) return(doc)
  nota <- sub("^Nota[.]\\s*", "", nota)
  officer::body_add_fpar(doc, officer::fpar(
    officer::ftext("Nota. ", allqu_fp_texto(italic = TRUE, size = 11)),
    officer::ftext(nota, allqu_fp_texto(size = 11))
  ))
}

# Tabla completa en formato APA 7: «Tabla N» en negrita, título en cursiva,
# solo bordes horizontales, símbolos en cursiva, una fuente y la nota.
allqu_word_tabla_apa <- function(doc, tabla, numero = 1, titulo = "", nota = "",
                                 alinear_izquierda = 1L, anchos = NULL) {
  tabla <- as.data.frame(tabla, check.names = FALSE, stringsAsFactors = FALSE)
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste("Tabla", numero), allqu_fp_texto(bold = TRUE)),
                                                   fp_p = officer::fp_par(padding.top = if (numero > 1) 12 else 0)))
  if (nzchar(titulo)) {
    doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(sub("[.]$", "", titulo), allqu_fp_texto(italic = TRUE))))
  }
  ft <- flextable::flextable(tabla)
  ft <- flextable::border_remove(ft)
  borde <- officer::fp_border(color = "black", width = 1, style = "solid")
  ft <- flextable::hline_top(ft, border = borde, part = "header")
  ft <- flextable::hline_bottom(ft, border = borde, part = "header")
  if (nrow(tabla) > 0) ft <- flextable::hline_bottom(ft, border = borde, part = "body")
  ft <- flextable::font(ft, fontname = ALLQU_FUENTE_APA, part = "all")
  ft <- flextable::fontsize(ft, size = 11, part = "all")
  ft <- flextable::bold(ft, bold = FALSE, part = "header")
  ft <- flextable::italic(ft, italic = FALSE, part = "all")
  cursiva <- which(allqu_es_simbolo_cursiva(names(tabla)))
  if (length(cursiva)) ft <- flextable::italic(ft, j = cursiva, italic = TRUE, part = "header")
  ft <- flextable::align(ft, align = "center", part = "header")
  ft <- flextable::align(ft, align = "center", part = "body")
  if (length(alinear_izquierda) && ncol(tabla) >= 1) {
    ft <- flextable::align(ft, j = alinear_izquierda, align = "left", part = "all")
  }
  ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
  if (!is.null(anchos) && length(anchos) == ncol(tabla)) {
    ft <- flextable::set_table_properties(ft, layout = "fixed")
    ft <- flextable::width(ft, j = seq_len(ncol(tabla)), width = anchos)
  } else {
    ft <- flextable::set_table_properties(ft, layout = "autofit", width = 1)
    ft <- flextable::fit_to_width(ft, max_width = 6.5)
  }
  doc <- flextable::body_add_flextable(doc, ft, align = "left")
  allqu_word_nota(doc, nota)
}

# Grados de libertad: enteros sin decimales; fraccionarios (Satterthwaite,
# Welch) con un decimal.
allqu_gl_apa <- function(x) {
  vapply(x, function(v) {
    if (is.na(v) || !is.finite(v)) return("")
    if (abs(v - round(v)) < 1e-6) return(format(round(v)))
    formatC(v, format = "f", digits = 1)
  }, character(1), USE.NAMES = FALSE)
}

# --- Figuras ----------------------------------------------------
# APA coloca «Figura N», el título y la nota fuera de la imagen. La versión
# que se descarga quita título, subtítulo y pie; en pantalla se conservan.
allqu_figura_publicable <- function(figura) {
  if (inherits(figura, "ggplot")) {
    figura <- figura + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL)
  }
  figura
}

# --- Referencias de paquetes R en APA 7 ---------------------------
# citation() devuelve el estilo propio de R ("Bates D, Mächler M (2015)").
# Aquí se reconstruye cada entrada en APA 7: autores con iniciales y «&»,
# título en tipo oración, revista y volumen en cursiva, DOI como URL, y
# para el software «(Version x) [R package]».
allqu_autores_apa <- function(personas) {
  if (is.null(personas) || !length(personas)) return("")
  iniciales <- function(given) {
    if (is.null(given) || !length(given)) return("")
    partes <- unlist(strsplit(paste(given, collapse = " "), "\\s+"))
    partes <- partes[nzchar(partes)]
    paste(vapply(partes, function(g) {
      if (grepl("^[A-ZÁÉÍÓÚÑ][.]?$", g)) return(paste0(substr(g, 1, 1), "."))
      if (grepl("-", g)) return(paste(paste0(substr(strsplit(g, "-")[[1]], 1, 1), "."), collapse = "-"))
      if (grepl("^[A-Z]{2,3}$", g)) return(paste(paste0(strsplit(g, "")[[1]], "."), collapse = " "))
      paste0(substr(g, 1, 1), ".")
    }, character(1)), collapse = " ")
  }
  nombres <- vapply(seq_along(personas), function(i) {
    p <- personas[[i]]
    fam <- allqu_latex_a_texto(paste(p$family, collapse = " "))
    if (!nzchar(fam) && length(p$given)) {
      partes <- unlist(strsplit(paste(p$given, collapse = " "), "\\s+"))
      if (length(partes) >= 2) { fam <- partes[length(partes)]; p$given <- partes[-length(partes)] }
    }
    ini <- iniciales(p$given)
    if (!nzchar(fam)) return(paste(p$given, collapse = " "))
    if (nzchar(ini)) paste0(fam, ", ", ini) else fam
  }, character(1))
  if (length(nombres) == 1) return(nombres)
  if (length(nombres) > 20) nombres <- c(nombres[1:19], "...", nombres[length(nombres)])
  paste0(paste(nombres[-length(nombres)], collapse = ", "), ", & ", nombres[length(nombres)])
}

allqu_latex_a_texto <- function(x) {
  acentos <- c('\\"a'="ä",'\\"o'="ö",'\\"u'="ü",'\\"A'="Ä",'\\"O'="Ö",'\\"U'="Ü",
               "\\'a"="á","\\'e"="é","\\'i"="í","\\'o"="ó","\\'u"="ú","\\'E"="É",
               "\\`a"="à","\\`e"="è","\\~n"="ñ","\\~N"="Ñ","\\c{c}"="ç","\\ss"="ß")
  for (k in names(acentos)) x <- gsub(k, acentos[[k]], x, fixed = TRUE)
  gsub("[{}]", "", x)
}

allqu_tipo_oracion <- function(titulo) {
  titulo <- gsub("[{}]", "", gsub("\\s+", " ", titulo))
  conservar <- c("R", "Gaussian", "Bayesian", "Monte", "Carlo", "Pearson", "Fisher", "SPSS", "SAS", "I", "II", "III")
  palabras <- strsplit(titulo, " ", fixed = TRUE)[[1]]
  inicio <- TRUE
  for (i in seq_along(palabras)) {
    w <- palabras[i]
    nucleo <- gsub("[^[:alpha:]-]", "", w)
    if (!inicio && grepl("^[[:upper:]][[:lower:]]+(-[[:upper:]]?[[:lower:]]+)*$", nucleo) && !nucleo %in% conservar) {
      palabras[i] <- tolower(w)
    } else if (inicio && grepl("^[[:upper:]][[:lower:]]+(-[[:upper:]][[:lower:]]+)+$", nucleo)) {
      palabras[i] <- paste0(substr(w, 1, 1), tolower(substring(w, 2)))
    }
    inicio <- grepl("[:.?!]$", w)
  }
  paste(palabras, collapse = " ")
}

allqu_cita_paquete_apa <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) return(character())
  cc <- tryCatch(utils::citation(pkg), error = function(e) NULL)
  if (is.null(cc)) return(character())
  version <- tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) "")
  vapply(seq_along(cc), function(i) {
    e <- unclass(cc[i])[[1]]
    tipo <- attr(e, "bibtype"); tipo <- if (is.null(tipo)) "manual" else tolower(tipo)
    campo <- function(n) { v <- e[[n]]; if (is.null(v)) "" else gsub("\\s+", " ", allqu_latex_a_texto(paste(v, collapse = " "))) }
    autores <- allqu_autores_apa(cc[i]$author)
    anio <- campo("year"); if (!nzchar(anio)) anio <- "s. f."
    cab <- paste0(autores, if (grepl("[.]$", autores)) " " else ". ", "(", anio, "). ")
    titulo <- sub("[.]$", "", allqu_tipo_oracion(campo("title")))
    doi <- campo("doi")
    enlace <- if (nzchar(doi)) paste0("https://doi.org/", doi) else campo("url")
    enlace <- sub(",.*$", "", enlace)
    if (tipo == "article") {
      vol <- campo("volume"); num <- campo("number"); pag <- gsub("-+", "–", campo("pages"))
      fuente <- paste0("*", campo("journal"), "*",
                       if (nzchar(vol)) paste0(", *", vol, "*") else "",
                       if (nzchar(num)) paste0("(", num, ")") else "",
                       if (nzchar(pag)) paste0(", ", pag) else "", ".")
      return(trimws(paste0(cab, titulo, ". ", fuente, if (nzchar(enlace)) paste0(" ", enlace) else "")))
    }
    if (tipo %in% c("book", "inbook")) {
      editorial <- campo("publisher")
      return(trimws(paste0(cab, "*", titulo, "*. ", if (nzchar(editorial)) paste0(editorial, ". ") else "", enlace)))
    }
    v <- regmatches(campo("note"), regexpr("[0-9]+([.-][0-9]+)+", campo("note")))
    if (!length(v) || !nzchar(v)) v <- version
    url_cran <- paste0("https://CRAN.R-project.org/package=", pkg)
    trimws(paste0(cab, "*", titulo, "*", if (nzchar(v)) paste0(" (Version ", v, ")") else "", " [R package]. ",
                  if (nzchar(enlace) && grepl("doi[.]org", enlace)) enlace else url_cran))
  }, character(1))
}
