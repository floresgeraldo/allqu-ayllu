# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# La conversión y la exportación se comprueban mediante los datos y su diagnóstico.
tariq_resultado_reproducible <- function(datos, meta, cfg) {
  list(datos = datos, diagnostico = diagnostico_variables_tariq(datos, meta),
       contrato = meta$contrato, formato = cfg$formato)
}

tariq_word_reproducible <- function(file, diagnostico) {
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "Diagnóstico de variables · Allqu Tariq", style = "heading 1")
  tabla <- flextable::autofit(flextable::flextable(diagnostico))
  doc <- flextable::body_add_flextable(doc, tabla)
  print(doc, target = file)
}

tariq_png_reproducible <- function(file, diagnostico) {
  resumen <- data.frame(Revisión = c("Sin observación", "Con observación"),
                        Variables = c(sum(!nzchar(diagnostico$Observacion)),
                                      sum(nzchar(diagnostico$Observacion))))
  figura <- ggplot2::ggplot(resumen, ggplot2::aes(Revisión, Variables)) +
    ggplot2::geom_col(fill = "#315C7D") +
    ggplot2::labs(title = "Diagnóstico de variables", x = NULL, y = "Variables") +
    ggplot2::theme_minimal()
  allqu_guardar_png_r(file, figura, 8, 5)
}

tariq_proyecto_r <- function(file, cfg, resultado, fuente, raiz, leer) {
  datos <- resultado$datos
  allqu_proyecto_reproducible(
    file, "Tariq", "tariq.R", datos, names(datos), nrow(datos), fuente, raiz,
    list(configuracion = cfg, estadisticos = resultado),
    c("R/tariq_reproducible.R", "R/contrato_allqu_ayllu.R",
      "apps/tariq/R/lectores.R", "apps/tariq/R/proyecto_allqu.R", "apps/tariq/R/metadatos_tariq.R"),
    c("ggplot2", "officer", "flextable", "ragg", "DBI", "RSQLite", "rio", "readODS",
      "arrow", "foreign", "fst", "jmvReadWrite", "jsonlite", "openssl", "R.matlab", "readr"),
    leer_fuente = leer
  )
}
