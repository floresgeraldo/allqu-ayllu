# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_conocer_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(
      fill = FALSE,
      class = "hero-card control-superior",
      bslib::card_header(div(class = "titulo-control", "Conozca sus datos")),
      shiny::p("Hatun usa la caracterización hecha en Allqucha. Aquí se revisa la base, no se vuelve a clasificar."),
      shiny::uiOutput(ns("orientacion"))
    ),
    bslib::navset_card_tab(
      bslib::nav_panel("Diccionario", DT::DTOutput(ns("diccionario"))),
      bslib::nav_panel("Cuantitativas", DT::DTOutput(ns("numericas"))),
      bslib::nav_panel("Categóricas / ordinales", DT::DTOutput(ns("categoricas")))
    )
  )
}

mod_conocer_server <- function(id, datos, metadatos = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    output$diccionario <- DT::renderDT({
      d <- datos(); shiny::req(d)
      m <- normalizar_meta_hatun(metadatos(), d)
      if (!nrow(m)) {
        return(DT::datatable(data.frame(Mensaje="La base no tiene caracterización disponible; Hatun usará inferencia mínima como respaldo."), rownames=FALSE))
      }
      cols <- intersect(c("Variable","Etiqueta","Rol","Tipo_medicion","Constructo","Dimension","Origen"), names(m))
      tabla_apa_dt(m[,cols,drop=FALSE])
    })

    output$numericas <- DT::renderDT({
      d <- datos(); shiny::req(d)
      vars <- variables_continuas_hatun(d, metadatos(), incluir_discretas=TRUE, incluir_items=TRUE)
      if (!length(vars)) return(DT::datatable(data.frame(Mensaje = "No hay variables cuantitativas disponibles."), rownames = FALSE))
      tab <- do.call(rbind, lapply(vars, function(v) {
        x <- suppressWarnings(as.numeric(d[[v]]))
        data.frame(
          Variable=v, Rol=rol_hatun(v, metadatos(), d), Tipo=tipo_hatun(v, metadatos(), d),
          N=sum(is.finite(x)), Perdidos=sum(is.na(d[[v]])), Media=round(mean(x,na.rm=TRUE),3),
          DE=round(stats::sd(x,na.rm=TRUE),3), Mediana=round(stats::median(x,na.rm=TRUE),3), check.names=FALSE)
      }))
      tabla_apa_dt(tab)
    })

    output$categoricas <- DT::renderDT({
      d <- datos(); shiny::req(d)
      vars <- variables_categoricas_hatun(d, metadatos(), incluir_ordinal=TRUE)
      if (!length(vars)) return(DT::datatable(data.frame(Mensaje = "No hay variables categóricas u ordinales disponibles."), rownames = FALSE))
      tab <- do.call(rbind, lapply(vars, function(v) {
        x <- d[[v]]
        data.frame(Variable=v, Rol=rol_hatun(v, metadatos(), d), Tipo=tipo_hatun(v, metadatos(), d),
                   N=sum(!is.na(x)), Categorías=length(unique(x[!is.na(x)])), Perdidos=sum(is.na(x)), check.names=FALSE)
      }))
      tabla_apa_dt(tab)
    })

    output$orientacion <- shiny::renderUI({
      d <- datos(); shiny::req(d)
      constantes <- names(d)[vapply(d, function(x) length(unique(x[!is.na(x)])) <= 1, logical(1))]
      faltantes <- sum(is.na(d))
      shiny::tagList(
        if (!length(constantes)) orientacion_caja("🟢 Variabilidad", "No se detectaron variables constantes.", "ok")
        else orientacion_caja("🔴 Variables constantes", paste("Revise:", paste(constantes, collapse=", ")), "error"),
        if (!faltantes) orientacion_caja("🟢 Datos perdidos", "No se detectaron valores perdidos.", "ok")
        else orientacion_caja("🟡 Datos perdidos", paste("La base contiene", faltantes, "celdas vacías. La preparación se gestiona en Allqucha."), "alerta")
      )
    })
  })
}
