# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
library(shiny)
library(bslib)
library(DT)
library(readxl)
library(vroom)
library(haven)
library(psych)

`%||%` <- function(x,y) if (is.null(x)) y else x
source("../../R/contrato_allqu_ayllu.R")
source("../../R/puente_r.R")
source("../../R/referencias_metodologicas.R")

source("../../R/lectura_allqucha.R")

empty_meta <- function(dat) {
  data.frame(
    Variable = names(dat),
    Representa = rep("", ncol(dat)),
    Tipo = vapply(dat, function(x) {
      if (inherits(x, c("Date","POSIXct","POSIXt"))) "Fecha/tiempo"
      else if (is.numeric(x)) "Numérica continua"
      else "Categórica nominal"
    }, character(1)),
    Constructo = "", Dimensión = "",
    Item_inverso_original = FALSE, Recodificar = FALSE, Inverso = FALSE,
    Mínimo = NA_real_, Máximo = NA_real_,
    Etiqueta = names(dat), Origen = "Definido por usuario",
    stringsAsFactors = FALSE, check.names = FALSE
  )
}

# v1.0.46: une metadatos por nombre de columna, no por posición ni por
# cantidad de campos. Los proyectos .allqu pueden traer el contrato canónico
# completo (con Incluir, Caracterizada, alias de compatibilidad, etc.), mientras
# que empty_meta() usa el subconjunto editable de Allqucha. Al crear un nuevo
# puntaje ambos esquemas deben poder convivir sin que rbind() cierre la sesión.
default_meta_value_allqucha <- function(x, n, nombre = "") {
  if (identical(nombre, "Incluir") || identical(nombre, "Caracterizada")) return(rep(TRUE, n))
  if (is.logical(x)) return(rep(FALSE, n))
  if (is.integer(x)) return(rep(NA_integer_, n))
  if (is.numeric(x)) return(rep(NA_real_, n))
  if (inherits(x, "Date")) return(rep(as.Date(NA), n))
  if (inherits(x, c("POSIXct", "POSIXt"))) return(rep(as.POSIXct(NA), n))
  rep("", n)
}

alinear_y_anexar_meta_allqucha <- function(meta, nuevas) {
  m <- as.data.frame(meta, stringsAsFactors = FALSE, check.names = FALSE)
  n <- as.data.frame(nuevas, stringsAsFactors = FALSE, check.names = FALSE)
  if (!nrow(n)) return(m)
  if (!nrow(m) && !ncol(m)) return(n)

  # El contrato normalizado permite completar alias/campos canónicos cuando
  # el metadato existente posee un esquema más amplio que empty_meta().
  canon_n <- tryCatch(normalizar_contrato_allqu_ayllu(n), error = function(e) data.frame())

  for (nm in setdiff(names(m), names(n))) {
    if (nrow(canon_n) == nrow(n) && nm %in% names(canon_n)) n[[nm]] <- canon_n[[nm]]
    else n[[nm]] <- default_meta_value_allqucha(m[[nm]], nrow(n), nm)
  }
  for (nm in setdiff(names(n), names(m))) {
    m[[nm]] <- default_meta_value_allqucha(n[[nm]], nrow(m), nm)
  }

  n <- n[, names(m), drop = FALSE]
  out <- rbind(m, n)
  rownames(out) <- NULL
  out
}

# La etiqueta es solo de presentación. Nunca renombra la columna original.
# Para puntajes, la dimensión tiene prioridad y se muestra sola; si no hay
# dimensión, se usa el constructo. Los ítems conservan su nombre original
# para evitar etiquetas duplicadas dentro de un instrumento.
etiqueta_automatica_allqucha <- function(meta, idx = seq_len(nrow(meta))) {
  if (is.null(meta) || !nrow(meta)) return(meta)
  if (!"Etiqueta" %in% names(meta)) meta$Etiqueta <- meta$Variable
  for (i in idx) {
    rep_i <- trimws(as.character(meta$Representa[i] %||% ""))
    con_i <- trimws(as.character(meta$Constructo[i] %||% ""))
    dim_i <- trimws(as.character(meta$Dimensión[i] %||% ""))
    actual <- trimws(as.character(meta$Etiqueta[i] %||% ""))
    # Una etiqueta escrita por el usuario no se reemplaza automáticamente.
    editable_auto <- !nzchar(actual) || identical(actual, as.character(meta$Variable[i])) ||
      actual %in% c(con_i, dim_i)
    if (!editable_auto) next
    if (identical(rep_i, "Dimensión/puntaje") && nzchar(dim_i)) meta$Etiqueta[i] <- dim_i
    else if (identical(rep_i, "Constructo/puntaje") && nzchar(con_i)) meta$Etiqueta[i] <- con_i
    else if (!identical(rep_i, "Ítem") && nzchar(dim_i)) meta$Etiqueta[i] <- dim_i
    else if (!identical(rep_i, "Ítem") && nzchar(con_i)) meta$Etiqueta[i] <- con_i
    else meta$Etiqueta[i] <- as.character(meta$Variable[i])
  }
  meta
}

allqucha_css <- tags$style(HTML("\n  .aq-shell{max-width:1500px;margin:0 auto;padding:18px 24px 32px;}\n  .aq-head{display:flex;justify-content:space-between;gap:20px;align-items:flex-start;margin-bottom:12px}\n  .aq-head h1{font-size:1.55rem;margin:0}.aq-muted{color:#667085}.aq-status{font-size:.9rem}\n  .aq-metrics{display:flex;gap:10px;flex-wrap:wrap;margin:10px 0 16px}.aq-chip{padding:7px 11px;border:1px solid #d7dce3;border-radius:999px;background:#fff}\n  .aq-grid{display:grid;grid-template-columns:minmax(0,1fr) 320px;gap:16px}.aq-panel{border:1px solid #dfe3e8;border-radius:14px;background:white;padding:15px}\n  .aq-actions{display:flex;gap:8px;flex-wrap:wrap;align-items:center}.aq-guide{background:#f7f9fc;border-radius:12px;padding:12px;margin-top:12px}.aq-code{background:#101828;color:#f2f4f7;padding:15px;border-radius:12px;white-space:pre-wrap;font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:.86rem}\n  .aq-instrument{border:1px solid #dfe3e8;border-radius:14px;padding:14px;margin-bottom:12px}.aq-tree{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;white-space:pre-wrap}.aq-ready{background:#ecfdf3;border:1px solid #abefc6;padding:13px;border-radius:12px}.aq-warn{background:#fffaeb;border:1px solid #fedf89;padding:13px;border-radius:12px}\n  .aq-stepper{display:grid;grid-template-columns:repeat(4,1fr);gap:8px;margin:4px 0 16px}.aq-step{border:1px solid #d7dce3;border-radius:12px;padding:10px 12px;background:#fff}.aq-step strong{display:block}.aq-step.done{background:#ecfdf3;border-color:#abefc6}.aq-step.current{background:#eff8ff;border-color:#84caff}.aq-overview{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:10px;margin:0 0 16px}.aq-overview-card{border:1px solid #dfe3e8;border-radius:12px;padding:12px;background:#fff}.aq-overview-card strong{font-size:1.1rem}.aq-help-inline{font-size:.9rem;color:#667085;margin-top:-6px;margin-bottom:10px}.aq-section-intro{margin-bottom:12px}.aq-table-note{background:#f7f9fc;border-left:4px solid #84caff;padding:10px 12px;border-radius:8px;margin-bottom:12px}
  @media(max-width:900px){.aq-grid{grid-template-columns:1fr}.aq-shell{padding:12px}.aq-stepper{grid-template-columns:1fr 1fr}.aq-overview{grid-template-columns:1fr}}\n"))

allqucha_aula_ui <- function(contexto = c("datos","variables","instrumentos","atipicos","r")) {
  contexto <- match.arg(contexto)
  textos <- list(
    datos=list(caso="Tiene una base de resultados de su aula y necesita comprobar que cada fila, variable y valor perdido representan lo que usted cree.", aporta="Preparar bien la base evita que una decisión posterior dependa de errores de estructura o codificación.", limite="Limpiar datos no debe significar borrar observaciones incómodas; cada transformación debe tener una razón verificable."),
    variables=list(caso="Su base contiene puntajes, grupos, momentos e identificadores y necesita decirle al programa qué representa cada variable.", aporta="Caracterizar correctamente la medición ayuda a que los análisis posteriores ofrezcan opciones pertinentes.", limite="Que una variable use números no significa que sea necesariamente cuantitativa continua; el significado sustantivo importa."),
    instrumentos=list(caso="Su cuestionario incluye ítems invertidos y dimensiones que necesita convertir en puntajes analizables.", aporta="Documenta inversión, composición y reglas de datos faltantes antes de calcular puntajes.", limite="Una puntuación computable no garantiza por sí sola que el instrumento sea válido para el uso que desea darle."),
    atipicos=list(caso="Al revisar resultados aparecen estudiantes con valores poco frecuentes o combinaciones inusuales.", aporta="z, IQR y Mahalanobis ayudan a localizar casos que merecen revisión antes del análisis.", limite="Ser atípico no significa ser un error ni justifica eliminar automáticamente al estudiante de la base."),
    r=list(caso="Quiere llevar a R la base que ya preparó y conservar un registro de las transformaciones realizadas.", aporta="RDS, CSV e historial R hacen visible cómo quedó la base y permiten continuar fuera de la interfaz.", limite="La exportación no reemplaza comprender las decisiones de preparación; revise siempre tipos, niveles y transformaciones en R.")
  )
  z <- textos[[contexto]]
  tags$details(class="aula-ayuda-plegable", tags$summary(strong("Ver un ejemplo de investigación de aula")),
    div(class="aula-ayuda-contenido", p(strong("Un caso posible. "),z$caso), p(strong("Qué podría aportar este paso. "),z$aporta), p(strong("Qué no debería asumirse. "),z$limite), p(strong("¿Cómo podría crecer este estudio? "),"Una base trazable permite pasar de una descripción de un aula a comparaciones, modelos más complejos o reproducción en R sin perder el origen de las decisiones.")))
}

allqucha_ui <- function(id = NULL) {
  ns <- if (is.null(id)) function(x) x else shiny::NS(id)

  div(
    class = "aq-shell",
    allqucha_css,
    div(
      class = "suite-route-tabs suite-main-tabs allqucha-main-tabs",
      navset_pill(
        id = ns("aq_tab"),
      nav_panel("Datos",
        allqucha_aula_ui("datos"),
        # v1.2.0: en la suite integrada la bienvenida ya ofrece estas opciones;
        # repetirlas aquí empujaba el importador fuera de la primera pantalla.
        if (!isTRUE(getOption("allqu.integrated"))) div(
          class = "aq-entry-guide",
          div(class = "aq-entry-title", strong("¿Cómo desea comenzar?")),
          div(
            class = "aq-entry-grid",
            div(
              class = "aq-entry-option",
              strong("Preparar una base de datos"),
              p("Cargue aquí un archivo compatible para revisar, limpiar y caracterizar sus variables antes del análisis.")
            ),
            div(
              class = "aq-entry-option",
              strong("Abrir o guardar un proyecto Allqu"),
              p("Si ya dispone de un archivo .allqu, use el botón Proyecto. Desde allí también puede guardar y descargar su proyecto en cualquier momento.")
            ),
            div(
              class = "aq-entry-option",
              strong("Convertir otros formatos"),
              p("Allqu Tariq permite convertir archivos de datos compatibles en proyectos Allqu y exportar proyectos Allqu a otros formatos."),
              p(class = "small text-muted", "Allqu Tariq está en la suite completa (menú: Convertir archivos) y funciona sin internet.")
            )
          )
        ),
        card(fill=FALSE,
          card_header("Base de trabajo"),
          fileInput(ns("archivo"), "Seleccione su archivo de datos (Excel, CSV, SPSS o Stata)", accept=c(".xlsx",".xls",".csv",".sav",".dta"),
                    buttonLabel = "Buscar archivo…", placeholder = "Ningún archivo seleccionado", width = "100%"),
          tags$details(class = "aq-ejemplos",
            tags$summary(strong("¿Quiere practicar? Use una base de ejemplo")),
            p(class = "aq-help-inline", "Bases simuladas para aprender y enseñar. No corresponden a personas reales."),
            layout_columns(col_widths = c(8, 4),
              selectInput(ns("ejemplo_base"), NULL, choices = c(
                "1. Encuesta a universitarios: ansiedad, autoeficacia, bienestar y rendimiento" = "ejemplo1_encuesta_universitarios.xlsx",
                "2a. Programa de tutoría: pre, post y seguimiento (una fila por estudiante)" = "ejemplo2_tutoria_ancho.xlsx",
                "2b. Programa de tutoría: formato largo (una fila por medición)" = "ejemplo2_tutoria_largo.xlsx"), width = "100%"),
              div(actionButton(ns("cargar_ejemplo"), "Cargar ejemplo", class = "btn-outline-primary"),
                  downloadButton(ns("descargar_ejemplo"), "Descargar base", class = "btn-outline-primary"))
            ),
            div(class = "aq-ejemplos-docs",
              span("Antes de empezar, lea: "),
              downloadButton(ns("descargar_guia_ejemplos"), "Guía explicativa (Word)", class = "btn-outline-primary btn-sm"),
              downloadButton(ns("descargar_codigos_word"), "Libro de códigos (Word)", class = "btn-outline-primary btn-sm"),
              downloadButton(ns("descargar_codigos_excel"), "Libro de códigos (Excel)", class = "btn-outline-primary btn-sm"))
          ),
          uiOutput(ns("data_metrics")),
          DTOutput(ns("data_preview"))
        ),
        card(fill=FALSE,
          card_header("Preparar datos"),
          layout_columns(
            div(
              textInput(ns("missing_codes"), "¿Su base usa códigos para indicar ‘sin respuesta’?", placeholder="Ej.: 99, 999, -1"),
              p(class="aq-help-inline", "Si 99 significa ‘no respondió’, escriba 99. Para varios códigos, sepárelos con comas.")
            ),
            radioButtons(ns("missing_rule"), "¿Qué hacer con casos que tienen datos perdidos?", c("No eliminar automáticamente"="none","Eliminar si superan un porcentaje"="threshold")),
            conditionalPanel("input.missing_rule === 'threshold'", numericInput(ns("missing_pct"), "Porcentaje máximo permitido", 20, min=0,max=100,step=5), ns=ns),
            checkboxInput(ns("drop_empty"), "Eliminar filas completamente vacías", TRUE),
            checkboxInput(ns("drop_dupes"), "Eliminar duplicados exactos", TRUE),
            col_widths=c(4,4,4,4,4)
          ),
          div(class="aq-actions", actionButton(ns("apply_clean"), "Aplicar preparación", class="btn-primary"), actionButton(ns("undo_clean"), "Volver a la base original", class="btn-outline-secondary")),
          uiOutput(ns("clean_summary"))
        )
      ),
      nav_panel("Variables",
        allqucha_aula_ui("variables"),
        div(class="aq-grid",
          div(class="aq-panel",
            h4("Revise y caracterice sus variables"),
            tags$details(class="aq-table-note suite-plegable", tags$summary("Haga clic en las filas para elegir variables y caracterícelas con el formulario de la derecha."), p("Puede elegir varias que cumplan la misma función. Función, tipo de medida, constructo e inversos se cambian con el formulario. En la tabla puede corregir dimensión, mínimo, máximo y «Nombre en tablas», que se usa en los reportes sin cambiar el nombre interno. El constructo queda protegido en las demás aplicaciones.")),
            uiOutput(ns("variable_status")),
            uiOutput(ns("variable_pendientes")),
            DTOutput(ns("variables_table"))
          ),
          div(class="aq-panel",
            h4("Caracterizar variables seleccionadas"),
            uiOutput(ns("bulk_seleccion")),
            selectInput(ns("bulk_rep"), "¿Qué función cumple?", choices=c(
              "Seleccione…"="",
              "Identifica cada caso"="Identificador",
              "Describe a las personas"="Sociodemográfica",
              "Describe el contexto"="Contexto",
              "Indica grupo, condición o intervención"="Condición/intervención",
              "Momento (longitudinal)"="Temporal",
              "Es un resultado o rendimiento"="Resultado/rendimiento",
              "Es un puntaje de constructo"="Constructo/puntaje",
              "Es un puntaje de dimensión"="Dimensión/puntaje",
              "Es un ítem de instrumento"="Ítem",
              "Otra función"="Otra")),
            selectInput(ns("bulk_type"), "¿Cómo está medida?", choices=c(
              "Seleccione…"="",
              "Categorías sin orden"="Categórica nominal",
              "Categorías con orden"="Ordinal",
              "Número entero / conteo"="Numérica discreta",
              "Número continuo"="Numérica continua",
              "Fecha o tiempo"="Fecha/tiempo",
              "Texto o identificador"="Texto/identificador")),
            textInput(ns("bulk_construct"), "Constructo", placeholder="Solo si corresponde"),
            textInput(ns("bulk_dimension"), "Dimensión", placeholder="Solo si corresponde"),
            uiOutput(ns("bulk_inversos")),
            layout_columns(numericInput(ns("bulk_min"), "Mínimo", NA), numericInput(ns("bulk_max"), "Máximo", NA)),
            actionButton(ns("apply_bulk"), "Aplicar a seleccionadas", class="btn-primary"),
            div(class="aq-guide",
              tags$details(tags$summary("Guía rápida para caracterizar variables"),
                tags$ul(
                  tags$li("Identificador: código del caso."), tags$li("Sociodemográfica: edad, sexo u otras características personales."),
                  tags$li("Contexto: aula, centro, turno, país."), tags$li("Condición/intervención: grupo experimental, tratamiento o condición."),
                  tags$li("Momento (longitudinal): identifica mediciones sucesivas de las mismas personas en una base larga, por ejemplo T1, T2, T3 y T4."),
                  tags$li("Resultado/rendimiento: nota, pretest, postest u otro resultado. Pretest y postest siguen siendo resultados continuos cuando están en columnas separadas."), tags$li("Constructo/puntaje: puntuación ya existente de un constructo."),
                  tags$li("Dimensión/puntaje: puntuación ya existente de una dimensión."), tags$li("Ítem: reactivo que pertenece a un instrumento."),
                  tags$li("Tipo describe cómo está medida; Función describe qué papel cumple en el estudio.")
                )
              )
            )
          )
        )
      ),
      nav_panel("Instrumentos", allqucha_aula_ui("instrumentos"), uiOutput(ns("instrument_ui"))),
      nav_panel("Casos atípicos",
        allqucha_aula_ui("atipicos"),
        div(class="aq-panel",
          h4("Revisar casos atípicos"),
          p("Identifique observaciones inusuales antes del análisis. Un caso detectado no se elimina automáticamente: primero se revisa y después usted decide."),
          div(class="aq-guia-inicio",
            strong("Para comenzar"),
            tags$ol(
              tags$li("Seleccione las variables numéricas que desea revisar."),
              tags$li("Elija uno o más criterios de detección."),
              tags$li("Revise los casos señalados antes de excluir o restaurar observaciones.")
            )
          ),
          tags$details(class="ayuda-plegable",
            tags$summary(strong("Ver criterios y ejemplo")),
            div(class="ayuda-contenido",
              tags$dl(
                tags$dt("Valores extremos individuales (z)"),
                tags$dd("Señala valores muy alejados del promedio de una variable."),
                tags$dt("Regla del boxplot (IQR)"),
                tags$dd("Señala valores situados fuera de los límites habituales de la distribución."),
                tags$dt("Combinaciones inusuales (Mahalanobis)"),
                tags$dd("Busca combinaciones poco habituales al considerar conjuntamente dos o más variables.")
              ),
              div(class="aq-ejemplo",
                strong("Ejemplo"),
                p("Un participante puede no ser extremo en ninguna variable por separado y, aun así, presentar una combinación inusual de puntajes. Por eso Mahalanobis puede aportar información adicional cuando se revisan varias variables.")
              ),
              p("Los criterios detectan casos para revisión. No determinan por sí solos que un dato sea erróneo ni que deba excluirse.")
            )
          ),
          h5(class="aq-config-titulo", "Configuración"),
          uiOutput(ns("outlier_controls")),
          h5(class="aq-resultados-titulo", "Resultados de la revisión"),
          uiOutput(ns("outlier_status")),
          DTOutput(ns("outlier_table")),
          uiOutput(ns("outlier_plot_ui")),
          tags$details(class="aq-decision-casos",
            tags$summary(strong("Decisiones sobre los casos revisados")),
            p(class="aq-help-inline", "Seleccione filas de la tabla y aplique una decisión. La base original permanece preservada."),
            div(class="aq-actions",
              actionButton(ns("exclude_outliers"), "Excluir seleccionados", class="btn-outline-danger"),
              actionButton(ns("restore_outliers"), "Restaurar seleccionados", class="btn-outline-primary"),
              actionButton(ns("restore_all_outliers"), "Restaurar todos", class="btn-outline-secondary")
            )
          ),
          tags$details(class="mt-3",
            tags$summary(strong("Método y referencias")),
            allqu_metodo_referencias_ui(c("tukey_outliers", "mahalanobis"),
              "La detección señala casos para revisión. Allqucha no elimina observaciones automáticamente y conserva una bitácora reversible.")
          )
        )
      ),
      nav_panel("Preparar para R",
        allqucha_aula_ui("r"),
        div(class="suite-bridge-note", h4("Lleve su base preparada a R"), p("Descargue la base tal como quedó después de sus decisiones en Allqucha. El historial explica las transformaciones para que pueda reconocer y reproducir progresivamente la preparación en R.")),
        div(class="aq-actions", downloadButton(ns("base_rds_r"), "Base RDS"), downloadButton(ns("base_csv_r"), "Base CSV"), downloadButton(ns("historial_r"), "Historial .R")),
        uiOutput(ns("code_history_ui"))
      ),
      nav_panel("Continuar", uiOutput(ns("continue_ui")))
      )
    )
  )
}

# Ejecución independiente: la misma UI, sin namespace de módulo.
legacy_ui <- allqucha_ui()

legacy_server <- function(input, output, session, shared=NULL) {
  standalone <- is.null(shared)
  rv <- reactiveValues(original=NULL, data=NULL, meta=NULL, code=list(), scores=list(), reliability=list(), purpose=list(),
                       clean_audit=NULL, inverse_flags=list(),
                       outlier_base=NULL, outlier_excluded=integer(), outlier_candidates=NULL, outlier_audit=data.frame())

  sync_meta_with_data <- function(default_construct = NULL, default_variable = NULL) {
    if (is.null(rv$data)) return(invisible())
    if (is.null(rv$meta)) rv$meta <- empty_meta(rv$data)

    faltantes <- setdiff(names(rv$data), rv$meta$Variable)
    if (length(faltantes)) {
      nuevas <- empty_meta(rv$data[faltantes])
      if (!is.null(default_variable) && default_variable %in% nuevas$Variable) {
        i <- match(default_variable, nuevas$Variable)
        nuevas$Representa[i] <- "Constructo/puntaje"
        nuevas$Tipo[i] <- "Numérica continua"
        nuevas$Constructo[i] <- default_construct %||% ""
      }
      rv$meta <- alinear_y_anexar_meta_allqucha(rv$meta, nuevas)
    }

    sobrantes <- setdiff(rv$meta$Variable, names(rv$data))
    if (length(sobrantes)) rv$meta <- rv$meta[!rv$meta$Variable %in% sobrantes,,drop=FALSE]
    invisible()
  }

  mark_shared <- function(){
    if (standalone) return(invisible())
    sync_meta_with_data()
    datos_validados <- tryCatch(
      allqu_validate_data(as.data.frame(rv$data, check.names = FALSE)),
      error = function(e) {
        showNotification(paste0("No se puede activar la base: ", conditionMessage(e)),
                         type = "error", duration = NULL)
        NULL
      }
    )
    if (is.null(datos_validados)) return(invisible(FALSE))
    original_validado <- tryCatch(
      allqu_validate_data(as.data.frame(rv$original %||% datos_validados, check.names = FALSE)),
      error = function(e) datos_validados
    )
    rv$data <- datos_validados
    rv$original <- original_validado
    shared$datos_originales <- original_validado
    shared$datos_activos <- datos_validados
    contrato <- normalizar_contrato_allqu_ayllu(rv$meta, datos_validados, propositos = rv$purpose)
    shared$metadatos_variables <- contrato
    shared$instrumentos <- instrumentos_desde_contrato(contrato, rv$data)
    shared$allqucha_state <- list(meta=rv$meta, contrato=contrato, instrumentos=shared$instrumentos,
                                  scores=rv$scores, reliability=rv$reliability,
                                  purpose=rv$purpose, code=rv$code,
                                  outlier_base=rv$outlier_base, outlier_excluded=rv$outlier_excluded, outlier_audit=rv$outlier_audit)

    if (!is.null(rv$data)) {
      id <- shared$base_activa_id %||% "allqucha"
      bases <- isolate(shared$bases %||% list())
      previo <- bases[[id]] %||% list()
      bases[[id]] <- list(
        id = id,
        etiqueta = previo$etiqueta %||% shared$nombre_archivo %||% "Base Allqucha",
        datos = as.data.frame(rv$data, check.names = FALSE),
        origen = previo$origen %||% shared$nombre_archivo %||% "Allqucha",
        metadatos = contrato,
        actualizado = as.character(Sys.time())
      )
      shared$bases <- bases
      shared$base_activa_id <- id
    }
    if (!is.null(shared$dirty)) shared$dirty <- TRUE
  }
  registrar_preparacion_r <- function(paso) {
    if (standalone || is.null(shared$archivo_fuente_r)) return(invisible())
    fuente <- shared$archivo_fuente_r
    fuente$pasos <- c(fuente$pasos, list(paso))
    shared$archivo_fuente_r <- fuente
  }

  append_code <- function(title, code){ rv$code[[length(rv$code)+1L]] <- list(title=title, code=code, time=Sys.time()); mark_shared() }

  cargar_base_allqucha <- function(ruta, nombre) {
    dat <- read_allqucha_data(ruta, nombre)
    rv$original <- dat; rv$data <- dat; rv$meta <- empty_meta(dat); rv$code <- list(); rv$scores <- list(); rv$reliability <- list(); rv$outlier_base <- NULL; rv$outlier_excluded <- integer(); rv$outlier_candidates <- NULL; rv$outlier_audit <- data.frame()
    if (!standalone) {
      shared$archivo_fuente_r <- list(nombre = nombre, ruta = ruta, pasos = list())
      shared$nombre_archivo <- nombre
      shared$base_activa_id <- "allqucha"
    }
    append_code("Importación", paste0("# Importe su archivo con el paquete correspondiente.\n# Archivo: ", nombre))
    mark_shared()
  }
  ruta_ejemplo_allqucha <- function(archivo) {
    candidatas <- c(file.path("inst", "ejemplos", archivo), file.path("..", "..", "inst", "ejemplos", archivo),
                    file.path(getOption("allqu.raiz", "."), "inst", "ejemplos", archivo))
    hit <- candidatas[file.exists(candidatas)]
    if (length(hit)) normalizePath(hit[1]) else NA_character_
  }
  observeEvent(input$cargar_ejemplo, {
    archivo <- input$ejemplo_base; req(archivo)
    ruta <- ruta_ejemplo_allqucha(archivo)
    if (is.na(ruta)) { showNotification("No se encontró la base de ejemplo en la instalación.", type = "error"); return() }
    tryCatch({
      cargar_base_allqucha(ruta, archivo)
      showNotification("Base de ejemplo cargada. Recuerde: son datos simulados.", type = "message", duration = 6)
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
  })
  descarga_ejemplo_fija <- function(archivo) downloadHandler(
    filename = function() archivo,
    content = function(file) file.copy(ruta_ejemplo_allqucha(archivo), file)
  )
  output$descargar_guia_ejemplos <- descarga_ejemplo_fija("guia_bases_ejemplo.docx")
  output$descargar_codigos_word <- descarga_ejemplo_fija("libro_de_codigos_bases_ejemplo.docx")
  output$descargar_codigos_excel <- descarga_ejemplo_fija("libro_de_codigos_bases_ejemplo.xlsx")
  output$descargar_ejemplo <- downloadHandler(
    filename = function() input$ejemplo_base %||% "ejemplo.xlsx",
    content = function(file) file.copy(ruta_ejemplo_allqucha(input$ejemplo_base), file)
  )

  observeEvent(input$archivo, {
    req(input$archivo)
    tryCatch({
      dat <- read_allqucha_data(input$archivo$datapath, input$archivo$name)
      rv$original <- dat; rv$data <- dat; rv$meta <- empty_meta(dat); rv$code <- list(); rv$scores <- list(); rv$reliability <- list(); rv$outlier_base <- NULL; rv$outlier_excluded <- integer(); rv$outlier_candidates <- NULL; rv$outlier_audit <- data.frame()
      if (!standalone) {
        shared$archivo_fuente_r <- list(nombre = input$archivo$name, ruta = input$archivo$datapath, pasos = list())
        shared$nombre_archivo <- input$archivo$name
        shared$base_activa_id <- "allqucha"
      }
      append_code("Importación", paste0("# Importe su archivo con el paquete correspondiente.\n# Archivo: ", input$archivo$name))
      mark_shared()
      showNotification("Base importada correctamente.", type = "message")
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 10)
    })
  })

  observe({
    if (standalone || !is.null(rv$data) || is.null(shared$datos_activos)) return()
    rv$original <- shared$datos_originales %||% shared$datos_activos
    rv$data <- shared$datos_activos
    st <- shared$allqucha_state %||% list()
    if (!is.null(st$meta)) {
      rv$meta <- st$meta
    } else if (!is.null(shared$metadatos_variables)) {
      cm <- normalizar_contrato_allqu_ayllu(shared$metadatos_variables, rv$data)
      rv$meta <- data.frame(
        Variable=cm$Variable, Representa=cm$Representa, Tipo=cm$Tipo,
        Constructo=cm$Constructo, `Dimensión`=cm$Dimension,
        Item_inverso_original=cm$Item_inverso_original, Recodificar=cm$Recodificar, Inverso=cm$Inverso,
        `Mínimo`=cm$Minimo, `Máximo`=cm$Maximo, Etiqueta=cm$Etiqueta, Origen=cm$Origen,
        stringsAsFactors=FALSE, check.names=FALSE
      )
    } else rv$meta <- empty_meta(rv$data)
    rv$scores <- st$scores %||% list(); rv$reliability <- st$reliability %||% list()
    rv$purpose <- st$purpose %||% list(); rv$code <- st$code %||% list()
    rv$outlier_base <- st$outlier_base %||% NULL; rv$outlier_excluded <- st$outlier_excluded %||% integer(); rv$outlier_audit <- st$outlier_audit %||% data.frame()
  })


  output$ux_stepper <- renderUI({
    tiene_base <- !is.null(rv$data)
    tiene_meta <- tiene_base && !is.null(rv$meta)
    ins_n <- if(tiene_meta) length(instruments()) else 0L
    listo <- tiene_base && tiene_meta
    pasos <- list(
      c("1", "Datos", if(tiene_base) "done" else "current"),
      c("2", "Caracterizar variables", if(tiene_meta) "done" else if(tiene_base) "current" else ""),
      c("3", "Instrumentos y puntajes", if(ins_n > 0) "done" else if(tiene_meta) "current" else ""),
      c("4", "Base lista", if(listo) "done" else "")
    )
    div(class="aq-stepper", lapply(pasos, function(x)
      div(class=paste("aq-step", x[[3]]), strong(paste0(x[[1]], ". ", x[[2]])),
          span(if(x[[3]] == "done") "✓ Completado" else if(x[[3]] == "current") "Ahora" else "Pendiente"))))
  })

  output$ux_overview <- renderUI({
    if(is.null(rv$data)) return(div(class="aq-guide", strong("Empiece cargando su base."), p("Allqucha le ayudará a prepararla y dejarla lista para el análisis.")))
    meta <- rv$meta %||% empty_meta(rv$data)
    if (!"Representa" %in% names(meta)) meta$Representa <- rep("", nrow(meta))
    if (!"Tipo" %in% names(meta)) meta$Tipo <- rep("", nrow(meta))
    if (!"Constructo" %in% names(meta)) meta$Constructo <- rep("", nrow(meta))
    if (!"Etiqueta" %in% names(meta)) meta$Etiqueta <- meta$Variable
    representa <- ifelse(is.na(meta$Representa), "", as.character(meta$Representa))
    tipo <- ifelse(is.na(meta$Tipo), "", as.character(meta$Tipo))
    constructo <- ifelse(is.na(meta$Constructo), "", as.character(meta$Constructo))
    n_items <- sum(representa == "Ítem")
    n_cat <- sum(grepl("Categórica|Ordinal", tipo))
    n_num <- sum(grepl("Numérica", tipo))
    n_ins <- length(unique(constructo[representa == "Ítem" & nzchar(constructo)]))
    div(class="aq-overview",
      div(class="aq-overview-card", strong(ncol(rv$data)), div("variables en la base"), small(paste(n_num,"numéricas ·",n_cat,"categóricas"))),
      div(class="aq-overview-card", strong(n_items), div("ítems identificados"), small(if(n_items) "Puede organizarlos por constructo y dimensión." else "Caracterícelos en la pestaña Variables.")),
      div(class="aq-overview-card", strong(n_ins), div("instrumentos identificados"), small(if(n_ins) "Listos para revisar puntajes y confiabilidad." else "Aparecerán al asignar constructos a los ítems."))
    )
  })

  output$variable_status <- renderUI({
    req(rv$meta)
    n <- nrow(rv$meta)
    sin_funcion <- sum(!nzchar(trimws(rv$meta$Representa %||% "")))
    items <- sum(rv$meta$Representa == "Ítem", na.rm=TRUE)
    div(class="aq-metrics",
      div(class="aq-chip", strong(n), " variables"),
      div(class="aq-chip", strong(items), " ítems"),
      div(class=if(sin_funcion) "aq-chip aq-warn" else "aq-chip", strong(sin_funcion), " sin función definida")
    )
  })

  output$project_status <- renderUI({ if(is.null(rv$data)) span("Sin base cargada") else span(strong(nrow(rv$data)), " casos · ", strong(ncol(rv$data)), " variables") })
  output$data_metrics <- renderUI({ req(rv$data); dat <- rv$data; nas <- is.na(dat); div(class="aq-metrics", div(class="aq-chip", strong(nrow(dat)), " casos"), div(class="aq-chip", strong(ncol(dat)), " variables"), div(class="aq-chip", strong(sum(rowSums(nas)>0)), " casos con datos faltantes"), div(class="aq-chip", strong(sum(nas)), " celdas vacías")) })
  output$data_preview <- renderDT({
    validate(need(!is.null(rv$data), "Cargue o abra una base para ver la vista previa."))
    req(rv$data); datatable(head(rv$data, 100), options=list(scrollX=TRUE,pageLength=12), rownames=FALSE) })

  observeEvent(input$apply_clean, {
    req(rv$original); dat <- rv$original
    n_inicial <- nrow(dat)
    codes <- trimws(unlist(strsplit(input$missing_codes %||% "", ","))); codes <- codes[nzchar(codes)]
    if (length(codes)) for (j in seq_along(dat)) dat[[j]][as.character(dat[[j]]) %in% codes] <- NA

    antes_vacias <- nrow(dat)
    if (isTRUE(input$drop_empty)) dat <- dat[rowSums(!is.na(dat))>0,,drop=FALSE]
    n_vacias <- antes_vacias - nrow(dat)

    antes_umbral <- nrow(dat)
    if (identical(input$missing_rule,"threshold")) dat <- dat[rowMeans(is.na(dat)) <= (input$missing_pct/100),,drop=FALSE]
    n_umbral <- antes_umbral - nrow(dat)

    antes_dupes <- nrow(dat)
    if (isTRUE(input$drop_dupes)) dat <- dat[!duplicated(dat),,drop=FALSE]
    n_dupes <- antes_dupes - nrow(dat)

    rownames(dat) <- NULL; rv$data <- dat
    rv$outlier_base <- NULL; rv$outlier_excluded <- integer(); rv$outlier_candidates <- NULL; rv$outlier_audit <- data.frame()
    rv$clean_audit <- list(
      n_inicial=n_inicial, n_final=nrow(dat),
      eliminados=n_inicial-nrow(dat),
      pct=if(n_inicial) 100*(n_inicial-nrow(dat))/n_inicial else 0,
      vacias=n_vacias, umbral=n_umbral, duplicados=n_dupes,
      missing_pct=input$missing_pct %||% NA_real_
    )
    code <- c("base_limpia <- datos", if(length(codes)) paste0("# Convertir códigos ", paste(codes, collapse=", "), " a NA"), if(isTRUE(input$drop_empty)) "base_limpia <- base_limpia[rowSums(!is.na(base_limpia)) > 0, ]", if(identical(input$missing_rule,"threshold")) paste0("base_limpia <- base_limpia[rowMeans(is.na(base_limpia)) <= ", input$missing_pct/100, ", ]"), if(isTRUE(input$drop_dupes)) "base_limpia <- base_limpia[!duplicated(base_limpia), ]")
    registrar_preparacion_r(list(
      accion = "limpieza",
      descripcion = "Aplicar códigos perdidos y filtros de filas desde la base original.",
      codigos = codes, vacias = isTRUE(input$drop_empty),
      umbral = if (identical(input$missing_rule, "threshold")) input$missing_pct / 100,
      duplicados = isTRUE(input$drop_dupes)
    ))
    append_code("Preparación de datos", paste(code, collapse="\n")); mark_shared()
  })
  observeEvent(input$undo_clean, { req(rv$original); rv$data <- rv$original; rv$clean_audit <- NULL; rv$outlier_base <- NULL; rv$outlier_excluded <- integer(); rv$outlier_candidates <- NULL; rv$outlier_audit <- data.frame(); registrar_preparacion_r(list(accion = "reiniciar", descripcion = "Volver a la base original.")); append_code("Deshacer preparación", "base_limpia <- datos"); mark_shared() })
  output$clean_summary <- renderUI({
    req(rv$data, rv$original)
    n0 <- nrow(rv$original); n1 <- nrow(rv$data); elim <- n0-n1
    pct <- if(n0) 100*elim/n0 else 0
    audit <- rv$clean_audit
    tagList(
      div(class="aq-metrics",
          div(class="aq-chip", "Antes: ", strong(n0), " casos"),
          div(class="aq-chip", "Ahora: ", strong(n1), " casos"),
          div(class="aq-chip", "Excluidos: ", strong(elim)),
          div(class="aq-chip", "Porcentaje excluido: ", strong(sprintf("%.1f%%",pct)))),
      if(!is.null(audit)) div(
        class=if(pct>=20) "aq-warn" else "aq-guide",
        strong("Trazabilidad de la preparación"),
        p(paste0("Filas vacías eliminadas: ",audit$vacias,
                 " · Por umbral de faltantes: ",audit$umbral,
                 " · Duplicados exactos: ",audit$duplicados,".")),
        if(pct>=20) p("Se eliminó al menos 20% de la base. Revise la decisión antes de continuar.")
      )
    )
  })

  output$variables_table <- renderDT({
    req(rv$meta)
    if (!"Etiqueta" %in% names(rv$meta)) rv$meta$Etiqueta <- rv$meta$Variable
    idx_constructo <- match("Constructo", names(rv$meta)) - 1L
    # v1.2.0: Función, Tipo e inversos solo se cambian con el formulario
    # (menús), para evitar valores escritos a mano que no se reconocen.
    bloqueadas <- c(0L, idx_constructo, match(c("Representa", "Tipo", "Item_inverso_original", "Recodificar"), names(rv$meta)) - 1L)
    bloqueadas <- bloqueadas[is.finite(bloqueadas) & bloqueadas >= 0]
    # v1.2.0: la vista muestra Sí/No y nombres legibles; los datos internos
    # (rv$meta) conservan sus nombres y valores lógicos.
    vista <- rv$meta
    # Ningún valor lógico se muestra como TRUE/FALSE: todo campo lógico se lee como Sí/No.
    for (col in names(vista)) {
      v <- vista[[col]]
      if (is.logical(v) || col %in% c("Item_inverso_original","Recodificar","Inverso") ||
          (is.character(v) && length(v) && all(toupper(v[!is.na(v) & nzchar(v)]) %in% c("TRUE","FALSE")) && any(!is.na(v) & nzchar(v)))) {
        vista[[col]] <- ifelse(toupper(as.character(v)) %in% "TRUE", "Sí", "No")
      }
      if (is.character(vista[[col]])) vista[[col]][is.na(vista[[col]])] <- ""
    }
    nombres_vista <- c(Variable = "Variable", Representa = "Función", Tipo = "Tipo de medida",
                       Constructo = "Constructo", Dimensión = "Dimensión",
                       Item_inverso_original = "¿Inverso en el instrumento?", Recodificar = "¿Recodificar?",
                       Mínimo = "Mínimo de la escala", Máximo = "Máximo de la escala",
                       Etiqueta = "Nombre en tablas (editable)")
    # v1.2.0: «Inverso» replica «Recodificar» y «Origen» es interno; ambos se ocultan
    # para no sugerir que el ítem ya viene invertido en el archivo.
    etiquetas <- names(vista)
    hit <- etiquetas %in% names(nombres_vista)
    etiquetas[hit] <- nombres_vista[etiquetas[hit]]
    # Columnas internas (contrato entre módulos) quedan ocultas, sin alterar los índices de edición.
    ocultas <- which(!names(vista) %in% names(nombres_vista)) - 1L
    vista$Representa[!nzchar(vista$Representa)] <- "Sin definir"
    datatable(vista, colnames = etiquetas, selection="multiple", editable=list(target="cell", disable=list(columns=unique(c(bloqueadas, ocultas)))),
              options=list(scrollX=TRUE,pageLength=50,lengthMenu=list(c(18,50,-1),c("18","50","Todas")), columnDefs=if (length(ocultas)) list(list(visible=FALSE, targets=ocultas)) else list(),
                           language=list(emptyTable="Todavía no hay variables")), rownames=FALSE)
  })
  observeEvent(input$variables_table_cell_edit, {
    info <- input$variables_table_cell_edit; i<-info$row; j<-info$col+1L; v<-info$value
    nm <- names(rv$meta)[j]
    if (nm %in% c("Inverso","Item_inverso_original","Recodificar") || is.logical(rv$meta[[nm]])) v <- tolower(trimws(v)) %in% c("true","1","sí","si","yes")
    if (identical(nm, "Constructo")) {
      showNotification("El constructo se modifica mediante la caracterización de Allqucha, no como una etiqueta de presentación.", type="warning")
      return()
    }
    rv$meta[i,j] <- v
    if (identical(nm, "Recodificar")) rv$meta$Inverso[i] <- isTRUE(v)
    if (nm %in% c("Representa","Dimensión")) rv$meta <- etiqueta_automatica_allqucha(rv$meta, i)
    mark_shared()
  })
  observeEvent(input$apply_bulk, {
    req(rv$meta); idx <- input$variables_table_rows_selected
    if (!length(idx)) {
      showNotification("Primero seleccione en la tabla una o varias variables (haga clic sobre sus filas).", type = "warning")
      return()
    }
    if(nzchar(input$bulk_rep %||% "")) rv$meta$Representa[idx] <- input$bulk_rep
    if(nzchar(input$bulk_type %||% "")) rv$meta$Tipo[idx] <- input$bulk_type
    if(nzchar(trimws(input$bulk_construct %||% ""))) rv$meta$Constructo[idx] <- trimws(input$bulk_construct)
    if(nzchar(trimws(input$bulk_dimension %||% ""))) rv$meta$Dimensión[idx] <- trimws(input$bulk_dimension)
    # v1.2.0: los inversos se marcan ítem por ítem dentro de la selección.
    # Lo que no se marca queda como no inverso, así también se puede corregir.
    if (isTRUE(mostrar_inversos_allqucha())) {
      inv <- rv$meta$Variable[idx] %in% (input$bulk_inv_items %||% character())
      recod <- inv & identical(input$bulk_inv_estado %||% "recodificar", "recodificar")
      rv$meta$Item_inverso_original[idx] <- inv
      rv$meta$Recodificar[idx] <- recod
      rv$meta$Inverso[idx] <- recod
    }
    if(!is.na(input$bulk_min)) rv$meta$Mínimo[idx] <- input$bulk_min
    if(!is.na(input$bulk_max)) rv$meta$Máximo[idx] <- input$bulk_max
    rv$meta <- etiqueta_automatica_allqucha(rv$meta, idx)
    append_code("Caracterización de variables", paste0("# Se caracterizaron en bloque: ", paste(rv$meta$Variable[idx], collapse=", ")))
    mark_shared()
    # v1.2.0: confirmar y vaciar el formulario, para que la siguiente selección
    # no herede por descuido el constructo, la recodificación o el rango.
    nombres <- rv$meta$Variable[idx]
    showNotification(paste0("Se aplicó a ", length(idx), if (length(idx) == 1) " variable: " else " variables: ",
                            paste(utils::head(nombres, 8), collapse = ", "), if (length(nombres) > 8) "…" else "."),
                     type = "message")
    updateSelectInput(session, "bulk_rep", selected = "")
    updateSelectInput(session, "bulk_type", selected = "")
    updateTextInput(session, "bulk_construct", value = "")
    updateTextInput(session, "bulk_dimension", value = "")
    updateNumericInput(session, "bulk_min", value = NA)
    updateNumericInput(session, "bulk_max", value = NA)
  })
  mostrar_inversos_allqucha <- reactive({
    idx <- input$variables_table_rows_selected
    if (!length(idx) || is.null(rv$meta)) return(FALSE)
    rep_sel <- input$bulk_rep %||% ""
    identical(rep_sel, "Ítem") || (!nzchar(rep_sel) && all(rv$meta$Representa[idx] %in% "Ítem"))
  })
  output$bulk_inversos <- renderUI({
    if (!isTRUE(mostrar_inversos_allqucha())) return(NULL)
    idx <- input$variables_table_rows_selected
    m <- isolate(rv$meta)
    vars <- m$Variable[idx]
    marcados <- vars[m$Item_inverso_original[idx] %in% TRUE]
    ya <- length(marcados) && !any(m$Recodificar[idx][m$Item_inverso_original[idx] %in% TRUE] %in% TRUE)
    div(class = "aq-guide",
      checkboxGroupInput(session$ns("bulk_inv_items"), "¿Cuáles de estos ítems son inversos (redactados en sentido contrario)?",
                         choices = vars, selected = marcados, inline = TRUE),
      radioButtons(session$ns("bulk_inv_estado"), "En su archivo, los ítems inversos…",
                   choices = c("todavía tienen la puntuación original: recodificarlos" = "recodificar",
                               "ya vienen invertidos: no tocarlos" = "ya"),
                   selected = if (ya) "ya" else "recodificar"),
      p(class = "aq-help-inline", "Los ítems que no marque quedan como directos. Para recodificar se necesitan el mínimo y el máximo de la escala.")
    )
  })
  output$variable_pendientes <- renderUI({
    req(rv$meta, rv$data)
    m <- rv$meta; dat <- rv$data
    lista <- function(v) paste0(paste(utils::head(v, 6), collapse = ", "), if (length(v) > 6) paste0(" y ", length(v) - 6, " más") else "")
    es_item <- m$Representa %in% "Ítem"
    con <- trimws(as.character(m$Constructo %||% ""))
    mn <- suppressWarnings(as.numeric(m$Mínimo)); mx <- suppressWarnings(as.numeric(m$Máximo))
    avisos <- character()
    v <- m$Variable[es_item & !nzchar(con)]
    if (length(v)) avisos <- c(avisos, paste0("Ítems sin constructo (no formarán ningún instrumento): ", lista(v), "."))
    v <- m$Variable[(m$Recodificar %in% TRUE) & !(is.finite(mn) & is.finite(mx))]
    if (length(v)) avisos <- c(avisos, paste0("Se recodificarán, pero falta el mínimo o el máximo de la escala: ", lista(v), "."))
    v <- m$Variable[es_item & nzchar(con) & !(m$Recodificar %in% TRUE) & !(is.finite(mn) & is.finite(mx))]
    if (length(v)) avisos <- c(avisos, paste0("Ítems sin mínimo y máximo de la escala (sirven para detectar valores imposibles): ", lista(v), "."))
    if (any(es_item & nzchar(con))) {
      tab <- table(con[es_item & nzchar(con)])
      v <- names(tab)[tab < 3]
      if (length(v)) avisos <- c(avisos, paste0("Constructos con menos de 3 ítems (revise si el nombre está escrito igual en todos): ", lista(v), "."))
    }
    fuera <- character()
    for (i in which(is.finite(mn) & is.finite(mx) & m$Variable %in% names(dat))) {
      x <- suppressWarnings(as.numeric(dat[[m$Variable[i]]]))
      if (any(x < mn[i] | x > mx[i], na.rm = TRUE)) fuera <- c(fuera, m$Variable[i])
    }
    if (length(fuera)) avisos <- c(avisos, paste0("Hay valores fuera del mínimo y máximo indicados (¿códigos de dato perdido como 99?): ", lista(fuera), "."))
    v <- m$Variable[(m$Item_inverso_original %in% TRUE) & !(m$Recodificar %in% TRUE)]
    if (length(v)) avisos <- c(avisos, paste0("Inversos que no se recodificarán (correcto solo si el archivo ya los trae invertidos): ", lista(v), "."))
    pocos <- vapply(m$Variable, function(nm) {
      x <- dat[[nm]]
      if (is.null(x) || !is.numeric(x)) return(FALSE)
      u <- unique(x[!is.na(x)])
      length(u) >= 2 && length(u) <= 7 && all(u == round(u))
    }, logical(1))
    v <- m$Variable[pocos & m$Tipo %in% "Numérica continua" & !es_item & !m$Representa %in% c("Constructo/puntaje", "Dimensión/puntaje")]
    if (length(v)) avisos <- c(avisos, paste0("Tienen pocos valores enteros y figuran como numéricas continuas. Si son códigos de categorías (por ejemplo, 1 = mujer, 2 = varón), márquelas como categóricas; si son ítems de una escala, márquelas como Ítem: ", lista(v), "."))
    if (!length(avisos)) {
      if (all(nzchar(trimws(m$Representa %||% ""))))
        return(div(class = "aq-ready", strong("Caracterización completa."), " No se encontraron pendientes."))
      return(NULL)
    }
    div(class = "aq-warn", style = "margin-bottom:12px",
        strong("Revise antes de continuar"),
        tags$ul(style = "margin:6px 0 0", lapply(avisos, tags$li)))
  })
  output$bulk_seleccion <- renderUI({
    req(rv$meta)
    idx <- input$variables_table_rows_selected
    if (!length(idx)) return(div(class = "aq-table-note", "Ninguna variable seleccionada. Haga clic en las filas de la tabla para elegirlas."))
    nombres <- rv$meta$Variable[idx]
    div(class = "aq-chip", strong(length(idx)), if (length(idx) == 1) " seleccionada: " else " seleccionadas: ",
        paste(utils::head(nombres, 6), collapse = ", "), if (length(nombres) > 6) "…" else "")
  })

  instruments <- reactive({
    req(rv$meta); z <- rv$meta[rv$meta$Representa=="Ítem" & nzchar(rv$meta$Constructo),,drop=FALSE]
    split(z, z$Constructo)
  })


  diagnosticar_inversos <- function(z) {
    vars <- intersect(z$Variable, names(rv$data %||% data.frame()))
    if (length(vars) < 3L) return(data.frame())
    d <- rv$data[vars]
    d <- as.data.frame(lapply(d, function(x) suppressWarnings(as.numeric(x))), check.names=FALSE)
    # Requiere variación suficiente
    okvars <- vars[vapply(d, function(x) sum(is.finite(x)) >= 5 && length(unique(x[is.finite(x)])) >= 2, logical(1))]
    if (length(okvars) < 3L) return(data.frame())
    dd <- d[okvars]
    aa <- tryCatch(psych::alpha(dd, check.keys=FALSE, warnings=FALSE), error=function(e) NULL)
    if (is.null(aa) || is.null(aa$item.stats) || !"r.drop" %in% names(aa$item.stats)) return(data.frame())
    rdrop <- aa$item.stats$r.drop
    data.frame(
      Variable=rownames(aa$item.stats),
      r_drop=as.numeric(rdrop),
      Posible_inverso=is.finite(rdrop) & rdrop < -0.10,
      stringsAsFactors=FALSE
    )
  }

  output$instrument_ui <- renderUI({
    ins <- instruments(); if(!length(ins)) return(div(class="aq-warn", strong("Todavía no hay instrumentos definidos."), p("Vaya a Variables, marque los reactivos como ‘Ítem’ y escriba el constructo al que pertenecen. Allqucha organizará aquí el instrumento automáticamente.")))
    tagList(lapply(names(ins), function(con){
      z <- ins[[con]]; dims <- unique(z$Dimensión[nzchar(z$Dimensión)]); key <- gsub("[^A-Za-z0-9]","_",con)
      tree <- if(length(dims)) paste(vapply(dims, function(d) paste0(d,"\n  └─ ",paste(z$Variable[z$Dimensión==d],collapse=", ")), character(1)), collapse="\n") else paste(z$Variable,collapse=", ")
      div(class="aq-instrument",
        h4(con), p(class="aq-muted", paste(nrow(z),"ítems", if(length(dims)) paste0(" · ",length(dims)," dimensiones") else "")),
        div(class="aq-tree", tree),
        uiOutput(session$ns(paste0("inverse_alert_",key))),
        radioButtons(session$ns(paste0("purpose_",key)), "¿Para qué utilizará este instrumento?", choices=c("Estructura establecida en estudio empírico"="empirico","AFE y otros procesos psicométricos"="afe","AFC y otros procesos psicométricos"="afc"), selected=rv$purpose[[con]] %||% "empirico"),
        conditionalPanel(sprintf("input['purpose_%s'] === 'empirico'", key), ns=session$ns,
          selectInput(session$ns(paste0("score_method_",key)), "¿Desea construir puntajes?", choices=c("No crear puntajes / ya existen"="none","Sí, usando la media de los ítems"="mean","Sí, usando la suma de los ítems"="sum")),
          numericInput(session$ns(paste0("score_min_",key)), "Porcentaje mínimo de ítems respondidos",80,min=0,max=100,step=5),
          if(length(dims)) checkboxInput(session$ns(paste0("score_dims_",key)), "Crear puntajes por dimensión", TRUE),
          checkboxInput(session$ns(paste0("score_total_",key)), "Crear puntaje global del constructo (solo si corresponde teóricamente)", FALSE),
          textInput(session$ns(paste0("score_name_",key)), "Nombre del puntaje global", value=paste0(gsub("\\s+","_",con),"_total")),
          checkboxInput(session$ns(paste0("reliability_",key)), "Calcular confiabilidad por dimensión y constructo", TRUE),
          actionButton(session$ns(paste0("run_score_",key)), "Construir puntajes / evaluar confiabilidad", class="btn-primary")
        ),
        conditionalPanel(sprintf("input['purpose_%s'] === 'afe'", key), ns=session$ns, div(class="aq-ready", "Allqucha no solicita dimensiones para AFE. Yupaq recibirá el conjunto de ítems y su nivel de medición.")),
        conditionalPanel(sprintf("input['purpose_%s'] === 'afc'", key), ns=session$ns, div(class=if(length(dims)) "aq-ready" else "aq-warn", if(length(dims)) "La estructura teórica está registrada y puede enviarse a Yupaq." else "AFC requiere registrar dimensiones y pertenencia de ítems.")),
        uiOutput(session$ns(paste0("inst_result_",key)))
      )
    }))
  })

  reliability_one <- function(d) {
    if (is.null(d) || ncol(d) < 2L) return(list(alpha=NA_real_, omega=NA_real_, n=sum(stats::complete.cases(d))))
    aa <- tryCatch(psych::alpha(d, check.keys=FALSE, warnings=FALSE), error=function(e) NULL)
    om <- tryCatch(psych::omega(d, nfactors=1, plot=FALSE, warnings=FALSE), error=function(e) NULL)
    list(alpha=if(is.null(aa)) NA_real_ else unname(aa$total$raw_alpha),
         omega=if(is.null(om)) NA_real_ else unname(om$omega.tot),
         n=sum(stats::complete.cases(d)))
  }

  safe_score_name <- function(x) {
    x <- iconv(x, to="ASCII//TRANSLIT", sub="")
    x <- gsub("[^A-Za-z0-9_]+", "_", x)
    x <- gsub("_+", "_", x)
    gsub("^_|_$", "", x)
  }

  # v1.0.45: los observadores dinámicos de Instrumentos deben existir una sola
  # vez por control. La versión anterior los creaba dentro de un observe()
  # reactivo sin destruir los anteriores. Al añadir/recalcular un puntaje,
  # rv$data/rv$meta invalidaban instruments() y se acumulaban callbacks para
  # el mismo botón. En sesiones largas un clic podía ejecutar confiabilidad
  # varias veces, especialmente psych::omega(), y aparentar un bloqueo.
  instrument_event_observers <- list()

  observe({
    ins <- instruments()

    # Destruir callbacks registrados en el ciclo reactivo anterior antes de
    # volver a enlazar los controles de los instrumentos actuales.
    if (length(instrument_event_observers)) {
      lapply(instrument_event_observers, function(obs) {
        try(obs$destroy(), silent = TRUE)
        NULL
      })
      instrument_event_observers <<- list()
    }

    if(!length(ins)) return()
    lapply(names(ins), function(con){
      local({ cc<-con; z<-ins[[cc]]; key<-gsub("[^A-Za-z0-9]","_",cc)
        output[[paste0("inverse_alert_",key)]] <- renderUI({
          diag <- diagnosticar_inversos(z)
          if(!nrow(diag)) return(div(class="aq-guide","No hay evidencia suficiente para diagnosticar ítems potencialmente inversos."))
          sug <- diag$Variable[diag$Posible_inverso]
          if(!length(sug)) return(div(class="aq-ready",strong("Ítems inversos:")," no se detectaron correlaciones ítem-total negativas marcadas."))
          marcados <- z$Variable[(z$Item_inverso_original %||% FALSE) %in% TRUE]
          pendientes <- setdiff(sug, marcados)
          div(
            class="aq-warn",
            strong("Posibles ítems inversos detectados"),
            p(paste0("Revise: ",paste(sug,collapse=", "),". Esta es una alerta diagnóstica; Allqucha no invierte automáticamente.")),
            if(length(pendientes)) actionButton(session$ns(paste0("mark_inverse_",key)),
                                                "Marcar condición inversa original",
                                                class="btn-outline-warning"),
            tags$details(
              tags$summary("Ver correlación ítem-total corregida"),
              div(class="tabla-apa-contenedor", tags$table(class="table table-sm tabla-apa-pura",
                         tags$thead(tags$tr(tags$th("Ítem"),tags$th("r.drop"),tags$th("Estado"))),
                         tags$tbody(lapply(seq_len(nrow(diag)),function(i)
                           tags$tr(tags$td(diag$Variable[i]),
                                   tags$td(sprintf("%.3f",diag$r_drop[i])),
                                   tags$td(if(diag$Posible_inverso[i]) "Revisar posible inversión" else "Sin alerta"))))))
            )
          )
        })
        instrument_event_observers[[paste0(cc, "::mark_inverse")]] <<- observeEvent(input[[paste0("mark_inverse_",key)]], {
          diag <- diagnosticar_inversos(z)
          sug <- diag$Variable[diag$Posible_inverso]
          idx <- match(sug,rv$meta$Variable); idx <- idx[!is.na(idx)]
          if(length(idx)) {
            rv$meta$Item_inverso_original[idx] <- TRUE
            append_code(paste0("Ítems inversos: ",cc),
                        paste0("# Marcados como ítems originalmente inversos para revisión: ",paste(sug,collapse=", "),".
# La recodificación del archivo debe decidirse por separado."))
            showNotification(paste("Marcados como originalmente inversos para revisión:",paste(sug,collapse=", ")),type="warning",duration=6)
            mark_shared()
          }
        }, ignoreInit=TRUE)
        instrument_event_observers[[paste0(cc, "::purpose")]] <<- observeEvent(input[[paste0("purpose_",key)]], { rv$purpose[[cc]] <- input[[paste0("purpose_",key)]]; mark_shared() }, ignoreInit=TRUE)
        instrument_event_observers[[paste0(cc, "::run_score")]] <<- observeEvent(input[[paste0("run_score_",key)]], {
          req(rv$data)
          # Siempre se recupera la metadata ACTUAL al pulsar el botón. Esto
          # evita reconstruir un puntaje con una configuración antigua si el
          # usuario cambió Recodificar/Inverso después de abrir el instrumento.
          ins_now <- instruments()
          z_now <- ins_now[[cc]] %||% z
          method <- input[[paste0("score_method_",key)]] %||% "none"
          vars <- intersect(z_now$Variable,names(rv$data))
          avisar_validacion(need(length(vars)>=2,"Se requieren al menos dos ítems disponibles."))
          d <- preparar_items_puntaje_allqucha(rv$data, z_now)

          recodificados_ahora <- sort(as.character(z_now$Variable[
            (z_now$Recodificar %||% z_now$Inverso %||% FALSE) %in% TRUE
          ]))
          score_info <- list(dimensiones=list(), total=NULL, recodificados=recodificados_ahora)
          code_parts <- c(paste0("items <- datos[c(\\\"", paste(vars,collapse="\\\", \\\""), "\\\")]"))
          # El Código R visible debe reproducir exactamente las inversiones aplicadas.
          for(v in vars){
            row_code <- z_now[z_now$Variable == v,,drop=FALSE]
            if(nrow(row_code) && isTRUE(row_code$Inverso[[1]]) &&
               is.finite(row_code$Mínimo[[1]]) && is.finite(row_code$Máximo[[1]])){
              code_parts <- c(
                code_parts,
                paste0(
                  'items[["', v, '"]] <- (',
                  row_code$Mínimo[[1]], ' + ', row_code$Máximo[[1]],
                  ') - items[["', v, '"]]'
                )
              )
            }
          }
          min_prop <- (input[[paste0("score_min_",key)]] %||% 80)/100
          dims_now <- unique(z_now$Dimensión[nzchar(z_now$Dimensión)])

          # v1.0.1: ningún puntaje puede sobrescribir silenciosamente una
          # variable existente. Validamos todos los nombres antes de escribir.
          if(method != "none") {
            nombres_nuevos <- character()
            if(length(dims_now) && isTRUE(input[[paste0("score_dims_",key)]])) {
              nombres_dim <- vapply(dims_now, function(dd) {
                nm0 <- safe_score_name(paste(cc, dd, sep="_"))
                if(!nzchar(nm0)) nm0 <- paste0(key, "_dimension")
                nm0
              }, character(1))
              nombres_nuevos <- c(nombres_nuevos, nombres_dim)
            } else nombres_dim <- character()
            if(isTRUE(input[[paste0("score_total_",key)]])) {
              nm_total_prev <- trimws(input[[paste0("score_name_",key)]] %||% paste0(key,"_total"))
              if(!nzchar(nm_total_prev)) {
                showNotification("Escriba un nombre para el puntaje global.", type="error", duration=7)
                return()
              }
              nombres_nuevos <- c(nombres_nuevos, nm_total_prev)
            } else nm_total_prev <- NULL
            if(anyDuplicated(nombres_nuevos)) {
              showNotification("Dos puntajes nuevos tendrían el mismo nombre. Cambie el nombre del puntaje global o las dimensiones.", type="error", duration=8)
              return()
            }
            colisiones <- intersect(nombres_nuevos, names(rv$data))
            # Un puntaje que Allqucha creó previamente para ESTE instrumento
            # puede recalcularse con el mismo nombre. Las variables originales
            # y los puntajes de otros instrumentos siguen protegidos.
            propios_previos <- nombres_puntajes_allqucha(rv$scores[[cc]])
            colisiones_protegidas <- setdiff(colisiones, propios_previos)
            if(length(colisiones_protegidas)) {
              showNotification(paste0("No se creó el puntaje porque el nombre ya existe en la base: ", paste(colisiones_protegidas, collapse=", "), ". Use otro nombre."), type="error", duration=9)
              return()
            }
            if(length(intersect(colisiones, propios_previos))) {
              showNotification("Se recalculará el puntaje previamente creado por Allqucha con la configuración actual.", type="message", duration=5)
            }
          }

          if(method != "none") {
            if(length(dims_now) && isTRUE(input[[paste0("score_dims_",key)]])) {
              for(dd in dims_now) {
                vdim <- intersect(z_now$Variable[z_now$Dimensión==dd], names(d))
                if(length(vdim) < 1L) next
                min_n <- ceiling(length(vdim)*min_prop); valid <- rowSums(!is.na(d[vdim]))
                sc <- if(method=="sum") rowSums(d[vdim],na.rm=TRUE) else rowMeans(d[vdim],na.rm=TRUE); sc[valid<min_n] <- NA_real_
                nm_dim <- unname(nombres_dim[[dd]])
                rv$data[[nm_dim]] <- sc; sync_meta_with_data(default_construct=cc, default_variable=nm_dim)
                mi <- match(nm_dim,rv$meta$Variable); if(!is.na(mi)){ rv$meta$Representa[mi] <- "Dimensión/puntaje"; rv$meta$Dimensión[mi] <- dd; rv$meta <- etiqueta_automatica_allqucha(rv$meta, mi) }
                score_info$dimensiones[[dd]] <- list(variable=nm_dim,method=method,items=vdim,min_n=min_n)
                code_parts <- c(
                  code_parts,
                  paste0("# Puntaje de dimensión: ", dd),
                  paste0("items_dim <- items[c(\"", paste(vdim, collapse="\", \""), "\")]") ,
                  paste0("validos_dim <- rowSums(!is.na(items_dim))"),
                  paste0("min_n_dim <- ceiling(ncol(items_dim) * ", format(min_prop, scientific=FALSE), ")"),
                  if(method=="sum") paste0("datos[[\"", nm_dim, "\"]] <- rowSums(items_dim, na.rm = TRUE)") else paste0("datos[[\"", nm_dim, "\"]] <- rowMeans(items_dim, na.rm = TRUE)"),
                  paste0("datos[[\"", nm_dim, "\"]][validos_dim < min_n_dim] <- NA_real_")
                )
              }
            }
            if(isTRUE(input[[paste0("score_total_",key)]])) {
              nm <- nm_total_prev; min_n <- ceiling(length(vars)*min_prop); valid <- rowSums(!is.na(d)); sc <- if(method=="sum") rowSums(d,na.rm=TRUE) else rowMeans(d,na.rm=TRUE); sc[valid<min_n] <- NA_real_
              rv$data[[nm]] <- sc; sync_meta_with_data(default_construct=cc,default_variable=nm); mi_total <- match(nm, rv$meta$Variable); if(!is.na(mi_total)) rv$meta <- etiqueta_automatica_allqucha(rv$meta, mi_total); score_info$total <- list(variable=nm,method=method,items=vars,min_n=min_n)
              code_parts <- c(
                code_parts,
                "# Puntaje global (solo si está teóricamente justificado)",
                "validos_total <- rowSums(!is.na(items))",
                paste0("min_n_total <- ceiling(ncol(items) * ", format(min_prop, scientific=FALSE), ")"),
                if(method=="sum") paste0("datos[[\"",nm,"\"]] <- rowSums(items, na.rm = TRUE)") else paste0("datos[[\"",nm,"\"]] <- rowMeans(items, na.rm = TRUE)"),
                paste0("datos[[\"",nm,"\"]][validos_total < min_n_total] <- NA_real_")
              )
            }
            rv$scores[[cc]] <- score_info
            inversiones <- normalizar_contrato_allqu_ayllu(z_now, rv$data)
            inversiones <- inversiones[inversiones$Variable %in% vars &
              inversiones$Recodificar & is.finite(inversiones$Minimo) &
              is.finite(inversiones$Maximo), c("Variable", "Minimo", "Maximo")]
            registrar_preparacion_r(list(
              accion = "puntajes", descripcion = paste("Invertir los ítems indicados y calcular puntajes de", cc),
              variables = vars, inversiones = inversiones,
              puntajes = c(unname(score_info$dimensiones), if (!is.null(score_info$total)) list(score_info$total))
            ))
          }

          if(isTRUE(input[[paste0("reliability_",key)]])) {
            withProgress(message = paste0("Calculando confiabilidad de ", cc), value = 0, {
              incProgress(0.20, detail = "Confiabilidad del constructo")
              rr_total <- reliability_one(d)
              rr_dims <- list()
              if(length(dims_now)) {
                paso_dim <- 0.65 / max(1, length(dims_now))
                for(dd in dims_now){
                  vdim <- intersect(z_now$Variable[z_now$Dimensión==dd],names(d))
                  if(length(vdim)>=2L) {
                    incProgress(paso_dim, detail = paste0("Dimensión: ", dd))
                    rr_dims[[dd]] <- reliability_one(d[vdim])
                  }
                }
              }
              rv$reliability[[cc]] <- c(rr_total,list(constructo=rr_total,dimensiones=rr_dims))
              incProgress(0.15, detail = "Preparando resultados")
            })
            code_parts <- c(code_parts,"# Confiabilidad del constructo", "psych::alpha(items, check.keys = FALSE)", "psych::omega(items, nfactors = 1, plot = FALSE)")
            if(length(rr_dims)) for(dd in names(rr_dims)){ vdim <- intersect(z_now$Variable[z_now$Dimensión==dd],names(d)); code_parts <- c(code_parts,paste0("# Confiabilidad de dimensión: ",dd),paste0("items_dim <- items[c(\"",paste(vdim,collapse="\", \""),"\")]") ,"psych::alpha(items_dim, check.keys = FALSE)","psych::omega(items_dim, nfactors = 1, plot = FALSE)") }
          }
          append_code(paste0("Instrumento: ",cc),paste(code_parts,collapse="\n")); mark_shared()
        })
        output[[paste0("inst_result_",key)]] <- renderUI({
          rr<-rv$reliability[[cc]]; ss<-rv$scores[[cc]]; if(is.null(rr)&&is.null(ss)) return(NULL)
          score_lines <- list()
          if(!is.null(ss)){
            if(length(ss$dimensiones)) score_lines <- c(score_lines,lapply(names(ss$dimensiones),function(dd) p(strong(paste0("Puntaje ",dd,": ")),ss$dimensiones[[dd]]$variable)))
            if(!is.null(ss$total)) score_lines <- c(score_lines,list(p(strong("Puntaje global: "),ss$total$variable)))
          }
          rel_lines <- list()
          if(!is.null(rr)){
            if(length(rr$dimensiones)) rel_lines <- c(rel_lines,lapply(names(rr$dimensiones),function(dd){r<-rr$dimensiones[[dd]];p(strong(paste0("Confiabilidad ",dd,": ")),sprintf("α = %.3f · ω = %.3f · N = %s",r$alpha,r$omega,r$n))}))
            r<-rr$constructo %||% rr
            pct_excl <- if(nrow(rv$data)) 100*(nrow(rv$data)-r$n)/nrow(rv$data) else 0
            rel_lines <- c(rel_lines,list(
              p(strong("Confiabilidad del constructo: "),sprintf("α = %.3f · ω = %.3f · N = %s",r$alpha,r$omega,r$n)),
              p(class="aq-muted",sprintf("Casos no usados en confiabilidad por datos incompletos: %d (%.1f%%).",nrow(rv$data)-r$n,pct_excl))
            ))
          }
          z_actual <- instruments()[[cc]] %||% data.frame()
          rec_actual <- if(nrow(z_actual)) sort(as.character(z_actual$Variable[(z_actual$Recodificar %||% z_actual$Inverso %||% FALSE) %in% TRUE])) else character()
          legado_sin_firma <- !is.null(ss) && is.null(ss$recodificados)
          rec_usados <- sort(as.character(ss$recodificados %||% character()))
          puntaje_desactualizado <- !is.null(ss) && (legado_sin_firma || !identical(rec_actual, rec_usados))
          div(
            class="aq-ready",
            if(puntaje_desactualizado) div(class="aq-warn",
              strong("El puntaje necesita reconstruirse."),
              p("La configuración de recodificación cambió después de construirlo. Pulse ‘Construir puntajes / evaluar confiabilidad’ para actualizar el puntaje antes de analizarlo.")) else NULL,
            tagList(score_lines),
            if(!is.null(ss)) p(class="aq-muted", paste0("Ítems recodificados al construir el puntaje: ", if(length(rec_usados)) paste(rec_usados, collapse=", ") else "ninguno", ".")) else NULL,
            tagList(rel_lines),
            if(!is.null(rr)) tags$details(
              class="mt-2",
              tags$summary(strong("Método y referencias")),
              allqu_metodo_referencias_ui(
                c("alpha","omega"),
                "La confiabilidad se documenta con alfa y omega. Estos coeficientes deben interpretarse junto con la estructura y el propósito del instrumento.",
                paquetes=c("psych")
              )
            ) else NULL
          )
        })
      })
    })
  })

  # ============================================================

  session$onSessionEnded(function() {
    if (length(instrument_event_observers)) {
      lapply(instrument_event_observers, function(obs) {
        try(obs$destroy(), silent = TRUE)
        NULL
      })
      instrument_event_observers <<- list()
    }
  })

  # v1.0.44 · Revisión reversible de casos atípicos
  # ============================================================
  output$outlier_controls <- renderUI({
    req(rv$data)
    nums <- names(rv$data)[vapply(rv$data, function(x) is.numeric(x) || is.integer(x), logical(1))]
    if (!length(nums)) return(div(class="aq-warn", "No hay variables numéricas disponibles para revisar."))
    ids <- names(rv$data)
    tagList(
      layout_columns(
        selectizeInput(session$ns("outlier_vars"), "1. Variables numéricas a revisar", choices=stats::setNames(nums, nums), multiple=TRUE,
                       options=list(placeholder="Seleccione puntajes o variables numéricas")),
        selectInput(session$ns("outlier_id"), "Identificador de los casos", choices=c("Número de fila"="", stats::setNames(ids, ids))),
        col_widths=c(8,4)
      ),
      div(class="aq-criterios-titulo", strong("2. Criterios de detección")),
      div(class="aq-criterios-grid",
        div(class="aq-criterio-card",
          checkboxInput(session$ns("outlier_z"), "Valores extremos individuales (z)", TRUE),
          p("Revisa cada variable por separado.")
        ),
        div(class="aq-criterio-card",
          checkboxInput(session$ns("outlier_iqr"), "Valores extremos según boxplot (IQR)", TRUE),
          p("Usa los límites derivados del rango intercuartílico.")
        ),
        div(class="aq-criterio-card",
          checkboxInput(session$ns("outlier_mahal"), "Combinaciones inusuales (Mahalanobis)", FALSE),
          p("Considera conjuntamente dos o más variables.")
        )
      ),
      tags$details(class="aq-opciones-avanzadas",
        tags$summary(strong("Opciones avanzadas")),
        p(class="aq-help-inline", "Los valores recomendados ya están cargados. Modifíquelos solo si su estrategia analítica lo requiere."),
        layout_columns(
          numericInput(session$ns("outlier_z_cut"), "Corte |z|", 3, min=2, max=6, step=.1),
          numericInput(session$ns("outlier_iqr_k"), "Multiplicador IQR", 1.5, min=1, max=4, step=.25),
          numericInput(session$ns("outlier_mahal_p"), "p de corte Mahalanobis", .001, min=.00001, max=.05, step=.001),
          col_widths=c(4,4,4)
        )
      ),
      div(class="aq-actions",
          actionButton(session$ns("detect_outliers"), "Revisar casos atípicos", class="btn-primary")),
      p(class="aq-help-inline", "La detección solo señala observaciones para revisión. No modifica la base.")
    )
  })

  observeEvent(input$outlier_id, {
    req(rv$data)
    id <- input$outlier_id %||% ""
    nums <- names(rv$data)[vapply(rv$data, function(x) is.numeric(x) || is.integer(x), logical(1))]
    disponibles <- setdiff(nums, id)
    seleccion <- setdiff(input$outlier_vars %||% character(), id)
    updateSelectizeInput(session, "outlier_vars", choices=stats::setNames(disponibles, disponibles), selected=seleccion, server=TRUE)
    if (nzchar(id) && id %in% (input$outlier_vars %||% character())) {
      showNotification("La variable elegida como identificador se retiró del análisis de casos atípicos. Un identificador no debe evaluarse como puntaje.", type="message", duration=7)
    }
  }, ignoreInit=TRUE)

  outlier_active_map <- reactive({
    if (is.null(rv$outlier_base)) return(seq_len(nrow(rv$data %||% data.frame())))
    setdiff(seq_len(nrow(rv$outlier_base)), rv$outlier_excluded %||% integer())
  })

  observeEvent(input$detect_outliers, {
    req(rv$data)
    vars <- setdiff(intersect(input$outlier_vars %||% character(), names(rv$data)), input$outlier_id %||% "")
    avisar_validacion(need(length(vars) >= 1L, "Seleccione al menos una variable numérica."))
    if (is.null(rv$outlier_base)) rv$outlier_base <- as.data.frame(rv$data, check.names=FALSE)
    d <- as.data.frame(rv$data, check.names=FALSE)
    mapa <- outlier_active_map()
    filas <- list()
    add_hit <- function(ii, metodo, variable, evidencia) {
      if (!length(ii)) return()
      for (k in seq_along(ii)) {
        j <- ii[[k]]
        filas[[length(filas)+1L]] <<- data.frame(
          Base_row=mapa[j], Metodo=metodo, Variable=variable,
          Evidencia=as.character(evidencia[[k]]), stringsAsFactors=FALSE, check.names=FALSE)
      }
    }
    if (isTRUE(input$outlier_z)) for (v in vars) {
      x <- suppressWarnings(as.numeric(d[[v]])); sx <- stats::sd(x, na.rm=TRUE)
      if (is.finite(sx) && sx > 0) {
        z <- (x-mean(x,na.rm=TRUE))/sx; ii <- which(is.finite(z) & abs(z) > input$outlier_z_cut)
        add_hit(ii, paste0("|z| > ", input$outlier_z_cut), v, sprintf("z = %.3f", z[ii]))
      }
    }
    if (isTRUE(input$outlier_iqr)) for (v in vars) {
      x <- suppressWarnings(as.numeric(d[[v]])); q <- stats::quantile(x,c(.25,.75),na.rm=TRUE,names=FALSE); ric <- q[2]-q[1]
      if (all(is.finite(q)) && is.finite(ric) && ric > 0) {
        li <- q[1]-input$outlier_iqr_k*ric; ls <- q[2]+input$outlier_iqr_k*ric
        ii <- which(is.finite(x) & (x<li | x>ls))
        add_hit(ii, paste0(input$outlier_iqr_k," × IQR"), v, sprintf("valor = %.3f; límites [%.3f, %.3f]",x[ii],li,ls))
      }
    }
    if (isTRUE(input$outlier_mahal) && length(vars) >= 2L) {
      x <- as.data.frame(lapply(d[vars], function(z) suppressWarnings(as.numeric(z))), check.names=FALSE)
      cc <- stats::complete.cases(x)
      if (sum(cc) > length(vars)+2L) {
        md <- tryCatch(stats::mahalanobis(x[cc,,drop=FALSE], colMeans(x[cc,,drop=FALSE]), stats::cov(x[cc,,drop=FALSE])), error=function(e) NULL)
        if (!is.null(md)) {
          corte <- stats::qchisq(1-input$outlier_mahal_p, df=length(vars)); pos <- which(cc)[which(md > corte)]
          add_hit(pos, paste0("Mahalanobis p < ", format(input$outlier_mahal_p, scientific=FALSE)), paste(vars,collapse=", "), sprintf("D² = %.3f; corte = %.3f",md[md>corte],corte))
        } else showNotification("No se pudo calcular Mahalanobis; revise colinealidad o variables constantes.", type="warning", duration=8)
      }
    }
    if (!length(filas)) {
      rv$outlier_candidates <- data.frame()
      showNotification("No se identificaron casos con los criterios seleccionados.", type="message")
    } else {
      raw <- do.call(rbind, filas)
      # Una fila por caso, conservando todos los criterios que lo señalaron.
      splitr <- split(raw, raw$Base_row)
      cand <- do.call(rbind, lapply(splitr, function(z) data.frame(
        Base_row=z$Base_row[1],
        Caso=if(nzchar(input$outlier_id %||% "")) as.character(rv$outlier_base[[input$outlier_id]][z$Base_row[1]]) else as.character(z$Base_row[1]),
        Metodo=paste(unique(z$Metodo),collapse="; "), Variable=paste(unique(z$Variable),collapse="; "),
        Evidencia=paste(unique(z$Evidencia),collapse=" | "), Estado="Candidato",
        stringsAsFactors=FALSE, check.names=FALSE)))
      rownames(cand) <- NULL; rv$outlier_candidates <- cand
      showNotification(paste(nrow(cand),"caso(s) requieren revisión."), type="message")
    }
  })

  outlier_display <- reactive({
    cand <- rv$outlier_candidates %||% data.frame()
    excl <- rv$outlier_excluded %||% integer()
    hist <- data.frame()
    if (!is.null(rv$outlier_base) && length(excl)) {
      hist <- data.frame(Base_row=excl,
        Caso=vapply(excl,function(i) if(nzchar(input$outlier_id %||% "") && input$outlier_id %in% names(rv$outlier_base)) as.character(rv$outlier_base[[input$outlier_id]][i]) else as.character(i),character(1)),
        Metodo="Historial", Variable="", Evidencia="Excluido de la base activa", Estado="Excluido",
        stringsAsFactors=FALSE, check.names=FALSE)
    }
    if (nrow(cand)) cand <- cand[!cand$Base_row %in% excl,,drop=FALSE]
    out <- if(nrow(cand) && nrow(hist)) rbind(cand,hist) else if(nrow(cand)) cand else hist
    if(nrow(out)) out[order(out$Base_row),,drop=FALSE] else data.frame()
  })


  outlier_boxplot_obj <- reactive({
    req(rv$data)
    vars <- setdiff(intersect(input$outlier_vars %||% character(), names(rv$data)), input$outlier_id %||% "")
    validate(need(length(vars)>=1, "Seleccione variables y pulse Revisar casos atípicos."))
    d <- as.data.frame(rv$data[,vars,drop=FALSE],check.names=FALSE)
    mapa <- outlier_active_map()
    cand <- rv$outlier_candidates %||% data.frame()
    hits <- if(nrow(cand)) unique(cand$Base_row) else integer()
    largo <- do.call(rbind,lapply(vars,function(v){
      data.frame(Base_row=mapa, Variable=v, Valor=suppressWarnings(as.numeric(d[[v]])), Señalado=mapa %in% hits, stringsAsFactors=FALSE,check.names=FALSE)
    }))
    largo <- largo[is.finite(largo$Valor),,drop=FALSE]
    ggplot2::ggplot(largo,ggplot2::aes(x=Variable,y=Valor)) +
      ggplot2::geom_boxplot(outlier.shape=NA,fill="#BFD7E2",color="#6FA0B8",linewidth=.55) +
      ggplot2::geom_jitter(data=largo[!largo$Señalado,,drop=FALSE],width=.12,alpha=.28,size=1.3,color="#6FA0B8") +
      ggplot2::geom_point(data=largo[largo$Señalado,,drop=FALSE],position=ggplot2::position_jitter(width=.08,height=0),size=2.5,shape=21,fill="#20B89A",color="#203F59") +
      ggplot2::facet_wrap(~Variable,scales="free_y") +
      ggplot2::labs(title="Casos señalados en la distribución de cada variable",subtitle="Los puntos destacados son candidatos para revisión; señalar no equivale a excluir",x=NULL,y="Valor") +
      ggplot2::theme_minimal(base_size=13) +
      ggplot2::theme(plot.title=ggplot2::element_text(face="bold",color="#203F59"),strip.text=ggplot2::element_text(face="bold",color="#203F59"),axis.text.x=ggplot2::element_blank(),axis.ticks.x=ggplot2::element_blank())
  })

  outlier_mahal_obj <- reactive({
    req(rv$data)
    vars <- setdiff(intersect(input$outlier_vars %||% character(), names(rv$data)), input$outlier_id %||% "")
    validate(need(isTRUE(input$outlier_mahal) && length(vars)>=2,"Active Mahalanobis y seleccione al menos dos variables."))
    x <- as.data.frame(lapply(rv$data[vars],function(z)suppressWarnings(as.numeric(z))),check.names=FALSE)
    cc <- stats::complete.cases(x); validate(need(sum(cc)>length(vars)+2,"No hay suficientes casos completos para representar Mahalanobis."))
    md <- stats::mahalanobis(x[cc,,drop=FALSE],colMeans(x[cc,,drop=FALSE]),stats::cov(x[cc,,drop=FALSE]))
    corte <- stats::qchisq(1-input$outlier_mahal_p,df=length(vars))
    mapa <- outlier_active_map(); df <- data.frame(Base_row=mapa[which(cc)],D2=as.numeric(md)); df$Señalado <- df$D2>corte; df$Indice <- seq_len(nrow(df))
    ggplot2::ggplot(df,ggplot2::aes(x=Indice,y=D2)) +
      ggplot2::geom_col(fill="#BFD7E2",color="#6FA0B8",linewidth=.2,width=.75) +
      ggplot2::geom_point(data=df[df$Señalado,,drop=FALSE],size=2.5,shape=21,fill="#20B89A",color="#203F59") +
      ggplot2::geom_hline(yintercept=corte,linetype=2,color="#203F59") +
      ggplot2::labs(title="Distancia de Mahalanobis",subtitle=paste0("Línea de referencia: χ²(",length(vars),") para p = ",format(input$outlier_mahal_p,scientific=FALSE)),x="Caso en la base activa",y="D²") +
      ggplot2::theme_minimal(base_size=13) + ggplot2::theme(plot.title=ggplot2::element_text(face="bold",color="#203F59"))
  })

  output$outlier_plot_box <- renderPlot({ print(outlier_boxplot_obj()) })
  output$outlier_plot_mahal <- renderPlot({ print(outlier_mahal_obj()) })
  output$outlier_plot_ui <- renderUI({
    cand <- rv$outlier_candidates %||% data.frame()
    if (is.null(rv$outlier_base) && !nrow(cand)) return(NULL)
    vars <- setdiff(intersect(input$outlier_vars %||% character(), names(rv$data %||% data.frame())), input$outlier_id %||% "")
    tagList(
      h5(class="aq-resultados-titulo","Gráficos y lectura"),
      div(class="aq-plot-panel",
        div(class="aq-plot-download",downloadButton(session$ns("outlier_box_png"),"Descargar boxplot PNG",class="btn btn-outline-primary btn-sm")),
        plotOutput(session$ns("outlier_plot_box"),height="390px"),
        allqu_lectura_grafico_ui(
          "Las cajas y puntos muestran dónde se sitúan los casos señalados en cada variable analizada.",
          paste0("Actualmente hay ",if(nrow(cand))length(unique(cand$Base_row)) else 0," caso(s) candidato(s) para revisión y ",length(rv$outlier_excluded %||% integer())," caso(s) excluido(s) de forma reversible."),
          "Compruebe errores de digitación, plausibilidad sustantiva y cuánto cambian los resultados al conservar o excluir un caso.",
          "Ser visualmente extremo o superar un corte diagnóstico no demuestra que el dato sea erróneo y no justifica eliminación automática.",
          "diagnostico"
        )
      ),
      if(isTRUE(input$outlier_mahal) && length(vars)>=2) div(class="aq-plot-panel",
        div(class="aq-plot-download",downloadButton(session$ns("outlier_mahal_png"),"Descargar Mahalanobis PNG",class="btn btn-outline-primary btn-sm")),
        plotOutput(session$ns("outlier_plot_mahal"),height="330px"),
        allqu_lectura_grafico_ui(
          "La distancia D² resume cuán inusual es la combinación multivariada de cada caso respecto del centro conjunto de las variables seleccionadas.",
          "Los puntos que superan la línea de referencia merecen revisión conjunta con los resultados univariados.",
          "Revise si la combinación es plausible, si existen problemas de codificación y si el caso ejerce influencia relevante en el análisis posterior.",
          "Superar el punto de corte no identifica automáticamente un error ni obliga a excluir el caso.",
          "diagnostico"
        )
      ) else NULL
    )
  })
  output$outlier_box_png <- downloadHandler(
    filename=function() paste0("Allqucha_atipicos_boxplot_",Sys.Date(),".png"),
    content=function(file) ggplot2::ggsave(filename=file,plot=outlier_boxplot_obj(),width=10,height=6.4,dpi=300,bg="white")
  )
  output$outlier_mahal_png <- downloadHandler(
    filename=function() paste0("Allqucha_atipicos_mahalanobis_",Sys.Date(),".png"),
    content=function(file) ggplot2::ggsave(filename=file,plot=outlier_mahal_obj(),width=10,height=6.2,dpi=300,bg="white")
  )
  outputOptions(output,"outlier_box_png",suspendWhenHidden=FALSE)
  outputOptions(output,"outlier_mahal_png",suspendWhenHidden=FALSE)

  output$outlier_table <- renderDT({
    x <- outlier_display()
    validate(need(nrow(x)>0, "Pulse Revisar casos atípicos para ver las observaciones señaladas. Los casos excluidos también aparecerán aquí."))
    vista <- x
    names(vista) <- c("Fila de referencia", "Caso", "Criterio", "Variable", "Evidencia", "Estado")
    datatable(vista, selection="multiple", rownames=FALSE, class="display compact tabla-apa", width="100%", options=list(scrollX=TRUE,pageLength=15,ordering=FALSE,autoWidth=FALSE))
  })
  output$outlier_status <- renderUI({
    req(rv$data)
    n0 <- if(is.null(rv$outlier_base)) nrow(rv$data) else nrow(rv$outlier_base)
    ne <- length(rv$outlier_excluded %||% integer())
    cand <- rv$outlier_candidates %||% data.frame()
    nr <- if(nrow(cand)) sum(!cand$Base_row %in% (rv$outlier_excluded %||% integer())) else 0L
    div(class="aq-metrics",
      div(class="aq-chip","Casos para revisar: ",strong(nr)),
      div(class="aq-chip","Excluidos: ",strong(ne)),
      div(class="aq-chip","Base activa: ",strong(nrow(rv$data))),
      div(class="aq-chip","Base de referencia: ",strong(n0)))
  })

  observeEvent(input$exclude_outliers, {
    x <- outlier_display(); idx <- input$outlier_table_rows_selected %||% integer()
    avisar_validacion(need(length(idx)>0,"Seleccione al menos un caso candidato."))
    sel <- x$Base_row[idx][x$Estado[idx]=="Candidato"]
    avisar_validacion(need(length(sel)>0,"La selección no contiene candidatos activos."))
    rv$outlier_excluded <- sort(unique(c(rv$outlier_excluded %||% integer(), sel)))
    if (is.null(rv$outlier_base)) rv$outlier_base <- as.data.frame(rv$data,check.names=FALSE)
    rv$data <- rv$outlier_base[-rv$outlier_excluded,,drop=FALSE]; rownames(rv$data)<-NULL
    bit <- data.frame(Fecha=as.character(Sys.time()), Base_row=sel, Accion="Excluir", stringsAsFactors=FALSE)
    rv$outlier_audit <- rbind(rv$outlier_audit %||% data.frame(),bit)
    registrar_preparacion_r(list(accion = "atipicos", descripcion = "Excluir los casos atípicos seleccionados.",
                                excluidos = rv$outlier_excluded))
    append_code("Casos atípicos", paste0("# Exclusión reversible de filas de referencia: ",paste(sel,collapse=", "),"\n# La base original permanece preservada en el proyecto."))
    mark_shared(); showNotification(paste(length(sel),"caso(s) excluidos de la base activa."),type="message")
  })

  observeEvent(input$restore_outliers, {
    req(rv$outlier_base)
    x <- outlier_display(); idx <- input$outlier_table_rows_selected %||% integer()
    avisar_validacion(need(length(idx)>0,"Seleccione al menos un caso excluido."))
    sel <- x$Base_row[idx][x$Estado[idx]=="Excluido"]
    avisar_validacion(need(length(sel)>0,"La selección no contiene casos excluidos."))
    rv$outlier_excluded <- setdiff(rv$outlier_excluded %||% integer(), sel)
    mantener <- setdiff(seq_len(nrow(rv$outlier_base)),rv$outlier_excluded)
    rv$data <- rv$outlier_base[mantener,,drop=FALSE]; rownames(rv$data)<-NULL
    bit <- data.frame(Fecha=as.character(Sys.time()), Base_row=sel, Accion="Restaurar", stringsAsFactors=FALSE)
    rv$outlier_audit <- rbind(rv$outlier_audit %||% data.frame(),bit)
    registrar_preparacion_r(list(accion = "atipicos", descripcion = "Restaurar las filas seleccionadas.",
                                excluidos = rv$outlier_excluded))
    append_code("Restaurar casos", paste0("# Restauración de filas de referencia: ",paste(sel,collapse=", ")))
    mark_shared()
  })

  observeEvent(input$restore_all_outliers, {
    req(rv$outlier_base)
    sel <- rv$outlier_excluded %||% integer()
    rv$data <- rv$outlier_base; rownames(rv$data)<-NULL; rv$outlier_excluded <- integer(); rv$outlier_candidates <- NULL
    if(length(sel)) rv$outlier_audit <- rbind(rv$outlier_audit %||% data.frame(), data.frame(Fecha=as.character(Sys.time()),Base_row=sel,Accion="Restaurar todos",stringsAsFactors=FALSE))
    registrar_preparacion_r(list(accion = "atipicos", descripcion = "Restaurar todos los casos de referencia.",
                                excluidos = integer()))
    append_code("Restaurar todos los casos", "# Se restauró la base de referencia previa a las exclusiones por atípicos.")
    mark_shared(); showNotification("Se restauraron todos los casos.",type="message")
  })

  output$base_rds_r <- downloadHandler(filename=function() "base_preparada_allqucha.rds", content=function(file){req(rv$data); saveRDS(as.data.frame(rv$data,check.names=FALSE),file)})
  output$base_csv_r <- downloadHandler(filename=function() "base_preparada_allqucha.csv", content=function(file){req(rv$data); utils::write.csv(as.data.frame(rv$data,check.names=FALSE),file,row.names=FALSE,fileEncoding="UTF-8",na="")})
  output$historial_r <- downloadHandler(filename=function() "preparacion_allqucha.R", content=function(file){
    req(rv$data)
    encabezado <- c("# Allqucha · historial pedagógico de preparación hacia R", "# Revise cada bloque antes de reutilizarlo con otra base.", "# La base preparada final puede descargarse como RDS/CSV.", "")
    bloques <- if(length(rv$code)) unlist(lapply(seq_along(rv$code),function(i)c(paste0("# ",i,". ",rv$code[[i]]$title),rv$code[[i]]$code,""))) else "# No hay transformaciones registradas."
    writeLines(c(encabezado,bloques),file,useBytes=TRUE)
  })

  output$code_history_ui <- renderUI({
    if(!length(rv$code)) return(div(class="aq-warn","Todavía no hay procesos registrados."))
    tagList(div(class="aq-guide", strong("Preparar y comprender la base en R"), p("Muestra, paso a paso, las transformaciones realizadas sobre la base. Use este historial para aprender cómo preparar en R una base equivalente. Las decisiones registradas son deterministas y no se generan mediante IA durante la sesión.")), lapply(seq_along(rv$code), function(i){ x<-rv$code[[i]]; tags$details(open=i==length(rv$code), tags$summary(paste(i,x$title)), div(class="aq-code",x$code)) }))
  })

  output$continue_ui <- renderUI({
    req(rv$data)
    purposes <- rv$purpose
    afe <- names(purposes)[vapply(purposes, identical, logical(1), "afe")]
    afc <- names(purposes)[vapply(purposes, identical, logical(1), "afc")]
    empiricos <- setdiff(names(instruments()), union(afe, afc))
    div(
      class="aq-panel",
      h3("Estado final del proyecto"),
      p(paste(nrow(rv$data),"casos ·",ncol(rv$data),"variables")),
      if(length(empiricos) || !length(instruments()))
        div(class="aq-ready", strong("Estudio empírico"), p("La base puede continuar a Allqu o Hatun.")),
      if(length(afe))
        div(class="aq-ready", strong("AFE y otros procesos psicométricos"), p(paste(afe,collapse=", "))),
      if(length(afc))
        div(class="aq-ready", strong("AFC y otros procesos psicométricos"), p(paste(afc,collapse=", "))),
      div(
        class="aq-actions",
        if(isTRUE(getOption("allqu.integrated"))) actionButton(session$ns("ir_allqu"), "Continuar a Allqu", class="btn-primary"),
        if(isTRUE(getOption("allqu.integrated"))) actionButton(session$ns("ir_hatun"), "Continuar a Hatun Allqu", class="btn-outline-primary"),
        if(isTRUE(getOption("allqu.integrated")) && (length(afe) || length(afc))) actionButton(session$ns("ir_yupaq"), "Continuar a Yupaq Allqu", class="btn-outline-primary")
      ),
      p(class="aq-muted","La base y la caracterización pertenecen al proyecto común; no es necesario volver a cargarlas.")
    )
  })

  observeEvent(input$ir_allqu, {
    if (!standalone) bslib::nav_select("suite_programa", selected="allqu", session=session$rootScope())
  })
  observeEvent(input$ir_hatun, {
    if (!standalone) bslib::nav_select("suite_programa", selected="hatun", session=session$rootScope())
  })
  observeEvent(input$ir_yupaq, {
    if (!standalone) bslib::nav_select("suite_programa", selected="yupaq", session=session$rootScope())
  })
}

if (!isTRUE(getOption("allqu.integrated"))) shinyApp(legacy_ui, function(input,output,session) legacy_server(input,output,session,NULL))
