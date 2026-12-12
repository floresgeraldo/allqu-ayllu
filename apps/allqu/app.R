# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ==========================================================
# ALLQU: ASISTENTE DIDÁCTICO DE ANÁLISIS ESTADÍSTICO
# Versión modular:
#   1. Importación
#   2. Descriptivos
#   3. Normalidad
#   4. Correlaciones
#   5. Comparaciones independientes y relacionadas
#   6. Regresión simple
# ==========================================================
#
# Instalar una sola vez:
# install.packages(c(
#   "shiny", "bslib", "readxl", "vroom", "haven",
#   "psych", "ggplot2", "DT", "officer", "flextable", "openxlsx", "rstatix"
# ))
#
# Luego abrir este archivo y hacer clic en "Run App".
# ==========================================================

library(shiny)
library(bslib)
library(readxl)
library(vroom)
library(haven)
library(psych)
library(ggplot2)
library(DT)

options(shiny.maxRequestSize = 50 * 1024^2)

source("../../R/contrato_allqu_ayllu.R")
source("../../R/puente_r.R")
source("../../R/version.R")
source("../../R/lectura_allqucha.R")
source("../../R/preparacion_reproducible.R")
source("../../R/salidas_correlacion.R")
source("../../R/descriptivos_reproducibles.R")
source("../../R/tablas_tesis.R")
source("../../R/normalidad_reproducible.R")
source("../../R/asociacion_reproducible.R")
source("../../R/comparacion_reproducible.R")
source("../../R/regresion_reproducible.R")
source("../../R/referencias_metodologicas.R")
source("R/utilidades.R")
source("R/supuestos.R")
source("R/mod_importar.R")
source("R/mod_descriptivos.R")
source("R/mod_tablas_tesis.R")
source("R/mod_normalidad.R")
source("R/mod_correlaciones.R")
raiz_proyecto_r <- normalizePath("../..", mustWork = TRUE)
source("R/mod_comparaciones.R")
source("R/mod_regresion.R")
source("R/mod_asociaciones.R")
source("R/mod_acerca.R")

legacy_ui <- page_sidebar(
  title = div(
    class = "cabecera-allqu",
    div(
      class = "marca-allqu",
      tags$span("Allqu"),
      tags$small("Análisis estadístico para investigadores")
    ),
    actionButton(
      "abrir_procesos",
      "☰ Recorrido",
      class = "btn boton-procesos"
    )
  ),
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#315C7D"
  ),

  sidebar = sidebar(
    id = "menu_principal",
    open = if (isTRUE(getOption("allqu.integrated"))) "always" else "closed",
    width = 260,

    h5("Ruta de análisis"),
    p(
      class = "text-muted",
      "Seleccione libremente el proceso que desea realizar. Allqu orienta sin sustituir el juicio del investigador."
    ),

    navset_pill(
      id = "seccion",
      selected = "como_usar",
      nav_panel("1. Cómo usar Allqu", value = "como_usar"),
      if (!isTRUE(getOption("allqu.integrated"))) nav_panel("2. Importar y preparar datos", value = "importar"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "2. Explorar datos y diagnóstico de supuestos" else "3. Explorar datos y diagnóstico de supuestos", value = "exploracion"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "3. Analizar relaciones" else "4. Analizar relaciones", value = "correlaciones"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "4. Comparar grupos" else "5. Comparar grupos", value = "comparaciones"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "5. Asociar categorías" else "6. Asociar categorías", value = "asociaciones"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "6. Modelar y predecir" else "7. Modelar y predecir", value = "regresion"),
      nav_panel("Acerca de Allqu", value = "acerca")
    ),

    hr(),

    checkboxInput(
      "mostrar_sugerencias",
      "Mostrar sugerencias de análisis",
      value = FALSE
    ),
    p(
      class = "text-muted texto-preferencia",
      "Desactivado por defecto. La sugerencia es breve y no sustituye la formación estadística."
    ),

    hr(),
    if (!isTRUE(getOption("allqu.integrated"))) tagList(
      h5("Proyecto"),
      p(
        class = "text-muted texto-preferencia",
        "Guarde la base, los metadatos y las preferencias para continuar en otra sesión."
      ),
      downloadButton("guardar_proyecto", "Guardar proyecto", class = "btn btn-sm btn-outline-primary w-100"),
      div(class = "espacio-control-proyecto"),
      fileInput("abrir_proyecto", NULL, accept = c(".allqu", ".rds"), buttonLabel = "Abrir proyecto", placeholder = "Ningún proyecto seleccionado"),
      actionButton("nuevo_proyecto", "Nuevo proyecto", class = "btn btn-sm btn-outline-secondary w-100"),
      hr()
    ),
    uiOutput("estado_base")
  ),

  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "estilos.css"),

    tags$script(HTML("
      function toggleMainSidebar() {
        const sidebarLayout = document.querySelector('.bslib-sidebar-layout');

        if (!sidebarLayout) return;

        const nativeToggle =
          sidebarLayout.querySelector('.collapse-toggle') ||
          sidebarLayout.querySelector('button.sidebar-toggle') ||
          sidebarLayout.querySelector('button[aria-controls]');

        if (nativeToggle) {
          nativeToggle.click();
          return;
        }

        const sidebar =
          sidebarLayout.querySelector('aside.sidebar') ||
          sidebarLayout.querySelector('.sidebar');

        if (sidebar) {
          const abierto = sidebarLayout.classList.toggle('sidebar-abierta-manual');
          document.body.classList.toggle('sidebar-manual-activa', abierto);
        }
      }

      function toggleDrawer(id) {
        const el = document.getElementById(id);
        if (!el) return;
        el.classList.toggle('drawer-abierto');
      }

      function closeDrawer(id) {
        const el = document.getElementById(id);
        if (!el) return;
        el.classList.remove('drawer-abierto');
      }

      function toggleCardFullscreen(button) {
        const card = button.closest('.card');
        if (!card) return;
        card.classList.toggle('card-pantalla-completa');
        document.body.classList.toggle(
          'sin-scroll',
          card.classList.contains('card-pantalla-completa')
        );
        button.innerHTML = card.classList.contains('card-pantalla-completa')
          ? '✕ Cerrar'
          : '⛶ Ampliar';

        window.dispatchEvent(new Event('resize'));
        setTimeout(function() {
          window.dispatchEvent(new Event('resize'));
        }, 180);
      }

      document.addEventListener('keydown', function(e) {
        if (e.key === 'Escape') {
          document.querySelectorAll('.drawer-abierto').forEach(function(el) {
            el.classList.remove('drawer-abierto');
          });
          document.querySelectorAll('.card-pantalla-completa').forEach(function(el) {
            el.classList.remove('card-pantalla-completa');
          });
          document.querySelectorAll('.boton-ampliar').forEach(function(el) {
            el.innerHTML = '⛶ Ampliar';
          });
          document.body.classList.remove('sin-scroll');
          window.dispatchEvent(new Event('resize'));
        }
      });
    "))
  ),


  conditionalPanel(
    condition = "input.seccion === 'como_usar'",
    div(
      class = "barra-contextual",
      h2("Cómo usar Allqu"),
      p("Allqu recibe una base ya preparada por Allqucha. Aquí no se cargan, caracterizan, excluyen ni transforman variables: cada pantalla corresponde únicamente a un proceso de análisis.")
    ),
    card(
      fill = FALSE, class = "card-seccion tarjeta-destacada",
      card_header("Antes de comenzar"),
      tags$ol(
        tags$li("Continúe con la base preparada y compartida por Allqucha; Allqu no modifica esa preparación."),
        tags$li("Explore los datos y revise los supuestos cuando el análisis lo requiera."),
        tags$li("Elija el proceso de análisis de acuerdo con su pregunta de investigación, no por el resultado que espera obtener."),
        tags$li("Revise e interprete los resultados; Allqu orienta, pero no sustituye el juicio metodológico."),
        tags$li("Guarde periódicamente el proyecto .allqu para poder retomarlo después de cerrar la sesión.")
      ),
      p(class="text-muted", "Use el menú de la izquierda para moverse entre las pantallas.")
    )
  ),
  if (!isTRUE(getOption("allqu.integrated"))) conditionalPanel(
    condition = "input.seccion === 'importar'",
    mod_importar_ui("importar")
  ),

  conditionalPanel(
    condition = "input.seccion === 'exploracion'",
    navset_card_tab(
      id = "exploracion_tabs",
      nav_panel("Explorar datos", mod_descriptivos_ui("descriptivos")),
      nav_panel("Diagnóstico de supuestos", mod_normalidad_ui("normalidad"))
    )
  ),

  conditionalPanel(
    condition = "input.seccion === 'correlaciones'",
    mod_correlaciones_ui("correlaciones")
  ),

  conditionalPanel(
    condition = "input.seccion === 'comparaciones'",
    mod_comparaciones_ui("comparaciones")
  ),

  conditionalPanel(
    condition = "input.seccion === 'asociaciones'",
    mod_asociaciones_ui("asociaciones")
  ),

  conditionalPanel(
    condition = "input.seccion === 'regresion'",
    mod_regresion_ui("regresion")
  ),

  conditionalPanel(
    condition = "input.seccion === 'acerca'",
    mod_acerca_ui("acerca")
  )
)


# ==========================================================
# v1.0.0. UI integrada real de Allqu
# ==========================================================
allqu_ui <- function(id) {
  ns <- NS(id)

  page_sidebar(
    title = NULL,
    sidebar = sidebar(
      id = ns("menu_principal"),
      open = "always",
      width = 245,
      h5("Allqu"),
      p(
        class = "text-muted",
        "Cada análisis se abre en una pantalla independiente desde el menú de la izquierda."
      ),
      checkboxInput(
        ns("mostrar_sugerencias"),
        "Mostrar sugerencias de análisis",
        value = FALSE
      ),
      p(
        class = "text-muted small",
        "La sugerencia es opcional y no sustituye el juicio estadístico."
      ),
      hr(),
      uiOutput(ns("estado_base"))
    ),

    div(
      class = "suite-route-tabs suite-main-tabs allqu-macro-horizontal",
      navset_pill(
        id = ns("seccion"),
        selected = "como_usar",

        nav_panel(
          "Cómo usar",
          value = "como_usar",
          div(
            class = "barra-contextual como-usar-cabecera",
            h2("Cómo usar Allqu"),
            p("Allqu recibe la base preparada por Allqucha y organiza los análisis en pantallas independientes.")
          ),
          card(
            fill = FALSE,
            class = "card-seccion tarjeta-destacada como-usar-card",
            card_header("Antes de comenzar"),
            tags$ol(
              tags$li("Explore las variables cuando necesite reconocer su distribución y sus características."),
              tags$li("Revise los supuestos cuando el análisis lo requiera."),
              tags$li("Abra Relaciones, Comparaciones, Asociaciones o Regresión según su pregunta de investigación."),
              tags$li("Revise resultados, interpretación, gráfico y código R antes de formular conclusiones.")
            ),
            p(class="text-muted", "Use el menú de la izquierda para moverse entre las pantallas de Allqu.")
          )
        ),

        nav_panel(
          "Descriptivos",
          value = "descriptivos",
          mod_descriptivos_ui(ns("descriptivos"))
        ),

        nav_panel(
          "Tablas para la tesis",
          value = "tablas_tesis",
          mod_tablas_tesis_ui(ns("tablas_tesis"))
        ),

        nav_panel(
          "Supuestos",
          value = "normalidad",
          mod_normalidad_ui(ns("normalidad"))
        ),

        nav_panel(
          "Relaciones",
          value = "correlaciones",
          mod_correlaciones_ui(ns("correlaciones"))
        ),

        nav_panel(
          "Comparaciones",
          value = "comparaciones",
          mod_comparaciones_ui(ns("comparaciones"))
        ),

        nav_panel(
          "Asociaciones",
          value = "asociaciones",
          mod_asociaciones_ui(ns("asociaciones"))
        ),

        nav_panel(
          "Regresión",
          value = "regresion",
          mod_regresion_ui(ns("regresion"))
        )
      )
    )
  )
}

allqu_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    legacy_server(input, output, session, shared = shared)
  })
}


legacy_server <- function(input, output, session, shared = NULL) {

  if (!isTRUE(getOption("allqu.integrated", FALSE))) observeEvent(TRUE, {
    showModal(modalDialog(
      title = "Antes de comenzar",
      div(
        class = "bienvenida-allqu",
        p("Allqu le ayudará a organizar y ejecutar análisis estadísticos orientados a la investigación, principalmente en Psicología y Educación, mediante R."),
        p("Durante el proceso podrá:"),
        tags$ul(
          class = "lista-check-bienvenida",
          tags$li("Preparar la base de datos"),
          tags$li("Explorar los datos y diagnosticar supuestos"),
          tags$li("Analizar relaciones, comparar grupos, asociar categorías y construir modelos"),
          tags$li("Generar tablas y reportes en formato APA")
        ),
        p(strong("Las decisiones metodológicas, la interpretación de los resultados y las conclusiones corresponden al investigador."))
      ),
      footer = modalButton("Comenzar"),
      easyClose = FALSE,
      size = "l"
    ))
  }, once = TRUE)

  datos_originales <- reactiveVal(NULL)
  datos_compartidos <- reactiveVal(NULL)
  nombre_archivo <- reactiveVal(NULL)
  nombres_reportes <- reactiveVal(NULL)
  metadatos_variables <- reactiveVal(NULL)


  # v1.0.0: el estado común se recibe explícitamente desde la suite.
  # userData/rootScope quedan solo como compatibilidad standalone.
  suite_shared <- shared
  if (is.null(suite_shared)) suite_shared <- session$userData$allqu_shared
  if (is.null(suite_shared)) {
    suite_shared <- tryCatch(session$rootScope()$userData$allqu_shared, error = function(e) NULL)
  }

  if (!is.null(suite_shared)) {
    crear_meta_suite <- function(d) {
      vars <- names(d)
      tipos <- vapply(d, function(x) {
        if (inherits(x, c("Date","POSIXct","POSIXt"))) "Fecha"
        else if (is.numeric(x) || is.integer(x)) "Numérica"
        else if (is.factor(x) || is.logical(x) || length(unique(x[!is.na(x)])) <= 12) "Categórica"
        else "Texto"
      }, character(1))
      data.frame(
        Variable = vars, `Tipo detectado` = unname(tipos), `Nombre para reportes` = vars,
        Representa = "Variable del estudio", `Constructo o instrumento` = "",
        Caracterizada = FALSE, Incluir = TRUE,
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }

    # v1.0.0: Allqu es consumidor de solo lectura. Ya no prepara, excluye ni
    # caracteriza la base compartida, y tampoco la vuelve a escribir en shared.
    observe({
      # v1.0.0: base_revision fuerza una nueva propagación completa.
      suite_shared$base_revision
      d <- suite_shared$datos_activos
      req(!is.null(d))
      d <- as.data.frame(d, check.names = FALSE)
      datos_originales(as.data.frame(suite_shared$datos_originales %||% d, check.names = FALSE))
      datos_compartidos(d)
      nombre_archivo(suite_shared$nombre_archivo %||% "base_preparada_allqucha")

      meta_shared <- suite_shared$metadatos_variables
      if (!is.null(meta_shared) && nrow(as.data.frame(meta_shared)) > 0 && "Variable" %in% names(as.data.frame(meta_shared))) {
        # v1.0.0: Allqucha es la fuente canónica de metadatos. Allqu adapta
        # explícitamente ese contrato al formato que aún consumen sus módulos.
        meta_shared <- normalizar_metadata(meta_shared, datos = d)
        metadatos_variables(meta_shared)
        mapa_nombres <- stats::setNames(meta_shared$`Nombre para reportes`, meta_shared$Variable)
        nombres_reportes(mapa_nombres)
      } else {
        meta <- crear_meta_suite(d)
        metadatos_variables(meta)
        nombres_reportes(stats::setNames(names(d), names(d)))
      }
    })
  }

  output$guardar_proyecto <- downloadHandler(
    filename = function() {
      base <- if (is.null(nombre_archivo()) || !nzchar(nombre_archivo())) {
        "proyecto_allqu"
      } else {
        tools::file_path_sans_ext(basename(nombre_archivo()))
      }
      paste0(base, "_Allqu_v1_9.allqu")
    },
    content = function(file) {
      req(datos_originales(), metadatos_variables())
      proyecto <- list(
        formato = "allqu_project",
        version_formato = 1L,
        version_allqu = "1.9",
        guardado_en = as.character(Sys.time()),
        nombre_archivo = nombre_archivo(),
        datos_originales = datos_originales(),
        datos_activos = datos_compartidos(),
        nombres_reportes = nombres_reportes(),
        metadatos_variables = metadatos_variables(),
        preferencias = list(
          mostrar_sugerencias = isTRUE(input$mostrar_sugerencias)
        )
      )
      saveRDS(proyecto, file, compress = "xz")
    }
  )

  observeEvent(input$abrir_proyecto, {
    req(input$abrir_proyecto)
    tryCatch({
      proyecto <- readRDS(input$abrir_proyecto$datapath)
      valido <- is.list(proyecto) &&
        identical(proyecto$formato, "allqu_project") &&
        !is.null(proyecto$datos_originales) &&
        !is.null(proyecto$metadatos_variables)
      validate(need(valido, "El archivo no corresponde a un proyecto válido de Allqu."))

      meta <- as.data.frame(proyecto$metadatos_variables, stringsAsFactors = FALSE)
      requeridas <- c(
        "Variable", "Tipo detectado", "Nombre para reportes",
        "Representa", "Constructo o instrumento", "Caracterizada", "Incluir"
      )
      validate(need(all(requeridas %in% names(meta)),
                    "El proyecto no contiene una caracterización de variables compatible."))

      datos_originales(as.data.frame(proyecto$datos_originales))
      metadatos_variables(meta)
      nombre_archivo(if (is.null(proyecto$nombre_archivo)) "proyecto_allqu" else proyecto$nombre_archivo)

      activas <- meta$Variable[as.logical(meta$Incluir)]
      activas <- intersect(activas, names(datos_originales()))
      datos_compartidos(datos_originales()[, activas, drop = FALSE])
      mapa <- stats::setNames(meta$`Nombre para reportes`, meta$Variable)
      nombres_reportes(mapa)

      sugerencias <- isTRUE(proyecto$preferencias$mostrar_sugerencias)
      updateCheckboxInput(session, "mostrar_sugerencias", value = sugerencias)
      bslib::nav_select("seccion", selected = "importar", session = session)

      showNotification(
        paste0("Proyecto abierto. Se restauraron ", nrow(meta),
               " variables y su caracterización."),
        type = "message", duration = 7
      )
    }, error = function(e) {
      showNotification(
        paste("No se pudo abrir el proyecto:", e$message),
        type = "error", duration = 10
      )
    })
  })

  observeEvent(input$nuevo_proyecto, {
    showModal(modalDialog(
      title = "Iniciar un nuevo proyecto",
      p("Se retirará de la sesión la base activa y la caracterización actual. El archivo original guardado en su equipo no será modificado."),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton(session$ns("confirmar_nuevo_proyecto"), "Iniciar nuevo proyecto", class = "btn-danger")
      )
    ))
  })

  observeEvent(input$confirmar_nuevo_proyecto, {
    removeModal()
    datos_originales(NULL)
    datos_compartidos(NULL)
    nombre_archivo(NULL)
    nombres_reportes(NULL)
    metadatos_variables(NULL)
    updateCheckboxInput(session, "mostrar_sugerencias", value = FALSE)
    bslib::nav_select("seccion", selected = "importar", session = session)
    showNotification("Se inició un proyecto nuevo.", type = "message")
  })

  observeEvent(input$abrir_procesos, {
    if (isTRUE(getOption("allqu.integrated"))) {
      session$sendCustomMessage("allqu-suite-toggle-sidebar", list(id = session$ns("menu_principal")))
    } else if (exists("toggle_sidebar", where = asNamespace("bslib"), inherits = FALSE)) {
      bslib::toggle_sidebar("menu_principal", open = NULL, session = session)
    }
  })

  # v1.0.0: dentro de Allqu Ayllu, la caracterización pertenece exclusivamente
  # a Allqucha. Allqu consume la base y los metadatos compartidos y no levanta
  # un segundo caracterizador en segundo plano. En modo independiente se conserva
  # el módulo histórico de importación/caracterización de Allqu.
  importacion <- NULL
  if (!isTRUE(getOption("allqu.integrated"))) {
    importacion <- mod_importar_server(
      id = "importar",
      datos_originales = datos_originales,
      datos_compartidos = datos_compartidos,
      nombre_archivo = nombre_archivo,
      nombres_reportes = nombres_reportes,
      metadatos_variables = metadatos_variables
    )
  }

  guardar_estado_allqu <- function(clave, valor) {
    if (is.null(suite_shared)) return(invisible())

    # v1.0.35: el estado compartido conserva solo resultados livianos.
    # Evita duplicar bases y objetos de modelos dentro de la sesión Shiny.
    aligerar_resultado <- function(x) {
      if (!is.list(x)) return(x)
      x$modelo <- NULL
      x$datos <- NULL
      x$df <- NULL
      x$data <- NULL
      x$model <- NULL
      x
    }

    st <- isolate(suite_shared$allqu_state %||% list())
    st[[clave]] <- aligerar_resultado(valor)
    st$actualizado <- as.character(Sys.time())
    suite_shared$allqu_state <- st
    suite_shared$dirty <- TRUE
    invisible()
  }
  estado_allqu <- function(clave) reactive({
    if (is.null(suite_shared)) return(NULL)
    st <- suite_shared$allqu_state %||% list()
    st[[clave]]
  })

  mod_descriptivos_server(
    id = "descriptivos", datos_compartidos = datos_compartidos,
    nombres_reportes = nombres_reportes, metadatos_variables = metadatos_variables,
    initial_state = estado_allqu("descriptivos"), on_result = guardar_estado_allqu,
    archivo_fuente = reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r)
  )

  mod_tablas_tesis_server(
    id = "tablas_tesis", datos_compartidos = datos_compartidos,
    metadatos_variables = metadatos_variables
  )

  mod_normalidad_server(
    id = "normalidad", datos_compartidos = datos_compartidos,
    nombres_reportes = nombres_reportes, metadatos_variables = metadatos_variables,
    initial_state = estado_allqu("normalidad"), on_result = guardar_estado_allqu,
    archivo_fuente = reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r)
  )

  mod_correlaciones_server(
    id = "correlaciones", datos_compartidos = datos_compartidos,
    nombres_reportes = nombres_reportes, metadatos_variables = metadatos_variables,
    mostrar_sugerencias = reactive(isTRUE(input$mostrar_sugerencias)),
    initial_state = estado_allqu("correlaciones"), on_result = guardar_estado_allqu,
    archivo_fuente = reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r)
  )

  mod_comparaciones_server(
    id = "comparaciones", datos_compartidos = datos_compartidos,
    nombres_reportes = nombres_reportes, metadatos_variables = metadatos_variables,
    mostrar_sugerencias = reactive(isTRUE(input$mostrar_sugerencias)),
    initial_state = estado_allqu("comparaciones"), on_result = guardar_estado_allqu,
    archivo_fuente = reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r)
  )

  mod_regresion_server(
    id = "regresion", datos_compartidos = datos_compartidos,
    nombres_reportes = nombres_reportes, metadatos_variables = metadatos_variables,
    initial_state = estado_allqu("regresion"), on_result = guardar_estado_allqu,
    archivo_fuente = reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r)
  )

  mod_asociaciones_server(
    id = "asociaciones", datos_compartidos = datos_compartidos,
    nombres_reportes = nombres_reportes, metadatos_variables = metadatos_variables,
    initial_state = estado_allqu("asociaciones"), on_result = guardar_estado_allqu,
    archivo_fuente = reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r)
  )

  mod_acerca_server("acerca")

  output$estado_base <- renderUI({

    if (is.null(datos_compartidos())) {
      div(
        class = "alert alert-secondary",
        strong("No hay una base cargada"),
        br(),
        "Importe una base para comenzar."
      )
    } else {
      div(
        class = "alert alert-success",
        strong("Base activa"),
        br(),
        nombre_archivo(),
        br(),
        paste(
          nrow(datos_compartidos()), "filas ·",
          ncol(datos_compartidos()), "columnas"
        )
      )
    }
  })
}

