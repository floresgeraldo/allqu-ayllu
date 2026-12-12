# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
library(shiny)
library(bslib)
library(readxl)
library(vroom)
library(haven)
library(ggplot2)
library(DT)
library(tidyr)

options(shiny.maxRequestSize = 100 * 1024^2)

source("../../R/contrato_allqu_ayllu.R")
source("../../R/puente_r.R")
source("../../R/version.R")
source("../../R/preparacion_reproducible.R")
source("../../R/lectura_allqucha.R")
source("../../R/longitudinal_reproducible.R")
source("../../R/mixtos_reproducible.R")
source("../../R/perfiles_reproducible.R")
source("../../R/mecanismos_reproducible.R")
raiz_proyecto_r <- normalizePath("../..", mustWork = TRUE)
source("../../R/referencias_metodologicas.R")
source("R/utilidades.R")
source("R/mod_importar.R")
source("R/mod_conocer.R")
source("R/mod_mixtos.R")
source("R/mod_perfiles.R")
source("R/mod_mecanismos.R")
source("R/mod_longitudinal.R")
source("R/mod_acerca.R")

legacy_ui <- page_sidebar(
  fillable = FALSE,
  title = div(
    class = "cabecera-hatun",
    div(
      class = "marca-hatun",
      tags$span("Hatun Allqu"),
      tags$small("Modelamiento avanzado guiado")
    ),
    actionButton("abrir_menu", "☰ Recorrido", class = "btn boton-menu")
  ),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#234F73"),
  sidebar = sidebar(
    id = "menu_principal",
    open = if (isTRUE(getOption("allqu.integrated"))) "always" else "closed",
    width = 285,
    h5("Recorrido del estudio"),
    p(
      class = "text-muted",
      "Avance desde la estructura del estudio hasta la comunicación del modelo."
    ),
    navset_pill(
      id = "seccion",
      selected = "como_usar",
      nav_panel("1. Cómo usar Hatun Allqu", value = "como_usar"),
      if (!isTRUE(getOption("allqu.integrated"))) nav_panel("2. Abrir estudio", value = "abrir"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "2. Conocer los datos" else "3. Conocer los datos", value = "conocer"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "3. Comprender el estudio" else "4. Comprender el estudio", value = "comprender"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "4A. Datos repetidos o agrupados" else "5A. Datos repetidos o agrupados", value = "mixtos"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "4B. Descubrir perfiles" else "5B. Descubrir perfiles", value = "perfiles"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "4C. Mecanismos y condiciones" else "5C. Mecanismos y condiciones", value = "mecanismos"),
      nav_panel(if (isTRUE(getOption("allqu.integrated"))) "4D. Cambios y trayectorias" else "5D. Cambios y trayectorias", value = "longitudinal"),
      nav_panel("Acerca de Hatun", value = "acerca")
    ),
    hr(),
    uiOutput("estado_lateral")
  ),
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "estilos.css")
  ),


  conditionalPanel(
    "input.seccion === 'como_usar'",
    bslib::card(
      class = "hero-card",
      bslib::card_header(div(class = "titulo-control", "Cómo usar Hatun Allqu")),
      p("Hatun Allqu reúne rutas de modelamiento avanzado. Pulse «Proyecto» para cargar o recuperar la base compartida por todo Allqu Ayllu. Use las pestañas para desplazarse directamente entre las pantallas."),
      tags$ol(
        tags$li("Abra una base o continúe con la base activa compartida por Allqu Ayllu."),
        tags$li("Conozca la estructura de sus datos antes de elegir un modelo."),
        tags$li("Use la guía para identificar si necesita modelos mixtos, perfiles, mediación/moderación o análisis longitudinal."),
        tags$li("Puede entrar directamente a una ruta si ya sabe qué modelo necesita."),
        tags$li("Guarde periódicamente el proyecto .allqu para poder retomarlo después de cerrar la sesión.")
      ),
      orientacion_caja("Navegación libre", "El menú de la izquierda permite entrar directamente a cada pantalla.", "info")
    )
  ),

  conditionalPanel("input.seccion === 'abrir'", mod_importar_ui("importar")),
  conditionalPanel("input.seccion === 'conocer'", mod_conocer_ui("conocer")),
  conditionalPanel(
    "input.seccion === 'comprender'",
    bslib::card(
      class = "hero-card",
      bslib::card_header(
        div(class = "titulo-control", "Comprenda su estudio")
      ),
      h4("¿Cuál situación se parece más a su investigación?"),
      p(
        class = "text-muted",
        "Elija la situación de investigación. Hatun propondrá una ruta y explicará las razones."
      ),
      div(
        class = "rutas-hatun",
        div(
          class = "ruta-hatun",
          div(class = "ruta-numero", "01"),
          h5("Cada participante aporta varias observaciones o pertenece a grupos"),
          p("Medidas repetidas, estudiantes dentro de aulas o participantes e ítems compartidos."),
          actionButton("ir_mixtos", "Comenzar esta ruta", class = "btn btn-outline-primary")
        ),
        div(
          class = "ruta-hatun",
          div(class = "ruta-numero", "02"),
          h5("Quiero descubrir grupos que todavía no conozco"),
          p("Configuraciones de participantes construidas a partir de indicadores continuos."),
          actionButton("ir_perfiles", "Comenzar esta ruta", class = "btn btn-outline-primary")
        ),
        div(
          class = "ruta-hatun",
          div(class = "ruta-numero", "03"),
          h5("Una variable podría explicar una relación o cambiarla"),
          p("Mediación o moderación con lenguaje metodológico sencillo."),
          actionButton("ir_mecanismos", "Comenzar esta ruta", class = "btn btn-outline-primary")
        ),
        div(
          class = "ruta-hatun",
          div(class = "ruta-numero", "04"),
          h5("Tengo varias mediciones y quiero estudiar el cambio"),
          p("Trayectorias individuales, cambio promedio y diferencias entre grupos."),
          actionButton("ir_longitudinal", "Comenzar esta ruta", class = "btn btn-outline-primary")
        )
      ),
      orientacion_caja(
        "Acceso directo",
        "Los usuarios con experiencia pueden omitir esta guía y entrar directamente al proyecto metodológico que necesitan.",
        "info"
      )
    )
  ),
  conditionalPanel("input.seccion === 'mixtos'", mod_mixtos_ui("mixtos")),
  conditionalPanel("input.seccion === 'perfiles'", mod_perfiles_ui("perfiles")),
  conditionalPanel("input.seccion === 'mecanismos'", mod_mecanismos_ui("mecanismos")),
  conditionalPanel("input.seccion === 'longitudinal'", mod_longitudinal_ui("longitudinal")),
  conditionalPanel("input.seccion === 'acerca'", mod_acerca_ui("acerca"))
)


# ==========================================================
# v1.0.0. Hatun integrado como módulo Shiny real
# ==========================================================
hatun_ui <- function(id) {
  ns <- NS(id)

  page_sidebar(
    fillable = FALSE,
    title = NULL,
    sidebar = NULL,


    div(
      class = "suite-route-tabs suite-main-tabs hatun-route-tabs",
      navset_pill(
        id = ns("seccion"),
        selected = "como_usar",
        nav_panel("Cómo usar", value = "como_usar"),
        nav_panel("Datos", value = "conocer"),
        nav_panel("Orientación", value = "comprender"),
        nav_panel("Mixtos", value = "mixtos"),
        nav_panel("Perfiles", value = "perfiles"),
        nav_panel("Mediación / moderación", value = "mecanismos"),
        nav_panel("Longitudinal", value = "longitudinal")
      )
    ),

    conditionalPanel(
      condition = "input.seccion === 'como_usar'", ns = ns,
      div(
        class = "barra-contextual como-usar-cabecera",
        h2("Cómo usar Hatun Allqu"),
        p("Hatun Allqu utiliza la base preparada por Allqucha y reúne rutas de modelamiento avanzado en pantallas independientes.")
      ),
      bslib::card(
        fill = FALSE,
        class = "card-seccion tarjeta-destacada como-usar-card",
        bslib::card_header("Antes de comenzar"),
        tags$ol(
          tags$li("Revise la estructura de los datos antes de elegir una familia de modelos."),
          tags$li("Elija Mixtos, Perfiles, Mediación o moderación, o Longitudinal según su pregunta de investigación."),
          tags$li("Configure únicamente las variables necesarias para el modelo seleccionado."),
          tags$li("Revise supuestos, resultados, interpretación, gráfico y código R antes de formular conclusiones.")
        ),
        p(class="text-muted", "Use el menú de la izquierda para moverse entre las pantallas de Hatun Allqu.")
      )
    ),

    conditionalPanel(
      condition = "input.seccion === 'conocer'", ns = ns,
      mod_conocer_ui(ns("conocer"))
    ),

    conditionalPanel(
      condition = "input.seccion === 'comprender'", ns = ns,
      bslib::card(
        class = "hero-card",
        bslib::card_header(div(class="titulo-control", "Comprenda su estudio")),
        h4("¿Cuál situación se parece más a su investigación?"),
        div(
          class = "rutas-hatun",
          div(class="ruta-hatun", div(class="ruta-numero","01"),
              h5("Datos repetidos o agrupados"),
              p("Medidas repetidas, estudiantes dentro de aulas o participantes agrupados."),
              actionButton(ns("ir_mixtos"), "Comenzar esta ruta", class="btn btn-outline-primary")),
          div(class="ruta-hatun", div(class="ruta-numero","02"),
              h5("Descubrir perfiles"),
              p("Grupos latentes construidos a partir de indicadores continuos."),
              actionButton(ns("ir_perfiles"), "Comenzar esta ruta", class="btn btn-outline-primary")),
          div(class="ruta-hatun", div(class="ruta-numero","03"),
              h5("Mecanismos y condiciones"),
              p("Mediación o moderación."),
              actionButton(ns("ir_mecanismos"), "Comenzar esta ruta", class="btn btn-outline-primary")),
          div(class="ruta-hatun", div(class="ruta-numero","04"),
              h5("Cambios y trayectorias"),
              p("Varias mediciones y estudio del cambio."),
              actionButton(ns("ir_longitudinal"), "Comenzar esta ruta", class="btn btn-outline-primary"))
        )
      )
    ),

    conditionalPanel(condition="input.seccion === 'mixtos'", ns=ns,
                     mod_mixtos_ui(ns("mixtos"))),
    conditionalPanel(condition="input.seccion === 'perfiles'", ns=ns,
                     mod_perfiles_ui(ns("perfiles"))),
    conditionalPanel(condition="input.seccion === 'mecanismos'", ns=ns,
                     mod_mecanismos_ui(ns("mecanismos"))),
    conditionalPanel(condition="input.seccion === 'longitudinal'", ns=ns,
                     mod_longitudinal_ui(ns("longitudinal")))
  )
}

hatun_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    legacy_server(input, output, session, shared = shared)
  })
}


legacy_server <- function(input, output, session, shared = NULL) {
  integrado <- isTRUE(getOption("allqu.integrated"))
  if (integrado) {
    datos_locales <- reactive(NULL)
    libro <- reactive(NULL)
  } else {
    importado <- mod_importar_server("importar")
    datos_locales <- importado$datos
    libro <- importado$libro_codigo
  }
  suite_shared <- shared
  if (is.null(suite_shared)) suite_shared <- tryCatch(session$rootScope()$userData$allqu_shared, error = function(e) NULL)
  datos <- reactive({
    if (!is.null(suite_shared)) {
      suite_shared$base_revision
      d <- suite_shared$datos_activos
      if (!is.null(d)) return(as.data.frame(d, check.names=FALSE))
    }
    datos_locales()
  })
  metadatos <- reactive({
    if (!is.null(suite_shared)) {
      suite_shared$base_revision
      return(suite_shared$metadatos_variables)
    }
    NULL
  })
  if (!is.null(suite_shared) && !integrado) observe({
    dl <- datos_locales()
    if (!is.null(dl)) {
      suite_shared$datos_originales <- dl
      suite_shared$datos_activos <- dl
      if (!isTRUE(isolate(suite_shared$restoring))) suite_shared$dirty <- TRUE
    }
  })

  guardar_estado_hatun <- function(clave, valor) {
    if (is.null(suite_shared)) return(invisible())
    st <- isolate(suite_shared$hatun_state %||% list())
    st[[clave]] <- valor
    st$actualizado <- as.character(Sys.time())
    suite_shared$hatun_state <- st
    suite_shared$dirty <- TRUE
    invisible()
  }
  estado_hatun <- function(clave) shiny::reactive({
    if (is.null(suite_shared)) return(NULL)
    st <- suite_shared$hatun_state %||% list()
    st[[clave]]
  })

  mod_conocer_server("conocer", datos, metadatos)
  mod_mixtos_server("mixtos", datos, metadatos, initial_state=estado_hatun("mixtos"),
                    on_result=guardar_estado_hatun,
                    archivo_fuente=reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r))
  mod_perfiles_server("perfiles", datos, metadatos, initial_state=estado_hatun("perfiles"), on_result=guardar_estado_hatun,
                      archivo_fuente=reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r), on_save_base = function(d, etiqueta, nuevas_variables = NULL) {
    if (is.null(suite_shared)) return(invisible(FALSE))
    meta_nueva <- agregar_metadatos_hatun(isolate(suite_shared$metadatos_variables), d, nuevas_variables)
    bases <- isolate(suite_shared$bases %||% list())
    id <- paste0("hatun_perfiles_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    bases[[id]] <- list(
      id = id, etiqueta = etiqueta, datos = as.data.frame(d, check.names = FALSE),
      origen = "Hatun Allqu", metadatos = meta_nueva, actualizado = as.character(Sys.time())
    )
    suite_shared$bases <- bases
    suite_shared$base_activa_id <- id
    suite_shared$datos_activos <- as.data.frame(d, check.names = FALSE)
    suite_shared$metadatos_variables <- meta_nueva
    st_hatun <- isolate(suite_shared$hatun_state %||% list()); st_hatun$ultima_base_derivada <- id; suite_shared$hatun_state <- st_hatun
    suite_shared$dirty <- TRUE
    invisible(TRUE)
  })
  mod_mecanismos_server("mecanismos", datos, metadatos, initial_state=estado_hatun("mecanismos"),
                        on_result=guardar_estado_hatun,
                        archivo_fuente=reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r))
  mod_longitudinal_server("longitudinal", datos, metadatos, initial_state=estado_hatun("longitudinal"),
                          on_result=guardar_estado_hatun,
                          archivo_fuente=reactive(if (!is.null(suite_shared)) suite_shared$archivo_fuente_r))
  mod_acerca_server("acerca")

  observeEvent(input$abrir_menu, {
    if (isTRUE(getOption("allqu.integrated"))) {
      session$sendCustomMessage("allqu-suite-toggle-sidebar", list(id = session$ns("menu_principal")))
    } else {
      bslib::toggle_sidebar(id = "menu_principal", open = NULL, session = session)
    }
  })

  observeEvent(input$ir_mixtos, bslib::nav_select("seccion", selected = "mixtos", session = session))
  observeEvent(input$ir_perfiles, bslib::nav_select("seccion", selected = "perfiles", session = session))
  observeEvent(input$ir_mecanismos, bslib::nav_select("seccion", selected = "mecanismos", session = session))
  observeEvent(input$ir_longitudinal, bslib::nav_select("seccion", selected = "longitudinal", session = session))

  output$progreso_principal <- renderUI({
    s <- input$seccion %||% "abrir"
    activo <- if (s == "abrir") 1 else if (s == "conocer") 2 else if (s == "comprender") 3 else if (s == "acerca") 6 else 4
    pasos <- c("Estudio", "Datos", "Comprender", "Modelo", "Diagnóstico", "Comunicación")

    div(
      class = "progreso-hatun",
      lapply(seq_along(pasos), function(i) {
        estado <- if (i < activo) "completo" else if (i == activo) "activo" else "pendiente"
        div(
          class = paste("progreso-paso", estado),
          span(class = "progreso-circulo", if (i < activo) "✓" else i),
          span(class = "progreso-etiqueta", pasos[[i]])
        )
      })
    )
  })

  output$estado_lateral <- renderUI({
    d <- datos()
    if (is.null(d)) {
      return(tagList(
        strong("Estado del estudio"),
        p(class = "text-muted", if (integrado) "No hay base activa. Prepárela en Allqucha." else "Aún no se ha importado una base.")
      ))
    }

    tagList(
      strong("Estado del estudio"),
      p(paste(nrow(d), "casos")),
      p(paste(ncol(d), "variables")),
      p(if (!is.null(metadatos()) && nrow(as.data.frame(metadatos())) > 0) "Caracterización de Allqucha disponible" else if (integrado) "Sin caracterización disponible" else if (is.null(libro())) "Sin libro de códigos" else "Libro de códigos disponible"),
      hr(),
      strong("Principio"),
      p(class = "text-muted", "Modelo básico → diagnóstico → ampliación justificada")
    )
  })
}

