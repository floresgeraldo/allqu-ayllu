# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_importar_ui <- function(id) {
  ns <- shiny::NS(id)

  if (isTRUE(getOption("allqu.integrated"))) {
    return(shiny::tagList(
      div(
        class = "bienvenida-hatun",
        div(
          class = "bienvenida-copy",
          span(class = "etiqueta-bienvenida", "Base compartida"),
          h2("Base del proyecto"),
          p("Hatun Allqu utiliza directamente la base cargada desde «Proyecto». No necesita importarla otra vez.")
        )
      ),
      bslib::card(
        fill = FALSE,
        class = "opcion-inicio opcion-principal tarjeta-accion-hatun",
        bslib::card_header("Base activa en Allqu Ayllu"),
        shiny::uiOutput(ns("suite_base_compartida")),
        p(class = "text-muted small", "Para cambiar de base o abrir otro proyecto, use «Proyecto» en la barra superior.")
      )
    ))
  }

    shiny::tagList(
    div(
      class = "bienvenida-hatun",
      div(
        class = "bienvenida-copy",
        span(class = "etiqueta-bienvenida", "Primer paso"),
        h2("Abramos su estudio"),
        p(
          "Puede importar una base o recuperar un proyecto del ecosistema. ",
          "La vista previa y los metadatos aparecerán únicamente cuando exista información que revisar."
        )
      )
    ),

    div(
      class = "inicio-opciones",
      bslib::card(
        fill = FALSE,
        class = "opcion-inicio opcion-principal tarjeta-accion-hatun",
        div(class = "opcion-icono", "↥"),
        h3("Importar una base de datos"),
        p(class = "text-muted", "CSV, Excel, SPSS o Stata."),
        shiny::fileInput(
          ns("archivo"),
          label = NULL,
          accept = c(".csv", ".xlsx", ".xls", ".sav", ".dta"),
          buttonLabel = "Seleccionar base",
          placeholder = "Ningún archivo seleccionado"
        ),
        shiny::tags$details(
          class = "opcion-secundaria",
          shiny::tags$summary("Añadir libro de códigos (opcional)"),
          p(
            class = "text-muted",
            "Permite reutilizar etiquetas, tipos, constructos y demás metadata."
          ),
          shiny::fileInput(
            ns("codigo"),
            label = NULL,
            accept = c(".csv", ".xlsx", ".xls"),
            buttonLabel = "Seleccionar libro",
            placeholder = "Ningún archivo seleccionado"
          )
        )
      ),

      bslib::card(
        fill = FALSE,
        class = "opcion-inicio tarjeta-accion-hatun",
        div(class = "opcion-icono", "⌂"),
        h3("Abrir un proyecto Allqu"),
        p(
          class = "text-muted",
          "Recupere la base y el libro de códigos sin repetir la preparación."
        ),
        shiny::fileInput(
          ns("proyecto"),
          label = NULL,
          accept = c(".allqu", ".hatun", ".rds"),
          buttonLabel = "Seleccionar proyecto",
          placeholder = "Ningún proyecto seleccionado"
        )
      )
    ),

    shiny::uiOutput(ns("contenido_importado"))
  )
}

mod_importar_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    datos <- shiny::reactiveVal(NULL)
    codigo <- shiny::reactiveVal(NULL)

    if (isTRUE(getOption("allqu.integrated"))) {
      suite_shared <- session$rootScope()$userData$allqu_shared
      output$suite_base_compartida <- shiny::renderUI({
        d <- suite_shared$datos_activos
        if (is.null(d)) {
          return(shiny::tagList(
            h4("Todavía no hay una base activa"),
            p("Pulse «Proyecto» en la barra superior y cargue una base o abra un proyecto Allqu.")
          ))
        }
        shiny::tagList(
          h4(suite_shared$nombre_archivo %||% "Base activa"),
          p(paste0(format(nrow(d), big.mark = ","), " casos · ", ncol(d), " variables")),
          p(class = "text-success", "✓ Hatun Allqu está utilizando esta base.")
        )
      })
    }

    shiny::observeEvent(input$archivo, {
      shiny::req(input$archivo)
      tryCatch({
        d <- leer_base_hatun(input$archivo$datapath, input$archivo$name)
        datos(d)
        shiny::showNotification("Base importada correctamente.", type = "message")
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 8)
      })
    })

    shiny::observeEvent(input$codigo, {
      shiny::req(input$codigo)
      tryCatch({
        c <- leer_base_hatun(input$codigo$datapath, input$codigo$name)
        codigo(c)
        shiny::showNotification("Libro de códigos importado.", type = "message")
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 8)
      })
    })

    shiny::observeEvent(input$proyecto, {
      shiny::req(input$proyecto)
      tryCatch({
        obj <- readRDS(input$proyecto$datapath)
        shiny::validate(
          shiny::need(
            is.list(obj) && !is.null(obj$datos),
            "El archivo no contiene un proyecto compatible."
          )
        )
        datos(as.data.frame(obj$datos, check.names = FALSE))
        codigo(obj$libro_codigo %||% NULL)
        shiny::showNotification("Proyecto abierto.", type = "message")
      }, error = function(e) {
        shiny::showNotification(
          paste("No se pudo abrir el proyecto:", conditionMessage(e)),
          type = "error",
          duration = 8
        )
      })
    })

    output$guardar <- shiny::downloadHandler(
      filename = function() {
        paste0("Estudio_Hatun_", format(Sys.Date(), "%Y%m%d"), ".allqu")
      },
      content = function(file) {
        shiny::req(datos())
        saveRDS(
          list(
            version = "hatun-0.4",
            datos = datos(),
            libro_codigo = codigo(),
            fecha = Sys.time()
          ),
          file
        )
      }
    )

    output$contenido_importado <- shiny::renderUI({
      d <- datos()

      if (is.null(d)) {
        return(
          div(
            class = "estado-vacio-hatun",
            div(class = "estado-vacio-icono", "○"),
            h3("Todavía no se ha importado una base"),
            p(
              "Cuando cargue un archivo, Hatun mostrará un resumen del estudio, ",
              "la vista previa y la información que circulará en el proyecto."
            ),
            div(
              class = "capacidades-inicio",
              span("Modelos mixtos"),
              span("Perfiles latentes"),
              span("Mediación y moderación"),
              span("Trayectorias")
            )
          )
        )
      }

      shiny::tagList(
        div(
          class = "resumen-estudio-grid",
          div(
            class = "resumen-estudio",
            span("Casos"),
            strong(format(nrow(d), big.mark = ","))
          ),
          div(
            class = "resumen-estudio",
            span("Variables"),
            strong(ncol(d))
          ),
          div(
            class = "resumen-estudio",
            span("Libro de códigos"),
            strong(if (is.null(codigo())) "No disponible" else "Disponible")
          ),
          div(
            class = "resumen-estudio accion-resumen",
            shiny::downloadButton(
              ns("guardar"),
              "Guardar proyecto",
              class = "btn btn-outline-primary"
            )
          )
        ),

        div(
          class = "importacion-resultados",
          bslib::navset_card_tab(
            bslib::nav_panel(
              "Vista previa",
              DT::DTOutput(ns("vista"))
            ),
            bslib::nav_panel(
              "Proyecto integrado",
              orientacion_caja(
                "Qué circulará en el proyecto",
                "La base y el libro de códigos viajan juntos. Las aplicaciones del ecosistema reutilizan esta información sin pedirla nuevamente.",
                "info"
              ),
              if (is.null(codigo())) {
                orientacion_caja(
                  "Libro de códigos no disponible",
                  "Puede continuar, aunque algunas decisiones deberán confirmarse manualmente.",
                  "alerta"
                )
              } else {
                orientacion_caja(
                  "Libro de códigos disponible",
                  paste("Se importaron", nrow(codigo()), "registros de variables."),
                  "ok"
                )
              }
            )
          )
        )
      )
    })

    output$vista <- DT::renderDT({
      shiny::req(datos())
      DT::datatable(
        utils::head(datos(), 30),
        options = list(
          scrollX = TRUE,
          pageLength = 10,
          autoWidth = TRUE
        ),
        rownames = FALSE
      )
    })

    list(
      datos = shiny::reactive(datos()),
      libro_codigo = shiny::reactive(codigo())
    )
  })
}
