# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_comparaciones_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="barra-contextual aq23-contexto", div(h2("Comparar grupos o mediciones"), p("Las variables y el diseño permanecen en pantalla; los resultados se muestran por pestañas."))),
    tags$details(class="hatun-guia-inicio suite-plegable", tags$summary("Para comenzar"), tags$ol(tags$li("Defina si compara grupos independientes o mediciones de las mismas unidades."), tags$li("Seleccione el resultado y el agrupamiento o los momentos."), tags$li("Revise qué condición afecta a cada procedimiento; la no normalidad no obliga por sí sola a usar una prueba por rangos."))),
    allqu_aula_ui("comparaciones"),
    div(class="aq23-workbench",
      card(class="card-seccion aq23-variables", fill=FALSE, card_header("Variables"), uiOutput(ns("banco_variables")), uiOutput(ns("configuracion_variables")), uiOutput(ns("alerta_combinacion"))),
      card(class="card-seccion aq23-config", fill=FALSE, card_header("Diseño de comparación"),
        div(class="aq-macro-tabs",
          navset_pill(id=ns("tipo_comparacion"), selected="independientes",
            nav_panel("Grupos independientes", value="independientes"),
            nav_panel("Medidas relacionadas", value="relacionadas"),
            nav_panel("Relacionadas por grupos", value="mixto")
          )
        ),
        div(class="aq23-prueba-superior", uiOutput(ns("selector_prueba_manual")), uiOutput(ns("advertencia_cambio"))),
        div(class="aq23-actions", actionButton(ns("analizar"), "Comparar", class="btn btn-primary"), actionButton(ns("nuevo"), "Cambiar variables", class="btn btn-outline-secondary"))
      ),
      card(class="card-seccion aq23-status", fill=FALSE, card_header("Estado"), uiOutput(ns("estado")), uiOutput(ns("estado_resultado")))
    ),
    conditionalPanel(
      condition = sprintf("output['%s']", ns("hay_resultados")),
      div(class = "aq-export-row",
          downloadButton(ns("exportar_word"), "Word", class = "btn btn-outline-primary btn-sm"),
          downloadButton(ns("exportar_excel"), "Excel", class = "btn btn-outline-primary btn-sm"))
    ),
    shiny::div(class="aq23-results", navset_card_tab(id=ns("resultados_tabs"),
      bslib::nav_panel("Resumen", uiOutput(ns("estrategia")), uiOutput(ns("recomendaciones"))),
      bslib::nav_panel("Supuestos y condiciones", uiOutput(ns("cumplimiento")), uiOutput(ns("opciones_supuestos")), acciones_detalle_supuestos_ui(ns), uiOutput(ns("qq_residuos_ui"))),
      bslib::nav_panel("Resultados", uiOutput(ns("titulo_tabla_apa")), div(class="tabla-navegable tabla-apa", tableOutput(ns("tabla_apa"))), uiOutput(ns("nota_tabla_apa"))),
      bslib::nav_panel("Post-hoc", uiOutput(ns("tarjeta_posthoc"))),
      bslib::nav_panel("Gráficos y lectura", div(class="aq-plot-panel",
        div(class="aq-plot-hint", strong("Comparación visual"), span("Observe posición, dispersión, solapamiento y patrón de cambio; contraste siempre con la prueba estadística.")),
        div(class="aq-plot-download", downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        plotOutput(ns("grafico"), height="100%"), uiOutput(ns("lectura_grafico")))),
      bslib::nav_panel("Interpretación", uiOutput(ns("campos_reporte"))),
      bslib::nav_panel("Método y referencias", uiOutput(ns("metodo_referencias"))),
      bslib::nav_panel("Reproducir en R", uiOutput(ns("datos_r_info")), div(class="aq-export-row", downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), uiOutput(ns("procedimiento_comparacion")))
    ))
  )
}

mod_comparaciones_server <- function(id, datos_compartidos, nombres_reportes,
                                      metadatos_variables = reactiveVal(NULL),
                                      mostrar_sugerencias = reactive(FALSE),
                                      initial_state = reactive(NULL),
                                      on_result = NULL, archivo_fuente = reactive(NULL)) {

  moduleServer(id, function(input, output, session) {
    mantener_outputs_allqu_activos(session, output, c('banco_variables', 'configuracion_variables', 'alerta_combinacion', 'estado', 'estado_resultado', 'estrategia', 'supuestos', 'evidencia', 'tabla', 'tarjeta_posthoc', 'posthoc', 'interpretacion', 'grafico', 'lectura_grafico', 'codigo', 'hay_resultados'))

    resultado <- reactiveVal(NULL)
    contexto_replica <- reactiveVal(NULL)
    output$banco_variables <- renderUI({
      d <- datos_compartidos()
      if (is.null(d)) return(div(class="alert alert-warning","No hay una base activa."))
      vars <- tryCatch(unique(c(variables_elegibles(datos_compartidos(), metadatos_variables(), analisis='comparacion', rol='resultado'), variables_elegibles(datos_compartidos(), metadatos_variables(), analisis='comparacion', rol='grupo'))), error=function(e) character(0))
      banco_variables_allqu_ui(d, vars, metadatos_variables(), "Variables compatibles con comparación")
    })


    # v1.0.0. persistencia del proceso
    observe({
      st <- initial_state()
      if (!is.null(st) && is.null(isolate(resultado()))) resultado(st)
    })
    observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val) && is.function(on_result)) on_result("comparaciones", val)
    }, ignoreInit = TRUE)


    # --------------------------------------------------------
    # FUNCIONES INTERNAS
    # --------------------------------------------------------

    # --------------------------------------------------------
    # CONFIGURACIÓN
    # --------------------------------------------------------

    output$configuracion_variables <- renderUI({
      req(datos_compartidos())
      cuantitativas <- variables_elegibles(datos_compartidos(), metadatos_variables(),
                                           analisis = "comparacion", rol = "resultado")
      tipo_comparacion <- input$tipo_comparacion %||% "independientes"
      if (identical(tipo_comparacion, "independientes")) {
        categoricas <- variables_elegibles(datos_compartidos(), metadatos_variables(),
                                           analisis = "comparacion", rol = "grupo")
        tagList(
          selectInput(session$ns("resultado"), "Variable cuantitativa",
                      choices = choices_para_reporte(cuantitativas, nombres_reportes)),
          selectInput(session$ns("grupo"), "Variable de agrupación",
                      choices = choices_para_reporte(categoricas, nombres_reportes))
        )
      } else {
        detectadas <- detectar_mediciones_repetidas(datos_compartidos(), metadatos_variables())
        mostrar_todas <- isTRUE(input$mostrar_otras_mediciones)
        opciones_med <- if (mostrar_todas || length(detectadas) < 2) cuantitativas else detectadas
        seleccion_inicial <- if (length(detectadas) >= 2) detectadas else character(0)
        sugerencias <- resultados_medidos_sugeridos(metadatos_variables, seleccion_inicial)
        campos <- tagList(
          selectizeInput(session$ns("mediciones"), "Mediciones del mismo resultado",
                         choices = choices_para_reporte(opciones_med, nombres_reportes),
                         selected = seleccion_inicial, multiple = TRUE,
                         options = list(plugins = list("remove_button"),
                                        placeholder = "Ejemplo: Pretest, Postest, Seguimiento")),
          checkboxInput(session$ns("mostrar_otras_mediciones"), "Añadir otra variable", FALSE),
          selectizeInput(
            session$ns("resultado_medido"),
            "Resultado o constructo evaluado (opcional)",
            choices = setNames(c("", sugerencias), c("", sugerencias)),
            selected = "",
            options = list(
              create = TRUE,
              openOnFocus = FALSE,
              allowEmptyOption = TRUE,
              placeholder = "Escriba para buscar o registrar el resultado"
            )
          )
        )
        if (identical(tipo_comparacion, "mixto")) {
          categoricas <- variables_elegibles(datos_compartidos(), metadatos_variables(),
                                             analisis = "comparacion", rol = "grupo")
          tagList(campos,
                  selectInput(session$ns("grupo_mixto"), "Variable de agrupación",
                              choices = choices_para_reporte(categoricas, nombres_reportes)))
        } else campos
      }
    })

    output$alerta_combinacion <- renderUI({
      req(datos_compartidos())

      tipo_comparacion <- input$tipo_comparacion %||% "independientes"
      if (identical(tipo_comparacion, "independientes")) {
        req(input$resultado, input$grupo)
        g <- convertir_factor(datos_compartidos()[[input$grupo]])
        k <- nlevels(droplevels(g[!is.na(g)]))

        if (k < 2) {
          div(class = "alert alert-danger alerta-ruta",
              strong("La variable de agrupación requiere al menos dos grupos."))
        } else if (k > 8) {
          div(class = "alert alert-warning alerta-ruta",
              strong("La variable tiene demasiadas categorías. "),
              "Comprueba que no sea un identificador o una variable cuantitativa.")
        } else {
          div(class = "alert alert-success alerta-ruta",
              strong("Diseño independiente detectado. "),
              paste0(k, " grupos disponibles."))
        }

      } else {
        mediciones_seleccionadas <- input$mediciones
        if (is.null(mediciones_seleccionadas)) {
          mediciones_seleccionadas <- character(0)
        }
        n_med <- length(mediciones_seleccionadas)
        if (n_med < 2) {
          div(class = "alert alert-secondary alerta-ruta",
              "Selecciona al menos dos mediciones de las mismas personas.")
        } else if (identical(tipo_comparacion, "mixto") && (is.null(input$grupo_mixto) || !nzchar(input$grupo_mixto))) {
          div(class = "alert alert-warning alerta-ruta",
              "Seleccione una variable de agrupación para el diseño mixto.")
        } else {
          etiqueta_diseno <- if (identical(tipo_comparacion, "mixto")) {
            "Diseño mixto detectado. "
          } else {
            "Diseño relacionado detectado. "
          }
          div(
            class = "alert alert-success alerta-ruta",
            strong(etiqueta_diseno),
            paste0(n_med, " mediciones seleccionadas.")
          )
        }
      }
    })

    observeEvent(
      list(
        input$tipo_comparacion,
        input$resultado,
        input$grupo,
        input$mediciones,
        input$grupo_mixto
      ),
      {
        resultado(NULL)
      },
      ignoreInit = TRUE
    )

    observeEvent(input$nuevo, {
      resultado(NULL)
    })

    # --------------------------------------------------------
    # EJECUTAR ANÁLISIS
    # --------------------------------------------------------

    observeEvent(input$analizar, {

      req(datos_compartidos())

      tipo <- input$tipo_comparacion %||% "independientes"
      grupo <- switch(tipo, independientes = input$grupo, relacionadas = NULL, input$grupo_mixto)
      variables <- if (identical(tipo, "independientes")) input$resultado else input$mediciones
      if (!identical(tipo, "relacionadas")) req(grupo)
      if (identical(tipo, "independientes")) req(variables)
      nombres <- nombre_para_reporte(variables, nombres_reportes)
      configuracion <- list(tipo = tipo, variable = variables, mediciones = variables, grupo = grupo,
                            nombre_y = nombres, nombres_mediciones = nombres,
                            nombre_g = if (!is.null(grupo)) nombre_para_reporte(grupo, nombres_reportes))
      if (!identical(tipo, "independientes")) {
        pares_pt <- ayllu_pares_parte_todo(variables, metadatos_variables, datos_compartidos())
        if (length(pares_pt)) {
          showNotification(ayllu_mensaje_parte_todo(pares_pt, NULL,
            "Las mediciones repetidas deben ser el mismo puntaje medido en distintos momentos o condiciones."), type = "error", duration = 15)
          resultado(NULL)
          return(invisible())
        }
        if (ayllu_rangos_distintos(variables, metadatos_variables, datos_compartidos())) {
          showNotification("Las mediciones seleccionadas tienen rangos teóricos distintos en Allqucha. Compararlas solo tiene sentido si están en la misma escala.", type = "warning", duration = 10)
        }
      }
      datos <- as.data.frame(datos_compartidos()[unique(c(variables, grupo))], check.names = FALSE)
      r <- allqu_calcular_comparacion(datos, configuracion, validar = avisar_validacion)
      contexto_replica(list(datos = datos, fuente = archivo_fuente(), configuracion = configuracion))
      resultado(r)
    })

    observeEvent(resultado(), {
      r <- resultado()
      if (!is.null(r)) showNotification(
        "Comparación calculada correctamente. Revise supuestos, tabla, comparaciones posteriores cuando correspondan, gráfico e interpretación.",
        type="message", duration=5
      )
    }, ignoreInit=TRUE)

    output$hay_resultados <- reactive(!is.null(resultado()))
    outputOptions(output, "hay_resultados", suspendWhenHidden = FALSE)

    output$estado_resultado <- renderUI({
      r <- resultado()
      if (is.null(r)) {
        div(class="alert alert-secondary",
            strong("Resultados"), " Configure las variables y pulse «Ejecutar análisis».")
      } else {
        div(class="alert alert-success",
            strong("Análisis ejecutado. "),
            "Revise supuestos, evidencia, tabla, interpretación y gráfico en los bloques siguientes.")
      }
    })

    output$estado <- renderUI({
      if (is.null(resultado())) {
        div(class = "tarjeta-inicial", div(class = "tarjeta-inicial-icono", "⚖"),
            h3("Aún no se ha ejecutado este análisis."),
            p("Configure la comparación en los paneles superiores."),
            div(class="flujo-mini", span("① Seleccionar"), span("→"), span("② Ejecutar"), span("→"), span("③ Revisar pestañas")))
      } else div(class="alert alert-success", strong("Análisis ejecutado. "), "Revise los resultados en las pestañas inferiores.")
    })

    # --------------------------------------------------------
    # ESTRATEGIA Y CAMBIO MANUAL
    # --------------------------------------------------------

    output$opciones_supuestos <- renderUI({
      r <- resultado(); req(r)
      pr <- tryCatch(prueba_actual(), error=function(e) r$recomendada %||% "")
      opciones_allqu_supuestos_ui("comparacion", pr)
    })

    output$cumplimiento <- renderUI({
      r <- resultado(); req(r)
      req(r)
      filas <- list()
      if (r$tipo == "independientes") {
        nms <- names(r$normas)
        if (is.null(nms) || any(!nzchar(nms))) nms <- levels(r$g)
        for (i in seq_along(r$normas)) {
          nrm <- r$normas[[i]]
          estado <- estado_por_p(nrm$p, .05, "mayor_igual")
          filas[[length(filas) + 1]] <- fila_supuesto(
            estado,
            paste0("Normalidad: ", nms[i]),
            paste0("W = ", ifelse(is.na(nrm$W), "", round(nrm$W, 3)),
                   "; ", p_texto_apa(nrm$p),
                   "; asimetría = ", round(nrm$skew, 2),
                   "; curtosis = ", round(nrm$kurtosis, 2)),
            "Para Shapiro a Wilk se espera p ≥ .05; la asimetría y la curtosis se revisan junto con los gráficos.",
            if (estado == "verde") "La distribución del grupo se encuentra dentro del criterio esperado."
            else "La distribución del grupo se encuentra fuera del criterio esperado y requiere revisión."
          )
        }
        estado_bf <- estado_por_p(r$bf$p, .05, "mayor_igual")
        filas[[length(filas) + 1]] <- fila_supuesto(
          estado_bf,
          "Homogeneidad de varianzas",
          paste0("Brown a Forsythe: F(", r$bf$gl1, ", ", r$bf$gl2, ") = ",
                 round(r$bf$estadistico, 2), "; ", p_texto_apa(r$bf$p)),
          "Se espera p ≥ .05, lo que indica una variabilidad aproximadamente similar entre los grupos.",
          if (estado_bf == "verde") "La variabilidad entre los grupos se encuentra dentro del criterio esperado."
          else "La variabilidad entre los grupos no es similar; las pruebas que asumen varianzas iguales requieren atención."
        )
      } else if (r$tipo == "relacionadas") {
        nrm <- r$diagnostico$normalidad
        estado <- estado_por_p(nrm$p, .05, "mayor_igual")
        filas[[1]] <- fila_supuesto(
          estado,
          if (r$k == 2) "Normalidad de las diferencias" else "Normalidad de los residuos",
          paste0("W = ", ifelse(is.na(nrm$W), "", round(nrm$W, 3)),
                 "; ", p_texto_apa(nrm$p)),
          "Para Shapiro a Wilk se espera p ≥ .05.",
          if (estado == "verde") "El resultado se encuentra dentro del criterio esperado."
          else "El resultado se encuentra fuera del criterio esperado y requiere revisión."
        )
        if (r$k > 2) {
          eps <- r$diagnostico$epsilon_gg
          est_eps <- if (is.na(eps)) "amarillo" else if (eps >= .75) "verde" else "amarillo"
          filas[[2]] <- fila_supuesto(
            est_eps,
            "Esfericidad / corrección",
            paste0("Epsilon de Greenhouse a Geisser = ", round(eps, 3)),
            "Un epsilon cercano a 1 indica menor desviación; valores < .75 sugieren una corrección más importante.",
            "Allqu aplica la corrección de Greenhouse a Geisser al ANOVA de medidas repetidas."
          )
        }
      } else {
        nrm <- r$diagnostico$normalidad
        estado <- estado_por_p(nrm$p, .05, "mayor_igual")
        filas[[1]] <- fila_supuesto(
          estado,
          "Normalidad de los residuos",
          paste0("W = ", ifelse(is.na(nrm$W), "", round(nrm$W, 3)),
                 "; ", p_texto_apa(nrm$p)),
          "Para Shapiro a Wilk se espera p ≥ .05.",
          if (estado == "verde") "Los residuos se encuentran dentro del criterio esperado."
          else "Los residuos se encuentran fuera del criterio esperado y requieren revisión."
        )
        for (j in seq_along(r$diagnostico$bf)) {
          bf <- r$diagnostico$bf[[j]]
          est <- estado_por_p(bf$p, .05, "mayor_igual")
          filas[[length(filas) + 1]] <- fila_supuesto(
            est,
            paste0("Homogeneidad en ", r$variables[j]),
            paste0("Brown a Forsythe: F = ", round(bf$estadistico, 2), "; ", p_texto_apa(bf$p)),
            "Se espera p ≥ .05 para una variabilidad aproximadamente similar entre los grupos en cada medición.",
            if (est == "verde") "La variabilidad se encuentra dentro del criterio esperado."
            else "La variabilidad difiere entre los grupos en esta medición y requiere atención."
          )
        }
        if (r$k > 2) {
          eps <- r$diagnostico$epsilon_gg
          filas[[length(filas) + 1]] <- fila_supuesto(
            if (eps >= .75) "verde" else "amarillo",
            "Esfericidad / corrección",
            paste0("Epsilon de Greenhouse a Geisser = ", round(eps, 3)),
            "Un epsilon cercano a 1 indica menor desviación; valores < .75 sugieren una corrección más importante.",
            "La interpretación del efecto del tiempo y de la interacción debe considerar la corrección correspondiente."
          )
        }
      }
      tabla_cumplimiento_ui(
        do.call(rbind, filas),
        nota = "Una alerta no invalida automáticamente el análisis. Revise los gráficos y sustente la selección de la prueba antes de interpretar los resultados."
      )
    })

    # v1.0.3. La prueba debe estar disponible ANTES de ejecutar el análisis.
    # La preselección usa las mismas reglas de decisión del análisis final,
    # pero todavía no genera ni guarda resultados.
    configuracion_prueba_previa <- reactive({
      d <- datos_compartidos()
      req(d)
      tipo <- input$tipo_comparacion %||% "independientes"

      if (identical(tipo, "independientes")) {
        req(input$resultado, input$grupo)
        y <- convertir_numerica(d[[input$resultado]])
        g <- convertir_factor(d[[input$grupo]])
        completos <- complete.cases(y, g) & is.finite(y)
        y <- y[completos]
        g <- droplevels(g[completos])
        k <- nlevels(g)
        if (length(y) < 6 || k < 2 || k > 8 || any(table(g) < 2)) return(NULL)

        normas <- lapply(split(y, g), allqu_cmp_normalidad_vector)
        normalidad_ok <- all(vapply(normas, function(z) z$ok, logical(1)))
        bf <- tryCatch(allqu_cmp_prueba_brown_forsythe(y, g), error = function(e) NULL)
        varianzas_ok <- !is.null(bf) && is.finite(bf$p) && bf$p >= .05

        if (k == 2) {
          opciones <- c(
            "t de Student" = "student",
            "t de Welch" = "welch",
            "U de Mann-Whitney" = "mann"
          )
          recomendada <- if (varianzas_ok) "student" else "welch"
        } else {
          opciones <- c(
            "ANOVA clásico" = "anova",
            "ANOVA de Welch" = "welch_anova",
            "H de Kruskal-Wallis" = "kruskal"
          )
          recomendada <- if (varianzas_ok) "anova" else "welch_anova"
        }
        return(list(tipo = tipo, opciones = opciones, recomendada = recomendada))
      }

      variables <- input$mediciones %||% character(0)
      if (length(variables) < 2) return(NULL)

      if (identical(tipo, "mixto")) {
        req(input$grupo_mixto)
        base <- d[, c(variables, input$grupo_mixto), drop = FALSE]
        for (v in variables) base[[v]] <- convertir_numerica(base[[v]])
        base[[input$grupo_mixto]] <- convertir_factor(base[[input$grupo_mixto]])
        completos <- complete.cases(base)
        base <- base[completos, , drop = FALSE]
        if (nrow(base) < 8) return(NULL)
        g <- droplevels(base[[input$grupo_mixto]])
        mat <- as.matrix(base[, variables, drop = FALSE])
        if (nlevels(g) < 2 || any(table(g) < 3) ||
            any(apply(mat, 2, function(x) length(unique(x)) < 2))) return(NULL)
        return(list(
          tipo = tipo,
          opciones = c("ANOVA mixto" = "anova_mixta"),
          recomendada = "anova_mixta"
        ))
      }

      mat <- as.data.frame(lapply(d[, variables, drop = FALSE], convertir_numerica))
      mat <- as.matrix(mat[complete.cases(mat), , drop = FALSE])
      if (nrow(mat) < 5 || any(apply(mat, 2, function(x) length(unique(x)) < 2))) return(NULL)
      k <- ncol(mat)

      if (k == 2) {
        normalidad_dif <- allqu_cmp_normalidad_vector(mat[, 2] - mat[, 1])
        opciones <- c(
          "t para muestras relacionadas" = "t_pareada",
          "Prueba de rangos con signo de Wilcoxon" = "wilcoxon"
        )
        recomendada <- "t_pareada"
      } else {
        residuos_aprox <- as.vector(
          sweep(sweep(mat, 1, rowMeans(mat), "-"), 2, colMeans(mat) - mean(mat), "-")
        )
        normalidad_res <- allqu_cmp_normalidad_vector(residuos_aprox)
        opciones <- c(
          "ANOVA de medidas repetidas con corrección GG" = "anova_rm",
          "Prueba de Friedman" = "friedman"
        )
        recomendada <- "anova_rm"
      }
      list(tipo = tipo, opciones = opciones, recomendada = recomendada)
    })

    output$selector_prueba_manual <- renderUI({
      cfg <- configuracion_prueba_previa()
      if (is.null(cfg)) {
        return(div(
          class = "alert alert-secondary mb-0",
          "Complete las variables del diseño para determinar las pruebas disponibles."
        ))
      }
      selectInput(
        session$ns("prueba_elegida"),
        "Prueba que se ejecutará y reportará",
        choices = cfg$opciones,
        selected = cfg$recomendada
      )
    })

    prueba_actual <- reactive({
      r <- resultado()
      cfg <- if (!is.null(r)) {
        list(opciones = r$opciones, recomendada = r$recomendada)
      } else {
        configuracion_prueba_previa()
      }
      req(cfg)
      if (is.null(input$prueba_elegida) ||
          !input$prueba_elegida %in% unname(cfg$opciones)) {
        cfg$recomendada
      } else {
        input$prueba_elegida
      }
    })

    output$estrategia <- renderUI({
      r <- resultado(); req(r)
      sugerencia <- NULL
      if (isTRUE(mostrar_sugerencias())) {
        nombre_recomendada <- names(r$opciones)[match(r$recomendada, r$opciones)]
        pista <- if (r$recomendada %in% c("student", "anova", "t_pareada", "anova_rm")) {
          "Pista: suele considerarse cuando el diseño y la evidencia disponible son compatibles con los supuestos del procedimiento paramétrico."
        } else if (r$recomendada %in% c("welch", "welch_anova")) {
          "Pista: suele considerarse cuando se comparan medias y la homogeneidad de varianzas no está suficientemente respaldada."
        } else {
          "Pista: suele considerarse cuando la naturaleza de los datos o la evidencia disponible hacen preferible un procedimiento basado en rangos."
        }
        sugerencia <- div(
          class = "sugerencia-breve",
          strong(paste("Sugerencia:", nombre_recomendada)),
          p(pista),
          tags$small("La sugerencia no se basa únicamente en normalidad. Las pruebas por rangos responden a preguntas distintas y deben elegirse por nivel de medición, forma de la distribución, diseño y objetivo inferencial.")
        )
      }

      if (r$tipo == "independientes") {
        grupos <- split(r$y, r$g)
        tabla_norm <- do.call(rbind, lapply(names(grupos), function(g) {
          x <- grupos[[g]]
          sw <- if (length(x) >= 3 && length(x) <= 5000 && length(unique(x)) >= 2) shapiro.test(x) else NULL
          data.frame(
            Grupo = g,
            n = length(x),
            W = if (is.null(sw)) NA else round(unname(sw$statistic), 3),
            p = if (is.null(sw)) "" else allqu_p_apa(sw$p.value),
            check.names = FALSE
          )
        }))
        evidencia <- tagList(
          h5("Normalidad por grupo (Shapiro-Wilk)"),
          tags$table(
            class = "table table-sm tabla-diagnostico",
            tags$thead(tags$tr(lapply(names(tabla_norm), tags$th))),
            tags$tbody(lapply(seq_len(nrow(tabla_norm)), function(i) {
              tags$tr(lapply(tabla_norm[i, ], function(z) tags$td(as.character(z))))
            }))
          ),
          p(strong("Homogeneidad de varianzas (Brown-Forsythe): "),
            paste0("F = ", round(r$bf$estadistico, 3), ", ", p_texto_apa(r$bf$p))),
          tags$small("Para revisar histogramas y gráficos Q-Q por grupo, abra Explorar datos y diagnóstico de supuestos.")
        )
      } else {
        x <- if (r$k == 2) r$mat[, 2] - r$mat[, 1] else as.vector(
          sweep(sweep(r$mat, 1, rowMeans(r$mat), "-"), 2, colMeans(r$mat) - mean(r$mat), "-")
        )
        sw <- if (length(x) >= 3 && length(x) <= 5000 && length(unique(x)) >= 2) shapiro.test(x) else NULL
        evidencia <- tagList(
          h5(if (r$k == 2) "Normalidad de las diferencias" else "Normalidad aproximada de los residuos"),
          p(if (is.null(sw)) "No fue posible calcular Shapiro-Wilk." else
              paste0("W = ", round(unname(sw$statistic), 3), ", ", p_texto_apa(sw$p.value))),
          if (r$k >= 3) p(paste0("Epsilon de Greenhouse-Geisser = ", round(r$diagnostico$epsilon_gg, 3))),
          tags$small("Para revisar gráficos y estadísticos adicionales, abra Explorar datos y diagnóstico de supuestos.")
        )
      }
      n_usado <- if (identical(r$tipo,"independientes")) length(r$y) else nrow(r$mat)
      tagList(
        resumen_uso_datos_ui(nrow(datos_compartidos()), n_usado),
        evidencia,
        sugerencia
      )
    })


    output$advertencia_cambio <- renderUI({
      r <- resultado()
      cfg <- if (!is.null(r)) {
        list(opciones = r$opciones, recomendada = r$recomendada)
      } else {
        configuracion_prueba_previa()
      }
      if (is.null(cfg)) return(NULL)
      actual <- prueba_actual()
      nombre_actual <- names(cfg$opciones)[match(actual, cfg$opciones)]
      tagList(
        div(class = "alert alert-light borde-suave", strong("Prueba seleccionada: "), nombre_actual),
        if (isTRUE(mostrar_sugerencias()) && !identical(actual, cfg$recomendada)) {
          div(class = "alert alert-warning alerta-ruta",
              "La selección del investigador difiere de la sugerencia opcional. Revise que la decisión esté metodológicamente justificada.")
        }
      )
    })


    # --------------------------------------------------------
    # EXTRACCIÓN DE RESULTADOS SEGÚN PRUEBA ELEGIDA
    # --------------------------------------------------------

    # v1.0.26: IC 95 % aproximados para tamaños de efecto que pueden
    # obtenerse sin introducir dependencias nuevas ni cambiar las pruebas.
    salida_prueba <- reactive({
      r <- resultado(); req(r)
      allqu_comparacion_prueba(r, prueba_actual())
    })

    # --------------------------------------------------------
    # TABLA APA
    # --------------------------------------------------------

    output$titulo_tabla_apa <- renderUI({
      r <- resultado(); req(r)
      if (r$tipo == "independientes") {
        tags$p(
          class = "titulo-apa",
          tags$strong("Diferencias en "),
          r$nombre_y,
          tags$strong(" según "),
          r$nombre_g
        )
      } else if (r$tipo == "relacionadas") {
        tags$p(
          class = "titulo-apa",
          tags$strong("Diferencias entre las mediciones seleccionadas")
        )
      } else {
        tags$p(
          class = "titulo-apa",
          tags$strong(paste0("Cambios entre mediciones según ", r$nombre_g))
        )
      }
    })

    tabla_apa_data <- reactive({
      r <- resultado(); req(r)
      allqu_tabla_comparacion(r, salida_prueba())
    })

    output$tabla_apa <- renderTable(
      tabla_apa_data(), striped = FALSE, bordered = FALSE, spacing = "s"
    )

    output$nota_tabla_apa <- renderUI({
      r <- resultado(); req(r)
      s <- salida_prueba()
      req(r, s)
      medida <- if (r$tipo == "mixto") {
        "Se presentan los efectos de grupo, medición e interacción grupo × medición."
      } else if (s$estrategia == "Paramétrica") {
        "Los valores descriptivos se presentan como M (DE)."
      } else {
        "Los valores descriptivos se presentan como Mediana (RIC)."
      }

      tags$p(
        class = "nota-apa",
        tags$em(
          paste0(
            "Nota. ", medida,
            " Prueba ejecutada: ", s$nombre,
            ". ", s$efecto_nombre, " = tamaño del efecto."
          )
        )
      )
    })

    # --------------------------------------------------------
    # CAMPOS PARA REDACTAR
    # --------------------------------------------------------

    output$campos_reporte <- renderUI({
      r <- resultado(); req(r)
      s <- salida_prueba()
      if (r$tipo == "mixto") {
        ef <- r$efectos
        if (nrow(ef) == 0) return(p("No fue posible extraer los efectos del modelo."))
        nombres_ef <- c(grupo = "Grupo", momento = "Medición", `grupo:momento` = "Grupo × Medición")
        tabla <- data.frame(
          Indicador = unname(nombres_ef[ef$Efecto]),
          Evidencia = paste0(
            "F(", round(ef$gl1, 2), ", ", round(ef$gl2, 2), ") = ",
            round(ef$F, 2), "; ", vapply(ef$p, p_texto_apa, character(1))
          ),
          `Dato para interpretar` = c(
            "Diferencias generales entre grupos",
            "Cambios generales entre mediciones",
            "Diferencias en el cambio entre los grupos"
          )[match(ef$Efecto, c("grupo", "momento", "grupo:momento"))],
          Interpretación = vapply(seq_len(nrow(ef)), function(i) {
            sig <- ef$p[i] < .05
            if (ef$Efecto[i] == "grupo") {
              if (sig) "Se encontraron diferencias generales entre los grupos." else "No se encontraron diferencias generales entre los grupos."
            } else if (ef$Efecto[i] == "momento") {
              if (sig) "Se encontraron cambios entre las mediciones." else "No se encontraron cambios suficientes entre las mediciones."
            } else {
              if (sig) "El cambio entre las mediciones fue diferente según el grupo." else "No se encontró evidencia suficiente de que el cambio difiera entre los grupos."
            }
          }, character(1)),
          check.names = FALSE
        )
        return(tagList(
          tabla_interpretacion_ui(tabla),
          tags$p(class = "nota-supuestos",
                 "La interacción Grupo × Medición es el resultado central cuando se desea saber si los grupos cambian de manera diferente.")
        ))
      }

      seleccionado_manual <- !identical(prueba_actual(), r$recomendada)
      if (r$tipo == "independientes") {
        tab <- r$resumen
        valores <- if (s$estrategia == "Paramétrica") tab$M else tab$Mediana
        mayor <- tab$Grupo[which.max(valores)]
        menor <- tab$Grupo[which.min(valores)]
        diferencia <- max(valores) - min(valores)
        indicador_principal <- if (r$k == 2) "Diferencia entre grupos" else "Diferencias entre grupos"
        interpretacion_principal <- if (s$p < .05) {
          paste0("Se encontró evidencia de diferencias entre los grupos. El valor central más alto corresponde a ", mayor, ".")
        } else {
          "No se encontró evidencia suficiente de diferencias entre los grupos."
        }
      } else {
        tab <- r$resumen
        valores <- if (s$estrategia == "Paramétrica") tab$M else tab$Mediana
        mayor <- tab$Medicion[which.max(valores)]
        menor <- tab$Medicion[which.min(valores)]
        diferencia <- max(valores) - min(valores)
        indicador_principal <- "Cambio entre mediciones"
        interpretacion_principal <- if (s$p < .05) {
          paste0("Se encontró evidencia de diferencias entre las mediciones. El valor central más alto corresponde a ", mayor, ".")
        } else {
          "No se encontró evidencia suficiente de diferencias entre las mediciones."
        }
      }
      tabla <- data.frame(
        Indicador = c(indicador_principal, "Tamaño del efecto", "Diferencia descriptiva máxima"),
        Evidencia = c(
          paste0(s$nombre, ": estadístico = ", round(s$estadistico, 2), "; ", p_texto_apa(s$p)),
          paste0(s$efecto_nombre, " = ", ifelse(is.na(s$efecto), "", round(s$efecto, 2))),
          as.character(round(diferencia, 2))
        ),
        `Dato para interpretar` = c(
          "Comparación de p con .05",
          "Magnitud del efecto, no solo significación",
          "Distancia observada entre los valores centrales"
        ),
        Interpretación = c(
          interpretacion_principal,
          if (is.na(s$efecto)) "No se dispone de una estimación del tamaño del efecto para esta salida."
          else "El tamaño del efecto debe interpretarse junto con el contexto y la literatura del área.",
          paste0("La mayor distancia descriptiva observada fue de ", round(diferencia, 2), " puntos.")
        ),
        check.names = FALSE
      )
      tagList(
        tabla_interpretacion_ui(tabla),
        if (s$estrategia != "Paramétrica") tags$p(class = "nota-supuestos",
          "Las pruebas basadas en rangos no deben describirse automáticamente como pruebas de medianas. Esa interpretación requiere condiciones adicionales sobre la forma de las distribuciones; aquí se interpreta el contraste de rangos y el patrón observado."),
        if (seleccionado_manual) tags$p(class = "nota-supuestos",
          "La prueba fue seleccionada manualmente y difiere de la sugerencia opcional de Allqu."),
        allqu_marco_interpretacion_ui(
          paste0("Se ejecutó ",s$nombre," para comparar ",if(r$tipo=="independientes")"grupos independientes" else "mediciones relacionadas","."),
          if(s$estrategia=="Paramétrica") "La comparación paramétrica se interpreta en términos de medias bajo las condiciones del procedimiento seleccionado." else "La comparación basada en rangos responde a una pregunta de orden/distribución; no debe traducirse automáticamente como una prueba de medianas sin condiciones adicionales.",
          "Revise independencia o pareamiento correcto, forma de los datos, dispersión, tamaños de grupo y los supuestos específicos de la prueba. Un valor p no sustituye el tamaño del efecto ni su intervalo.",
          "Puede describir la evidencia de diferencias y su magnitud dentro de la comparación realizada.",
          "Una diferencia estadística no demuestra por sí sola una causa. Tampoco la falta de normalidad aislada determina automáticamente el uso de una prueba por rangos.",
          "Reproduzca la comparación en R y contraste la salida. Si prueba otra estrategia, explique qué pregunta y qué condiciones cambian."
        )
      )
    })

    posthoc_data <- reactive({
      r <- resultado(); req(r)
      allqu_posthoc_comparacion(r, prueba_actual(), salida_prueba())
    })

    mensaje_posthoc <- reactive({
      r <- resultado(); req(r)
      s <- salida_prueba()
      if (is.na(s$p)) return("No se dispone de un valor p para decidir comparaciones posteriores.")
      if (s$p >= .05) return("El contraste global no fue significativo; no se ejecutaron comparaciones post hoc.")
      if (r$tipo == "independientes" && r$k <= 2) return("Hay solo dos grupos; la prueba principal ya corresponde a esa comparación y no requiere post hoc.")
      if (r$tipo == "relacionadas" && r$k <= 2) return("Hay solo dos mediciones; la prueba principal ya corresponde a esa comparación y no requiere post hoc.")
      if (r$tipo == "mixto") {
        inter <- r$efectos[grepl("grupo:momento", r$efectos$Efecto, fixed=TRUE), , drop=FALSE]
        if (!nrow(inter) || is.na(inter$p[1]) || inter$p[1] >= .05) return("La interacción Grupo × Medición no fue significativa; no se ejecutaron efectos simples de seguimiento.")
      }
      "No hay comparaciones post hoc disponibles para la combinación seleccionada."
    })

    output$tarjeta_posthoc <- renderUI({
      ph <- posthoc_data()
      if (is.null(ph)) {
        return(card(
          class = "card-seccion", fill = FALSE,
          card_header("Comparaciones posteriores"),
          tags$p(class="nota-supuestos", mensaje_posthoc())
        ))
      }
      card(
        class = "card-seccion", fill = FALSE,
        card_header(paste("Comparaciones múltiples", attr(ph, "metodo"))),
        div(class = "tabla-navegable tabla-apa", tableOutput(session$ns("posthoc")))
      )
    })

    output$posthoc <- renderTable(posthoc_data(), striped = FALSE, bordered = FALSE)

    # --------------------------------------------------------
    # GRÁFICO
    # --------------------------------------------------------

    grafico_obj <- reactive({
      r <- resultado(); req(r)
      allqu_figura_comparacion(r)
    })
    output$grafico <- renderPlot({ print(grafico_obj()) })


    output$lectura_grafico <- renderUI({
      r <- resultado(); req(r)
      if (r$tipo == "independientes") {
        medias <- tapply(r$y, r$g, mean, na.rm=TRUE)
        obs <- if(length(medias)>=2) paste0("Las medias observadas van de ", formato_num_apa(min(medias),2), " a ", formato_num_apa(max(medias),2), ". La figura permite ver también dispersión y solapamiento entre grupos.") else "Revise conjuntamente posición y dispersión del grupo."
        allqu_lectura_grafico_ui("Cada caja resume la distribución de un grupo; los puntos muestran observaciones individuales y el rombo representa la media.", obs, "Compare solapamiento, dispersión, asimetría y observaciones alejadas, además de la estimación e intervalo de la prueba seleccionada.", "La separación visual no prueba significación ni causalidad, y un punto alejado no debe excluirse automáticamente.", "comunicacion")
      } else if (r$tipo == "relacionadas") {
        medias <- colMeans(r$mat, na.rm=TRUE)
        allqu_lectura_grafico_ui("Las líneas finas conectan mediciones de la misma unidad; la línea destacada resume la trayectoria media.", paste0("La media más baja es ", formato_num_apa(min(medias),2), " y la más alta ", formato_num_apa(max(medias),2), ". Observe también cuánta variabilidad individual existe alrededor del promedio."), "Revise trayectorias discordantes, cambios concentrados en pocos casos y si el patrón medio representa razonablemente a las unidades.", "Un cambio temporal observado no demuestra por sí mismo que una intervención lo haya causado; esa inferencia depende del diseño.", "comunicacion")
      } else {
        allqu_lectura_grafico_ui("Cada línea resume la media de un grupo a través de las mediciones; la forma relativa de las líneas ayuda a comprender la interacción.", "Líneas claramente no paralelas son compatibles visualmente con cambios diferentes entre grupos, pero la inferencia debe basarse en el efecto de interacción y su incertidumbre.", "Revise tamaño y dirección de las diferencias, barras de error, posibles cruces y si la codificación de los momentos refleja el diseño real.", "El gráfico no convierte una interacción en evidencia causal si el diseño no permite esa inferencia.", "comunicacion")
      }
    })

    # --------------------------------------------------------
    # DETALLES TÉCNICOS Y RECOMENDACIONES
    # --------------------------------------------------------

    output$tabla_tecnica <- renderTable({
      r <- resultado(); req(r)
      s <- salida_prueba()

      if (r$tipo == "independientes") {
        data.frame(
          Indicador = c(
            "Casos válidos",
            "Número de grupos",
            "Normalidad razonable",
            "Brown-Forsythe",
            "Prueba ejecutada",
            "Estadístico",
            "p",
            "Tamaño del efecto"
          ),
          Resultado = c(
            length(r$y),
            r$k,
            if (r$normalidad_ok) "Sí" else "No",
            paste0("", p_texto_apa(r$bf$p)),
            s$nombre,
            round(s$estadistico, 3),
            formatear_p(s$p),
            paste0(
              s$efecto_nombre, " = ",
              ifelse(is.na(s$efecto), "", round(s$efecto, 3))
            )
          ),
          check.names = FALSE
        )
      } else if (r$tipo == "relacionadas") {
        data.frame(
          Indicador = c(
            "Participantes completos",
            "Número de mediciones",
            "Normalidad relevante",
            "Prueba ejecutada",
            "Estadístico",
            "p",
            "Tamaño del efecto"
          ),
          Resultado = c(
            nrow(r$mat),
            r$k,
            if (r$diagnostico$normalidad_ok) "Sí" else "No",
            s$nombre,
            round(s$estadistico, 3),
            formatear_p(s$p),
            paste0(
              s$efecto_nombre, " = ",
              ifelse(is.na(s$efecto), "", round(s$efecto, 3))
            )
          ),
          check.names = FALSE
        )
      } else {
        data.frame(
          Indicador = c(
            "Participantes completos",
            "Número de grupos",
            "Número de mediciones",
            "Efecto central",
            "Estadístico de interacción",
            "p de interacción"
          ),
          Resultado = c(
            nrow(r$mat),
            nlevels(r$g),
            r$k,
            "Grupo × Medición",
            round(s$estadistico, 3),
            formatear_p(s$p)
          ),
          check.names = FALSE
        )
      }
    }, striped = FALSE, bordered = FALSE)

    output$recomendaciones <- renderUI({
      r <- resultado(); req(r)
      s <- salida_prueba()

      items <- c(
        paste0("La salida principal utiliza ", s$nombre, "."),
        "La tabla APA presenta los descriptivos acordes con la estrategia ejecutada.",
        "Interpreta la significación junto con el tamaño del efecto.",
        "La selección manual queda señalada cuando difiere de la recomendación."
      )

      if (r$tipo == "relacionadas" && r$k >= 3 &&
          prueba_actual() == "anova_rm") {
        items <- c(
          items,
          paste0(
            "El ANOVA usa corrección de Greenhouse-Geisser (ε = ",
            round(r$diagnostico$epsilon_gg, 3), ")."
          )
        )
      }

      tags$ul(lapply(items, tags$li))
    })


    valores_qq_residuos <- reactive({
      r <- resultado(); req(r)
      allqu_valores_qq_comparacion(r)
    })

    output$qq_residuos_ui <- renderUI({
      r <- resultado(); req(r)
      vals <- valores_qq_residuos()
      if (is.null(vals) || !length(vals)) return(NULL)
      titulo <- if (r$tipo == "relacionadas" && r$k == 2) "Ver gráfico Q-Q de las diferencias" else "Ver gráfico Q-Q de los residuos"
      tags$details(class="aq-qq-residuos",
        tags$summary(strong(titulo)),
        p(class="text-muted", "Los puntos deberían seguir aproximadamente la línea de referencia. Desviaciones pequeñas pueden ser tolerables; curvaturas marcadas o puntos muy alejados requieren revisión."),
        div(class="aq-plot-download", downloadButton(session$ns("qq_residuos_png"), "Descargar Q-Q PNG", class="btn btn-outline-primary btn-sm")),
        plotOutput(session$ns("qq_residuos"), height="360px")
      )
    })

    qq_residuos_obj <- reactive({
      r <- resultado(); req(r)
      p <- allqu_qq_comparacion(r)
      validate(need(!is.null(p), "No hay suficientes valores para construir el gráfico Q-Q."))
      p
    })

    output$qq_residuos <- renderPlot({ print(qq_residuos_obj()) })
    output$qq_residuos_png <- downloadHandler(
      filename = function() paste0("Allqu_QQ_residuos_", Sys.Date(), ".png"),
      content = function(file) allqu_guardar_png_r(file, qq_residuos_obj(), 8.5, 5.5)
    )
    outputOptions(output, "qq_residuos_png", suspendWhenHidden = FALSE)

    detalle_supuestos_data <- reactive({
      r <- resultado(); req(r)
      allqu_detalle_comparacion(r)
    })

    output$detalle_supuestos <- renderUI({
      detalle_supuestos_ui(detalle_supuestos_data(), "El detalle amplía la tabla resumida y no reemplaza la revisión de gráficos ni la justificación de la prueba elegida.")
    })
    output$descargar_detalle_supuestos <- downloadHandler(
      filename=function() "informe_diagnostico_comparacion_allqu.docx",
      content=function(file) {
        r <- resultado(); req(r)
        allqu_word_supuestos_comparacion(file, r, input$incluir_graficos_diagnosticos)
      }
    )


    referencias_comparacion <- reactive({
      allqu_referencias_comparacion(prueba_actual())
    })

    output$metodo_referencias <- renderUI({
      req(resultado())
      allqu_metodo_referencias_ui(referencias_comparacion(), "Las referencias corresponden a la estrategia ejecutada y a los principales diagnósticos que sustentan su interpretación.")
    })

    output$exportar_word <- downloadHandler(
      filename = function() "tabla_comparacion_allqu.docx",
      content = function(file) {
        r <- resultado(); req(r)
        allqu_word_comparacion(file, r, prueba_actual())
      }
    )

    output$exportar_excel <- downloadHandler(
      filename = function() "comparacion_allqu.xlsx",
      content = function(file) {
        exportar_tabla_excel(tabla_apa_data(), file, tabla_tecnica = resultado()$resumen)
      }
    )

    output$exportar_png <- downloadHandler(
      filename = function() "figura_comparacion_allqu.png",
      content = function(file) {
        allqu_guardar_png_r(file, grafico_obj(), 10, 6.5)
      }
    )

    observeEvent(input$guia_comparacion, {
      req(resultado())
      r <- resultado(); req(r)
      s <- salida_prueba()

      showModal(
        modal_guia_visual(
          titulo = "Ayúdame a interpretar la comparación",
          introduccion = "Revisa primero el patrón descriptivo y después contrástalo con la prueba y el tamaño del efecto.",
          pasos = if (r$tipo == "independientes") {
            c(
              "Compara el centro de los grupos.",
              "Observa la dispersión y el solapamiento.",
              "Identifica valores alejados.",
              "Contrasta el patrón gráfico con la prueba ejecutada."
            )
          } else {
            c(
              "Observa la dirección del cambio entre mediciones.",
              "Revisa si el cambio es consistente entre participantes.",
              "Identifica trayectorias alejadas.",
              "Contrasta el patrón gráfico con la prueba ejecutada."
            )
          },
          evidencia = c(
            paste0("Prueba ejecutada: ", s$nombre, "."),
            paste0("", p_texto_apa(s$p), "."),
            paste0(
              s$efecto_nombre, " = ",
              ifelse(is.na(s$efecto), "", round(s$efecto, 3)),
              "."
            )
          ),
          precauciones = c(
            "Una diferencia estadística no implica necesariamente relevancia práctica.",
            "No elimines casos atípicos sin justificación.",
            "La elección manual de una prueba debe justificarse metodológicamente."
          )
        )
      )
    })
    codigo_r_comparacion <- reactive({
      r <- resultado(); req(r)
      actual <- prueba_actual()
      if (identical(r$tipo, "independientes")) {
        prep <- sprintf(
          'base_comp <- datos[c("%s", "%s")]\nbase_comp <- base_comp[complete.cases(base_comp), , drop = FALSE]\nbase_comp[["%s"]] <- factor(base_comp[["%s"]])\n',
          input$resultado, input$grupo, input$grupo, input$grupo
        )
        codigo_prueba <- switch(actual,
          student = sprintf('prueba <- t.test(`%s` ~ `%s`, data = base_comp, var.equal = TRUE)\nprueba\n\n# d de Cohen\ng <- factor(base_comp[["%s"]])\ny <- base_comp[["%s"]]\nniv <- levels(g)\nx1 <- y[g == niv[1]]; x2 <- y[g == niv[2]]\nsp <- sqrt(((length(x1)-1)*var(x1) + (length(x2)-1)*var(x2)) / (length(x1)+length(x2)-2))\nd <- (mean(x2)-mean(x1))/sp\nd', input$resultado, input$grupo, input$grupo, input$resultado),
          welch = sprintf('prueba <- t.test(`%s` ~ `%s`, data = base_comp, var.equal = FALSE)\nprueba\n\n# d de Cohen descriptivo\ng <- factor(base_comp[["%s"]])\ny <- base_comp[["%s"]]\nniv <- levels(g)\nx1 <- y[g == niv[1]]; x2 <- y[g == niv[2]]\nsp <- sqrt(((length(x1)-1)*var(x1) + (length(x2)-1)*var(x2)) / (length(x1)+length(x2)-2))\nd <- (mean(x2)-mean(x1))/sp\nd', input$resultado, input$grupo, input$grupo, input$resultado),
          mann = sprintf('prueba <- wilcox.test(`%s` ~ `%s`, data = base_comp, exact = FALSE)\nprueba\n\n# r aproximado a partir del valor p (misma regla usada por Allqu)\nsigno <- sign(diff(tapply(base_comp[["%s"]], base_comp[["%s"]], median)))\nr <- signo * abs(qnorm(prueba$p.value / 2)) / sqrt(nrow(base_comp))\nr', input$resultado, input$grupo, input$resultado, input$grupo),
          anova = sprintf('modelo <- aov(`%s` ~ `%s`, data = base_comp)\ntabla_anova <- summary(modelo)[[1]]\ntabla_anova\n\n# eta cuadrado\neta2 <- tabla_anova$`Sum Sq`[1] / sum(tabla_anova$`Sum Sq`)\neta2\n\n# Post hoc de Tukey cuando el contraste global es significativo\nif (tabla_anova$`Pr(>F)`[1] < .05) TukeyHSD(modelo)', input$resultado, input$grupo),
          welch_anova = sprintf('prueba <- oneway.test(`%s` ~ `%s`, data = base_comp, var.equal = FALSE)\nprueba\n\n# Si el contraste global es significativo y rstatix está disponible:\nif (prueba$p.value < .05 && requireNamespace("rstatix", quietly = TRUE)) {\n  rstatix::games_howell_test(base_comp, `%s` ~ `%s`)\n}', input$resultado, input$grupo, input$resultado, input$grupo),
          kruskal = sprintf('prueba <- kruskal.test(`%s` ~ `%s`, data = base_comp)\nprueba\n\n# epsilon cuadrado\nk <- nlevels(factor(base_comp[["%s"]]))\nepsilon2 <- (unname(prueba$statistic) - k + 1) / (nrow(base_comp) - k)\nepsilon2\n\n# Post hoc de Dunn con ajuste de Holm si corresponde\nif (prueba$p.value < .05 && requireNamespace("rstatix", quietly = TRUE)) {\n  rstatix::dunn_test(base_comp, `%s` ~ `%s`, p.adjust.method = "holm")\n}', input$resultado, input$grupo, input$grupo, input$resultado, input$grupo),
          '# Prueba no identificada'
        )
        codigo <- paste0(prep, codigo_prueba)
      } else if (identical(r$tipo, "relacionadas")) {
        vars <- r$variables_internas
        prep <- paste0('mediciones <- datos[c(', paste(sprintf('"%s"', vars), collapse = ', '), ')]\n',
                       'mediciones <- mediciones[complete.cases(mediciones), , drop = FALSE]\n')
        codigo_prueba <- switch(actual,
          t_pareada = sprintf('prueba <- t.test(mediciones[["%s"]], mediciones[["%s"]], paired = TRUE)\nprueba\n\n# d_z\ndif <- mediciones[["%s"]] - mediciones[["%s"]]\nd_z <- mean(dif) / sd(dif)\nd_z', vars[1], vars[2], vars[2], vars[1]),
          wilcoxon = sprintf('prueba <- wilcox.test(mediciones[["%s"]], mediciones[["%s"]], paired = TRUE, exact = FALSE)\nprueba\n\n# r aproximado a partir del valor p\nsigno <- sign(median(mediciones[["%s"]] - mediciones[["%s"]]))\nr <- signo * abs(qnorm(prueba$p.value / 2)) / sqrt(nrow(mediciones))\nr', vars[1], vars[2], vars[2], vars[1]),
          anova_rm = paste0('datos_largos <- data.frame(\n  sujeto = factor(rep(seq_len(nrow(mediciones)), times = ncol(mediciones))),\n',
                           '  momento = factor(rep(names(mediciones), each = nrow(mediciones)), levels = names(mediciones)),\n',
                           '  valor = as.vector(as.matrix(mediciones))\n)\n',
                           'modelo <- aov(valor ~ momento + Error(sujeto / momento), data = datos_largos)\nsummary(modelo)\n\n',
                           '# Corrección de Greenhouse-Geisser usada por Allqu\nmat <- as.matrix(mediciones)\nn <- nrow(mat); k <- ncol(mat)\nmedia_general <- mean(mat)\nmedias_sujeto <- rowMeans(mat)\nmedias_momento <- colMeans(mat)\nss_total <- sum((mat - media_general)^2)\nss_sujeto <- k * sum((medias_sujeto - media_general)^2)\nss_momento <- n * sum((medias_momento - media_general)^2)\nss_error <- ss_total - ss_sujeto - ss_momento\ngl1 <- k - 1\ngl2 <- (n - 1) * (k - 1)\nF <- (ss_momento / gl1) / (ss_error / gl2)\nS <- cov(mat)\nC <- diag(k) - matrix(1/k, k, k)\nSC <- C %*% S %*% C\nepsilon_GG <- sum(diag(SC))^2 / ((k - 1) * sum(diag(SC %*% SC)))\nepsilon_GG <- max(1/(k-1), min(1, epsilon_GG))\ngl1_GG <- epsilon_GG * gl1\ngl2_GG <- epsilon_GG * gl2\np_GG <- pf(F, gl1_GG, gl2_GG, lower.tail = FALSE)\neta2_p <- ss_momento / (ss_momento + ss_error)\nc(F=F, gl1_GG=gl1_GG, gl2_GG=gl2_GG, p=p_GG, eta2_p=eta2_p)\n\n# Post hoc si el ANOVA RM corregido es significativo: t pareadas + Holm\nif (p_GG < .05) {\n  pares <- combn(seq_len(ncol(mediciones)), 2, simplify = FALSE)\n  ph <- do.call(rbind, lapply(pares, function(ix) {\n    tt <- t.test(mediciones[[ix[1]]], mediciones[[ix[2]]], paired=TRUE)\n    data.frame(Comparacion=paste(names(mediciones)[ix[1]], names(mediciones)[ix[2]], sep=" - "), DM=mean(mediciones[[ix[2]]] - mediciones[[ix[1]]]), t=unname(tt$statistic), p=tt$p.value)\n  }))\n  ph$p_ajustada <- p.adjust(ph$p, method="holm")\n  ph\n}'),
          friedman = 'prueba <- friedman.test(as.matrix(mediciones))\nprueba\n\n# W de Kendall\nW <- unname(prueba$statistic) / (nrow(mediciones) * (ncol(mediciones) - 1))\nW\n\n# Post hoc si Friedman es significativo: Wilcoxon pareadas + Holm\nif (prueba$p.value < .05) {\n  pares <- combn(seq_len(ncol(mediciones)), 2, simplify = FALSE)\n  ph <- do.call(rbind, lapply(pares, function(ix) {\n    w <- wilcox.test(mediciones[[ix[1]]], mediciones[[ix[2]]], paired=TRUE, exact=FALSE)\n    data.frame(Comparacion=paste(names(mediciones)[ix[1]], names(mediciones)[ix[2]], sep=" - "), V=unname(w$statistic), p=w$p.value)\n  }))\n  ph$p_ajustada <- p.adjust(ph$p, method="holm")\n  ph\n}',
          '# Prueba no identificada'
        )
        codigo <- paste0(prep, codigo_prueba)
      } else {
        vars <- input$mediciones
        codigo <- paste0(
          'mediciones <- datos[c(', paste(sprintf('"%s"', vars), collapse = ', '), ', "', input$grupo_mixto, '")]\n',
          'mediciones <- mediciones[complete.cases(mediciones), , drop = FALSE]\n',
          'datos_largos <- data.frame(\n  sujeto = factor(rep(seq_len(nrow(mediciones)), times = ', length(vars), ')),\n',
          '  grupo = factor(rep(mediciones[["', input$grupo_mixto, '"]], times = ', length(vars), ')),\n',
          '  momento = factor(rep(c(', paste(sprintf('"%s"', vars), collapse = ', '), '), each = nrow(mediciones))),\n',
          '  valor = as.vector(as.matrix(mediciones[c(', paste(sprintf('"%s"', vars), collapse = ', '), ')]))\n)\n',
          'modelo <- aov(valor ~ grupo * momento + Error(sujeto / momento), data = datos_largos)\n',
          'sm <- summary(modelo)\nsm\n\n',
          '# Extraer p de la interacción Grupo x Medición\n',
          'inter_tab <- as.data.frame(sm[["Error: sujeto:momento"]][[1]])\n',
          'rn <- trimws(rownames(inter_tab))\n',
          'i_inter <- match("grupo:momento", rn)\n',
          'p_inter <- if (is.na(i_inter)) NA_real_ else inter_tab$`Pr(>F)`[i_inter]\n\n',
          '# Contrastes simples de seguimiento solo ante interacción significativa\n',
          'if (is.finite(p_inter) && p_inter < .05) {\n',
          '  filas <- list(); ii <- 1L\n',
          '  niveles_g <- levels(datos_largos$grupo)\n',
          '  niveles_m <- levels(datos_largos$momento)\n',
          '  if (length(niveles_g) >= 2) {\n',
          '    pares_g <- combn(niveles_g, 2, simplify=FALSE)\n',
          '    for (mom in niveles_m) for (pg in pares_g) {\n',
          '      d0 <- datos_largos[datos_largos$momento == mom, ]\n',
          '      tt <- tryCatch(t.test(d0$valor[d0$grupo==pg[1]], d0$valor[d0$grupo==pg[2]], var.equal=FALSE), error=function(e) NULL)\n',
          '      if (!is.null(tt)) { filas[[ii]] <- data.frame(Familia="Grupos dentro de medición", Comparacion=paste0(mom, ": ", pg[1], " a ", pg[2]), t=unname(tt$statistic), p=tt$p.value); ii <- ii + 1L }\n',
          '    }\n  }\n',
          '  pares_m <- combn(seq_along(niveles_m), 2, simplify=FALSE)\n',
          '  mat_val <- as.matrix(mediciones[c(', paste(sprintf('"%s"', vars), collapse = ', '), ')])\n',
          '  g0 <- factor(mediciones[["', input$grupo_mixto, '"]])\n',
          '  for (ng in niveles_g) for (pm in pares_m) {\n',
          '    idxg <- which(g0 == ng)\n',
          '    tt <- tryCatch(t.test(mat_val[idxg, pm[1]], mat_val[idxg, pm[2]], paired=TRUE), error=function(e) NULL)\n',
          '    if (!is.null(tt)) { filas[[ii]] <- data.frame(Familia="Mediciones dentro de grupo", Comparacion=paste0(ng, ": ", niveles_m[pm[1]], " a ", niveles_m[pm[2]]), t=unname(tt$statistic), p=tt$p.value); ii <- ii + 1L }\n',
          '  }\n',
          '  if (length(filas)) {\n',
          '    ph <- do.call(rbind, filas)\n',
          '    ph$p_ajustada <- ave(ph$p, ph$Familia, FUN=function(x) p.adjust(x, method="holm"))\n',
          '    ph\n',
          '  }\n',
          '}\n',
          '# Los contrastes simples son seguimiento de la interacción global, no la sustituyen.'
        )
      }
      nombre_prueba <- names(r$opciones)[match(actual, unname(r$opciones))]
      if (!length(nombre_prueba) || is.na(nombre_prueba)) nombre_prueba <- actual
      list(codigo = codigo, decision = paste0("Prueba ejecutada: ", nombre_prueba, "."))
    })

    output$procedimiento_comparacion <- renderUI({
      z <- codigo_r_comparacion(); req(z)
      procedimiento_r_ui(z$codigo, z$decision)
    })


    datos_r_analisis <- reactive({
      r <- resultado(); req(r)
      if (identical(r$tipo,"independientes")) {
        out <- data.frame(r$y, r$g, check.names=FALSE); names(out) <- c(input$resultado, input$grupo); out
      } else if (identical(r$tipo,"relacionadas")) {
        out <- as.data.frame(r$mat, check.names=FALSE); names(out) <- r$variables_internas; out
      } else {
        out <- as.data.frame(r$mat, check.names=FALSE); names(out) <- r$variables_internas; out[[input$grupo_mixto]] <- r$g; out
      }
    })
    transformaciones_r <- reactive({ r<-resultado(); req(r); c("Se exportan los mismos casos completos utilizados por la comparación.", paste0("Diseño: ", switch(r$tipo, independientes="grupos independientes", relacionadas="medidas relacionadas", mixto="medidas relacionadas por grupos", r$tipo), "."), paste0("Prueba seleccionada: ", names(r$opciones)[match(prueba_actual(), unname(r$opciones))] %||% prueba_actual(), "."), "La no normalidad aislada no se utilizó como orden automática para elegir una prueba basada en rangos.") })

    output$datos_r_info <- renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- downloadHandler(filename=function() paste0("datos_analisis_comparación.rds"), content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- downloadHandler(filename=function() paste0("datos_analisis_comparación.csv"), content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
        r <- resultado(); req(r)
        contexto <- contexto_replica()
        if (is.null(contexto)) {
          if (is.null(file)) return(NULL)
          z <- codigo_r_comparacion(); req(z)
          return(allqu_escribir_bundle_r(file, datos_r_analisis(), z$codigo, "Comparación", transformaciones_r()))
        }
        prueba <- prueba_actual()
        allqu_proyecto_reproducible(
          file, "Comparacion", "comparacion.R", contexto$datos, names(contexto$datos),
          nrow(contexto$datos), contexto$fuente, raiz_proyecto_r,
          list(configuracion = contexto$configuracion, prueba = prueba,
               incluir_graficos = isTRUE(input$incluir_graficos_diagnosticos),
               estadisticos = allqu_referencia_comparacion(r, prueba)),
          c("R/comparacion_reproducible.R", "R/referencias_metodologicas.R", "apps/allqu/R/supuestos.R"),
          c("ggplot2", "psych", "officer", "flextable", "ragg", "rstatix")
        )
      }
    observeEvent(list(resultado(), prueba_actual()), {
      req(resultado())
      if (is.null(contexto_replica())) return()
      allqu_anotar_receta_r(session, receta_reproduccion())
    }, ignoreInit = TRUE)

    output$descargar_paquete_r <- downloadHandler(
      filename=function() paste0("Allqu_Comparación_para_R_", Sys.Date(), ".zip"),
      content = receta_reproduccion
    )

  })
}
