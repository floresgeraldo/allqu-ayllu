# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_mecanismos_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(
      fill = FALSE,
      class = "hero-card control-superior aq23-hatun-config",
      bslib::card_header(div(class = "titulo-control", "Comprenda mecanismos y condiciones")),
      shiny::p(class="text-muted", "Elija el mecanismo que desea estudiar."),
      hatun_guia_inicio_ui(
        c(
          "Elija si desea estudiar mediación o moderación.",
          "Seleccione la variable inicial, la variable intermedia y el resultado.",
          "Revise la ruta construida y ejecute el modelo."
        ),
        shiny::tagList(
          shiny::tags$dl(
            shiny::tags$dt("Mediación"), shiny::tags$dd("Examina si una tercera variable puede ayudar a comprender la relación entre una variable inicial y un resultado."),
            shiny::tags$dt("Moderación"), shiny::tags$dd("Examina si la relación entre una variable inicial y un resultado cambia según otra variable.")
          ),
          shiny::div(class="hatun-ejemplo",
            shiny::strong("Ejemplo de mediación"),
            shiny::p("Puede estudiar si la autoeficacia ayuda a comprender la relación entre reflexión en el aprendizaje y autonomía.")
          ),
          shiny::p("El número de muestras bootstrap de la mediación ya tiene un valor predeterminado y puede modificarse en Opciones avanzadas.")
        )
      ),
      shiny::div(class="aq-macro-tabs",
        bslib::navset_pill(id=ns("tipo"), selected="mediacion",
          bslib::nav_panel("Mediación", value="mediacion"),
          bslib::nav_panel("Moderación", value="moderacion")
        )
      ),
      hatun_aula_ui("mecanismos"),
      shiny::h5(class="hatun-config-titulo", "Configuración"),
      shiny::uiOutput(ns("banco_variables")),
      shiny::uiOutput(ns("controles_variables")),
      shiny::uiOutput(ns("variables_disponibles")),
      shiny::actionButton(ns("ejecutar"), "Construir y ejecutar modelo", class = "btn btn-primary boton-ejecutar")
    ,
      shiny::uiOutput(ns("estado_configuracion")),
      shiny::uiOutput(ns("estado_restaurado"))),
    div(
      class = "espacio-resultados",
      bslib::navset_card_tab(
        id = ns("resultados_tabs"),
      bslib::nav_panel("Modelo y razones", shiny::uiOutput(ns("razones"))),
      bslib::nav_panel("Supuestos y condiciones", shiny::tagList(
        DT::DTOutput(ns("supuestos")),
        shiny::uiOutput(ns("qq_residuos_ui"))
      )),
      bslib::nav_panel("Tabla APA", shiny::uiOutput(ns("titulo_apa")), DT::DTOutput(ns("tabla")), hatun_botones_exportacion(ns)),
      bslib::nav_panel("Interpretación", shiny::uiOutput(ns("interpretacion"))),
      bslib::nav_panel("Método y referencias", shiny::uiOutput(ns("metodo_referencias"))),
      bslib::nav_panel("Gráficos y lectura", div(class = "aq-plot-panel",
        div(class="aq-plot-hint", strong("Lectura del gráfico"), span("Use el gráfico para interpretar el mecanismo o la condición; no se apoye únicamente en un coeficiente.")),
        shiny::div(class="aq-plot-download", shiny::downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        div(class = "panel-grafico", shiny::plotOutput(ns("grafico"), height = "100%")),
        shiny::uiOutput(ns("grafico_adicional_ui")), shiny::uiOutput(ns("lectura_grafico")))),
        bslib::nav_panel("Reproducir en R", shiny::uiOutput(ns("datos_r_info")), shiny::div(class="aq-export-row", shiny::downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), shiny::uiOutput(ns("codigo")))
      )
    )
  )
}

mod_mecanismos_server <- function(id, datos, metadatos = reactive(NULL), initial_state = shiny::reactive(NULL), on_result = NULL,
                                   archivo_fuente = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    mantener_outputs_hatun_activos(session, output, c('banco_variables', 'controles_variables', 'variables_disponibles', 'estado_configuracion', 'estado_restaurado', 'razones', 'supuestos', 'qq_residuos_ui', 'qq_mec_a', 'qq_mec_b', 'qq_mec_total', 'qq_mec_mod', 'tabla', 'interpretacion', 'metodo_referencias', 'grafico', 'grafico_adicional_ui', 'grafico_bootstrap', 'lectura_grafico', 'codigo'))

    output$banco_variables <- shiny::renderUI({
      d <- datos()
      if (is.null(d)) return(shiny::div(class="alert alert-warning","No hay una base activa."))
      banco_variables_hatun_ui(d, metadatos(), c("numericas"))
    })

    # v1.0.0: feedback visible cuando no hay base.
    shiny::observeEvent(input$ejecutar, {
      if (is.null(datos())) {
        shiny::showNotification(
          "No hay una base activa. Cargue o prepare la base en Allqucha antes de ejecutar este modelo.",
          type = "warning", duration = 8
        )
      }
    }, ignoreInit = TRUE)

    output$controles_variables <- shiny::renderUI({
      d <- datos()
      if (is.null(d) || !ncol(d)) {
        return(shiny::div(class="alert alert-warning","No hay una base activa. Prepare la base en Allqucha."))
      }
      cat <- catalogo_hatun(d, metadatos())
      nums <- cat$numericas
      if (!length(nums)) {
        return(shiny::div(class="alert alert-warning",
          "Hatun no encuentra variables cuantitativas utilizables en la base activa."))
      }
      opts <- c("Seleccione"="", choices_hatun(nums, metadatos(), d))
      tipo_actual <- input$tipo %||% "mediacion"
      etiqueta_m <- if (identical(tipo_actual, "mediacion")) {
        "2. Variable que podría mediar la relación (M)"
      } else {
        "2. Variable que podría modificar la relación (W)"
      }
      shiny::tagList(
        bslib::layout_columns(
          col_widths=c(4,4,4),
          shiny::selectInput(session$ns("x"),"1. Variable inicial o predictora (X)",choices=opts,
                             selected=preservar_seleccion_hatun(isolate(input$x),nums)),
          shiny::selectInput(session$ns("m"),etiqueta_m,choices=opts,
                             selected=preservar_seleccion_hatun(isolate(input$m),nums)),
          shiny::selectInput(session$ns("y"),"3. Resultado que desea explicar (Y)",choices=opts,
                             selected=preservar_seleccion_hatun(isolate(input$y),nums))
        ),
        shiny::tags$details(
          class="hatun-opciones-avanzadas",
          shiny::tags$summary(shiny::strong("Opciones avanzadas")),
          shiny::numericInput(session$ns("boot"),"Muestras bootstrap para mediación",
                              value=isolate(input$boot %||% 1000),min=200,max=5000,step=200),
          shiny::p(class="small text-muted", "Este parámetro se utiliza únicamente cuando se ejecuta una mediación.")
        )
      )
    })

    output$variables_disponibles <- shiny::renderUI({
      d <- datos()
      if (is.null(d)) return(shiny::div(class="alert alert-warning","No hay una base activa."))
      cat <- catalogo_hatun(d, metadatos())
      if (length(cat$numericas) < 3) {
        shiny::div(class="alert alert-warning",
          paste0("Hatun encuentra ", length(cat$numericas),
                 " variable(s) cuantitativa(s). Se necesitan al menos tres para mediación/moderación."))
      } else {
        shiny::div(class="alert alert-light",
          paste0("Variables cuantitativas disponibles: ", length(cat$numericas),
                 ". Seleccione tres variables distintas."))
      }
    })

    valores_mecanismo <- shiny::reactive({
      list(
        tipo = input$tipo %||% "mediacion",
        x = input$x %||% "",
        m = input$m %||% "",
        y = input$y %||% ""
      )
    })

    output$estado_configuracion <- shiny::renderUI({
      if (is.null(datos())) return(shiny::div(class="alert alert-warning", "No hay una base activa. Prepare la base en Allqucha."))
      v <- valores_mecanismo()
      ok <- isTRUE(nzchar(v$x) && nzchar(v$m) && nzchar(v$y) && length(unique(c(v$x,v$m,v$y))) == 3)
      if (ok) shiny::div(class="alert alert-success",
                         paste0("Configuración completa: ", etiqueta_hatun(v$x,metadatos(),datos()), " → ", etiqueta_hatun(v$m,metadatos(),datos()), " → ", etiqueta_hatun(v$y,metadatos(),datos()), "."))
      else shiny::div(class="alert alert-secondary", "Seleccione X, M/W y Y; deben ser tres variables distintas.")
    })

    output$estado_restaurado <- shiny::renderUI({
      st <- initial_state()
      if (is.null(st)) return(NULL)
      shiny::div(class="alert alert-info",
        shiny::strong("Resultado previo disponible en el proyecto. "),
        "Mediación/moderación fue guardado en la sesión anterior. Puede conservarlo como antecedente o volver a ejecutar con la configuración actual.")
    })

    contexto_replica <- shiny::reactiveVal(NULL)
    resultado <- shiny::eventReactive(input$ejecutar, {
      d <- datos(); shiny::req(d)
      v <- valores_mecanismo()
      cfg <- c(v, list(boot = input$boot, semilla = 2026L,
                      x_label = etiqueta_hatun(v$x, metadatos(), d),
                      m_label = etiqueta_hatun(v$m, metadatos(), d),
                      y_label = etiqueta_hatun(v$y, metadatos(), d)))
      pares_pt <- ayllu_pares_parte_todo(c(v$x, v$m, v$y), metadatos(), d)
      shiny::validate(shiny::need(!length(pares_pt), ayllu_mensaje_parte_todo(pares_pt, NULL,
        "X, M/W y Y deben ser constructos distintos o, al menos, no contenerse entre sí.")))
      r <- hatun_calcular_mecanismos(d, cfg, validar = shiny::validate)
      contexto_replica(list(datos = as.data.frame(d[c(v$x, v$m, v$y)], check.names = FALSE),
                            fuente = archivo_fuente(), configuracion = cfg))
      r
    })

    shiny::observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val)) {
        if (is.function(on_result)) on_result("mecanismos", val)
        shiny::showNotification("Modelo calculado correctamente. Revise las pestañas de resultados.", type="message", duration=5)
      }
    }, ignoreInit = TRUE)

    output$razones <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      if (r$tipo == "mediacion") {
        shiny::tagList(shiny::h5("Ruta construida"), shiny::p(paste(r$x_label, "→", r$m_label, "→", r$y_label)), shiny::p("Se estiman el efecto inicial, el mecanismo propuesto, el efecto directo y el efecto indirecto mediante bootstrap."))
      } else {
        shiny::tagList(shiny::h5("Ruta construida"), shiny::p(paste("El efecto de", r$x_label, "sobre", r$y_label, "puede cambiar según", r$m_label)), shiny::p("Se incluye una interacción entre el predictor y el moderador."))
      }
    })

    output$supuestos <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      mod <- if (r$tipo == "mediacion") r$mb else r$modelo
      res <- residuals(mod); fit <- fitted(mod)
      sk <- asimetria_hatun(res); ku <- curtosis_hatun(res); ch <- suppressWarnings(cor(abs(res), fit))
      tab <- data.frame(
        Estado = c(estado_supuesto(abs(sk) <= 1), estado_supuesto(abs(ku) <= 2), estado_supuesto(abs(ch) < .30)),
        Supuesto = c("Simetría de residuos", "Curtosis de residuos", "Variabilidad residual"),
        Evidencia = c(paste0("Asimetría = ", round(sk,3)), paste0("Curtosis = ", round(ku,3)), paste0("Cor(|residuo|, ajustado) = ", round(ch,3))),
        `Valor esperado` = c("Entre -1 y 1 como referencia", "Entre -2 y 2 como referencia", "Asociación pequeña, idealmente < |.30|"),
        Interpretación = c("Los residuos deberían distribuirse sin una asimetría marcada.", "Las colas no deberían ser excesivamente pronunciadas.", "La variabilidad de los residuos debería mantenerse aproximadamente estable."),
        `Posible efecto` = c("Desviaciones fuertes pueden afectar intervalos y pruebas.", "Casos extremos pueden influir en las estimaciones.", "La heterocedasticidad puede afectar los errores estándar."), check.names = FALSE)
      panel_supuestos(tab)
    })

    output$qq_residuos_ui <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      if (r$tipo == "mediacion") {
        shiny::tags$details(class="mt-3",
          shiny::tags$summary(shiny::strong("Ver gráficos Q-Q de los residuos")),
          shiny::p(class="small text-muted", "La mediación estima varios modelos. Se muestran por separado los residuos de la ruta a, del modelo de Y con mediador y del efecto total."),
          bslib::layout_columns(col_widths=c(4,4,4),
            shiny::div(class="aq-plot-panel",shiny::div(class="aq-plot-download",shiny::downloadButton(session$ns("qq_mec_a_png"),"Descargar ruta a",class="btn btn-outline-primary btn-sm")),shiny::plotOutput(session$ns("qq_mec_a"), height="330px")),
            shiny::div(class="aq-plot-panel",shiny::div(class="aq-plot-download",shiny::downloadButton(session$ns("qq_mec_b_png"),"Descargar modelo Y",class="btn btn-outline-primary btn-sm")),shiny::plotOutput(session$ns("qq_mec_b"), height="330px")),
            shiny::div(class="aq-plot-panel",shiny::div(class="aq-plot-download",shiny::downloadButton(session$ns("qq_mec_total_png"),"Descargar efecto total",class="btn btn-outline-primary btn-sm")),shiny::plotOutput(session$ns("qq_mec_total"), height="330px"))
          )
        )
      } else {
        shiny::tags$details(class="mt-3",
          shiny::tags$summary(shiny::strong("Ver gráfico Q-Q de los residuos")),
          shiny::p(class="small text-muted", "El gráfico corresponde al modelo de moderación con el término de interacción X × M/W."),
          shiny::div(class="aq-plot-download",shiny::downloadButton(session$ns("qq_mec_mod_png"),"Descargar Q-Q PNG",class="btn btn-outline-primary btn-sm")),
          shiny::plotOutput(session$ns("qq_mec_mod"), height="380px")
        )
      }
    })

    output$qq_mec_a <- shiny::renderPlot({
      r <- resultado(); shiny::req(r); shiny::req(r$tipo == "mediacion")
      print(qq_residuos_hatun(stats::residuals(r$ma), "Q-Q: ruta a (M ~ X)"))
    })
    output$qq_mec_b <- shiny::renderPlot({
      r <- resultado(); shiny::req(r); shiny::req(r$tipo == "mediacion")
      print(qq_residuos_hatun(stats::residuals(r$mb), "Q-Q: modelo de Y (Y ~ X + M)"))
    })
    output$qq_mec_total <- shiny::renderPlot({
      r <- resultado(); shiny::req(r); shiny::req(r$tipo == "mediacion")
      print(qq_residuos_hatun(stats::residuals(r$total), "Q-Q: efecto total (Y ~ X)"))
    })
    output$qq_mec_mod <- shiny::renderPlot({
      r <- resultado(); shiny::req(r); shiny::req(r$tipo == "moderacion")
      print(qq_residuos_hatun(stats::residuals(r$modelo), "Q-Q de residuos del modelo de moderación"))
    })
    output$qq_mec_a_png <- shiny::downloadHandler(filename=function()paste0("Hatun_mediacion_QQ_ruta_a_",Sys.Date(),".png"),content=function(file){r<-resultado();shiny::req(r,r$tipo=="mediacion");hatun_qq_mecanismos(file, r, "a")})
    output$qq_mec_b_png <- shiny::downloadHandler(filename=function()paste0("Hatun_mediacion_QQ_modelo_Y_",Sys.Date(),".png"),content=function(file){r<-resultado();shiny::req(r,r$tipo=="mediacion");hatun_qq_mecanismos(file, r, "b")})
    output$qq_mec_total_png <- shiny::downloadHandler(filename=function()paste0("Hatun_mediacion_QQ_total_",Sys.Date(),".png"),content=function(file){r<-resultado();shiny::req(r,r$tipo=="mediacion");hatun_qq_mecanismos(file, r, "total")})
    output$qq_mec_mod_png <- shiny::downloadHandler(filename=function()paste0("Hatun_moderacion_QQ_",Sys.Date(),".png"),content=function(file){r<-resultado();shiny::req(r,r$tipo=="moderacion");hatun_qq_mecanismos(file, r, "mod")})
    for (nm in c("qq_mec_a_png","qq_mec_b_png","qq_mec_total_png","qq_mec_mod_png")) shiny::outputOptions(output,nm,suspendWhenHidden=FALSE)

    output$titulo_apa <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      titulo_apa_ui(1, if (r$tipo == "mediacion") "Efectos del modelo de mediación" else "Coeficientes del modelo de moderación")
    })
    output$tabla <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      tab <- r$tabla
      num <- vapply(tab, is.numeric, logical(1)); tab[num] <- lapply(tab[num], round, 3)
      if ("p" %in% names(tab)) tab$p <- vapply(tab$p, p_apa_tabla, character(1))
      tabla_apa_dt(tab)
    })

    output$interpretacion <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      if (r$tipo == "mediacion") {
        compatible <- r$ic[1] * r$ic[2] > 0
        shiny::tagList(
          orientacion_caja("Efecto indirecto", paste0("a × b = ", round(r$indirecto,3), "; IC bootstrap 95% [", round(r$ic[1],3), ", ", round(r$ic[2],3), "]. ", if (compatible) "El intervalo no incluye cero, lo que aporta evidencia compatible con un efecto indirecto." else "El intervalo incluye cero; no se observa evidencia suficiente de un efecto indirecto."), if (compatible) "ok" else "alerta"),
          orientacion_caja("Cautela causal", "La mediación estadística no demuestra por sí sola un mecanismo causal. El diseño temporal, el control de confundidores y la teoría son indispensables.", "info")
        )
      } else {
        p_int <- summary(r$modelo)$coefficients["Xc:Mc","Pr(>|t|)"]
        pend_txt <- paste0(r$pendientes$Nivel, ": B = ", round(r$pendientes$Pendiente,3), collapse=" · ")
        shiny::tagList(
          orientacion_caja("Interacción", paste0("p ", p_apa(p_int), ". ", if (p_int < .05) "Se observa evidencia de que la relación cambia según el moderador." else "No se observa evidencia suficiente de que la relación cambie según el moderador."), if (p_int < .05) "ok" else "alerta"),
          orientacion_caja("Pendientes simples", pend_txt, "info"),
          orientacion_caja("Lectura", "Interprete la interacción con el gráfico y las pendientes simples; el coeficiente principal de X corresponde al nivel promedio del moderador centrado.", "info")
        )
      }
    })

    output$metodo_referencias <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      if (r$tipo == "mediacion") {
        allqu_metodo_referencias_ui(
          c("mediation","bootstrap"),
          paste0("Se estimó una mediación simple mediante regresión lineal. El efecto indirecto a × b se evaluó con ", r$boot, " remuestras bootstrap."),
          paquetes=character()
        )
      } else {
        allqu_metodo_referencias_ui(
          c("moderation"),
          "La moderación se estimó mediante un término de interacción con predictor y moderador centrados."
        )
      }
    })

    grafico_obj <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      hatun_figura_mecanismos(r)
        })
    output$grafico <- shiny::renderPlot({ print(grafico_obj()) })

    grafico_bootstrap_obj <- shiny::reactive({
      r <- resultado(); shiny::req(r); shiny::req(r$tipo == "mediacion")
      hatun_bootstrap_mecanismos(r)
    })

    output$grafico_adicional_ui <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      if (r$tipo != "mediacion") return(NULL)
      shiny::tags$details(class="mt-3",
        shiny::tags$summary(shiny::strong("Ver distribución bootstrap del efecto indirecto")),
        shiny::p(class="small text-muted", "Este gráfico complementa el diagrama y permite revisar la distribución remuestreada del efecto indirecto."),
        shiny::div(class="aq-plot-download",shiny::downloadButton(session$ns("bootstrap_png"),"Descargar bootstrap PNG",class="btn btn-outline-primary btn-sm")),
        shiny::plotOutput(session$ns("grafico_bootstrap"), height="360px")
      )
    })
    output$grafico_bootstrap <- shiny::renderPlot({ print(grafico_bootstrap_obj()) })
    output$bootstrap_png <- shiny::downloadHandler(filename=function()paste0("Hatun_mediacion_bootstrap_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_bootstrap_obj(), 8, 5.5))
    shiny::outputOptions(output,"bootstrap_png",suspendWhenHidden=FALSE)

    output$lectura_grafico <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      if (r$tipo == "mediacion") {
        fuera0 <- is.finite(r$ic[1]) && is.finite(r$ic[2]) && (r$ic[1] > 0 || r$ic[2] < 0)
        allqu_lectura_grafico_ui(
          "El diagrama organiza las rutas X → M → Y y muestra el efecto indirecto; la figura adicional representa la distribución bootstrap del efecto indirecto.",
          paste0("Efecto indirecto = ", round(r$indirecto,3), "; IC 95 % bootstrap [", round(r$ic[1],3), ", ", round(r$ic[2],3), "]", if(fuera0) ", que no incluye 0." else ", que incluye 0."),
          "Revise magnitud, dirección e incertidumbre del efecto indirecto, además de temporalidad, diseño y supuestos de las regresiones que forman la mediación.",
          "Un efecto indirecto estadísticamente distinto de cero no demuestra un mecanismo causal si el diseño no sustenta esa inferencia.",
          "comunicacion"
        )
      } else {
        inter <- stats::coef(r$modelo)["Xc:Mc"]
        allqu_lectura_grafico_ui(
          "Las líneas muestran la relación predicha entre X e Y para niveles bajo, promedio y alto del moderador.",
          paste0("El coeficiente de interacción X × moderador es ", round(inter,3), ". Pendientes más diferentes implican mayor cambio de la relación a través del moderador."),
          "Revise si el rango del moderador está bien representado y evite interpretar segmentos de la figura donde casi no hay datos observados.",
          "La interacción describe dependencia estadística del efecto respecto del moderador; no demuestra causalidad por sí sola.",
          "comunicacion"
        )
      }
    })

    output$exportar_word <- shiny::downloadHandler(
      filename = function() paste0("Hatun_mecanismos_", Sys.Date(), ".docx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_word_mecanismos(file, r) }
    )
    output$exportar_excel <- shiny::downloadHandler(
      filename = function() paste0("Hatun_mecanismos_", Sys.Date(), ".xlsx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_exportar_excel(r$tabla, file, "Resultados") }
    )

    output$exportar_png <- shiny::downloadHandler(
      filename = function() paste0("Hatun_grafico_", Sys.Date(), ".png"),
      content = function(file) { allqu_guardar_png_r(file, grafico_obj(), 10, 6.2) }
    )

    codigo_r_hatun <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      prep <- paste0(
        'base <- datos[c("', r$x_var, '", "', r$m_var, '", "', r$y_var, '")]\n',
        'base <- base[complete.cases(base), , drop = FALSE]\n',
        'names(base) <- c("X", "M", "Y")\n'
      )
      if (r$tipo == "mediacion") {
        codigo <- paste0(
          prep,
          'modelo_a <- lm(M ~ X, data = base)\n',
          'modelo_b <- lm(Y ~ X + M, data = base)\n',
          'modelo_total <- lm(Y ~ X, data = base)\n\n',
          'set.seed(2026, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")\n',
          'efecto_indirecto <- replicate(', r$boot, ', {\n',
          '  i <- sample.int(nrow(base), replace = TRUE)\n',
          '  muestra <- base[i, , drop = FALSE]\n',
          '  a <- coef(lm(M ~ X, data = muestra))["X"]\n',
          '  b <- coef(lm(Y ~ X + M, data = muestra))["M"]\n',
          '  a * b\n',
          '})\n',
          'quantile(efecto_indirecto, c(.025, .975), na.rm = TRUE)'
        )
        list(codigo=codigo, decision=paste0("Mediación con ", r$boot, " remuestras bootstrap y semilla 2026 para el efecto indirecto."))
      } else {
        codigo <- paste0(
          prep,
          'base$Xc <- as.numeric(scale(base$X, scale = FALSE))\n',
          'base$Mc <- as.numeric(scale(base$M, scale = FALSE))\n',
          'modelo <- lm(Y ~ Xc * Mc, data = base)\n',
          'summary(modelo)\n\n',
          '# Pendientes simples en -1 DE, media y +1 DE del moderador\n',
          'sd_m <- sd(base$Mc)\n',
          'niveles <- c(-sd_m, 0, sd_m)\n',
          'b <- coef(modelo)\n',
          'pendientes <- b["Xc"] + niveles * b["Xc:Mc"]\n',
          'pendientes'
        )
        list(codigo=codigo, decision="Moderación con predictor y moderador centrados en su media antes de estimar la interacción.")
      }
    })

    output$codigo <- shiny::renderUI({ z<-codigo_r_hatun(); shiny::req(z); codigo_r_ui(z$codigo,z$decision) })
    datos_r_analisis <- shiny::reactive({
      r <- resultado(); shiny::req(r); out<-as.data.frame(r$base,check.names=FALSE); names(out)[1:3]<-c(r$x_var,r$m_var,r$y_var); out
    })
    transformaciones_r <- shiny::reactive({ {r<-resultado(); c("Se exportan los mismos casos completos utilizados por el análisis.", if(r$tipo=="mediacion") paste0("Bootstrap del efecto indirecto: ",r$boot," remuestras, semilla 2026.") else "El predictor y el moderador se centran en su media dentro del script reproducible.", if(r$tipo=="mediacion") "La evidencia de un efecto indirecto no demuestra por sí sola un mecanismo causal." else "La interacción se interpreta junto con pendientes condicionales y rango del moderador.")} })
    output$datos_r_info <- shiny::renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.rds", content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.csv", content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
      r <- resultado(); ctx <- contexto_replica(); shiny::req(r, ctx)
      allqu_proyecto_reproducible(
        file, "Mecanismos", "mecanismos.R", ctx$datos, names(ctx$datos), nrow(ctx$datos),
        ctx$fuente, raiz_proyecto_r,
        list(configuracion = ctx$configuracion, estadisticos = hatun_referencia_mecanismos(r)),
        c("R/mecanismos_reproducible.R", "R/referencias_metodologicas.R"),
        c("ggplot2", "officer", "flextable", "ragg", "withr"),
        utilidades = "apps/hatun/R/utilidades.R"
      )
    }
    shiny::observeEvent(resultado(), {
      shiny::req(resultado())
      allqu_anotar_receta_r(session, receta_reproduccion())
    })

    output$descargar_paquete_r <- shiny::downloadHandler(filename=function() paste0("Hatun_Mediación_o_moderación_para_R_",Sys.Date(),".zip"), content = receta_reproduccion)

  })
}
