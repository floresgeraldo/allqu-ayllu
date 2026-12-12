# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_mixtos_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(
      fill = FALSE,
      class = "hero-card control-superior aq23-hatun-config",
      bslib::card_header(div(class = "titulo-control", "Construya el estudio")),
      orientacion_caja("Situación", "Use esta ruta cuando una persona aporte varias observaciones, los participantes pertenezcan a grupos o los mismos estímulos sean respondidos por varias personas.", "info"),
      hatun_guia_inicio_ui(
        c(
          "Seleccione el resultado que desea explicar.",
          "Indique qué variable identifica a cada participante.",
          "Seleccione una o más variables que podrían explicar el resultado."
        ),
        shiny::tagList(
          shiny::p("Hatun construye primero una estructura básica y deja las decisiones adicionales en un apartado separado."),
          shiny::tags$dl(
            shiny::tags$dt("Resultado"), shiny::tags$dd("La variable continua que desea explicar."),
            shiny::tags$dt("Participante"), shiny::tags$dd("La variable que identifica a la persona que aporta observaciones repetidas."),
            shiny::tags$dt("Variables explicativas"), shiny::tags$dd("Las condiciones o características cuya relación con el resultado desea estudiar.")
          ),
          shiny::div(class="hatun-ejemplo",
            shiny::strong("Ejemplo"),
            shiny::p("Si cada estudiante fue evaluado en varios momentos, el resultado puede ser Motivación, el participante puede ser ID y Momento puede ser una variable explicativa.")
          )
        )
      ),
      hatun_aula_ui("mixtos"),
      shiny::h5(class="hatun-config-titulo", "Configuración"),
      shiny::uiOutput(ns("banco_variables")),
      shiny::uiOutput(ns("controles_variables")),
      shiny::uiOutput(ns("modelo_previsto")),
      shiny::actionButton(ns("ejecutar"), "Construir y ejecutar modelo", class = "btn btn-primary boton-ejecutar")
    ,
      shiny::uiOutput(ns("estado_configuracion")),
      shiny::uiOutput(ns("catalogo_disponible")),
      shiny::uiOutput(ns("estado_restaurado"))),
    div(
      class = "espacio-resultados",
      bslib::navset_card_tab(
        id = ns("resultados_tabs"),
      bslib::nav_panel("Modelo y razones", shiny::uiOutput(ns("razones"))),
      bslib::nav_panel("Supuestos y condiciones", shiny::tagList(
        DT::DTOutput(ns("supuestos")),
        shiny::tags$details(class="mt-3",
          shiny::tags$summary(shiny::strong("Ver gráfico Q-Q de los residuos")),
          shiny::p(class="small text-muted", "El gráfico usa exactamente los residuos del modelo mixto estimado. Desviaciones pequeñas son esperables; curvaturas marcadas o puntos muy alejados requieren revisión."),
          shiny::div(class="aq-plot-download", shiny::downloadButton(ns("qq_png"), "Descargar Q-Q PNG", class="btn btn-outline-primary btn-sm")),
          shiny::plotOutput(ns("qq_residuos"), height="380px")
        )
      )),
      bslib::nav_panel("Tabla APA", shiny::uiOutput(ns("titulo_apa")), DT::DTOutput(ns("tabla")), hatun_botones_exportacion(ns)),
      bslib::nav_panel("Interpretación", shiny::uiOutput(ns("interpretacion"))),
      bslib::nav_panel("Método y referencias", shiny::uiOutput(ns("metodo_referencias"))),
      bslib::nav_panel("Gráficos y lectura", div(class = "aq-plot-panel",
        div(class="aq-plot-hint", strong("Lectura del gráfico"), span("Busque patrones en los residuos: una nube sin forma sistemática respalda mejor el ajuste.")),
        shiny::div(class="aq-plot-download", shiny::downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        div(class = "panel-grafico", shiny::plotOutput(ns("grafico"), height = "100%")), shiny::uiOutput(ns("lectura_grafico")))),
        bslib::nav_panel("Reproducir en R", shiny::uiOutput(ns("datos_r_info")), shiny::div(class="aq-export-row", shiny::downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), shiny::uiOutput(ns("codigo")))
      )
    )
  )
}

mod_mixtos_server <- function(id, datos, metadatos = reactive(NULL), initial_state = shiny::reactive(NULL), on_result = NULL,
                               archivo_fuente = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    mantener_outputs_hatun_activos(session, output, c('banco_variables', 'controles_variables', 'modelo_previsto', 'estado_configuracion', 'catalogo_disponible', 'estado_restaurado', 'razones', 'supuestos', 'qq_residuos', 'tabla', 'interpretacion', 'metodo_referencias', 'grafico', 'lectura_grafico', 'codigo'))

    output$banco_variables <- shiny::renderUI({
      d <- datos()
      if (is.null(d)) return(shiny::div(class="alert alert-warning","No hay una base activa."))
      banco_variables_hatun_ui(d, metadatos(), c("numericas","categoricas","identificadores"))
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
      ids <- cat$identificadores
      grupos <- unique(c(cat$categoricas, ids))
      fijos <- unique(c(nums, cat$categoricas))
      if (!length(nums)) {
        return(shiny::div(class="alert alert-warning","No hay resultados cuantitativos disponibles para un modelo mixto."))
      }
      shiny::tagList(
        bslib::layout_columns(
          col_widths=c(6,6),
          shiny::selectInput(session$ns("resultado"),"1. ¿Qué resultado continuo desea analizar?",
            choices=c("Seleccione"="",choices_hatun(nums, metadatos(), d)),
            selected=preservar_seleccion_hatun(isolate(input$resultado),nums)),
          shiny::selectInput(session$ns("participante"),"2. ¿Qué variable identifica a cada participante?",
            choices=c("Seleccione"="",choices_hatun(ids, metadatos(), d)),
            selected=preservar_seleccion_hatun(isolate(input$participante),ids))
        ),
        shiny::selectizeInput(session$ns("fijos"),"3. ¿Qué variables podrían explicar el resultado?",
          choices=choices_hatun(fijos, metadatos(), d),multiple=TRUE,
          selected=preservar_seleccion_hatun(isolate(input$fijos),fijos,multiple=TRUE),
          options=list(plugins=list("remove_button"))),
        shiny::tags$details(
          class="hatun-opciones-avanzadas",
          shiny::tags$summary(shiny::strong("Opciones adicionales del modelo")),
          shiny::p(class="small text-muted", "Úselas solo cuando la estructura de su estudio las requiera."),
          bslib::layout_columns(
            col_widths=c(6,6),
            shiny::selectInput(session$ns("grupo"),"Aula, grupo o institución adicional",
              choices=c("Ninguno"="",choices_hatun(grupos, metadatos(), d)),
              selected=preservar_seleccion_hatun(isolate(input$grupo),grupos)),
            shiny::selectInput(session$ns("item"),"Ítem o estímulo compartido entre participantes",
              choices=c("Ninguno"="",choices_hatun(setdiff(ids,isolate(input$participante %||% "")), metadatos(), d)),
              selected=preservar_seleccion_hatun(isolate(input$item),setdiff(ids,isolate(input$participante %||% ""))))
          ),
          shiny::selectInput(session$ns("pendiente"),"Efecto que podría variar entre participantes",
            choices=c("Ninguno"="",choices_hatun(isolate(input$fijos %||% character(0)), metadatos(), d)),
            selected=preservar_seleccion_hatun(isolate(input$pendiente),isolate(input$fijos %||% character(0))))
        )
      )
    })

    output$modelo_previsto <- shiny::renderUI({
      y <- input$resultado %||% ""; id <- input$participante %||% ""; fijos <- input$fijos %||% character(0)
      if (!nzchar(y) || !nzchar(id) || !length(fijos)) return(NULL)
      pendiente <- input$pendiente %||% ""; grupo <- input$grupo %||% ""; item <- input$item %||% ""
      aleatorios <- if (nzchar(pendiente) && pendiente %in% fijos) paste0("(1 + `", pendiente, "` | `", id, "`)") else paste0("(1 | `", id, "`)")
      extras <- character(0)
      if (nzchar(grupo) && grupo != id) extras <- c(extras, paste0("(1 | `", grupo, "`)") )
      if (nzchar(item) && item != id) extras <- c(extras, paste0("(1 | `", item, "`)") )
      fijo_txt <- paste(sprintf("`%s`", fijos), collapse = " + ")
      formula_txt <- paste0("`", y, "` ~ ", fijo_txt, " + ", paste(c(aleatorios, extras), collapse = " + "))
      shiny::div(class="alert alert-light",
        shiny::strong("Modelo que se ejecutará: "), "Modelo lineal mixto.",
        shiny::tags$br(), shiny::span(class="small text-muted", "Los efectos fijos describen las asociaciones principales y los términos entre paréntesis modelan la variación agrupada."),
        shiny::tags$pre(formula_txt)
      )
    })

    output$estado_configuracion <- shiny::renderUI({
      if (is.null(datos())) return(shiny::div(class="alert alert-warning", "No hay una base activa. Prepare la base en Allqucha."))
      ok <- isTRUE(nzchar(input$resultado %||% "") && nzchar(input$participante %||% "") &&
                   length(input$fijos %||% character(0)) >= 1)
      if (ok) shiny::div(class="alert alert-success", "Configuración mínima completa. Puede ejecutar el modelo.")
      else shiny::div(class="alert alert-secondary", "Seleccione el resultado, el identificador del participante y al menos una variable explicativa.")
    })

    output$catalogo_disponible <- shiny::renderUI({
      d <- datos(); if (is.null(d)) return(NULL)
      cat <- catalogo_hatun(d, metadatos())
      shiny::div(class="alert alert-light",
        paste0("Hatun reconoce ", length(cat$numericas), " variable(s) cuantitativa(s), ",
               length(cat$categorias %||% cat$categoricas), " categórica(s) y ",
               length(cat$identificadores), " posible(s) identificador(es)."))
    })

    output$estado_restaurado <- shiny::renderUI({
      st <- initial_state()
      if (is.null(st)) return(NULL)
      shiny::div(class="alert alert-info",
        shiny::strong("Resultado previo disponible en el proyecto. "),
        "Modelo mixto fue guardado en la sesión anterior. Puede conservarlo como antecedente o volver a ejecutar con la configuración actual.")
    })

    contexto_replica <- shiny::reactiveVal(NULL)
    resultado <- shiny::eventReactive(input$ejecutar, {
      d <- datos(); shiny::req(d)
      cfg <- list(resultado = input$resultado %||% "", participante = input$participante %||% "",
                  fijos = input$fijos %||% character(), pendiente = input$pendiente %||% "",
                  grupo = input$grupo %||% "", item = input$item %||% "")
      shiny::validate(shiny::need(!cfg$resultado %in% cfg$fijos,
        "El resultado no puede figurar también entre las variables explicativas. Quítelo de la lista 3."))
      pares_pt <- ayllu_pares_parte_todo(c(cfg$resultado, cfg$fijos), metadatos(), d)
      shiny::validate(shiny::need(!length(pares_pt), ayllu_mensaje_parte_todo(pares_pt, NULL,
        "Elija variables explicativas que no sean partes del resultado ni partes unas de otras.")))
      r <- hatun_calcular_mixtos(d, cfg, validar = shiny::validate)
      vars <- unique(c(cfg$resultado, cfg$participante, cfg$fijos, cfg$grupo, cfg$item))
      contexto_replica(list(datos = as.data.frame(d[vars[nzchar(vars)]], check.names = FALSE),
                            fuente = archivo_fuente(), configuracion = cfg))
      r
    })

    shiny::observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val)) {
        if (is.function(on_result)) on_result("mixtos", val)
        shiny::showNotification("Modelo mixto calculado correctamente.", type="message", duration=5)
      }
    }, ignoreInit = TRUE)

    output$razones <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      razones <- c(
        paste("Se consideró", input$participante, "porque identifica observaciones aportadas por la misma persona."),
        if (nzchar(input$grupo)) paste("Se consideró", input$grupo, "porque representa una agrupación superior.") else NULL,
        if (nzchar(input$item)) paste("Se consideró", input$item, "porque los estímulos pueden diferir entre sí.") else NULL,
        if (nzchar(input$pendiente)) paste("Se permitió que el efecto de", input$pendiente, "varíe entre participantes.") else NULL
      )
      shiny::tagList(
        shiny::h5("Modelo sugerido"), shiny::tags$pre(deparse(r$formula)),
        shiny::h5("¿Por qué?"), shiny::tags$ul(lapply(razones, shiny::tags$li))
      )
    })

    output$supuestos <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      m <- r$modelo
      conv <- is.null(m@optinfo$conv$lme4$messages)
      singular <- lme4::isSingular(m, tol = 1e-4)
      sk <- asimetria_hatun(r$residuos); ku <- curtosis_hatun(r$residuos)
      cor_het <- suppressWarnings(stats::cor(abs(r$residuos), r$ajustados, use = "complete.obs"))
      tab <- data.frame(
        Estado = c(estado_supuesto(conv, TRUE), estado_supuesto(!singular, TRUE), estado_supuesto(abs(sk) <= 1, FALSE), estado_supuesto(abs(ku) <= 2, FALSE), estado_supuesto(abs(cor_het) < .30, FALSE)),
        Supuesto = c("Convergencia", "Ajuste no singular", "Simetría de residuos", "Curtosis de residuos", "Variabilidad residual"),
        Evidencia = c(if (conv) "Sin mensajes de convergencia" else paste(m@optinfo$conv$lme4$messages, collapse = "; "), if (singular) "Modelo singular" else "Modelo no singular", paste0("Asimetría = ", round(sk, 3)), paste0("Curtosis = ", round(ku, 3)), paste0("Cor(|residuo|, ajustado) = ", round(cor_het, 3))),
        `Valor esperado` = c("Sin mensajes", "No singular", "Entre -1 y 1 como referencia", "Entre -2 y 2 como referencia", "Asociación pequeña, idealmente < |.30|"),
        Interpretación = c("El algoritmo terminó de estimar el modelo.", "La estructura aleatoria aporta variabilidad estimable.", "Los residuos no muestran una asimetría marcada.", "Las colas no se alejan excesivamente de la referencia.", "La dispersión residual no debería crecer sistemáticamente con los valores ajustados."),
        `Posible efecto` = c(if (conv) "Puede continuar con el diagnóstico." else "Las estimaciones pueden ser inestables.", if (!singular) "La estructura propuesta es defendible." else "Puede ser necesario simplificar los efectos aleatorios.", if (abs(sk) <= 1) "No se observa una alerta fuerte." else "Revise el gráfico Q-Q y la robustez.", if (abs(ku) <= 2) "No se observa una alerta fuerte." else "Revise casos extremos.", if (abs(cor_het) < .30) "No se observa una señal fuerte." else "Los errores estándar pueden requerir cautela."),
        check.names = FALSE
      )
      panel_supuestos(tab)
    })

    output$qq_residuos <- shiny::renderPlot({
      r <- resultado(); shiny::req(r)
      print(qq_residuos_hatun(r$residuos, "Q-Q de residuos del modelo mixto"))
    })
    output$qq_png <- shiny::downloadHandler(filename=function() paste0("Hatun_mixtos_QQ_",Sys.Date(),".png"), content=function(file){r<-resultado();shiny::req(r);allqu_guardar_png_r(file, hatun_qq_mixtos(r), 8, 5.5)})
    shiny::outputOptions(output,"qq_png",suspendWhenHidden=FALSE)

    output$titulo_apa <- shiny::renderUI({ shiny::req(resultado()); titulo_apa_ui(1, paste("Efectos fijos del modelo para", input$resultado)) })
    output$tabla <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      tab <- r$fijo
      tab$B <- round(tab$B, 3); tab$EE <- round(tab$EE, 3); tab$gl <- round(tab$gl, 1); tab$t <- round(tab$t, 3); tab$p <- vapply(tab$p, p_apa_tabla, character(1))
      tabla_apa_dt(tab)
    })

    output$interpretacion <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      filas <- r$fijo[r$fijo$Termino != "(Intercept)", , drop = FALSE]
      textos <- lapply(seq_len(nrow(filas)), function(i) {
        z <- filas[i, ]
        sig <- z$p < .05
        orientacion_caja(
          z$Termino,
          paste0("B = ", round(z$B, 3), ", p ", p_apa(z$p), ". ", if (sig) "Se observa evidencia de una asociación con el resultado, manteniendo constantes los demás términos." else "No se observa evidencia suficiente de una asociación distinta de cero en este modelo."),
          if (sig) "ok" else "alerta"
        )
      })
      shiny::tagList(textos, orientacion_caja("Límite de la orientación", "La interpretación depende de la codificación, el diseño, la teoría y la calidad de los datos. Revise la literatura metodológica y sustantiva antes de concluir.", "info"))
    })

    grafico_obj <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      hatun_figura_mixtos(r)
        })
    output$grafico <- shiny::renderPlot({ print(grafico_obj()) })

    output$lectura_grafico <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      allqu_lectura_grafico_ui(
        "El gráfico muestra los residuos frente a los valores ajustados del modelo mixto; cada observación conserva la estructura de agrupamiento modelada.",
        paste0("El modelo se estimó con ", nrow(r$base), " observaciones. La nube debería distribuirse sin una forma sistemática marcada alrededor de cero."),
        "Busque curvatura, embudos, conglomerados o puntos con residuos inusualmente grandes. Revise además el Q-Q y la estructura aleatoria.",
        "Una nube visualmente regular no garantiza que la estructura aleatoria sea la óptima ni transforma asociaciones en efectos causales.",
        "diagnostico"
      )
    })

    output$metodo_referencias <- shiny::renderUI({
      shiny::req(resultado())
      allqu_metodo_referencias_ui(c("mixed_lme4","lmertest"), "El modelo lineal mixto se estima con lmerTest/lme4 mediante REML; se documentan tanto la base metodológica como la implementación.", paquetes=c("lme4","lmerTest"))
    })

    output$exportar_word <- shiny::downloadHandler(
      filename = function() paste0("Hatun_mixtos_", Sys.Date(), ".docx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_word_mixtos(file, r) }
    )
    output$exportar_excel <- shiny::downloadHandler(
      filename = function() paste0("Hatun_mixtos_", Sys.Date(), ".xlsx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_exportar_excel(r$fijo, file, "Resultados") }
    )

    output$exportar_png <- shiny::downloadHandler(
      filename = function() paste0("Hatun_grafico_", Sys.Date(), ".png"),
      content = function(file) { allqu_guardar_png_r(file, grafico_obj(), 10, 6.2) }
    )

    codigo_r_hatun <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      vars_modelo <- unique(all.vars(r$formula))
      codigo <- paste0(
        "variables <- c(", paste(sprintf('"%s"', vars_modelo), collapse = ", "), ")\n",
        "base_modelo <- datos[variables]\n",
        "base_modelo <- base_modelo[complete.cases(base_modelo), , drop = FALSE]\n\n",
        "modelo <- lmerTest::lmer(\n  ", paste(deparse(r$formula), collapse = "\n  "),
        ",\n  data = base_modelo,\n  REML = TRUE,\n  control = lme4::lmerControl(optimizer = \"bobyqa\")\n)\nsummary(modelo)"
      )
      list(codigo = codigo, decision = "Modelo lineal mixto estimado por REML con optimizador bobyqa y los mismos casos completos del análisis.")
    })

    output$codigo <- shiny::renderUI({
      z <- codigo_r_hatun(); shiny::req(z)
      codigo_r_ui(z$codigo, z$decision)
    })
    datos_r_analisis <- shiny::reactive({
      r <- resultado(); shiny::req(r); as.data.frame(r$base,check.names=FALSE)
    })
    transformaciones_r <- shiny::reactive({ c("Se exportan exactamente los casos completos y las clases utilizadas por el modelo mixto.", paste0("Fórmula: ", paste(deparse(resultado()$formula),collapse=" "), "."), "La estructura aleatoria reconoce la dependencia entre observaciones de una misma unidad.") })
    output$datos_r_info <- shiny::renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.rds", content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.csv", content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
      r <- resultado(); ctx <- contexto_replica(); shiny::req(r, ctx)
      allqu_proyecto_reproducible(
        file, "Modelo_mixto", "mixtos.R", ctx$datos, names(ctx$datos), nrow(ctx$datos),
        ctx$fuente, raiz_proyecto_r,
        list(configuracion = ctx$configuracion, estadisticos = hatun_referencia_mixtos(r)),
        c("R/mixtos_reproducible.R", "R/referencias_metodologicas.R"),
        c("ggplot2", "lme4", "lmerTest", "officer", "flextable", "ragg"),
        utilidades = "apps/hatun/R/utilidades.R"
      )
    }
    shiny::observeEvent(resultado(), {
      shiny::req(resultado())
      allqu_anotar_receta_r(session, receta_reproduccion())
    })

    output$descargar_paquete_r <- shiny::downloadHandler(filename=function() paste0("Hatun_Modelo_mixto_para_R_",Sys.Date(),".zip"), content = receta_reproduccion)

  })
}
