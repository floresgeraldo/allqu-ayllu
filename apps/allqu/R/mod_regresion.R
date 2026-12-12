# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_regresion_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="barra-contextual aq23-contexto", div(h2("Modelar y predecir"), p("Seleccione un resultado y uno o múltiples predictores directamente en pantalla."))),
    tags$details(class="hatun-guia-inicio suite-plegable", tags$summary("Para comenzar"), tags$ol(tags$li("Identifique qué variable desea explicar o predecir."), tags$li("Seleccione predictores con sustento en su pregunta y diseño."), tags$li("Revise ajuste, coeficientes, diagnósticos y límites de interpretación; significación no implica causalidad."))),
    allqu_aula_ui("regresion"),
    div(class="aq23-workbench",
      card(class="card-seccion aq23-variables", fill=FALSE, card_header("Variables"), uiOutput(ns("banco_variables")), uiOutput(ns("selector_y")), uiOutput(ns("selector_x")), uiOutput(ns("config_categorias")), uiOutput(ns("alerta_combinacion"))),
      card(class="card-seccion aq23-config", fill=FALSE, card_header("Tipo de modelo"),
        div(class="aq-macro-tabs",
          navset_pill(id=ns("modelo"), selected="lineal",
            nav_panel("Regresión lineal", value="lineal"),
            nav_panel("Logística binaria", value="logistica"),
            nav_panel("Regresión ordinal", value="ordinal"),
            nav_panel("Regresión multinomial", value="multinomial")
          )
        ),
        div(class="aq23-actions", actionButton(ns("analizar"), "Ejecutar modelo", class="btn btn-primary"), actionButton(ns("nuevo"), "Cambiar variables", class="btn btn-outline-secondary"))),
      card(class="card-seccion aq23-status", fill=FALSE, card_header("Estado"), uiOutput(ns("estado")), uiOutput(ns("estado_resultado")))
    ),
    conditionalPanel(
      condition = sprintf("output['%s']", ns("hay_resultados")),
      div(class = "aq-export-row",
          downloadButton(ns("exportar_word"), "Word", class = "btn btn-outline-primary btn-sm"),
          downloadButton(ns("exportar_excel"), "Excel", class = "btn btn-outline-primary btn-sm"))
    ),
    shiny::div(class="aq23-results", navset_card_tab(id=ns("resultados_tabs"),
      bslib::nav_panel("Resumen", uiOutput(ns("resumen_modelo"))),
      bslib::nav_panel("Supuestos y condiciones", uiOutput(ns("cumplimiento")), uiOutput(ns("opciones_supuestos")), acciones_detalle_supuestos_ui(ns)),
      bslib::nav_panel("Coeficientes", uiOutput(ns("titulo_apa")), div(class="tabla-navegable tabla-apa", tableOutput(ns("tabla_apa"))), uiOutput(ns("nota_apa"))),
      bslib::nav_panel("Diagnósticos gráficos", div(class="tabla-navegable tabla-apa", tableOutput(ns("diagnosticos"))), uiOutput(ns("graficos_diagnosticos_ui"))),
      bslib::nav_panel("Gráficos y lectura", div(class="aq-plot-panel",
        div(class="aq-plot-hint", strong("Ajuste del modelo"), span("Compare lo observado con lo predicho y busque patrones sistemáticos que el modelo no esté capturando.")),
        div(class="aq-plot-download", downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        plotOutput(ns("grafico"), height="100%"), uiOutput(ns("lectura_grafico")))),
      bslib::nav_panel("Interpretación", uiOutput(ns("interpretacion"))),
      bslib::nav_panel("Método y referencias", uiOutput(ns("metodo_referencias"))),
      bslib::nav_panel("Reproducir en R", uiOutput(ns("datos_r_info")), div(class="aq-export-row", downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), uiOutput(ns("procedimiento_regresion")))
    ))
  )
}

mod_regresion_server <- function(id, datos_compartidos, nombres_reportes,
                                   metadatos_variables = reactiveVal(NULL), initial_state = reactive(NULL), on_result = NULL,
                                   archivo_fuente = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    mantener_outputs_allqu_activos(session, output, c('banco_variables', 'selector_y', 'selector_x', 'config_categorias', 'alerta_combinacion', 'estado', 'estado_resultado', 'supuestos', 'resumen_modelo', 'tabla', 'interpretacion', 'grafico', 'lectura_grafico', 'diagnosticos', 'graficos_diagnosticos_ui', 'diag_grafico_1', 'diag_grafico_2', 'diag_grafico_3', 'codigo', 'hay_resultados'))

    resultado <- reactiveVal(NULL)
    contexto_replica <- reactiveVal(NULL)

    variables_resultado_categorico <- function(tipo_modelo = c("ordinal", "multinomial")) {
      tipo_modelo <- match.arg(tipo_modelo)
      d <- datos_compartidos(); if (is.null(d)) return(character(0))
      meta <- tryCatch(normalizar_metadata(metadatos_variables(), d), error=function(e) NULL)
      vars <- names(d)
      if (!is.null(meta)) {
        mm <- meta[match(vars, meta$Variable),,drop=FALSE]
        tipo <- as.character(mm$Tipo_medicion); tipo[is.na(tipo)] <- ""
        rol <- as.character(mm$Rol); rol[is.na(rol)] <- ""
        inc <- mm$Incluir; inc[is.na(inc)] <- TRUE
      } else { tipo <- rol <- rep("",length(vars)); inc <- rep(TRUE,length(vars)) }
      k <- vapply(d, function(x) length(unique(x[!is.na(x)])), integer(1))
      if (tipo_modelo == "ordinal") {
        declarado <- grepl("ordinal", tolower(tipo)) | vapply(d, is.ordered, logical(1))
        ok <- inc & rol != "Identificador" & k >= 3 & k <= 12 & declarado
      } else {
        declarado <- grepl("nominal|categor", tolower(tipo)) & !grepl("dicot",tolower(tipo))
        clase_cat <- vapply(d,function(x) is.factor(x)||is.character(x),logical(1))
        ok <- inc & rol != "Identificador" & k >= 3 & k <= 12 & (declarado | clase_cat)
      }
      vars[ok]
    }


    output$banco_variables <- renderUI({
      d <- datos_compartidos()
      if (is.null(d)) return(div(class="alert alert-warning","No hay una base activa."))
      vars <- tryCatch(unique(c(variables_elegibles(datos_compartidos(), metadatos_variables(), analisis='regresion_lineal'), variables_elegibles(datos_compartidos(), metadatos_variables(), analisis='regresion_logistica', rol='dependiente'), variables_resultado_categorico('ordinal'), variables_resultado_categorico('multinomial'))), error=function(e) character(0))
      banco_variables_allqu_ui(d, vars, metadatos_variables(), "Variables disponibles para modelar")
    })


    # v1.0.0. persistencia del proceso
    observe({
      st <- initial_state()
      if (!is.null(st) && is.null(isolate(resultado()))) resultado(st)
    })
    observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val) && is.function(on_result)) on_result("regresion", val)
    }, ignoreInit = TRUE)


    output$selector_y <- renderUI({
      req(datos_compartidos())
      modelo_tipo <- input$modelo %||% "lineal"
      if (identical(modelo_tipo, "lineal")) {
        vars <- variables_elegibles(datos_compartidos(), metadatos_variables(), analisis = "regresion_lineal")
      } else if (identical(modelo_tipo, "logistica")) {
        vars <- variables_elegibles(datos_compartidos(), metadatos_variables(), analisis = "regresion_logistica", rol = "dependiente")
      } else if (identical(modelo_tipo, "ordinal")) {
        vars <- variables_resultado_categorico("ordinal")
      } else {
        vars <- variables_resultado_categorico("multinomial")
      }
      validate(need(length(vars) > 0, "No se encontraron variables dependientes compatibles."))
      selectInput(session$ns("y"), "Variable dependiente", choices = choices_para_reporte(vars, nombres_reportes))
    })

    output$selector_x <- renderUI({
      req(datos_compartidos())
      vars <- variables_elegibles(datos_compartidos(), metadatos_variables(), analisis = "regresion_lineal")
      if (!is.null(input$y)) vars <- setdiff(vars, input$y)
      validate(need(length(vars) > 0, "No se encontraron predictores cuantitativos."))
      selectizeInput(session$ns("x"), "Predictores", choices = choices_para_reporte(vars, nombres_reportes),
                     multiple = TRUE, selected = character(0),
                     options = list(plugins = list("remove_button")))
    })

    categorias_observadas <- reactive({
      req(datos_compartidos(), input$y)
      x <- datos_compartidos()[[input$y]]
      if (is.ordered(x)) {
        lev <- levels(droplevels(x))
      } else if (is.numeric(x)) {
        lev <- as.character(sort(unique(x[!is.na(x)])))
      } else if (is.factor(x)) {
        presentes <- unique(as.character(x[!is.na(x)]))
        lev <- levels(droplevels(x))
        lev <- c(lev[lev %in% presentes], setdiff(presentes, lev))
      } else {
        lev <- unique(as.character(x[!is.na(x)]))
      }
      lev[nzchar(trimws(lev))]
    })

    output$config_categorias <- renderUI({
      req(input$modelo, input$y)
      cats <- categorias_observadas()
      if (identical(input$modelo, "ordinal")) {
        tagList(
          div(
            class = "alert alert-info",
            strong("Orden sustantivo de la respuesta"),
            p("Arrastre las categorías para ordenarlas de menor a mayor. Allqu utilizará exactamente este orden en el modelo."),
            selectizeInput(
              session$ns("orden_ordinal"),
              "Orden de categorías",
              choices = cats,
              selected = cats,
              multiple = TRUE,
              options = list(
                plugins = list("drag_drop"),
                persist = TRUE,
                create = FALSE,
                maxItems = length(cats)
              )
            ),
            checkboxInput(
              session$ns("confirmar_orden_ordinal"),
              "Confirmo que este orden representa correctamente la progresión de la variable.",
              FALSE
            )
          )
        )
      } else if (identical(input$modelo, "logistica") && length(cats) == 2L) {
        selectInput(
          session$ns("evento_logistico"),
          "Categoría que se modelará como evento",
          choices = cats,
          selected = cats[[2]]
        )
      } else if (identical(input$modelo, "multinomial") && length(cats) >= 3L) {
        selectInput(
          session$ns("referencia_multinomial"),
          "Categoría de referencia",
          choices = cats,
          selected = cats[[1]]
        )
      } else {
        NULL
      }
    })

    output$alerta_combinacion <- renderUI({
      req(input$y, input$x)
      if (length(input$x) == 0) {
        div(class = "alert alert-warning", "Selecciona al menos un predictor.")
      } else {
        div(class = "alert alert-success", paste0("Modelo con ", length(input$x), " predictor(es)."))
      }
    })

    observeEvent(list(input$modelo, input$y, input$x, input$orden_ordinal, input$confirmar_orden_ordinal, input$evento_logistico, input$referencia_multinomial), resultado(NULL), ignoreInit = TRUE)
    observeEvent(input$nuevo, resultado(NULL))

    observeEvent(input$analizar, {
      req(datos_compartidos())
      avisar_validacion(need(nzchar(input$y %||% ""), "Seleccione la variable dependiente."),
                        need(length(input$x) > 0, "Seleccione al menos un predictor."))
      mapa <- if (is.function(nombres_reportes)) nombres_reportes() else nombres_reportes
      configuracion <- list(tipo = input$modelo %||% "lineal", y = input$y, x = input$x,
                            etiqueta_y = nombre_para_reporte(input$y, mapa),
                            etiquetas_x = nombre_para_reporte(input$x, mapa), mapa = mapa,
                            evento_logistico = input$evento_logistico, orden_ordinal = input$orden_ordinal,
                            confirmar_orden_ordinal = input$confirmar_orden_ordinal,
                            referencia_multinomial = input$referencia_multinomial)
      pares_pt <- ayllu_pares_parte_todo(c(input$y, input$x), metadatos_variables(), datos_compartidos())
      if (length(pares_pt)) {
        showNotification(ayllu_mensaje_parte_todo(pares_pt, mapa,
          if (length(ayllu_pares_con(pares_pt, input$y))) "Use como predictores variables de otros constructos, no partes de la variable dependiente." else
            "Elija el puntaje total o sus dimensiones (o ítems), pero no ambos a la vez: juntos generan colinealidad perfecta."),
          type = "error", duration = 15)
        resultado(NULL)
        return(invisible())
      }
      datos <- as.data.frame(datos_compartidos()[unique(c(input$y, input$x))], check.names = FALSE)
      r <- allqu_calcular_regresion(datos, configuracion,
                                   validar = avisar_validacion, notificar = shiny::showNotification)
      if (!is.null(r)) {
        contexto_replica(list(datos = datos, fuente = archivo_fuente(), configuracion = configuracion))
        resultado(r)
      }
    })

    observeEvent(resultado(), {
      r <- resultado()
      if (!is.null(r)) showNotification(
        "Modelo calculado correctamente. Revise supuestos, coeficientes, gráfico y diagnósticos.",
        type="message", duration=5
      )
    }, ignoreInit=TRUE)

    output$hay_resultados <- reactive(!is.null(resultado()))
    outputOptions(output, "hay_resultados", suspendWhenHidden = FALSE)

    output$estado_resultado <- renderUI({
      r <- resultado()
      if (is.null(r)) {
        div(class="alert alert-secondary",
            strong("Resultados"), " Seleccione una variable dependiente y al menos un predictor.")
      } else {
        div(class="alert alert-success",
            strong("Modelo ejecutado. "),
            "Revise supuestos, resumen, coeficientes, interpretación, gráfico y diagnósticos.")
      }
    })

    output$estado <- renderUI({
      if (is.null(resultado())) {
        div(class = "tarjeta-inicial", div(class = "tarjeta-inicial-icono", "📉"),
            h3("Aún no has configurado este análisis."), p("Pulsa “🎛 Elegir variables” para comenzar."),
            div(class = "flujo-mini", span("① Elegir variables"), span("→"), span("② Analizar"),
                span("→"), span("③ Revisar resultados"), span("→"), span("④ Exportar")))
      }
    })

    output$opciones_supuestos <- renderUI({
      r <- resultado(); req(r)
      tipo <- switch(r$tipo, lineal="regresion_lineal", logistica="regresion_logistica", ordinal="regresion_ordinal", multinomial="regresion_multinomial", "regresion_lineal")
      opciones_allqu_supuestos_ui(tipo, r$tipo)
    })

    output$cumplimiento <- renderUI({
      r <- resultado(); req(r); filas <- list()
      vmax <- max(r$vif, na.rm=TRUE); est_vif <- estado_por_umbral(vmax,5,10)
      if (r$tipo == "lineal") {
        p_sh<-if(is.null(r$shapiro)) NA_real_ else unname(r$shapiro$p.value); w_sh<-if(is.null(r$shapiro)) NA_real_ else unname(r$shapiro$statistic)
        est_sh<-estado_por_p(p_sh,.05,"mayor_igual")
        filas[[length(filas)+1]]<-fila_supuesto(est_sh,"Normalidad de los residuos",paste0("W = ",ifelse(is.na(w_sh),"",round(w_sh,3)),"; p = ",ifelse(is.na(p_sh),"",formatear_p(p_sh))),"Para Shapiro a Wilk se espera p ≥ .05.",if(est_sh=="verde") "Los residuos se encuentran dentro del criterio esperado." else "Los residuos requieren revisión.")
        est_bp<-estado_por_p(r$p_bp,.05,"mayor_igual")
        filas[[length(filas)+1]]<-fila_supuesto(est_bp,"Homocedasticidad",paste0("BP = ",round(r$bp,2),"; ", p_texto_apa(r$p_bp)),"Se espera p ≥ .05.",if(est_bp=="verde") "La dispersión residual se mantiene dentro de lo esperado." else "La dispersión residual requiere revisión.")
      }
      filas[[length(filas)+1]]<-fila_supuesto(est_vif,"Colinealidad",paste0("VIF máximo = ",round(vmax,2)),"Se espera VIF < 5; entre 5 y 10 requiere revisión; > 10 constituye una alerta importante.",if(est_vif=="verde") "Los predictores aportan información suficientemente diferenciada." else "Algunos predictores comparten mucha información.")
      if (r$tipo %in% c("lineal","logistica")) {
        cmax<-max(r$cook,na.rm=TRUE); est_cook<-estado_por_umbral(cmax,1)
        filas[[length(filas)+1]]<-fila_supuesto(est_cook,"Observaciones influyentes",paste0("Distancia de Cook máxima = ",round(cmax,3)),"Como referencia general se espera Cook < 1.",if(est_cook=="verde") "No se detectó una influencia extrema según este criterio." else "Al menos una observación puede modificar de manera importante los coeficientes.")
      }
      if (r$tipo == "lineal") {
        est_dw<-if(is.na(r$dw)) "amarillo" else if(r$dw>=1.5&&r$dw<=2.5) "verde" else "amarillo"
        filas[[length(filas)+1]]<-fila_supuesto(est_dw,"Independencia de residuos",paste0("Durbin a Watson = ",round(r$dw,2)),"Referencia práctica: 1.5 a 2.5.",if(est_dw=="verde") "La dependencia residual se encuentra dentro del rango de referencia." else "Conviene revisar la independencia de los residuos.")
      } else if (r$tipo == "logistica") {
        est_epv<-if(r$epv>=10) "verde" else if(r$epv>=5) "amarillo" else "rojo"
        filas[[length(filas)+1]]<-fila_supuesto(est_epv,"Casos por predictor",paste0("Categoría menos frecuente por predictor = ",round(r$epv,1)),"Referencia práctica: al menos 10 casos de la categoría menos frecuente por predictor.",if(est_epv=="verde") "La cantidad de casos se encuentra dentro de la referencia práctica." else "La estimación puede ser inestable por escasez de casos.")
      } else {
        mincat<-r$min_categoria %||% NA_real_
        estado_n<-if(is.finite(mincat)&&mincat>=20) "verde" else if(is.finite(mincat)&&mincat>=10) "amarillo" else "rojo"
        filas[[length(filas)+1]]<-fila_supuesto(estado_n,"Representación de categorías",paste0("Categoría menos frecuente: n = ",mincat),"No existe un único corte universal; categorías muy pequeñas vuelven inestables las estimaciones.",if(estado_n=="verde") "Las categorías tienen una representación razonable para revisar el modelo." else "Alguna categoría tiene pocos casos; interprete coeficientes e IC con cautela.")
        cpp<-r$casos_por_parametro %||% NA_real_; estado_cpp<-if(is.finite(cpp)&&cpp>=10) "verde" else if(is.finite(cpp)&&cpp>=5) "amarillo" else "rojo"
        filas[[length(filas)+1]]<-fila_supuesto(estado_cpp,"Información disponible para la complejidad del modelo",paste0("Casos por parámetro estimado ≈ ",round(cpp,1)),"Es una referencia diagnóstica, no un corte universal. Valores bajos sugieren mayor riesgo de estimaciones inestables.",if(estado_cpp=="verde") "La relación entre casos y parámetros no activa esta alerta práctica." else "La complejidad del modelo es alta para la información disponible; revise IC, convergencia y estabilidad.")
        if(r$tipo=="ordinal"){
          if(isTRUE(r$po_disponible)){
            estado_po<-if(is.finite(r$po_pmin)&&r$po_pmin>=.05) "verde" else "amarillo"
            filas[[length(filas)+1]]<-fila_supuesto(estado_po,"Odds proporcionales",paste0("p mínimo en pruebas nominales = ",formatear_p(r$po_pmin)),"En la prueba nominal, p ≥ .05 no aporta evidencia de efectos no proporcionales para el predictor evaluado.",if(estado_po=="verde") "No se detectó evidencia de violación mediante las pruebas nominales disponibles." else "Al menos un predictor presenta evidencia compatible con odds no proporcionales; interprete el OR común con cautela.")
          } else {
            filas[[length(filas)+1]]<-fila_supuesto("amarillo","Odds proporcionales","No evaluado automáticamente","La regresión ordinal con un OR común presupone proporcionalidad de odds. Allqu no ejecuta automáticamente una segunda estimación para este diagnóstico, para proteger la estabilidad de la sesión.","El modelo fue estimado, pero este supuesto queda pendiente de revisión. El código R visible muestra una forma de evaluarlo por separado.")
          }
        }
      }
      tabla_cumplimiento_ui(do.call(rbind,filas),nota="Los criterios son referencias prácticas y deben interpretarse junto con el diseño, la teoría y los diagnósticos del modelo.")
    })

    output$resumen_modelo <- renderUI({
      r<-resultado(); req(r); uso<-resumen_uso_datos_ui(nrow(datos_compartidos()),r$n)
      cuerpo<-switch(r$tipo,
        lineal=tags$ul(tags$li(paste0("n = ",r$n,".")),tags$li(paste0("R² = ",round(r$r2,3),"; R² ajustado = ",round(r$r2_adj,3),".")),tags$li(paste0("F(",r$gl1,", ",r$gl2,") = ",round(r$F,2),", ", p_texto_apa(r$p_modelo),"."))),
        logistica=tags$ul(tags$li(paste0("Evento modelado: ",r$evento,".")),tags$li(paste0("χ²(",r$gl,") = ",round(r$chi,2),", ", p_texto_apa(r$p_modelo),".")),tags$li(paste0("Pseudo-R² = ",round(r$pseudo_r2,3),"; AUC = ",round(r$auc,3),".")),tags$li(paste0("Sensibilidad = ",round(r$sensibilidad,3),"; especificidad = ",round(r$especificidad,3),"."))),
        ordinal=tags$ul(tags$li(paste0("Orden de categorías: ",paste(r$niveles,collapse=" < "),".")),tags$li(paste0("χ²(",r$gl,") = ",round(r$chi,2),", ", p_texto_apa(r$p_modelo),".")),tags$li(paste0("Pseudo-R² de McFadden = ",round(r$pseudo_r2,3),".")),tags$li(paste0("Exactitud de clasificación = ",round(100*r$exactitud,1),"%."))),
        multinomial=tags$ul(tags$li(paste0("Categoría de referencia: ",r$referencia,".")),tags$li(paste0("χ²(",r$gl,") = ",round(r$chi,2),", ", p_texto_apa(r$p_modelo),".")),tags$li(paste0("Pseudo-R² de McFadden = ",round(r$pseudo_r2,3),".")),tags$li(paste0("Exactitud de clasificación = ",round(100*r$exactitud,1),"%.")))
      )
      tagList(uso,cuerpo)
    })

    tabla_apa_data <- reactive({
      r <- resultado(); req(r)
      allqu_tabla_regresion(r, nombres_reportes)
    })

    output$titulo_apa <- renderUI({
      r<-resultado(); req(r); tipo<-switch(r$tipo,lineal="Modelo de regresión lineal",logistica="Modelo de regresión logística binaria",ordinal="Modelo de regresión ordinal",multinomial="Modelo de regresión multinomial")
      tags$p(class="titulo-apa",tags$strong(paste(tipo,"de",r$etiqueta_y)))
    })
    output$tabla_apa <- renderTable(tabla_apa_data(),striped=FALSE,bordered=FALSE)
    output$nota_apa <- renderUI({
      r<-resultado(); req(r)
      nota<-switch(r$tipo,
        lineal=paste0("Nota. Variable dependiente = ",r$etiqueta_y,". R² = ",round(r$r2,2),", R² ajustado = ",round(r$r2_adj,2),", F(",r$gl1,", ",r$gl2,") = ",round(r$F,2),", ", p_texto_apa(r$p_modelo),". β incluye IC 95 %."),
        logistica=paste0("Nota. Variable dependiente = ",r$etiqueta_y,"; referencia = ",r$referencia,"; evento = ",r$evento,". χ²(",r$gl,") = ",round(r$chi,2),", ", p_texto_apa(r$p_modelo),". OR = razón de momios."),
        ordinal=paste0("Nota. Variable dependiente ordinal = ",r$etiqueta_y,"; orden utilizado = ",paste(r$niveles,collapse=" < "),". Las OR > 1 indican desplazamiento hacia categorías superiores según este orden."),
        multinomial=paste0("Nota. Variable dependiente = ",r$etiqueta_y,"; referencia = ",r$referencia,". RRR = razón de riesgos relativos frente a la categoría de referencia.")
      )
      tags$p(class="nota-apa",tags$em(nota))
    })

    output$interpretacion <- renderUI({
      r<-resultado(); req(r); ctab<-r$coefs[r$coefs$Variable!="(Intercept)",,drop=FALSE]
      if(r$tipo=="lineal"){
        tabla_modelo<-data.frame(Indicador=c("Variabilidad explicada","Significación del modelo"),Evidencia=c(paste0("R² = ",round(r$r2,3),"; R² ajustado = ",round(r$r2_adj,3)),paste0("F(",r$gl1,", ",r$gl2,") = ",round(r$F,2),"; ", p_texto_apa(r$p_modelo))),`Dato para interpretar`=c("Porcentaje explicado por R²","Comparación de p con .05"),Interpretación=c(paste0("El modelo explica aproximadamente ",round(100*r$r2,1),"% de la variabilidad observada en ",r$etiqueta_y,"."),if(r$p_modelo<.05) "En conjunto, los predictores aportan información estadística sobre la variable dependiente." else "No se encontró evidencia suficiente de aporte conjunto."),check.names=FALSE)
        filas_pred<-lapply(seq_len(nrow(ctab)),function(i){idx<-match(ctab$Variable[i],r$coefs$Variable);b<-r$betas[idx];pval<-ctab$`Pr(>|t|)`[i];data.frame(Indicador=nombre_para_reporte(ctab$Variable[i],nombres_reportes),Evidencia=paste0("β = ",formato_num_apa(b,2),"; IC 95 % [",formato_num_apa(r$beta_li[idx],2),", ",formato_num_apa(r$beta_ls[idx],2),"]; ", p_texto_apa(pval)),`Dato para interpretar`="Dirección, magnitud, incertidumbre y p",Interpretación=if(pval<.05) paste0("Asociación ",ifelse(b>=0,"positiva","negativa")," controlando los demás predictores.") else "No se encontró evidencia suficiente de un aporte individual.",check.names=FALSE)})
      } else {
        etiqueta_ajuste<-if(r$tipo=="logistica") paste0("AUC = ",round(r$auc,3)) else paste0("Exactitud = ",round(100*r$exactitud,1),"%")
        tabla_modelo<-data.frame(Indicador=c("Ajuste global","Desempeño descriptivo"),Evidencia=c(paste0("χ²(",r$gl,") = ",round(r$chi,2),"; ", p_texto_apa(r$p_modelo)),etiqueta_ajuste),`Dato para interpretar`=c("Comparación con modelo nulo","No sustituye la evaluación sustantiva del modelo"),Interpretación=c(if(is.finite(r$p_modelo)&&r$p_modelo<.05) "El conjunto de predictores mejora el modelo respecto del modelo sin predictores." else "No se encontró evidencia suficiente de mejora global.","Revise además los coeficientes, sus IC y la distribución de las categorías."),check.names=FALSE)
        filas_pred<-lapply(seq_len(nrow(ctab)),function(i){pval<-ctab$`Pr(>|z|)`[i]; ef<-if(r$tipo=="multinomial") ctab$RRR[i] else ctab$OR[i]; nom<-if(r$tipo=="multinomial") "RRR" else "OR"; pref<-if(r$tipo=="multinomial") paste0(ctab$Categoria[i]," · ") else ""; data.frame(Indicador=paste0(pref,nombre_para_reporte(ctab$Variable[i],nombres_reportes)),Evidencia=paste0(nom," = ",round(ef,2),"; IC 95 % [",round(ctab$LI[i],2),", ",round(ctab$LS[i],2),"]; ", p_texto_apa(pval)),`Dato para interpretar`=paste0(nom," = 1 indica ausencia de cambio relativo"),Interpretación=if(pval<.05) paste0("El predictor se asocia con un cambio relativo ",ifelse(ef>1,"positivo","negativo")," en la respuesta modelada.") else "No se encontró evidencia suficiente de un aporte individual.",check.names=FALSE)})
      }
      tagList(
        tabla_interpretacion_ui(do.call(rbind,c(list(tabla_modelo),filas_pred))),
        allqu_marco_interpretacion_ui(
          paste0(switch(r$tipo,lineal="Modelo de regresión lineal",logistica="Modelo de regresión logística binaria",ordinal="Modelo de regresión ordinal",multinomial="Modelo de regresión multinomial")," estimado para ",r$etiqueta_y," con ",nrow(ctab)," término(s) predictor(es) mostrados."),
          if(r$tipo=="lineal") "Cada coeficiente resume la asociación con el resultado manteniendo constantes los demás términos incluidos en el modelo." else if(r$tipo=="ordinal") paste0("Los coeficientes y OR se interpretan respetando el orden sustantivo usado: ",paste(r$niveles,collapse=" < "),".") else "Los coeficientes expresan cambios relativos en la respuesta modelada respecto de sus categorías de referencia y de los demás términos incluidos.",
          "Revise el ajuste global, intervalos de confianza, codificación de categorías, colinealidad y los diagnósticos específicos del modelo antes de centrar la lectura en valores p individuales.",
          "Puede describir asociaciones condicionadas a los predictores incluidos y, cuando el diseño y la validación lo permitan, utilizar el modelo con fines de predicción.",
          "El modelo no convierte por sí solo asociaciones observacionales en efectos causales. En regresión ordinal, un único OR también puede ser inadecuado si falla el supuesto de odds proporcionales.",
          "Reproduzca el modelo en R, identifique la fórmula y las categorías de referencia, y pruebe después una modificación explícita del conjunto de predictores."
        )
      )
    })

    grafico_obj <- reactive({
      r <- resultado(); req(r)
      allqu_figura_regresion(r)
    })
    output$grafico <- renderPlot({ print(grafico_obj()) })


    output$lectura_grafico <- renderUI({
      r <- resultado(); req(r)
      if (r$tipo == "lineal") {
        cor_op <- suppressWarnings(stats::cor(r$datos[[r$y]], r$pred, use="complete.obs"))
        allqu_lectura_grafico_ui("Cada punto compara el resultado observado con el valor predicho por el modelo; la diagonal representa coincidencia perfecta.", paste0("La correlación descriptiva entre observado y predicho es ", formato_num_apa(cor_op,2), "."), "Busque desviaciones sistemáticas de la diagonal, grupos de puntos y observaciones con errores grandes. Use además los diagnósticos de residuos e influencia.", "Una buena correspondencia observada-predicha no demuestra causalidad ni garantiza que todos los supuestos estén satisfechos.", "comunicacion")
      } else if (r$tipo == "logistica") {
        allqu_lectura_grafico_ui("El histograma compara las probabilidades predichas para casos observados sin y con el evento.", paste0("AUC = ", formato_num_apa(r$auc,3), "; exactitud = ", formato_num_apa(100*r$exactitud,1), " %."), "Revise cuánto se solapan las distribuciones y no confunda discriminación con calibración. Examine también observaciones influyentes.", "Una separación visual favorable no convierte el modelo en causal ni garantiza utilidad fuera de la muestra analizada.", "comunicacion")
      } else {
        allqu_lectura_grafico_ui("La figura compara categorías observadas y categorías predichas por el modelo.", paste0("Exactitud global = ", formato_num_apa(100*r$exactitud,1), " %."), "Revise qué categorías se confunden entre sí y si las categorías menos frecuentes están suficientemente representadas.", "La exactitud global puede ocultar errores concentrados en categorías pequeñas y no demuestra causalidad.", "comunicacion")
      }
    })

    graficos_diagnosticos_obj <- reactive({
      r <- resultado(); req(r)
      allqu_graficos_regresion(r)
    })
    output$diag_grafico_1 <- renderPlot({ z<-graficos_diagnosticos_obj(); req(length(z)>=1); print(z[[1]]) })
    output$diag_grafico_2 <- renderPlot({ z<-graficos_diagnosticos_obj(); req(length(z)>=2); print(z[[2]]) })
    output$diag_grafico_3 <- renderPlot({ z<-graficos_diagnosticos_obj(); req(length(z)>=3); print(z[[3]]) })
    output$graficos_diagnosticos_ui <- renderUI({
      r<-resultado(); req(r)
      if (r$tipo == "lineal") tagList(
        layout_columns(
          div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("diag_png_1"),"Descargar Q-Q PNG",class="btn btn-outline-primary btn-sm")),plotOutput(session$ns("diag_grafico_1"),height="300px")),
          div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("diag_png_2"),"Descargar residuos PNG",class="btn btn-outline-primary btn-sm")),plotOutput(session$ns("diag_grafico_2"),height="300px")),
          col_widths=c(6,6)),
        div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("diag_png_3"),"Descargar Cook PNG",class="btn btn-outline-primary btn-sm")),plotOutput(session$ns("diag_grafico_3"),height="300px")),
        allqu_lectura_grafico_ui("Estos gráficos revisan forma de residuos, patrón de dispersión e influencia de observaciones.", paste0("Casos con Cook > 4/n: ",sum(r$cook>4/r$n),"; VIF máximo = ",round(max(r$vif),2),"."), "En Q-Q busque desviaciones sistemáticas; en residuos-ajustados, curvatura o embudo; en Cook, casos que concentren influencia.", "Una alerta gráfica no ordena excluir casos ni invalida automáticamente el modelo; indica qué aspecto requiere revisión o análisis de sensibilidad.", "diagnostico")
      ) else if (r$tipo == "logistica") tagList(
        div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("diag_png_1"),"Descargar Cook PNG",class="btn btn-outline-primary btn-sm")),plotOutput(session$ns("diag_grafico_1"),height="300px")),
        allqu_lectura_grafico_ui("La distancia de Cook ayuda a localizar observaciones con influencia potencial sobre el ajuste logístico.", paste0("Casos con Cook > 4/n: ",sum(r$cook>4/r$n),"."), "Revise los casos señalados en contexto y compare el modelo con y sin ellos solo como análisis de sensibilidad justificado.", "Una observación influyente no es automáticamente un error ni debe eliminarse para mejorar el modelo.", "diagnostico")
      ) else div(class="alert alert-secondary","Para este tipo de regresión, los diagnósticos principales se resumen en la tabla y en la figura de clasificación. La auditoría evita añadir gráficos sin una función diagnóstica clara.")
    })

    for (i in 1:3) {
      local({
        ii <- i
        output[[paste0("diag_png_",ii)]] <- downloadHandler(
          filename=function() paste0("Allqu_regresion_diagnostico_",ii,"_",Sys.Date(),".png"),
          content=function(file){
            z <- graficos_diagnosticos_obj(); req(length(z)>=ii)
            allqu_guardar_png_r(file, z[[ii]], 8.5, 5.5)
          }
        )
        outputOptions(output,paste0("diag_png_",ii),suspendWhenHidden=FALSE)
      })
    }

    output$diagnosticos <- renderTable({
      r<-resultado(); req(r)
      if(r$tipo=="lineal") data.frame(Indicador=c("Normalidad de residuos","Casos con Cook > 4/n","VIF máximo"),Resultado=c(if(is.null(r$shapiro)) "No calculado" else paste0("", p_texto_apa(r$shapiro$p.value)),sum(r$cook>4/r$n),round(max(r$vif),2)),check.names=FALSE)
      else if(r$tipo=="logistica") data.frame(Indicador=c("AUC","Sensibilidad","Especificidad","Exactitud","Pseudo-R²","VIF máximo"),Resultado=round(c(r$auc,r$sensibilidad,r$especificidad,r$exactitud,r$pseudo_r2,max(r$vif)),3),check.names=FALSE)
      else {
        ind<-c("Exactitud","Pseudo-R² de McFadden","Categoría menos frecuente","Casos por parámetro","VIF máximo")
        val<-c(round(r$exactitud,3),round(r$pseudo_r2,3),r$min_categoria,round(r$casos_por_parametro,2),round(max(r$vif),2))
        if(r$tipo=="ordinal") {ind<-c(ind,"Odds proporcionales");val<-c(val,if(isTRUE(r$po_disponible)) paste0("p mín. = ",formatear_p(r$po_pmin)) else "No evaluado")}
        data.frame(Indicador=ind,Resultado=val,check.names=FALSE)
      }
    },striped=TRUE,bordered=TRUE)

    detalle_supuestos_data <- reactive({
      r <- resultado(); req(r)
      allqu_detalle_regresion(r)
    })
    output$detalle_supuestos <- renderUI({ detalle_supuestos_ui(detalle_supuestos_data(), "Los criterios son referencias prácticas y deben interpretarse junto con los gráficos diagnósticos.") })
    output$descargar_detalle_supuestos <- downloadHandler(
      filename=function() "informe_diagnostico_regresion_allqu.docx",
      content=function(file) {
        r <- resultado(); req(r)
        allqu_word_supuestos_regresion(file, r, input$incluir_graficos_diagnosticos)
      }
    )


    referencias_regresion <- reactive({
      r <- resultado(); req(r)
      allqu_referencias_regresion(r)
    })

    output$metodo_referencias <- renderUI({
      r <- resultado(); req(r)
      pkg <- switch(r$tipo, ordinal="ordinal", multinomial="nnet", character())
      allqu_metodo_referencias_ui(referencias_regresion(), paste0("Referencias metodológicas y diagnósticas del modelo de ", r$tipo, " ejecutado por Allqu."), paquetes=pkg)
    })

    output$exportar_word <- downloadHandler(
      filename = function() "tabla_regresion_allqu.docx",
      content = function(file) {
        r <- resultado(); req(r)
        allqu_word_regresion(file, r, nombres_reportes)
      }
    )

    output$exportar_excel <- downloadHandler(
      filename = function() "regresion_allqu.xlsx",
      content = function(file) {
        exportar_tabla_excel(tabla_apa_data(), file,
                             tabla_tecnica = resultado()$coefs,
                             diagnosticos = { rr<-resultado(); if(rr$tipo=="lineal") data.frame(Predictor=names(rr$vif),VIF=unname(rr$vif)) else if(rr$tipo=="logistica") data.frame(AUC=rr$auc,Sensibilidad=rr$sensibilidad,Especificidad=rr$especificidad,Exactitud=rr$exactitud) else data.frame(Exactitud=rr$exactitud,Pseudo_R2=rr$pseudo_r2,Categoria_menor=rr$min_categoria,Casos_por_parametro=rr$casos_por_parametro,Odds_proporcionales=if(rr$tipo=="ordinal" && isTRUE(rr$po_disponible)) paste0("p min = ",formatear_p(rr$po_pmin)) else if(rr$tipo=="ordinal") "No evaluado" else NA,VIF_max=max(rr$vif)) })
      }
    )

    output$exportar_png <- downloadHandler(
      filename = function() "figura_regresion_allqu.png",
      content = function(file) {
        allqu_guardar_png_r(file, grafico_obj(), 10, 6.5)
      }
    )
    codigo_r_regresion <- reactive({
      r <- resultado(); req(r); req(r, input$y, input$x)
      vars <- c(input$y, input$x)
      prep <- paste0('variables <- c(', paste(sprintf('"%s"', vars), collapse = ', '), ')\n',
                     'base_modelo <- datos[variables]\n',
                     'base_modelo <- base_modelo[complete.cases(base_modelo), , drop = FALSE]\n')
      formula_txt <- paste0('`', input$y, '` ~ ', paste(sprintf('`%s`', input$x), collapse = ' + '))
      tipo_modelo<-input$modelo %||% "lineal"
      if(tipo_modelo=="lineal"){
        codigo<-paste0(prep,'modelo <- lm(',formula_txt,', data = base_modelo)\nsummary(modelo)\nconfint(modelo)'); decision<-"Regresión lineal estimada con casos completos; se muestran coeficientes, beta estandarizada e IC 95 %."
      } else if(tipo_modelo=="logistica"){
        niveles<-r$niveles %||% levels(factor(r$datos[[input$y]])); evento<-r$evento %||% if(length(niveles)>=2) niveles[2] else "segundo nivel"
        codigo<-paste0(prep,'niveles <- levels(factor(base_modelo[["',input$y,'"]]))\nbase_modelo$.evento <- as.numeric(base_modelo[["',input$y,'"]] == niveles[2])\nmodelo <- glm(.evento ~ ',paste(sprintf('`%s`',input$x),collapse=' + '),', data = base_modelo, family = binomial())\nsummary(modelo)\nexp(cbind(OR = coef(modelo), confint.default(modelo)))'); decision<-paste0("Regresión logística binaria; el evento corresponde al segundo nivel (",evento,").")
      } else if(tipo_modelo=="ordinal"){
        codigo<-paste0(prep,'orden <- c(',paste(sprintf('"%s"',r$niveles),collapse=", "),')\nbase_modelo$.respuesta <- ordered(as.character(base_modelo[["',input$y,'"]]), levels = orden)\nmodelo <- ordinal::clm(.respuesta ~ ',paste(sprintf('`%s`',input$x),collapse=' + '),', data = base_modelo, link = "logit", Hess = TRUE, model = FALSE)\nsummary(modelo)\n# Diagnóstico opcional de odds proporcionales:\nordinal::nominal_test(modelo)'); decision<-paste0("Regresión ordinal. Verifique que el orden de categorías sea sustantivamente correcto: ",paste(r$niveles,collapse=" < "),". Revise además el supuesto de odds proporcionales.")
      } else {
        codigo<-paste0(prep,'base_modelo$.respuesta <- factor(base_modelo[["',input$y,'"]])\nmodelo <- nnet::multinom(.respuesta ~ ',paste(sprintf('`%s`',input$x),collapse=' + '),', data = base_modelo, trace = FALSE, Hess = TRUE)\nsummary(modelo)'); decision<-paste0("Regresión multinomial. Categoría de referencia: ",r$referencia,".")
      }
      list(codigo = codigo, decision = decision)
    })

    output$procedimiento_regresion <- renderUI({
      z <- codigo_r_regresion(); req(z)
      procedimiento_r_ui(z$codigo, z$decision)
    })


    datos_r_analisis <- reactive({
      r <- resultado(); req(r)
      if (!is.null(r$datos)) return(as.data.frame(r$datos, check.names=FALSE))
      d <- as.data.frame(datos_compartidos()[, c(input$y,input$x), drop=FALSE], check.names=FALSE)
      d[complete.cases(d),,drop=FALSE]
    })
    transformaciones_r <- reactive({ r<-resultado(); req(r); c("Se exportan los casos y variables que alimentaron el modelo después del tratamiento de datos faltantes.", paste0("Tipo de modelo: ", r$tipo, "."), if(identical(r$tipo,"ordinal")) paste0("Orden sustantivo utilizado: ", paste(r$niveles,collapse=" < "), ".") else NULL, if(identical(r$tipo,"logistica")) paste0("Evento modelado: ", r$evento, "; referencia: ", r$referencia, ".") else NULL, if(identical(r$tipo,"multinomial")) paste0("Categoría de referencia: ", r$referencia, ".") else NULL) })

    output$datos_r_info <- renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- downloadHandler(filename=function() paste0("datos_analisis_regresión.rds"), content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- downloadHandler(filename=function() paste0("datos_analisis_regresión.csv"), content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
        r <- resultado(); req(r)
        contexto <- contexto_replica()
        if (is.null(contexto)) {
          if (is.null(file)) return(NULL)
          z <- codigo_r_regresion(); req(z)
          return(allqu_escribir_bundle_r(file, datos_r_analisis(), z$codigo, "Regresión", transformaciones_r()))
        }
        cfg <- contexto$configuracion
        cfg$mapa <- stats::setNames(nombre_para_reporte(r$x, nombres_reportes), r$x)
        allqu_proyecto_reproducible(
          file, "Regresion", "regresion.R", contexto$datos, names(contexto$datos),
          nrow(contexto$datos), contexto$fuente, raiz_proyecto_r,
          list(configuracion = cfg, estadisticos = allqu_referencia_regresion(r, cfg$mapa),
               incluir_graficos = isTRUE(input$incluir_graficos_diagnosticos)),
          c("R/regresion_reproducible.R", "R/referencias_metodologicas.R", "apps/allqu/R/supuestos.R"),
          c("ggplot2", "officer", "flextable", "ragg", "nnet", "ordinal", "withr")
        )
      }
    observeEvent(resultado(), {
      req(resultado())
      if (is.null(contexto_replica())) return()
      allqu_anotar_receta_r(session, receta_reproduccion())
    }, ignoreInit = TRUE)

    output$descargar_paquete_r <- downloadHandler(
      filename=function() paste0("Allqu_Regresión_para_R_", Sys.Date(), ".zip"),
      content = receta_reproduccion
    )

  })
}
