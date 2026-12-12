# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_perfiles_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(
      fill = FALSE,
      class = "hero-card control-superior aq23-hatun-config",
      bslib::card_header(div(class = "titulo-control", "Descubra perfiles")),
      orientacion_caja("Situación", "Use esta ruta cuando los grupos no estén definidos y desee identificar configuraciones de participantes a partir de indicadores continuos.", "info"),
      hatun_guia_inicio_ui(
        c(
          "Seleccione al menos dos características que deberían definir los perfiles.",
          "Pulse Comparar soluciones para que Hatun evalúe varias cantidades de perfiles.",
          "Revise la solución sugerida y compruebe si tiene sentido teórico."
        ),
        shiny::tagList(
          shiny::p("El análisis busca grupos de participantes con patrones semejantes en varias características, sin definir esos grupos de antemano."),
          shiny::div(class="hatun-ejemplo",
            shiny::strong("Ejemplo"),
            shiny::p("Motivación, autoeficacia, autonomía y ansiedad pueden utilizarse conjuntamente para explorar si aparecen perfiles diferenciados de estudiantes.")
          ),
          shiny::p("De forma predeterminada, Hatun compara de 2 a 5 perfiles y estandariza los indicadores. Puede cambiar esas decisiones en Opciones avanzadas.")
        )
      ),
      hatun_aula_ui("perfiles"),
      shiny::h5(class="hatun-config-titulo", "Configuración"),
      shiny::uiOutput(ns("banco_variables")),
      shiny::uiOutput(ns("selector_indicadores")),
      shiny::tags$details(
        class="hatun-opciones-avanzadas",
        shiny::tags$summary(shiny::strong("Opciones avanzadas")),
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::numericInput(ns("min_k"), "Número mínimo de perfiles", 2, min = 2, max = 6),
          shiny::numericInput(ns("max_k"), "Número máximo de perfiles", 5, min = 2, max = 8),
          shiny::checkboxInput(ns("estandarizar"), "Estandarizar indicadores", TRUE)
        )
      ),
      shiny::tagList(
        shiny::actionButton(ns("ejecutar"), "Comparar soluciones", class = "btn btn-primary boton-ejecutar"),
      shiny::uiOutput(ns("estado_configuracion")),
      shiny::uiOutput(ns("estado_restaurado")),
        shiny::actionButton(ns("guardar_base"), "Guardar perfiles como base derivada", class = "btn btn-outline-primary ms-2")
      )
    ),
    div(
      class = "espacio-resultados",
      bslib::navset_card_tab(
        id = ns("resultados_tabs"),
      bslib::nav_panel("Modelo y razones", shiny::uiOutput(ns("razones"))),
      bslib::nav_panel("Supuestos y condiciones", DT::DTOutput(ns("supuestos"))),
      bslib::nav_panel("Tabla APA", shiny::uiOutput(ns("titulo_apa")), DT::DTOutput(ns("tabla")), hatun_botones_exportacion(ns)),
      bslib::nav_panel("Interpretación", shiny::uiOutput(ns("interpretacion"))),
      bslib::nav_panel("Método y referencias", shiny::uiOutput(ns("metodo_referencias"))),
      bslib::nav_panel("Clasificación", DT::DTOutput(ns("clasificacion"))),
      bslib::nav_panel("Gráficos y lectura", div(class = "aq-plot-panel",
        div(class="aq-plot-hint", strong("Lectura del gráfico"), span("Compare la forma y separación de los perfiles; la interpretación debe tener sentido teórico además de estadístico.")),
        shiny::div(class="aq-plot-download", shiny::downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        div(class = "panel-grafico", shiny::plotOutput(ns("grafico"), height = "100%")), shiny::uiOutput(ns("comparacion_grafica_ui")), shiny::uiOutput(ns("lectura_grafico")))),
        bslib::nav_panel("Reproducir en R", shiny::uiOutput(ns("datos_r_info")), shiny::div(class="aq-export-row", shiny::downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), shiny::uiOutput(ns("codigo")))
      )
    )
  )
}

mod_perfiles_server <- function(id, datos, metadatos = reactive(NULL), on_save_base = NULL, initial_state = shiny::reactive(NULL), on_result = NULL,
                                 archivo_fuente = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    mantener_outputs_hatun_activos(session, output, c('banco_variables', 'selector_indicadores', 'estado_configuracion', 'estado_restaurado', 'razones', 'comparacion', 'tabla', 'interpretacion', 'metodo_referencias', 'clasificacion', 'grafico', 'grafico_bic', 'comparacion_grafica_ui', 'lectura_grafico', 'codigo'))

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

    output$selector_indicadores <- shiny::renderUI({
      d <- datos()
      if (is.null(d) || !ncol(d)) {
        return(shiny::div(class="alert alert-warning","No hay una base activa. Prepare la base en Allqucha."))
      }
      cat <- catalogo_hatun(d, metadatos())
      candidatos <- setdiff(cat$numericas,cat$identificadores)
      if (length(candidatos) < 2) {
        return(shiny::div(class="alert alert-warning","Se requieren al menos dos indicadores cuantitativos disponibles."))
      }
      shiny::selectizeInput(
        session$ns("indicadores"),
        "¿Qué indicadores describen los perfiles?",
        choices=choices_hatun(candidatos, metadatos(), d),
        selected=preservar_seleccion_hatun(isolate(input$indicadores),candidatos,multiple=TRUE),
        multiple=TRUE,
        options=list(plugins=list("remove_button"),placeholder="Seleccione dos o más indicadores")
      )
    })

    output$estado_configuracion <- shiny::renderUI({
      if (is.null(datos())) return(shiny::div(class="alert alert-warning", "No hay una base activa. Prepare la base en Allqucha."))
      ok <- isTRUE(length(input$indicadores %||% character(0)) >= 2)
      if (ok) shiny::div(class="alert alert-success", "Configuración mínima completa. Puede ejecutar el modelo.")
      else shiny::div(class="alert alert-secondary", "Seleccione al menos dos indicadores continuos para construir perfiles.")
    })

    output$estado_restaurado <- shiny::renderUI({
      st <- initial_state()
      if (is.null(st)) return(NULL)
      shiny::div(class="alert alert-info",
        shiny::strong("Resultado previo disponible en el proyecto. "),
        "Perfiles fue guardado en la sesión anterior. Puede conservarlo como antecedente o volver a ejecutar con la configuración actual.")
    })

    contexto_replica <- shiny::reactiveVal(NULL)
    resultado <- shiny::eventReactive(input$ejecutar, {
      d <- datos(); shiny::req(d)
      cfg <- list(indicadores = input$indicadores, min_k = input$min_k, max_k = input$max_k,
                  estandarizar = input$estandarizar, semilla = 11223L)
      pares_pt <- ayllu_pares_parte_todo(cfg$indicadores, metadatos(), d)
      shiny::validate(shiny::need(!length(pares_pt), ayllu_mensaje_parte_todo(pares_pt, NULL,
        "Como indicadores use las dimensiones o el puntaje total, no ambos: si no, la misma información cuenta dos veces.")))
      r <- hatun_calcular_perfiles(d, cfg, validar = shiny::validate)
      contexto_replica(list(datos = as.data.frame(d[cfg$indicadores], check.names = FALSE),
                            fuente = archivo_fuente(), configuracion = cfg))
      r
    })

    shiny::observeEvent(input$guardar_base, {
      r <- resultado(); shiny::req(r)
      avisar_validacion(shiny::need(is.function(on_save_base), "Esta opción está disponible dentro de Allqu Ayllu."))
      d2 <- as.data.frame(r$base_original, check.names = FALSE)
      d2$Perfil_Hatun <- NA_integer_
      d2$Perfil_Hatun[r$idx_completos] <- as.integer(r$mejor$classification)
      probs <- r$mejor$z
      if (!is.null(probs)) {
        for (j in seq_len(ncol(probs))) {
          nm <- paste0("Prob_Perfil", j, "_Hatun")
          d2[[nm]] <- NA_real_
          d2[[nm]][r$idx_completos] <- probs[, j]
        }
      }
      nuevas <- data.frame(
        Variable = "Perfil_Hatun", Etiqueta = "Perfil Hatun", Rol = "Variable del estudio",
        Tipo_medicion = "Categórica nominal", Constructo = "", Dimension = "",
        Caracterizada = TRUE, Incluir = TRUE, Origen = "Hatun · Perfil", stringsAsFactors = FALSE
      )
      if (!is.null(probs)) {
        nuevas <- rbind(nuevas, data.frame(
          Variable = paste0("Prob_Perfil", seq_len(ncol(probs)), "_Hatun"),
          Etiqueta = paste0("Probabilidad perfil ", seq_len(ncol(probs)), " (Hatun)"),
          Rol = "Variable del estudio", Tipo_medicion = "Numérica continua",
          Constructo = "", Dimension = "", Caracterizada = TRUE, Incluir = TRUE,
          Origen = "Hatun · Probabilidad posterior", stringsAsFactors = FALSE
        ))
      }
      on_save_base(
        d2,
        paste0("Perfiles Hatun · ", r$mejor_k, " perfiles"),
        nuevas
      )
      shiny::showNotification("Base derivada guardada en Proyecto.", type = "message")
    })

    shiny::observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val)) {
        if (is.function(on_result)) on_result("perfiles", val)
        shiny::showNotification("Soluciones de perfiles calculadas correctamente.", type="message", duration=5)
      }
    }, ignoreInit = TRUE)

    output$razones <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      comp <- r$comparacion
      fila <- comp[comp$k == r$mejor_k, , drop = FALSE]
      otros_bic <- comp$BIC[comp$k != r$mejor_k]
      delta_bic <- if (length(otros_bic)) min(otros_bic, na.rm = TRUE) - fila$BIC else NA_real_
      ent <- fila$Entropia
      pct <- fila$Porcentaje_minimo
      nmin <- fila$Perfil_minimo
      prob_media <- mean(r$prob_max, na.rm = TRUE)
      prob_baja <- mean(r$prob_max < .70, na.rm = TRUE) * 100
      mejor_aic_k <- comp$k[which.min(comp$AIC)]
      acuerdo_aic <- identical(as.integer(mejor_aic_k), as.integer(r$mejor_k))
      frontera <- r$mejor_k %in% c(r$min_k, r$max_k)

      calidad_ent <- if (is.finite(ent) && ent >= .80) {
        "clasificación definida"
      } else if (is.finite(ent) && ent >= .60) {
        "clasificación moderadamente definida"
      } else {
        "clasificación que requiere cautela"
      }
      calidad_tamano <- if (is.finite(pct) && pct >= 5) {
        "sin perfiles por debajo del 5 % en la solución sugerida"
      } else {
        "con al menos un perfil menor al 5 %, por lo que conviene revisar su estabilidad"
      }

      shiny::tagList(
        shiny::h5(paste("Solución inicial sugerida:", r$mejor_k, "perfiles")),
        shiny::p(
          "Hatun la sugiere porque presenta el menor BIC entre las soluciones comparadas. ",
          "Los demás indicadores que ya calcula la suite se muestran como evidencia complementaria para que el investigador revise la propuesta."
        ),
        shiny::tags$ul(
          shiny::tags$li(shiny::strong("Criterio de selección: "), paste0("BIC = ", round(fila$BIC, 3), ", el menor de las soluciones evaluadas", if (is.finite(delta_bic)) paste0("; diferencia frente al siguiente BIC = ", round(delta_bic, 3)) else "", ".")),
          shiny::tags$li(shiny::strong("Modelo de covarianza retenido: "), fila$Modelo),
          shiny::tags$li(shiny::strong("Clasificación: "), paste0("entropía = ", round(ent, 3), " (", calidad_ent, ").")),
          shiny::tags$li(shiny::strong("Probabilidad posterior: "), paste0("media de la probabilidad asignada = ", round(prob_media, 3), "; ", round(prob_baja, 1), " % de los casos queda por debajo de .70.")),
          shiny::tags$li(shiny::strong("Tamaño del perfil menor: "), paste0(nmin, " casos (", round(pct, 1), " %), ", calidad_tamano, ".")),
          shiny::tags$li(shiny::strong("Otros criterios disponibles: "), paste0("AIC = ", round(fila$AIC, 3), "; ICL = ", round(fila$ICL, 3), ". El AIC ", if (acuerdo_aic) "coincide" else paste0("no coincide (favorece ", mejor_aic_k, " perfiles)"), " con la solución sugerida por BIC.")),
          shiny::tags$li(shiny::strong("Base del análisis: "), paste(length(r$vars), "indicadores continuos y", nrow(r$x), "casos completos", if (isTRUE(r$estandarizar)) "con indicadores estandarizados." else "en sus escalas originales.")),
          if (frontera) shiny::tags$li(shiny::strong("Revisión del rango: "), paste0("La solución sugerida está en el límite ", if (r$mejor_k == r$max_k) "superior" else "inferior", " del rango explorado. Conviene ampliar o revisar el rango antes de cerrar la decisión."))
        ),
        orientacion_caja(
          "Cómo decidir",
          "La sugerencia estadística es un punto de partida. Antes de retener la solución, compare ajuste, separación, tamaño de los perfiles y, sobre todo, si los perfiles tienen sentido teórico y son útiles para la pregunta de investigación.",
          "info"
        )
      )
    })

    output$supuestos <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      tab <- data.frame(
        Estado = c(estado_supuesto(nrow(r$x) >= 100, TRUE), estado_supuesto(length(r$vars) >= 2, TRUE), estado_supuesto(min(table(r$clase)) >= 20, FALSE), estado_supuesto(mean(r$prob_max, na.rm=TRUE) >= .80, FALSE), estado_supuesto(length(r$idx_completos) == nrow(r$base_original), FALSE)),
        Condición = c("Tamaño de muestra", "Número de indicadores", "Tamaño del perfil menor", "Probabilidades posteriores", "Casos completos"),
        Evidencia = c(paste(nrow(r$x), "casos"), paste(length(r$vars), "indicadores"), paste(min(table(r$clase)), "casos"), paste0("Probabilidad media = ", round(mean(r$prob_max, na.rm=TRUE), 3), "; entropía = ", round(r$comparacion$Entropia[r$comparacion$k == r$mejor_k], 3)), paste0(nrow(r$x), " de ", nrow(r$base_original), " casos utilizados")),
        `Valor esperado` = c("≥ 100 en esta versión inicial", "≥ 2", "Evitar perfiles muy pequeños", "Probabilidades altas y entropía cercana a 1 favorecen clasificación", "Revisar cuántos casos se excluyen por datos incompletos"),
        Interpretación = c("La solución dispone de una base mínima para exploración.", "Los perfiles se construyen con múltiples indicadores.", "Los perfiles pequeños pueden ser inestables o poco útiles.", "La clasificación debe evaluarse junto con el ajuste y el sentido teórico.", "El análisis utiliza casos completos en todos los indicadores seleccionados."),
        `Posible efecto` = c("Con muestras pequeñas, la solución puede cambiar con facilidad.", "Muy pocos indicadores limitan la diferenciación.", "Un perfil pequeño exige cautela.", "Una clasificación difusa limita el uso de la pertenencia asignada.", "La exclusión de muchos casos puede cambiar la composición de los perfiles."),
        check.names = FALSE
      )
      panel_supuestos(tab)
    })

    output$titulo_apa <- shiny::renderUI({ shiny::req(resultado()); titulo_apa_ui(1, "Comparación de soluciones de perfiles latentes") })
    output$tabla <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      tab <- r$comparacion
      tab[, c("logLik", "AIC", "BIC", "ICL", "Entropia", "Porcentaje_minimo")] <- lapply(tab[, c("logLik", "AIC", "BIC", "ICL", "Entropia", "Porcentaje_minimo")], round, 3)
      names(tab) <- c("Perfiles", "Modelo", "logLik", "AIC", "BIC", "ICL", "Entropía", "N perfil menor", "% perfil menor")
      tabla_apa_dt(tab)
    })

    output$interpretacion <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      ent <- r$comparacion$Entropia[r$comparacion$k == r$mejor_k]
      pct <- r$comparacion$Porcentaje_minimo[r$comparacion$k == r$mejor_k]
      shiny::tagList(
        orientacion_caja("Solución sugerida", paste("La solución de", r$mejor_k, "perfiles presenta el menor BIC entre las alternativas evaluadas."), "ok"),
        orientacion_caja("Calidad de clasificación", paste("Entropía =", round(ent, 3), "y probabilidad posterior media =", round(mean(r$prob_max, na.rm=TRUE), 3), ".", round(mean(r$prob_max < .70, na.rm=TRUE) * 100, 1), "% de los casos tiene una probabilidad máxima inferior a .70. Estos indicadores describen cuán definida es la clasificación, pero no determinan por sí solos la solución."), if (ent >= .80 && mean(r$prob_max, na.rm=TRUE) >= .80) "ok" else "alerta"),
        orientacion_caja("Perfil de menor tamaño", paste(round(pct, 1), "% de los casos. Revise si representa un patrón sustantivo y estable, no solo una partición estadística."), if (pct >= 5) "ok" else "error"),
        if (r$mejor_k == r$max_k) orientacion_caja("Revise el rango", "La solución sugerida coincide con el máximo de perfiles explorado. Antes de cerrar la decisión, conviene comprobar si ampliar el máximo cambia la tendencia del BIC.", "alerta"),
        orientacion_caja("Decisión final", "Compare ajuste, separación, tamaño, calidad de clasificación y utilidad teórica. Hatun propone una solución inicial, no reemplaza la decisión del investigador.", "info")
      )
    })

    output$clasificacion <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      tab <- r$resumen_clase
      tab$Porcentaje <- round(tab$Porcentaje, 1)
      tab$Prob_media_asignacion <- round(tab$Prob_media_asignacion, 3)
      tab$Incertidumbre_media <- round(tab$Incertidumbre_media, 3)
      names(tab) <- c("Perfil", "N", "%", "Probabilidad media de asignación", "Incertidumbre media")
      tabla_apa_dt(tab)
    })

    grafico_obj <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      hatun_figura_perfiles(r)
        })
    output$grafico <- shiny::renderPlot({ print(grafico_obj()) })

    grafico_bic_obj <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      hatun_bic_perfiles(r)
    })
    output$grafico_bic <- shiny::renderPlot({ print(grafico_bic_obj()) })
    output$bic_png <- shiny::downloadHandler(filename=function()paste0("Hatun_perfiles_BIC_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_bic_obj(), 8, 5.5))
    shiny::outputOptions(output,"bic_png",suspendWhenHidden=FALSE)
    output$comparacion_grafica_ui <- shiny::renderUI({
      shiny::tagList(shiny::h5("Cómo compiten las soluciones"), shiny::div(class="aq-plot-download",shiny::downloadButton(session$ns("bic_png"),"Descargar BIC PNG",class="btn btn-outline-primary btn-sm")), shiny::plotOutput(session$ns("grafico_bic"),height="320px"))
    })
    output$lectura_grafico <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      ent <- r$comparacion$Entropia[r$comparacion$k==r$mejor_k]
      pct <- r$comparacion$Porcentaje_minimo[r$comparacion$k==r$mejor_k]
      allqu_lectura_grafico_ui(
        "El primer gráfico compara las medias de los indicadores por perfil; el segundo muestra cómo cambia el BIC al comparar distintas cantidades de perfiles.",
        paste0("La solución seleccionada contiene ",r$mejor_k," perfiles, entropía = ",round(ent,3)," y el perfil menor reúne ",round(pct,1)," % de los casos."),
        "Revise separación, tamaño de perfiles, incertidumbre de clasificación, estabilidad y sentido teórico. Si el mejor número coincide con el máximo explorado, amplíe el rango antes de cerrar la decisión.",
        "Los perfiles son una solución de un modelo estadístico y no deben interpretarse automáticamente como tipos naturales de personas.",
        "comunicacion"
      )
    })

    output$metodo_referencias <- shiny::renderUI({
      shiny::req(resultado())
      allqu_metodo_referencias_ui(c("mclust"), "Los perfiles se estiman con modelos de mezclas gaussianas y selección basada en los criterios implementados por mclust.", paquetes=c("mclust"))
    })

    output$exportar_word <- shiny::downloadHandler(
      filename = function() paste0("Hatun_perfiles_", Sys.Date(), ".docx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_word_perfiles(file, r) }
    )
    output$exportar_excel <- shiny::downloadHandler(
      filename = function() paste0("Hatun_perfiles_", Sys.Date(), ".xlsx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_exportar_excel(r$comparacion, file, "Resultados") }
    )

    output$exportar_png <- shiny::downloadHandler(
      filename = function() paste0("Hatun_grafico_", Sys.Date(), ".png"),
      content = function(file) { allqu_guardar_png_r(file, grafico_obj(), 10, 6.2) }
    )

    codigo_r_hatun <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      vars <- paste(sprintf('"%s"', r$vars), collapse = ", ")
      transformacion <- if (isTRUE(r$estandarizar)) "x_modelo <- scale(indicadores)" else "x_modelo <- as.matrix(indicadores)"
      codigo <- paste0(
        "set.seed(11223L, kind = \"Mersenne-Twister\", normal.kind = \"Inversion\", sample.kind = \"Rejection\")\n",
        "indicadores <- datos[c(", vars, ")]\n",
        "indicadores <- indicadores[complete.cases(indicadores), , drop = FALSE]\n",
        transformacion, "\n\n",
        "ajustes <- lapply(", r$min_k, ":", r$max_k, ", function(k) {\n",
        "  bic <- mclust::mclustBIC(\n    x_modelo, G = k,\n    modelNames = c(\"EEI\", \"VVV\"),\n    verbose = FALSE\n  )\n",
        "  mclust::Mclust(x_modelo, x = bic, verbose = FALSE)\n",
        "})\n\n",
        "BIC <- vapply(ajustes, function(modelo) -modelo$bic, numeric(1))\n",
        "mejor_idx <- which.min(BIC)\n",
        "mejor_k <- ", r$min_k, ":", r$max_k, "[mejor_idx]\n",
        "modelo_final <- ajustes[[mejor_idx]]\n",
        "summary(modelo_final)"
      )
      list(codigo = codigo, decision = paste0("Se compararon soluciones de ", r$min_k, " a ", r$max_k, " perfiles y se seleccionó el menor BIC; estructuras de covarianza evaluadas: EEI y VVV."))
    })

    output$codigo <- shiny::renderUI({
      z <- codigo_r_hatun(); shiny::req(z)
      codigo_r_ui(z$codigo, z$decision)
    })
    datos_r_analisis <- shiny::reactive({
      r <- resultado(); shiny::req(r); as.data.frame(r$x,check.names=FALSE)
    })
    transformaciones_r <- shiny::reactive({ {r<-resultado(); c("Se exportan los mismos casos completos en los indicadores seleccionados.", paste0("Indicadores: ",paste(r$vars,collapse=", "),"."), paste0("Se comparan soluciones de ",r$min_k," a ",r$max_k," perfiles."), if(r$estandarizar) "Los indicadores se estandarizan dentro del script antes de Mclust." else "No se estandarizan los indicadores.", "Los perfiles son una representación estadística; no deben tratarse automáticamente como tipos naturales de personas.")} })
    output$datos_r_info <- shiny::renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.rds", content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.csv", content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
      r <- resultado(); ctx <- contexto_replica(); shiny::req(r, ctx)
      allqu_proyecto_reproducible(
        file, "Perfiles", "perfiles.R", ctx$datos, names(ctx$datos), nrow(ctx$datos),
        ctx$fuente, raiz_proyecto_r,
        list(configuracion = ctx$configuracion, estadisticos = hatun_referencia_perfiles(r)),
        c("R/perfiles_reproducible.R", "R/referencias_metodologicas.R"),
        c("ggplot2", "mclust", "tidyr", "officer", "flextable", "ragg", "withr"),
        utilidades = "apps/hatun/R/utilidades.R"
      )
    }
    shiny::observeEvent(resultado(), {
      shiny::req(resultado())
      allqu_anotar_receta_r(session, receta_reproduccion())
    })

    output$descargar_paquete_r <- shiny::downloadHandler(filename=function() paste0("Hatun_Perfiles_para_R_",Sys.Date(),".zip"), content = receta_reproduccion)

  })
}
