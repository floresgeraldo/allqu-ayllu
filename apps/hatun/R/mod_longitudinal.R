# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_longitudinal_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(
      fill = FALSE,
      class = "hero-card control-superior aq23-hatun-config",
      bslib::card_header(div(class = "titulo-control", "Analice cambios y trayectorias")),
      orientacion_caja("Formato esperado", "La versión inicial trabaja con una base larga: una fila por participante y momento.", "info"),
      hatun_guia_inicio_ui(
        c(
          "Indique qué variable identifica a cada participante.",
          "Seleccione la variable que representa el tiempo o momento.",
          "Seleccione el resultado que desea estudiar a lo largo del tiempo."
        ),
        shiny::tagList(
          shiny::p("Hatun utiliza la caracterización realizada en Allqucha para proponer inicialmente cómo tratar el tiempo."),
          shiny::tags$dl(
            shiny::tags$dt("Momentos diferenciados"), shiny::tags$dd("Conviene cuando interesa comparar T1, T2, T3 y T4 sin asumir que el cambio sigue una trayectoria lineal."),
            shiny::tags$dt("Trayectoria continua"), shiny::tags$dd("Conviene cuando interesa modelar cómo aumenta o disminuye el resultado conforme transcurre el tiempo.")
          ),
          shiny::div(class="hatun-ejemplo",
            shiny::strong("Ejemplo"),
            shiny::p("Si cada participante tiene una fila en T1, otra en T2 y así sucesivamente, ID identifica al participante, Momento representa el tiempo y Motivación puede ser el resultado.")
          )
        )
      ),
      hatun_aula_ui("longitudinal"),
      shiny::h5(class="hatun-config-titulo", "Configuración"),
      shiny::uiOutput(ns("banco_variables")),
      shiny::uiOutput(ns("controles_variables")),
      shiny::uiOutput(ns("modelo_previsto")),
      shiny::actionButton(ns("ejecutar"), "Construir y ejecutar trayectoria", class = "btn btn-primary boton-ejecutar")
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
        shiny::tags$details(class="mt-3",
          shiny::tags$summary(shiny::strong("Ver gráfico Q-Q de los residuos")),
          shiny::p(class="small text-muted", "El gráfico usa los residuos del modelo longitudinal estimado. Úselo junto con los indicadores numéricos; no decida la adecuación del modelo con una sola prueba."),
          shiny::div(class="aq-plot-download", shiny::downloadButton(ns("qq_png"), "Descargar Q-Q PNG", class="btn btn-outline-primary btn-sm")),
          shiny::plotOutput(ns("qq_residuos"), height="380px")
        )
      )),
      bslib::nav_panel("Tabla APA", shiny::uiOutput(ns("titulo_apa")), DT::DTOutput(ns("tabla")), hatun_botones_exportacion(ns)),
      bslib::nav_panel("Interpretación", shiny::uiOutput(ns("interpretacion"))),
      bslib::nav_panel("Método y referencias", shiny::uiOutput(ns("metodo_referencias"))),
      bslib::nav_panel("Gráficos y lectura", div(class = "aq-plot-panel",
        div(class="aq-plot-hint", strong("Lectura del gráfico"), span("Distinga las trayectorias individuales de la tendencia promedio y observe si el cambio es plausible para el diseño.")),
        shiny::div(class="aq-plot-download", shiny::downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        div(class = "panel-grafico", shiny::plotOutput(ns("grafico"), height = "100%")), shiny::uiOutput(ns("lectura_grafico")))),
        bslib::nav_panel("Reproducir en R", shiny::uiOutput(ns("datos_r_info")), shiny::div(class="aq-export-row", shiny::downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), shiny::downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), shiny::uiOutput(ns("codigo")))
      )
    )
  )
}

mod_longitudinal_server <- function(id, datos, metadatos = reactive(NULL), initial_state = shiny::reactive(NULL), on_result = NULL,
                                     archivo_fuente = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    mantener_outputs_hatun_activos(session, output, c('banco_variables', 'controles_variables', 'sugerencia_tiempo', 'control_pendiente', 'modelo_previsto', 'estado_configuracion', 'estado_restaurado', 'razones', 'supuestos', 'qq_residuos', 'tabla', 'interpretacion', 'metodo_referencias', 'grafico', 'lectura_grafico', 'codigo'))

    output$banco_variables <- shiny::renderUI({
      d <- datos()
      if (is.null(d)) return(shiny::div(class="alert alert-warning","No hay una base activa."))
      banco_variables_hatun_ui(d, metadatos(), c("identificadores","temporales","numericas","categoricas"))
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
      ids <- cat$identificadores
      tiempos <- cat$temporales
      resultados <- cat$numericas
      grupos <- setdiff(cat$categoricas, isolate(input$tiempo %||% ""))

      if (!length(ids) || !length(resultados)) {
        return(shiny::div(class="alert alert-warning",
          paste0("Para esta ruta Hatun necesita un identificador y un resultado cuantitativo. IDs disponibles: ",
                 length(ids), " · resultados: ", length(resultados), ".")))
      }
      if (!length(tiempos)) {
        tiempo_ui <- shiny::selectInput(session$ns("tiempo"),"2. Variable de tiempo o momento",
          choices=c("Seleccione"=""),
          selected="")
        aviso <- shiny::div(class="alert alert-warning",
          "No se detectó una variable temporal. Si su base es longitudinal, caracterice la variable de tiempo en Allqucha.")
      } else {
        tiempo_ui <- shiny::selectInput(session$ns("tiempo"),"2. Variable de tiempo o momento",
          choices=c("Seleccione"="",choices_hatun(tiempos, metadatos(), d)),
          selected=preservar_seleccion_hatun(isolate(input$tiempo),tiempos))
        aviso <- NULL
      }
      shiny::tagList(
        bslib::layout_columns(
          col_widths=c(4,4,4),
          shiny::selectInput(session$ns("id"),"1. Identificador del participante",
            choices=c("Seleccione"="",choices_hatun(ids, metadatos(), d)),
            selected=preservar_seleccion_hatun(isolate(input$id),ids)),
          tiempo_ui,
          shiny::selectInput(session$ns("resultado"),"3. Resultado continuo",
            choices=c("Seleccione"="",choices_hatun(resultados, metadatos(), d)),
            selected=preservar_seleccion_hatun(isolate(input$resultado),resultados))
        ),
        aviso,
        shiny::tags$details(
          class="hatun-opciones-avanzadas",
          shiny::tags$summary(shiny::strong("Opciones adicionales del modelo")),
          shiny::selectInput(session$ns("grupo"),"Grupo de comparación",
            choices=c("Ninguno"="",choices_hatun(grupos, metadatos(), d)),
            selected=preservar_seleccion_hatun(isolate(input$grupo),grupos)),
          shiny::radioButtons(session$ns("forma_tiempo"), "Cómo representar el tiempo",
            choices = c("Según caracterización de Allqucha"="auto", "Trayectoria continua"="continuo", "Momentos diferenciados"="momentos"),
            selected = isolate(input$forma_tiempo %||% "auto"), inline = TRUE),
          shiny::uiOutput(session$ns("sugerencia_tiempo")),
          shiny::uiOutput(session$ns("control_pendiente"))
        )
      )
    })

    output$sugerencia_tiempo <- shiny::renderUI({
      d <- datos(); shiny::req(d)
      v <- input$tiempo %||% ""
      if (!nzchar(v)) return(shiny::p(class="small text-muted", "Seleccione una variable temporal."))
      tipo <- tipo_hatun(v, metadatos(), d)
      sugerido <- if (tipo %in% c("Categórica nominal","Categórica dicotómica","Ordinal")) "momentos diferenciados" else "trayectoria continua"
      shiny::p(class="small text-muted", paste0("Allqucha la caracteriza como ", if(nzchar(tipo)) tipo else "sin tipo declarado", "; se sugiere ", sugerido, "."))
    })

    output$control_pendiente <- shiny::renderUI({
      forma <- input$forma_tiempo %||% "auto"
      v <- input$tiempo %||% ""
      d <- datos()
      tipo <- if (!is.null(d) && nzchar(v)) tipo_hatun(v, metadatos(), d) else ""
      continuo <- if (forma == "continuo") TRUE else if (forma == "momentos") FALSE else !tipo %in% c("Categórica nominal","Categórica dicotómica","Ordinal")
      if (!continuo) {
        return(shiny::div(class="form-text text-muted",
          shiny::strong("Cambio entre participantes: "),
          "la pendiente aleatoria se ofrece solo cuando el tiempo se modela como trayectoria continua."))
      }
      shiny::checkboxInput(session$ns("pendiente"),"Permitir que el cambio varíe entre participantes",
                           value=isTRUE(isolate(input$pendiente %||% TRUE)))
    })

    output$modelo_previsto <- shiny::renderUI({
      d <- datos()
      if (is.null(d)) return(NULL)
      id <- input$id %||% ""; tiempo <- input$tiempo %||% ""; y <- input$resultado %||% ""; grupo <- input$grupo %||% ""
      if (!nzchar(id) || !nzchar(tiempo) || !nzchar(y)) return(NULL)
      tipo <- tipo_hatun(tiempo, metadatos(), d)
      forma <- input$forma_tiempo %||% "auto"
      tiempo_num <- if (forma == "continuo") TRUE else if (forma == "momentos") FALSE else !tipo %in% c("Categórica nominal","Categórica dicotómica","Ordinal")
      fijo <- paste0("`", tiempo, "`")
      if (nzchar(grupo)) fijo <- paste0(fijo, " * `", grupo, "`")
      usa_pendiente <- isTRUE(input$pendiente) && tiempo_num
      aleatorio <- if (usa_pendiente) paste0("(1 + `", tiempo, "` | `", id, "`)") else paste0("(1 | `", id, "`)")
      formula_txt <- paste0("`", y, "` ~ ", fijo, " + ", aleatorio)
      shiny::div(class="alert alert-light",
        shiny::strong("Modelo que se ejecutará: "), "Modelo lineal mixto longitudinal.",
        shiny::tags$br(), shiny::span(class="small text-muted", if (tiempo_num) "El tiempo se tratará como trayectoria continua." else "El tiempo se tratará como momentos diferenciados."),
        shiny::tags$pre(formula_txt)
      )
    })

    output$estado_configuracion <- shiny::renderUI({
      if (is.null(datos())) return(shiny::div(class="alert alert-warning", "No hay una base activa. Prepare la base en Allqucha."))
      ok <- isTRUE(nzchar(input$id %||% "") && nzchar(input$tiempo %||% "") && nzchar(input$resultado %||% ""))
      if (ok) shiny::div(class="alert alert-success", "Configuración mínima completa. Puede ejecutar el modelo.")
      else shiny::div(class="alert alert-secondary", "Seleccione identificador, tiempo y resultado.")
    })

    output$estado_restaurado <- shiny::renderUI({
      st <- initial_state()
      if (is.null(st)) return(NULL)
      shiny::div(class="alert alert-info",
        shiny::strong("Resultado previo disponible en el proyecto. "),
        "Longitudinal fue guardado en la sesión anterior. Puede conservarlo como antecedente o volver a ejecutar con la configuración actual.")
    })

    contexto_replica <- shiny::reactiveVal(NULL)
    resultado <- shiny::eventReactive(input$ejecutar, {
      d <- datos(); shiny::req(d)
      cfg <- list(id = input$id %||% "", tiempo = input$tiempo %||% "",
                  resultado = input$resultado %||% "", grupo = input$grupo %||% "",
                  forma_tiempo = input$forma_tiempo %||% "auto", pendiente = input$pendiente,
                  tipo_tiempo = tipo_hatun(input$tiempo %||% "", metadatos(), d))
      r <- hatun_calcular_longitudinal(d, cfg, validar = shiny::validate)
      vars <- unique(c(cfg$id, cfg$tiempo, cfg$resultado, cfg$grupo))
      contexto_replica(list(datos = as.data.frame(d[vars[nzchar(vars)]], check.names = FALSE),
                            fuente = archivo_fuente(), configuracion = cfg))
      r
    })

    shiny::observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val)) {
        if (is.function(on_result)) on_result("longitudinal", val)
        shiny::showNotification("Modelo longitudinal calculado correctamente.", type="message", duration=5)
      }
    }, ignoreInit = TRUE)

    output$razones <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      shiny::tagList(shiny::h5("Trayectoria construida"), shiny::tags$pre(deparse(r$formula)), shiny::tags$ul(
        shiny::tags$li("Cada participante aporta varias observaciones."),
        shiny::tags$li(if (r$tiempo_num) "El tiempo se interpreta como una trayectoria numérica." else "El tiempo se interpreta como momentos diferenciados."),
        if (nzchar(input$grupo)) shiny::tags$li("La interacción tiempo × grupo evalúa si las trayectorias difieren.") else NULL,
        if (isTRUE(input$pendiente) && r$tiempo_num) shiny::tags$li("La velocidad de cambio puede variar entre participantes.") else NULL
      ))
    })

    output$supuestos <- DT::renderDT({
      r <- resultado(); shiny::req(r)
      res <- residuals(r$modelo); fit <- fitted(r$modelo); sk <- asimetria_hatun(res); ku <- curtosis_hatun(res)
      conv <- is.null(r$modelo@optinfo$conv$lme4$messages); sing <- lme4::isSingular(r$modelo)
      tab <- data.frame(
        Estado=c(estado_supuesto(conv,TRUE),estado_supuesto(!sing,TRUE),estado_supuesto(abs(sk)<=1),estado_supuesto(abs(ku)<=2)),
        Supuesto=c("Convergencia","Ajuste no singular","Simetría de residuos","Curtosis de residuos"),
        Evidencia=c(if(conv)"Sin mensajes" else paste(r$modelo@optinfo$conv$lme4$messages,collapse="; "),if(sing)"Modelo singular" else "Modelo no singular",paste0("Asimetría = ",round(sk,3)),paste0("Curtosis = ",round(ku,3))),
        `Valor esperado`=c("Sin mensajes","No singular","Entre -1 y 1 como referencia","Entre -2 y 2 como referencia"),
        Interpretación=c("El modelo pudo estimarse.","La variabilidad individual propuesta es estimable.","Los residuos no deberían mostrar asimetría marcada.","Las colas no deberían ser excesivamente pronunciadas."),
        `Posible efecto`=c("La falta de convergencia compromete el modelo.","La singularidad puede requerir simplificación.","Revise robustez si hay desviación fuerte.","Revise casos extremos si hay desviación fuerte."),check.names=FALSE)
      panel_supuestos(tab)
    })

    output$qq_residuos <- shiny::renderPlot({
      r <- resultado(); shiny::req(r)
      print(qq_residuos_hatun(stats::residuals(r$modelo), "Q-Q de residuos del modelo longitudinal"))
    })
    output$qq_png <- shiny::downloadHandler(filename=function() paste0("Hatun_longitudinal_QQ_",Sys.Date(),".png"), content=function(file){r<-resultado();shiny::req(r);allqu_guardar_png_r(file, hatun_qq_longitudinal(r), 8, 5.5)})
    shiny::outputOptions(output,"qq_png",suspendWhenHidden=FALSE)

    output$titulo_apa <- shiny::renderUI({ shiny::req(resultado()); titulo_apa_ui(1, paste("Modelo de cambio en", input$resultado)) })
    output$tabla <- DT::renderDT({
      r <- resultado(); shiny::req(r); tab <- r$tabla
      tab$B <- round(tab$B,3); tab$EE <- round(tab$EE,3); tab$gl <- round(tab$gl,1); tab$t <- round(tab$t,3); tab$p <- vapply(tab$p,p_apa_tabla,character(1)); tabla_apa_dt(tab)
    })

    output$interpretacion <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      filas <- r$tabla[r$tabla$Termino != "(Intercept)",,drop=FALSE]
      shiny::tagList(lapply(seq_len(nrow(filas)), function(i){z<-filas[i,]; orientacion_caja(z$Termino,paste0("B = ",round(z$B,3),", p ",p_apa(z$p),". ",if(z$p<.05)"Se observa evidencia de cambio o diferencia en la trayectoria asociada con este término." else "No se observa evidencia suficiente de cambio o diferencia asociada con este término."),if(z$p<.05)"ok" else "alerta")}), orientacion_caja("Orientación", "La forma temporal debe estar justificada. Una trayectoria lineal puede ser insuficiente si el cambio presenta curvatura o etapas.", "info"))
    })

    grafico_obj <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      hatun_figura_longitudinal(r, list(id = r$id_var, tiempo = r$tiempo_var,
                                        resultado = r$resultado_var, grupo = r$grupo_var))
        })
    output$grafico <- shiny::renderPlot({ print(grafico_obj()) })

    output$lectura_grafico <- shiny::renderUI({
      r <- resultado(); shiny::req(r)
      n_id <- length(unique(r$base[[r$id_var]]))
      allqu_lectura_grafico_ui(
        "Las líneas claras muestran trayectorias individuales y la línea destacada resume el patrón medio a través del tiempo.",
        paste0("Se representan ", n_id, " unidades con mediciones repetidas. ", if(nzchar(r$grupo_var)) "Compare si las trayectorias medias difieren entre grupos y contraste esa lectura con la interacción tiempo × grupo." else "Compare el patrón medio con la variabilidad entre trayectorias individuales."),
        "Revise no linealidad, participantes con patrones discordantes, concentración de datos en ciertos momentos y el tratamiento de tiempo continuo frente a momentos diferenciados.",
        "Una trayectoria media ascendente o descendente no demuestra por sí sola que el tiempo o una intervención sea la causa del cambio.",
        "comunicacion"
      )
    })

    output$metodo_referencias <- shiny::renderUI({
      shiny::req(resultado())
      allqu_metodo_referencias_ui(c("mixed_lme4","lmertest"), "La trayectoria longitudinal se estima como un modelo lineal mixto, respetando la dependencia de observaciones repetidas dentro de participante.", paquetes=c("lme4","lmerTest"))
    })

    output$exportar_word <- shiny::downloadHandler(
      filename = function() paste0("Hatun_longitudinal_", Sys.Date(), ".docx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_word_longitudinal(file, r) }
    )
    output$exportar_excel <- shiny::downloadHandler(
      filename = function() paste0("Hatun_longitudinal_", Sys.Date(), ".xlsx"),
      content = function(file) { r <- resultado(); shiny::req(r); hatun_exportar_excel(r$tabla, file, "Resultados") }
    )

    output$exportar_png <- shiny::downloadHandler(
      filename = function() paste0("Hatun_grafico_", Sys.Date(), ".png"),
      content = function(file) { allqu_guardar_png_r(file, grafico_obj(), 10, 6.2) }
    )

    codigo_r_hatun <- shiny::reactive({
      r <- resultado(); shiny::req(r)
      vars <- unique(c(r$resultado_var, r$tiempo_var, r$id_var, if (nzchar(r$grupo_var)) r$grupo_var else NULL))
      codigo <- paste0(
        "variables <- c(", paste(sprintf('"%s"', vars), collapse = ", "), ")\n",
        "base_modelo <- datos[variables]\n",
        "base_modelo <- base_modelo[complete.cases(base_modelo), , drop = FALSE]\n",
        "base_modelo[[\"", r$id_var, "\"]] <- factor(base_modelo[[\"", r$id_var, "\"]])\n",
        if (identical(r$transformacion_tiempo, "fecha_a_transcurrido")) paste0("base_modelo[[\"", r$tiempo_var, "\"]] <- as.numeric(base_modelo[[\"", r$tiempo_var, "\"]] - min(base_modelo[[\"", r$tiempo_var, "\"]], na.rm = TRUE))\n") else "",
        if (identical(r$transformacion_tiempo, "texto_a_numerico")) paste0("base_modelo[[\"", r$tiempo_var, "\"]] <- as.numeric(as.character(base_modelo[[\"", r$tiempo_var, "\"]]))\n") else "",
        if (!r$tiempo_num) paste0("base_modelo[[\"", r$tiempo_var, "\"]] <- factor(base_modelo[[\"", r$tiempo_var, "\"]])\n") else "",
        if (nzchar(r$grupo_var)) paste0("base_modelo[[\"", r$grupo_var, "\"]] <- factor(base_modelo[[\"", r$grupo_var, "\"]])\n") else "",
        "\nmodelo <- lmerTest::lmer(\n  ", paste(deparse(r$formula), collapse = "\n  "),
        ",\n  data = base_modelo,\n  REML = TRUE,\n  control = lme4::lmerControl(optimizer = \"bobyqa\")\n)\nsummary(modelo)"
      )
      list(codigo = codigo, decision = if (r$tiempo_num) "El tiempo fue modelado como variable numérica." else "El tiempo fue modelado como momentos categóricos.")
    })

    output$codigo <- shiny::renderUI({
      z <- codigo_r_hatun(); shiny::req(z)
      codigo_r_ui(z$codigo, z$decision)
    })
    datos_r_analisis <- shiny::reactive({
      r <- resultado(); shiny::req(r); as.data.frame(r$base,check.names=FALSE)
    })
    transformaciones_r <- shiny::reactive({ {r<-resultado(); c("Se exporta la estructura longitudinal exacta utilizada por el modelo.", paste0("ID: ",r$id_var,"; tiempo: ",r$tiempo_var,"; resultado: ",r$resultado_var,"."), if(r$tiempo_num) "El tiempo fue modelado como continuo." else "El tiempo fue modelado como momentos categóricos.", paste0("Fórmula: ",paste(deparse(r$formula),collapse=" "),"."))} })
    output$datos_r_info <- shiny::renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.rds", content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- shiny::downloadHandler(filename=function() "datos_analisis_hatun.csv", content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
      r <- resultado(); ctx <- contexto_replica(); shiny::req(r, ctx)
      allqu_proyecto_reproducible(
        file, "Longitudinal", "longitudinal.R", ctx$datos, names(ctx$datos), nrow(ctx$datos),
        ctx$fuente, raiz_proyecto_r,
        list(configuracion = ctx$configuracion, estadisticos = hatun_referencia_longitudinal(r)),
        c("R/longitudinal_reproducible.R", "R/referencias_metodologicas.R"),
        c("ggplot2", "lme4", "lmerTest", "officer", "flextable", "ragg"),
        utilidades = "apps/hatun/R/utilidades.R"
      )
    }
    shiny::observeEvent(resultado(), {
      shiny::req(resultado())
      allqu_anotar_receta_r(session, receta_reproduccion())
    })

    output$descargar_paquete_r <- shiny::downloadHandler(filename=function() paste0("Hatun_Longitudinal_para_R_",Sys.Date(),".zip"), content = receta_reproduccion)

  })
}
