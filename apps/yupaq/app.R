# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
library(shiny)
library(bslib)
library(readxl)
library(vroom)
library(haven)
library(DT)

options(shiny.maxRequestSize = 100 * 1024^2)
source("../../R/contrato_allqu_ayllu.R")
source("../../R/puente_r.R")
source("../../R/version.R")
source("../../R/preparacion_reproducible.R")
source("../../R/lectura_allqucha.R")
source("../../R/yupaq_reproducible.R")
raiz_proyecto_r <- normalizePath("../..", mustWork = TRUE)
source("../../R/referencias_metodologicas.R")
source("R/utilidades.R")

# Código legado de interfaz independiente retirado antes de v1.0.29: Yupaq opera como módulo de la suite.

# ==========================================================
# v1.0.0. Yupaq integrado como módulo Shiny real
# ==========================================================
# Capa contextual de investigación de aula. No modifica cálculo ni criterios.
yupaq_aula_ui <- function(procedimiento) {
  casos <- list(
    afe=list(caso="Adaptó o construyó un cuestionario para explorar estrategias de aprendizaje, participación u otra característica de sus estudiantes.", pregunta="¿Cómo parecen agruparse los ítems en estos datos?", base="Ítems del instrumento correctamente codificados y una muestra informativa para estudiar su estructura.", aporta="Explora una estructura factorial posible mediante adecuación, número de factores, cargas y comunalidades.", limite="KMO, Bartlett o una solución interpretable no validan por sí solos el instrumento ni demuestran que esa estructura sea universal.", crecer="Contraste la estructura en otra muestra y, si existe un modelo previo, evalúelo con AFC."),
    afc=list(caso="Dispone de una estructura teórica o publicada y quiere examinar si resulta compatible con los datos de sus estudiantes.", pregunta="¿Los datos son compatibles con la estructura factorial especificada?", base="Mapa previo de dimensiones e ítems, tipo de medición correctamente registrado y datos adecuados al estimador.", aporta="Integra ajuste global y cargas para evaluar la compatibilidad entre modelo y datos.", limite="Un punto de corte favorable no certifica validez; modificar el modelo solo para mejorar índices puede debilitar su fundamento teórico.", crecer="Replicar en otra muestra, reunir otras evidencias de validez y estudiar invariancia cuando se comparen grupos."),
    confiabilidad=list(caso="Quiere examinar la consistencia de los puntajes de una escala antes de utilizarlos para describir o analizar a sus estudiantes.", pregunta="¿Qué evidencia de consistencia ofrecen los ítems de esta dimensión o escala?", base="Ítems de una puntuación con estructura y clave de corrección definidas.", aporta="Alfa, omega y diagnóstico por ítem aportan evidencia sobre consistencia de los puntajes.", limite="Un alfa u omega elevado no demuestra por sí solo unidimensionalidad ni validez, y un ítem señalado no debe eliminarse automáticamente.", crecer="Revise estructura factorial, contenido, otras fuentes de validez y replique la evidencia en nuevas aplicaciones."),
    validez=list(caso="Después de un AFC, quiere reunir evidencias sobre convergencia y diferenciación de las dimensiones de un instrumento usado en su contexto educativo.", pregunta="¿Las cargas y relaciones entre factores ofrecen evidencia compatible con convergencia y discriminación?", base="Un AFC previamente estimado y una estructura teórica que justifique las dimensiones.", aporta="AVE, confiabilidad compuesta y comparaciones entre factores aportan piezas de evidencia.", limite="Ningún criterio aislado certifica la validez de la interpretación de los puntajes.", crecer="Integre contenido, estructura, relación con otras variables, consecuencias de uso y nuevas muestras."),
    invariancia=list(caso="Quiere comparar puntajes entre, por ejemplo, grados, turnos o grupos y necesita saber si la medición funciona de manera suficientemente comparable.", pregunta="¿La estructura de medición mantiene parámetros comparables entre los grupos evaluados?", base="Mismo instrumento aplicado a grupos bien definidos, con tamaños y categorías suficientes para la secuencia de modelos.", aporta="Compara niveles progresivos de invariancia mediante modelos anidados e índices de ajuste.", limite="Los cambios en CFI/RMSEA son evidencia práctica, no un veredicto automático; sin invariancia suficiente ciertas comparaciones pueden ser difíciles de sostener.", crecer="Revise fuentes de no invariancia, replique en nuevas muestras y justifique qué comparaciones son defendibles.")
  )
  z <- casos[[procedimiento]]
  if (is.null(z)) return(NULL)
  tags$details(class="aula-ayuda-plegable", tags$summary(strong("Ver un ejemplo de investigación de aula")),
    div(class="aula-ayuda-contenido",
      p(strong("Un caso posible. "),z$caso), p(strong("La pregunta. "),z$pregunta),
      p(strong("Qué necesitaría en mi base. "),z$base), p(strong("Qué podría averiguar. "),z$aporta),
      p(strong("Qué no podría afirmar. "),z$limite), p(strong("¿Cómo podría crecer este estudio? "),z$crecer),
      p(class="small text-muted","Puede fortalecer el diseño y las evidencias sin que aprender R sea obligatorio; si desea autonomía de programación, “Reproducir en R” ofrece un camino paralelo.")
    ))
}


yupaq_marco_psicometrico_ui <- function() {
  # v1.2.0: plegado; el resumen queda visible en una línea.
  tags$details(
    class="marco-psicometrico-yupaq suite-plegable",
    tags$summary(strong("Antes de interpretar: "), "Yupaq organiza evidencias estadísticas; no convierte por sí solo un cuestionario en un instrumento validado."),
    div(class="advertencia-recomendacion",
      strong("Puerta metodológica previa."),
      p("Antes de interpretar AFE, AFC, confiabilidad, validez convergente/discriminante o invariancia, debe existir un proceso instrumental defendible: un instrumento previamente desarrollado por un equipo con experiencia pertinente, una adaptación que haya seguido y documentado sus etapas, o un desarrollo propio sustentado por conocimiento especializado y revisión de contenido."),
      p("La revisión de contenido por personas expertas con conocimiento teórico y experiencia investigadora, y en las adaptaciones la equivalencia lingüística y cultural, preceden y orientan los análisis estadísticos de estructura interna.")
    ),
    tags$ul(
      tags$li("Si utiliza un instrumento previamente desarrollado, documente su fundamento teórico, quién lo desarrolló, la experiencia del equipo y las evidencias disponibles para poblaciones y contextos comparables."),
      tags$li("Si está adaptando o traduciendo un instrumento, documente el proceso de adaptación lingüística y cultural, la revisión por personas expertas, el pilotaje o estudio de procesos de respuesta cuando corresponda y las nuevas evidencias en la población objetivo."),
      tags$li("Si el instrumento es de desarrollo propio, la experiencia en el constructo, la definición del contenido y la revisión experta deben preceder e informar los análisis estadísticos."),
      tags$li("AFE, AFC, confiabilidad, convergencia, discriminación e invariancia son piezas de una argumentación de validez y confiabilidad; ninguna sustituye las etapas anteriores ni decide por sí sola la calidad del instrumento.")
    ),
    p(class="small text-muted","Revise Antecedentes antes de interpretar los resultados actuales. Yupaq ayuda a documentar evidencia; la responsabilidad sobre el proceso de desarrollo, adaptación y uso corresponde al equipo investigador.")
  )
}



yupaq_ui <- function(id) {
  ns <- NS(id)
  page_sidebar(
  fillable = FALSE,
  title = div(
    class = "cabecera-yupaq",
    div(class = "marca-yupaq", tags$span("Yupaq Allqu"), tags$small("Evidencias de validez y confiabilidad")),
    actionButton(ns("abrir_menu"), "☰ Recorrido", class = "btn boton-menu")
  ),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#234F73"),
  sidebar = NULL,

  tags$head(tags$link(rel="stylesheet", type="text/css", href="estilos.css")),

  div(
    class = "suite-route-tabs suite-main-tabs yupaq-route-tabs",
    navset_pill(
      id = ns("seccion"),
      selected = "como_usar",
      nav_panel("Cómo usar", value = "como_usar"),
      nav_panel("Antecedentes", value = "antecedentes"),
      nav_panel("Diagnóstico", value = "diagnostico_previo"),
      nav_panel("Estudio actual", value = "estudio_actual"),
      nav_panel("Estructura", value = "estructura"),
      nav_panel("Confiabilidad", value = "confiabilidad"),
      nav_panel("Convergente / discriminante", value = "validez_cd"),
      nav_panel("Invariancia", value = "invariancia"),
      nav_panel("Integración", value = "integracion"),
      nav_panel("Ficha", value = "ficha")
    )
  ),


  conditionalPanel("input.seccion === 'como_usar'", ns = ns,
    div(
      class="barra-contextual como-usar-cabecera",
      h2("Cómo usar Yupaq Allqu"),
      p("Yupaq Allqu utiliza la base preparada por Allqucha y organiza la evaluación psicométrica en pantallas independientes.")
    ),
    card(class="card-seccion tarjeta-destacada como-usar-card",
      card_header("Antes de comenzar"),
      yupaq_marco_psicometrico_ui(),
      tags$ol(
        tags$li("Identifique si trabaja con un instrumento previamente desarrollado, una adaptación/traducción o un instrumento de desarrollo propio."),
        tags$li("Documente la experiencia y el sustento del equipo desarrollador o, en una adaptación, las etapas lingüísticas, culturales, de contenido y pilotaje pertinentes antes de interpretar AFE/AFC como si fueran el inicio del proceso."),
        tags$li("Registre las evidencias psicométricas disponibles y distinga entre contenido, estructura interna, relaciones con otras variables y confiabilidad."),
        tags$li("Revise la estructura interna y la confiabilidad de acuerdo con el propósito del estudio."),
        tags$li("No utilice los análisis para justificar cambios improvisados de ítems o dimensiones.")
      ),
      p(class="text-muted", "Use el menú de la izquierda para moverse entre las pantallas de Yupaq Allqu.")
    )
  ),
  conditionalPanel("input.seccion === 'antecedentes'", ns = ns,
    div(class="barra-contextual", h2("Antecedentes psicométricos del instrumento"), p("Esta fase es obligatoria tanto para estudios instrumentales como para estudios sustantivos.")),
    card(class="card-seccion tarjeta-destacada",
      card_header("Identifique el origen del instrumento"),
      radioButtons(ns("origen"), NULL,
        choices=c(
          "Instrumento previamente desarrollado con antecedentes psicométricos"="validado",
          "Instrumento en adaptación o traducción"="adaptacion",
          "Instrumento de desarrollo propio"="propio"
        ),
        selected="validado", inline=TRUE),
      conditionalPanel("input.origen === 'adaptacion'", ns = ns,
        div(class="advertencia-recomendacion",
          h4("Adaptación: el análisis estadístico no es el primer paso"),
          p("Una adaptación no consiste únicamente en traducir ítems y ejecutar AFE o AFC. Documente las decisiones lingüísticas y culturales, la revisión del contenido por personas con experiencia pertinente y las pruebas previas necesarias para la población objetivo.")),
        checkboxInput(ns("adapt_fuente"), "Se identificó la versión fuente, su sustento teórico y las condiciones de uso", FALSE),
        checkboxInput(ns("adapt_linguistica"), "Se documentó la traducción/adaptación lingüística y cultural según el contexto", FALSE),
        checkboxInput(ns("adapt_expertos"), "Personas expertas revisaron contenido, pertinencia y equivalencia de los ítems", FALSE),
        checkboxInput(ns("adapt_piloto"), "Se realizó pilotaje o revisión de procesos de respuesta cuando correspondía", FALSE),
        checkboxInput(ns("adapt_plan"), "Se planificó reunir nuevas evidencias psicométricas en la población objetivo", FALSE),
        uiOutput(ns("estado_adaptacion_ui"))
      ),
      conditionalPanel("input.origen === 'propio'", ns = ns,
        div(class="advertencia-fuerte",
          h4("Desarrollo propio: revisión de madurez"),
          p("La construcción de un instrumento exige especialización en el constructo. El tiempo de lectura, por sí solo, no sustituye la formación ni la experiencia profesional o investigadora.")),
        layout_columns(
          numericInput(ns("anos_constructo"), "Años trabajando el constructo", 0, min=0, step=.5),
          numericInput(ns("fuentes_especializadas"), "Fuentes especializadas revisadas", 0, min=0, step=1),
          col_widths=c(6,6)
        ),
        checkboxInput(ns("formacion_especializada"), "Formación especializada en el área del constructo", FALSE),
        checkboxInput(ns("publicaciones_constructo"), "Publicaciones arbitradas sobre el constructo", FALSE),
        checkboxInput(ns("proyectos_constructo"), "Participación en proyectos de investigación sobre el constructo", FALSE),
        checkboxInput(ns("experiencia_profesional"), "Experiencia profesional directamente vinculada al constructo", FALSE),
        checkboxInput(ns("especialista_equipo"), "Participación activa de un especialista reconocido en el equipo", FALSE),
        checkboxInput(ns("revision_instrumentos"), "Revisión de instrumentos previos sobre el mismo constructo", FALSE),
        checkboxInput(ns("solo_interes"), "Mi principal antecedente es el interés personal por el tema", FALSE),
        uiOutput(ns("riesgo_desarrollo_ui"))
      )
    ),

    card(class="card-seccion",
      card_header("Agregar estudio psicométrico previo"),
      p(class="text-muted", "Registre principalmente casillas y valores numéricos. Los campos vacíos se interpretan como información no registrada, no como evidencia ausente."),
      layout_columns(
        textInput(ns("cita"), "Citación parentética", placeholder="(Flores, 2024)"),
        selectInput(ns("pais"), "País", choices=c("Perú","Argentina","Bolivia","Chile","Colombia","Ecuador","España","México","Otro")),
        numericInput(ns("n_prev"), "Tamaño muestral", NA, min=1),
        col_widths=c(5,4,3)
      ),
      h5("Evidencias reportadas"),
      checkboxGroupInput(ns("evidencias_prev"), NULL,
        choices=c("Contenido"="contenido","AFE"="afe","AFC"="afc","Confiabilidad"="confiabilidad","Convergente"="convergente","Discriminante"="discriminante","Criterio"="criterio","Invariancia"="invariancia"), inline=TRUE),
      conditionalPanel("input.evidencias_prev && input.evidencias_prev.indexOf('contenido') >= 0", ns = ns,
        h6("Contenido"),
        layout_columns(
          numericInput(ns("jueces_n"), "Número de jueces", NA, min=1),
          numericInput(ns("aiken_min"), "V de Aiken mínima", NA, min=0, max=1, step=.01),
          numericInput(ns("ivc"), "IVC", NA, min=0, max=1, step=.01),
          col_widths=c(4,4,4)
        ),
        radioButtons(ns("describe_jueces"), "¿El estudio describe quiénes fueron los jueces?", choices=c("Sí"="si","No"="no"), inline=TRUE),
        conditionalPanel("input.describe_jueces === 'si'", ns = ns,
          checkboxGroupInput(ns("perfil_jueces"), "Características reportadas", choices=c("Especialistas en el constructo"="constructo","Psicometría"="psicometria","Metodología"="metodologia","Población objetivo"="poblacion","Profesionales del área"="profesionales"), inline=TRUE)
        )
      ),
      conditionalPanel("input.evidencias_prev && input.evidencias_prev.indexOf('afe') >= 0", ns = ns,
        h6("AFE"), layout_columns(
          numericInput(ns("kmo"), "KMO", NA, min=0,max=1,step=.01),
          numericInput(ns("bartlett_p"), "Bartlett p", NA, min=0,max=1,step=.001),
          numericInput(ns("factores_prev"), "Factores", NA, min=1,step=1),
          numericInput(ns("varianza_prev"), "Varianza explicada (%)", NA, min=0,max=100,step=.1),
          numericInput(ns("carga_min_prev"), "Carga mínima", NA, min=-1,max=1,step=.01),
          numericInput(ns("comunalidad_min"), "Comunalidad mínima", NA, min=0,max=1,step=.01),
          col_widths=c(2,2,2,2,2,2)
        )
      ),
      conditionalPanel("input.evidencias_prev && input.evidencias_prev.indexOf('afc') >= 0", ns = ns,
        h6("AFC"), layout_columns(
          numericInput(ns("cfi"), "CFI", NA, min=0,max=1,step=.001),
          numericInput(ns("tli"), "TLI", NA, min=0,max=1,step=.001),
          numericInput(ns("rmsea"), "RMSEA", NA, min=0,max=1,step=.001),
          numericInput(ns("rmsea_lo"), "RMSEA IC inferior", NA, min=0,max=1,step=.001),
          numericInput(ns("rmsea_hi"), "RMSEA IC superior", NA, min=0,max=1,step=.001),
          numericInput(ns("srmr"), "SRMR", NA, min=0,max=1,step=.001),
          col_widths=c(2,2,2,2,2,2)
        ),
        layout_columns(
          numericInput(ns("chisq"), "χ²", NA, min=0), numericInput(ns("df"), "gl", NA, min=1),
          numericInput(ns("aic"), "AIC", NA), numericInput(ns("bic"), "BIC", NA), col_widths=c(3,3,3,3)
        )
      ),
      conditionalPanel("input.evidencias_prev && input.evidencias_prev.indexOf('confiabilidad') >= 0", ns = ns,
        h6("Confiabilidad"), layout_columns(
          numericInput(ns("alpha_prev"), "α", NA, min=-1,max=1,step=.001),
          numericInput(ns("omega_prev"), "ω", NA, min=0,max=1,step=.001),
          numericInput(ns("icc_prev"), "ICC", NA, min=-1,max=1,step=.001),
          numericInput(ns("retest_prev"), "Test-retest", NA, min=-1,max=1,step=.001),
          col_widths=c(3,3,3,3)
        )
      ),
      conditionalPanel("input.evidencias_prev && (input.evidencias_prev.indexOf('convergente') >= 0 || input.evidencias_prev.indexOf('discriminante') >= 0 || input.evidencias_prev.indexOf('criterio') >= 0)", ns = ns,
        h6("Relaciones con otras variables"), layout_columns(
          numericInput(ns("r_convergente"), "Convergente r / indicador", NA, min=-1,max=1,step=.001),
          numericInput(ns("r_discriminante"), "Discriminante r / indicador", NA, min=-1,max=1,step=.001),
          numericInput(ns("r_criterio"), "Criterio r / indicador", NA, min=-1,max=1,step=.001),
          col_widths=c(4,4,4)
        )
      ),
      conditionalPanel("input.evidencias_prev && input.evidencias_prev.indexOf('invariancia') >= 0", ns = ns,
        h6("Invariancia"), layout_columns(
          selectInput(ns("nivel_invar"), "Nivel máximo reportado", choices=c("Configural","Métrica","Escalar","Estricta")),
          numericInput(ns("dcfi"), "ΔCFI", NA, step=.001), numericInput(ns("drmsea"), "ΔRMSEA", NA, step=.001), col_widths=c(4,4,4)
        )
      ),
      actionButton(ns("agregar_estudio"), "Agregar antecedente", class="btn-primary")
    ),
    card(class="card-seccion", card_header("Antecedentes registrados"), DTOutput(ns("tabla_antecedentes"))),
    tags$details(class="ayuda-plegable", tags$summary("ⓘ Asistencia opcional mediante IA"),
      div(class="ayuda-contenido",
        p("Puede utilizar una IA para clasificar y segmentar la información reportada en la descripción del instrumento. La verificación manual de contraste corresponde al investigador."),
        textAreaInput(ns("prompt_ia"), "Prompt sugerido", value=prompt_ia_yupaq, rows=12),
        downloadButton(ns("descargar_prompt"), "Descargar prompt")
      )
    )
  ),

  conditionalPanel("input.seccion === 'diagnostico_previo'", ns = ns,
    div(class="barra-contextual", h2("Diagnóstico de antecedentes"), p("Yupaq integra las evidencias previas antes de solicitar la base de datos.")),
    uiOutput(ns("semaforo_prev_ui")),
    card(class="card-seccion",
      card_header("Principio de integración"),
      div(class="mensaje-principio", strong("La validez no se establece con una única prueba."),
        p("Para operar con mayor tranquilidad deben reunirse todas o la mayoría de las fuentes de evidencia pertinentes al uso previsto. Un resultado favorable aislado no demuestra validez.")),
      uiOutput(ns("matriz_evidencias_prev"))
    )
  ),

  conditionalPanel("input.seccion === 'estudio_actual'", ns = ns,
    div(class="barra-contextual", h2("Estudio actual"), p("La base se carga después de revisar los antecedentes psicométricos.")),
    card(class="card-seccion",
      card_header("Propósito del estudio"),
      radioButtons(ns("proposito"), NULL, choices=c("Estudio instrumental"="instrumental","Estudio sustantivo"="sustantivo"), selected="instrumental", inline=TRUE),
      conditionalPanel("input.proposito === 'sustantivo'", ns = ns,
        div(class="advertencia-recomendacion",
          h4("Ruta recomendada"),
          p("Los análisis psicométricos de Yupaq están diseñados principalmente para estudios instrumentales. Si el instrumento ya cuenta con evidencias suficientes para el mismo idioma, país, rango etario y contexto, se recomienda conservar la versión validada y continuar en Allqucha para preparar la base y construir los puntajes."),
          p(strong("Después, utilice Allqu o Hatun Allqu según la pregunta sustantiva de investigación."))
        )
      ),
      checkboxInput(ns("mismo_contexto"), "El instrumento ya fue validado para el mismo idioma, país, población/rango etario y contexto de aplicación", FALSE),
      conditionalPanel("input.mismo_contexto === true", ns = ns,
        div(class="advertencia-fuerte",
          h4("⚠ Preserve la versión validada"),
          p("La modificación de un ítem puede descalibrar el instrumento. Las evidencias publicadas corresponden a la versión original y no necesariamente se mantienen después de modificar contenido, opciones de respuesta, dimensiones o puntuación."),
          p("Si es posible, consulte con los autores originales acerca de la modificabilidad de la prueba. Una mejora en α, ω, CFI, TLI o RMSEA no implica necesariamente una mejora del instrumento."))
      )
    ),
    if (isTRUE(getOption("allqu.integrated")))
      card(class="card-seccion", card_header("Base recibida de Allqucha"), p(class="text-muted", "Yupaq no vuelve a cargar ni reclasificar la base. Usa los datos, tipos de medición y estructura registrados en Allqucha."), uiOutput(ns("resumen_base")))
    else layout_columns(
      card(class="card-seccion", card_header("Importar base"), fileInput(ns("archivo"), "Base de datos", accept=c(".xlsx",".xls",".csv",".txt",".tsv",".sav",".zsav",".por",".dta")), uiOutput(ns("resumen_base"))),
      card(class="card-seccion", card_header("Importar proyecto Allqucha"), fileInput(ns("proyecto_allqu"), "Proyecto .allqu", accept=c(".allqu",".rds")), uiOutput(ns("resumen_proyecto"))), col_widths=c(6,6)
    ),
    card(class="card-seccion", card_header("Vista previa de la base"), DTOutput(ns("vista_base")))
  ),

  conditionalPanel("input.seccion === 'estructura'", ns = ns,
    yupaq_marco_psicometrico_ui(),
    div(class="barra-contextual", h2("Estructura interna"), p("AFE y AFC se ofrecen para estudios instrumentales o cuando exista una justificación metodológica suficiente.")),
    uiOutput(ns("advertencia_proposito_psico")),
    card(class="card-seccion",
      card_header(if (isTRUE(getOption("allqu.integrated"))) "Estructura recibida de Allqucha" else "Mapa teórico de dimensiones"),
      if (!isTRUE(getOption("allqu.integrated"))) tagList(layout_columns(textInput(ns("nombre_dimension"), "Dimensión", placeholder="Ej.: Vigor"), selectizeInput(ns("items_dimension"), "Ítems", choices=NULL, multiple=TRUE), col_widths=c(4,8)), actionButton(ns("agregar_dimension"), "Agregar dimensión", class="btn-primary")),
      if (isTRUE(getOption("allqu.integrated"))) p(class="text-muted", "La estructura es de solo lectura. Si necesita corregirla, hágalo en Allqucha."),
      uiOutput(ns("banco_variables_yupaq")),
      selectInput(ns("constructo_yupaq"), "Instrumento o constructo", choices=c("Seleccione"="")),
      uiOutput(ns("ruta_yupaq")), DTOutput(ns("tabla_mapa"))
    ),
    div(class="aq-macro-tabs yupaq-estructura-macro",
      navset_card_tab(
      nav_panel("AFE",
        card(class="card-seccion", card_header("Análisis factorial exploratorio"),
          tags$details(class="suite-bridge-note suite-plegable",
            tags$summary("Para comenzar"),
            tags$ol(
              tags$li("Seleccione los ítems cuyo agrupamiento desea explorar."),
              tags$li("Use el análisis paralelo como una evidencia para considerar cuántos factores examinar."),
              tags$li("Revise después adecuación, cargas y comunalidades junto con la teoría; ninguna cifra aislada valida el instrumento.")),
            tags$details(class="ayuda-plegable", tags$summary("Ver ejemplo y explicación"),
              div(class="ayuda-contenido",
                p("El AFE es pertinente cuando la estructura todavía se está explorando. KMO y Bartlett ayudan a valorar si las relaciones observadas ofrecen una base razonable para factorizar, pero no demuestran validez."),
                p("El análisis paralelo sugiere una cantidad inicial de factores; la decisión final también debe considerar teoría, interpretabilidad y calidad de las cargas.")))
          ),
          yupaq_aula_ui("afe"),
          uiOutput(ns("selector_instrumento_afe")),
          uiOutput(ns("selector_items_afe")),
          div(class="aq-warn",
            tags$strong("¿Cuántos factores retener?"),
            tags$p("Use el análisis paralelo como evidencia inicial. La sugerencia es editable y no sustituye la decisión teórica."),
            actionButton(ns("analisis_paralelo"), "Calcular análisis paralelo", class="btn btn-outline-primary"),
            uiOutput(ns("resultado_paralelo"))
          ),
          layout_columns(numericInput(ns("n_factores"), "Número de factores", 2, min=1, step=1), selectInput(ns("rotacion"), "Rotación", choices=c("oblimin","promax","varimax")), col_widths=c(4,8)),
          actionButton(ns("calcular_afe"), "Calcular AFE", class="btn-primary")
        ),
        navset_card_tab(
          nav_panel("Resumen", uiOutput(ns("resumen_afe")), uiOutput(ns("interpretacion_afe_resumen"))),
          nav_panel("Supuestos y condiciones", uiOutput(ns("condiciones_afe"))),
          nav_panel("Resultados",
            div(class="resultado-tabla-bloque", h5("Cargas factoriales"), DTOutput(ns("cargas_afe"))),
            div(class="resultado-tabla-bloque", h5("Comunalidades"), DTOutput(ns("comunalidades_afe"))),
            div(class="aq-export-row", downloadButton(ns("exportar_afe_word"),"Word"), downloadButton(ns("exportar_afe_excel"),"Excel"))),
          nav_panel("Interpretación", uiOutput(ns("interpretacion_afe"))),
          nav_panel("Gráficos y lectura", uiOutput(ns("graficos_afe_ui"))),
          nav_panel("Reproducir en R", uiOutput(ns("datos_r_afe_info")), div(class="aq-export-row", downloadButton(ns("datos_r_afe_rds"),"Datos RDS"), downloadButton(ns("datos_r_afe_csv"),"Datos CSV"), downloadButton(ns("bundle_r_afe"),"Análisis para R")), uiOutput(ns("codigo_afe"))),
          nav_panel("Método y referencias", uiOutput(ns("metodo_refs_afe")))
        )
      ),
      nav_panel("AFC",
        card(class="card-seccion", card_header("Análisis factorial confirmatorio"),
          tags$details(class="suite-bridge-note suite-plegable",
            tags$summary("Para comenzar"),
            tags$ol(
              tags$li("Compruebe que la estructura teórica de dimensiones e ítems sea la que desea poner a prueba."),
              tags$li("Yupaq utilizará el tipo de medición registrado para construir la estimación."),
              tags$li("Interprete conjuntamente el ajuste global, las cargas y la coherencia teórica; no certifique el modelo por un único punto de corte.")),
            tags$details(class="ayuda-plegable", tags$summary("Ver ejemplo y explicación"),
              div(class="ayuda-contenido",
                p("El AFC contrasta una estructura definida previamente. Los índices CFI, TLI, RMSEA y SRMR aportan información complementaria; ninguno por sí solo demuestra que una escala sea válida."),
                p("Si los ítems fueron registrados como ordinales, Yupaq usa WLSMV; en el caso continuo utiliza MLR y FIML para la información faltante según la implementación actual.")))
          ),
          yupaq_aula_ui("afc"),
          uiOutput(ns("selector_instrumento_afc")),
          uiOutput(ns("resumen_estructura_afc")),
          p(class="text-muted", "Yupaq construye el modelo a partir del mapa teórico. No necesita escribir sintaxis lavaan."),
          actionButton(ns("calcular_afc"), "Calcular AFC", class="btn-primary")
        ),
        navset_card_tab(
          nav_panel("Resumen", uiOutput(ns("estado_afc")), uiOutput(ns("interpretacion_afc_resumen"))),
          nav_panel("Supuestos y condiciones", uiOutput(ns("condiciones_afc"))),
          nav_panel("Resultados",
            div(class="resultado-tabla-bloque", h5("Índices de ajuste"), DTOutput(ns("ajuste_afc"))),
            div(class="resultado-tabla-bloque", h5("Cargas factoriales"), DTOutput(ns("cargas_afc"))),
            div(class="aq-export-row", downloadButton(ns("exportar_afc_word"),"Word"), downloadButton(ns("exportar_afc_excel"),"Excel"))),
          nav_panel("Interpretación", uiOutput(ns("interpretacion_afc"))),
          nav_panel("Gráficos y lectura", uiOutput(ns("graficos_afc_ui"))),
          nav_panel("Reproducir en R", uiOutput(ns("datos_r_afc_info")), div(class="aq-export-row", downloadButton(ns("datos_r_afc_rds"),"Datos RDS"), downloadButton(ns("datos_r_afc_csv"),"Datos CSV"), downloadButton(ns("bundle_r_afc"),"Análisis para R")), uiOutput(ns("codigo_afc"))),
          nav_panel("Método y referencias", uiOutput(ns("metodo_refs_afc")))
        )
      )
    ))
  ),

  conditionalPanel("input.seccion === 'confiabilidad'", ns = ns,
    yupaq_marco_psicometrico_ui(),
    div(class="barra-contextual", h2("Confiabilidad"), p("Evalúe la consistencia de las puntuaciones por dimensión y, cuando tenga sustento, del constructo completo.")),
    tags$details(class="suite-bridge-note suite-plegable",
      tags$summary("Para comenzar"),
      tags$ol(
        tags$li("Seleccione el instrumento o constructo cuya puntuación desea examinar."),
        tags$li("Revise alfa y omega como evidencias de consistencia, no como certificados de validez."),
        tags$li("Examine el diagnóstico por ítem junto con el contenido y la estructura teórica antes de modificar una escala.")),
      tags$details(class="ayuda-plegable", tags$summary("Ver ejemplo y explicación"), div(class="ayuda-contenido",
        p("Un coeficiente alto no demuestra por sí solo unidimensionalidad ni validez. Alfa y omega dependen de la estructura de los ítems y deben interpretarse junto con otras evidencias."),
        p("Un ítem señalado por su correlación ítem-resto merece revisión, no eliminación automática.")))
    ),
    yupaq_aula_ui("confiabilidad"),
    uiOutput(ns("banco_variables_yupaq_conf")),
    uiOutput(ns("selector_instrumento_conf")),
    uiOutput(ns("resumen_escala_conf")),
    actionButton(ns("calcular_conf"), "Calcular confiabilidad", class="btn-primary"),
    navset_card_tab(
      nav_panel("Resumen", uiOutput(ns("estado_conf")), uiOutput(ns("interpretacion_conf_resumen"))),
      nav_panel("Supuestos y condiciones", uiOutput(ns("condiciones_conf"))),
      nav_panel("Resultados",
        div(class="resultado-tabla-bloque", h5("Confiabilidad por puntuación"), DTOutput(ns("tabla_conf"))),
        div(class="aq-export-row", downloadButton(ns("exportar_conf_word"),"Word"), downloadButton(ns("exportar_conf_excel"),"Excel")),
        card(class="card-seccion", card_header("Diagnóstico por ítem"), selectInput(ns("escala_diag"), "Escala", choices=NULL), div(class="resultado-tabla-bloque", DTOutput(ns("tabla_items_diag"))))),
      nav_panel("Interpretación", uiOutput(ns("interpretacion_conf"))),
      nav_panel("Gráficos y lectura", uiOutput(ns("graficos_conf_ui"))),
      nav_panel("Reproducir en R", uiOutput(ns("datos_r_conf_info")), div(class="aq-export-row", downloadButton(ns("datos_r_conf_rds"),"Datos RDS"), downloadButton(ns("datos_r_conf_csv"),"Datos CSV"), downloadButton(ns("bundle_r_conf"),"Análisis para R")), uiOutput(ns("codigo_conf"))),
      nav_panel("Método y referencias", uiOutput(ns("metodo_refs_conf")))
    )
  ),



  conditionalPanel("input.seccion === 'validez_cd'", ns = ns,
    yupaq_marco_psicometrico_ui(),
    div(class="barra-contextual", h2("Validez convergente y discriminante"), p("Aprovecha el AFC ya calculado para resumir AVE, confiabilidad compuesta y discriminación entre factores.")),
    tags$details(class="suite-bridge-note suite-plegable", tags$summary("Para comenzar"), p("Estas evidencias amplían la lectura del AFC. AVE, CR y Fornell-Larcker son criterios parciales dentro de una argumentación de validez; ninguno certifica por sí solo el instrumento.")),
    yupaq_aula_ui("validez"),
    uiOutput(ns("estado_validez_cd")),
    actionButton(ns("calcular_validez_cd"), "Calcular evidencias", class="btn-primary"),
    navset_card_tab(
      nav_panel("Resumen", uiOutput(ns("interpretacion_validez_resumen"))),
      nav_panel("Supuestos y condiciones", uiOutput(ns("condiciones_validez"))),
      nav_panel("Resultados", card(class="card-seccion", card_header("Convergente por dimensión"), DTOutput(ns("tabla_validez_convergente"))), card(class="card-seccion", card_header("Discriminante entre dimensiones"), DTOutput(ns("tabla_validez_discriminante"))), div(class="aq-export-row", downloadButton(ns("exportar_validez_word"), "Word"), downloadButton(ns("exportar_validez_excel"), "Excel"))),
      nav_panel("Interpretación", uiOutput(ns("interpretacion_validez"))),
      nav_panel("Gráficos y lectura", uiOutput(ns("graficos_validez_ui"))),
      nav_panel("Reproducir en R", uiOutput(ns("datos_r_validez_info")), div(class="aq-export-row", downloadButton(ns("datos_r_validez_rds"),"Datos RDS"), downloadButton(ns("datos_r_validez_csv"),"Datos CSV"), downloadButton(ns("bundle_r_validez"),"Análisis para R")), uiOutput(ns("codigo_validez_cd"))),
      nav_panel("Método y referencias", div(class="nota-metodologica", p("El AVE se calcula como el promedio de las cargas completamente estandarizadas al cuadrado (λ²). La confiabilidad compuesta (CR) usa cargas estandarizadas y varianzas de error; otras implementaciones pueden emplear denominadores distintos.")), uiOutput(ns("metodo_refs_validez")))
    )
  ),

  conditionalPanel("input.seccion === 'invariancia'", ns = ns,
    yupaq_marco_psicometrico_ui(),
    div(class="barra-contextual", h2("Invariancia factorial"), p("Compara modelos de medición entre grupos. La secuencia se adapta al tipo de indicador: continua u ordinal.")),
    tags$details(class="suite-bridge-note suite-plegable", tags$summary("Para comenzar"), p("Seleccione el grupo que desea comparar. La invariancia se evalúa como una secuencia de restricciones; los cambios en índices de ajuste son evidencia de apoyo y no una regla automática de decisión.")),
    yupaq_aula_ui("invariancia"),
    uiOutput(ns("selector_grupo_invar")),
    actionButton(ns("calcular_invar"), "Evaluar invariancia", class="btn-primary"),
    navset_card_tab(
      nav_panel("Resumen", uiOutput(ns("estado_invar")), uiOutput(ns("interpretacion_invar_resumen"))),
      nav_panel("Supuestos y condiciones", uiOutput(ns("condiciones_invar"))),
      nav_panel("Resultados", card(class="card-seccion", card_header("Diagnóstico previo por grupo"), DTOutput(ns("tabla_grupos_invar"))), uiOutput(ns("panel_categorias_invar")), card(class="card-seccion", card_header("Comparación de modelos"), DTOutput(ns("tabla_invar"))), div(class="aq-export-row", downloadButton(ns("exportar_invar_word"), "Word"), downloadButton(ns("exportar_invar_excel"), "Excel"))),
      nav_panel("Interpretación", uiOutput(ns("interpretacion_invar"))),
      nav_panel("Gráficos y lectura", uiOutput(ns("graficos_invar_ui"))),
      nav_panel("Reproducir en R", uiOutput(ns("datos_r_invar_info")), div(class="aq-export-row", downloadButton(ns("datos_r_invar_rds"),"Datos RDS"), downloadButton(ns("datos_r_invar_csv"),"Datos CSV"), downloadButton(ns("bundle_r_invar"),"Análisis para R")), uiOutput(ns("codigo_invar"))),
      nav_panel("Método y referencias", p(class="text-muted", "Los cambios en CFI y RMSEA son criterios prácticos de apoyo. La invariancia no debe decidirse por un único punto de corte."), uiOutput(ns("metodo_refs_invar")))
    )
  ),


  conditionalPanel("input.seccion === 'integracion'", ns = ns,
    div(class="barra-contextual", h2("Integración de evidencias"), p("Yupaq integra antecedentes, resultados actuales, vacíos y riesgos para la interpretación de los puntajes sin convertir un punto de corte aislado en un veredicto.")),
    uiOutput(ns("semaforo_integrado")),
    card(class="card-seccion", card_header("Riesgos metodológicos"), uiOutput(ns("riesgos_ui"))),
    card(class="card-seccion", card_header("Riesgo para usos posteriores"), DTOutput(ns("tabla_usos")))
  ),

  conditionalPanel("input.seccion === 'ficha'", ns = ns,
    div(class="barra-contextual", h2("Ficha de análisis"), p("Yupaq no redacta resultados para copiar. Organiza evidencias para que el investigador comprenda y escriba con criterio propio.")),
    card(class="card-seccion tarjeta-destacada", card_header("Evidencias organizadas"), uiOutput(ns("ficha_ui")), downloadButton(ns("descargar_ficha"), "Descargar ficha CSV", class="btn-primary"))
  ),

  conditionalPanel("input.seccion === 'acerca'", ns = ns,
    div(class="barra-contextual", h2("Acerca de Yupaq Allqu"), p("Autoría, propósito, motor estadístico y principios metodológicos.")),
    card(class="card-seccion tarjeta-destacada", card_header("Yupaq Allqu"),
      p(tags$strong("Desarrollo de la propuesta y diseño metodológico")),
      p("Dirección: Geraldo César Flores Suárez. Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic)."),
      p(tags$strong("Motor estadístico")), p("R, Shiny y paquetes de software libre"),
      p(tags$strong("Asistencia y revisión del código")),
      p("Allqu Ayllu fue concebido y dirigido por Geraldo César Flores Suárez. El código y los documentos (textos de ayuda, guías, bases de ejemplo y documentación) fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo su dirección, revisión y validación. Estas revisiones mediante IA no sustituyen una revisión humana externa independiente."),
      p("Allqu Ayllu nació para que estudiantes y docentes no tengan que pedir código cada vez que necesitan un análisis, sobre todo a una inteligencia artificial, como hoy es frecuente. Un código generado a pedido no siempre es correcto, cambia de una consulta a otra y rara vez queda revisado. Aquí cada resultado viene acompañado de un proyecto en R que lo reproduce paso a paso. Ese código es abierto y está pensado para ser examinado: invitamos a especialistas en estadística y psicometría a revisarlo, validarlo y reportar cualquier error o mejora. Allqu Ayllu nació también para ser mejorado: cualquier persona puede estudiar su código, corregirlo o ampliarlo, con o sin ayuda de una IA, conforme a la licencia GPL-3."),
      p(tags$strong("Propósito")), p("Asistir a investigadores en la revisión, obtención, integración e interpretación de evidencias de validez y confiabilidad de instrumentos psicométricos cuantitativos."),
      div(class="mensaje-principio", "Yupaq organiza evidencia y riesgos metodológicos, pero no certifica la validez de un instrumento ni sustituye el juicio del investigador.")
    ),
    tags$details(class="ayuda-plegable", tags$summary("ⓘ Familia Allqu"), div(class="ayuda-contenido",
      tags$dl(tags$dt("Allqucha"), tags$dd("Preparación de bases, libros de códigos, puntajes y confiabilidad de variables derivadas."), tags$dt("Allqu"), tags$dd("Análisis estadísticos habituales, tablas, gráficos y comunicación de resultados."), tags$dt("Hatun Allqu"), tags$dd("Modelamiento avanzado: multinivel, perfiles, mecanismos y trayectorias."), tags$dt("Yupaq Allqu"), tags$dd("Evaluación de evidencias de validez y confiabilidad para instrumentos adaptados, traducidos o desarrollados."))
    )),
    tags$details(class="ayuda-plegable", tags$summary("ⓘ Filosofía"), div(class="ayuda-contenido", tags$ul(
      tags$li("La validez se sustenta mediante múltiples fuentes de evidencia."), tags$li("La estadística no compensa una construcción conceptual débil."), tags$li("La teoría tiene prioridad sobre la optimización de indicadores."), tags$li("Las decisiones metodológicas corresponden al investigador."), tags$li("La modificación de instrumentos consolidados requiere justificación y nuevas evidencias cuando corresponda.")
    ))),
    tags$details(class="ayuda-plegable", tags$summary("ⓘ Privacidad"), div(class="ayuda-contenido", p("Los análisis se ejecutan mediante R dentro de la sesión activa. Yupaq no envía la base a servicios externos de inteligencia artificial. El prompt de IA es opcional y se utiliza fuera de la aplicación bajo responsabilidad del investigador.")))
  )
)

}


legacy_ui <- yupaq_ui("legacy")

yupaq_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    legacy_server(input, output, session, shared = shared)
  })
}

legacy_server <- function(input, output, session, shared = NULL) {
  # v1.0.0. mantener outputs Yupaq aun cuando la ruta esté temporalmente oculta.
  session$onFlushed(function() {
    for (id in c('banco_variables_yupaq', 'banco_variables_yupaq_conf', 'selector_instrumento_afe', 'selector_items_afe', 'selector_instrumento_afc', 'selector_instrumento_conf', 'resumen_estructura_afc', 'resumen_escala_conf', 'tabla_mapa', 'diag_previo', 'kmo', 'bartlett', 'parallel', 'afe_cargas', 'afe_grafico', 'afc_ajuste', 'afc_cargas', 'afc_grafico', 'conf_tabla', 'conf_resumen', 'estado_validez_cd', 'tabla_validez_convergente', 'tabla_validez_discriminante', 'selector_grupo_invar', 'estado_invar', 'tabla_grupos_invar', 'panel_categorias_invar', 'tabla_categorias_invar', 'tabla_invar')) {
      try(shiny::outputOptions(output, id, suspendWhenHidden = FALSE), silent = TRUE)
    }
  }, once = FALSE)

  mapa_desde_metadatos <- function(mm) {
    m <- normalizar_contrato_allqu_ayllu(mm, datos())
    if (is.null(m) || !nrow(m)) {
      return(data.frame(Constructo=character(), Dimension=character(), Item=character(),
                        Proposito=character(), Tipo_medicion=character(),
                        stringsAsFactors=FALSE))
    }
    ok <- m$Representa == "Ítem" & nzchar(m$Constructo)
    if (!any(ok)) {
      return(data.frame(Constructo=character(), Dimension=character(), Item=character(),
                        Proposito=character(), Tipo_medicion=character(),
                        stringsAsFactors=FALSE))
    }
    unique(data.frame(
      Constructo = m$Constructo[ok],
      Dimension = m$Dimension[ok],
      Item = m$Variable[ok],
      Proposito = m$Proposito_estructura[ok],
      Tipo_medicion = m$Tipo[ok],
      stringsAsFactors = FALSE
    ))
  }

  antecedentes <- reactiveVal(data.frame())
  datos <- reactiveVal(NULL)
  mapa <- reactiveVal(data.frame(Constructo=character(), Dimension=character(), Item=character(), Proposito=character(), Tipo_medicion=character(), stringsAsFactors=FALSE))
  res_afe <- reactiveVal(NULL)
  afe_anterior <- reactiveVal(NULL)
  res_afc <- reactiveVal(NULL)
  res_conf <- reactiveVal(NULL)
  res_validez_cd <- reactiveVal(NULL)
  res_invar <- reactiveVal(NULL)


  # v1.0.0: la suite entrega shared explícitamente.
  suite_shared <- shared
  if (is.null(suite_shared)) suite_shared <- session$userData$allqu_shared
  if (is.null(suite_shared)) suite_shared <- tryCatch(session$rootScope()$userData$allqu_shared, error=function(e) NULL)
  if (!is.null(suite_shared)) {
    observeEvent(suite_shared$restore_token, {
      st <- isolate(suite_shared$yupaq_state)
      d <- isolate(suite_shared$datos_activos)
      if (!is.null(d)) {
        datos(as.data.frame(d))
        updateSelectizeInput(session,"items_dimension",choices=names(d),server=TRUE)
      }
      if (!is.null(st)) {
        if (!is.null(st$antecedentes)) antecedentes(st$antecedentes)
        if (!is.null(st$mapa)) mapa(st$mapa)
        if (!is.null(st$res_afe)) res_afe(st$res_afe)
        if (!is.null(st$res_afc)) res_afc(st$res_afc)
        if (!is.null(st$res_conf)) res_conf(st$res_conf)
        if (!is.null(st$res_validez_cd)) res_validez_cd(st$res_validez_cd)
        if (!is.null(st$res_invar)) res_invar(st$res_invar)
      } else {
        # Prioridad: jerarquía declarada en la caracterización canónica de Allqucha.
        mm <- mapa_desde_metadatos(isolate(suite_shared$metadatos_variables))
        if (nrow(mm)) mapa(mm)
        if (!nrow(mapa())) {
          ac <- isolate(suite_shared$allqucha_state)
          if (!is.null(ac$mapa) && nrow(ac$mapa) && all(c("Dimension","Item") %in% names(ac$mapa)))
            mapa(data.frame(Constructo="Instrumento", Dimension=ac$mapa$Dimension, Item=ac$mapa$Item, Proposito="establecida", Tipo_medicion="", stringsAsFactors=FALSE))
        }
      }
    }, ignoreInit=FALSE)
    observe({
      # La base activa y la jerarquía de ítems provienen directamente de Allqucha.
      suite_shared$base_revision
      d <- suite_shared$datos_activos
      if (!is.null(d)) {
        d <- as.data.frame(d, check.names=FALSE)
        datos(d)
        updateSelectizeInput(session,"items_dimension",choices=names(d),server=TRUE)
      }
      mm <- mapa_desde_metadatos(suite_shared$metadatos_variables)
      if (nrow(mm)) mapa(mm)
    })

    observe({
      # Yupaq consume la base preparada; no la reemplaza. Solo persiste su propio estado psicométrico.
      suite_shared$yupaq_state <- list(antecedentes=antecedentes(), mapa=mapa(), res_afe=res_afe(), res_afc=res_afc(), res_conf=res_conf(), res_validez_cd=res_validez_cd(), res_invar=res_invar())
      if ((!is.null(datos()) || nrow(antecedentes()) || nrow(mapa())) && !isTRUE(isolate(suite_shared$restoring))) suite_shared$dirty <- TRUE
    })
  }

  observeEvent(input$abrir_menu, {
    if (isTRUE(getOption("allqu.integrated"))) {
      session$sendCustomMessage("allqu-suite-toggle-sidebar", list(id = session$ns("menu_principal")))
    } else {
      bslib::toggle_sidebar("menu_principal", open = NULL, session = session)
    }
  })

  output$riesgo_desarrollo_ui <- renderUI({
    req(input$origen == "propio")
    r <- riesgo_desarrollo(input)
    div(class=paste("semaforo-card", r$nivel), h4(paste("Madurez declarada:", toupper(r$nivel))), p(r$texto), tags$small(paste("Puntaje orientativo:", r$puntos, "/ 12")))
  })

  output$estado_adaptacion_ui <- renderUI({
    req(input$origen == "adaptacion")
    pasos <- c(input$adapt_fuente, input$adapt_linguistica, input$adapt_expertos, input$adapt_piloto, input$adapt_plan)
    n <- sum(vapply(pasos, isTRUE, logical(1)))
    if (n == length(pasos)) {
      div(class="diagnostico-ok", strong("Proceso previo documentado"), p("Ha marcado las etapas principales de esta guía. Esto no certifica la adaptación: verifique que cada etapa esté documentada y metodológicamente justificada."))
    } else {
      div(class="advertencia-recomendacion", strong("Adaptación aún por documentar"), p(paste0("Ha marcado ",n," de ",length(pasos)," componentes de esta guía. Yupaq puede calcular resultados, pero no debe interpretarlos como validación de una adaptación incompleta.")))
    }
  })


  contextos_replica <- reactiveVal(list())
  guardar_replica_yupaq <- function(tipo, datos, cfg) {
    contextos <- isolate(contextos_replica())
    contextos[[tipo]] <- list(datos = as.data.frame(datos, check.names = FALSE), configuracion = cfg,
                              fuente = if (!is.null(suite_shared)) suite_shared$archivo_fuente_r)
    contextos_replica(contextos)
  }
  exportar_replica_yupaq <- function(file, tipo, r) {
    req(r, is.null(r$error))
    contextos <- contextos_replica()
    ctx <- contextos[[if (tipo == "validez") "afc" else tipo]]
    validate(need(!is.null(ctx), "Vuelva a ejecutar el análisis para crear el proyecto de R."))
    cfg <- ctx$configuracion
    cfg$tipo <- tipo
    if (tipo == "conf") cfg$escala <- input$escala_diag %||% names(r$diag)[1]
    paralelo <- NULL
    if (tipo == "afe") {
      cp <- contextos$paralelo
      pa <- resultado_paralelo()
      if (!is.null(cp) && !is.null(pa) && identical(cp$datos, ctx$datos)) paralelo <- pa
    }
    cfg$paralelo <- !is.null(paralelo)
    cfg$citar_paralelo <- tipo == "afe" && !is.null(resultado_paralelo())
    allqu_proyecto_reproducible(
      file, paste0("Yupaq_", tipo), "yupaq.R", ctx$datos, names(ctx$datos), nrow(ctx$datos),
      ctx$fuente, raiz_proyecto_r,
      list(configuracion = cfg, estadisticos = yupaq_referencia(tipo, r, paralelo)),
      c("R/yupaq_reproducible.R", "R/referencias_metodologicas.R"),
      c("ggplot2", "psych", "GPArotation", "lavaan", "officer", "flextable", "ragg", "withr"),
      utilidades = "apps/yupaq/R/utilidades.R"
    )
  }

  # v1.0.0: los botones analíticos nunca deben fallar silenciosamente.
  observeEvent(input$analisis_paralelo, {
    if (is.null(datos())) showNotification("No hay una base activa para el análisis paralelo. Prepare o cargue la base en Allqucha.", type="warning", duration=8)
  }, ignoreInit=TRUE)
  observeEvent(input$calcular_afe, {
    if (is.null(datos())) showNotification("No hay una base activa para el AFE. Prepare o cargue la base en Allqucha.", type="warning", duration=8)
  }, ignoreInit=TRUE)
  observeEvent(input$calcular_afc, {
    if (is.null(datos())) showNotification("No hay una base activa para el AFC. Prepare o cargue la base en Allqucha.", type="warning", duration=8)
    else if (!nrow(mapa())) showNotification("El AFC necesita una estructura constructo → dimensión → ítem registrada en Allqucha.", type="warning", duration=8)
  }, ignoreInit=TRUE)
  # v1.0.27: evidencias convergentes y discriminantes a partir del AFC ya estimado.
  observeEvent(input$calcular_validez_cd, {
    r <- res_afc()
    avisar_validacion(need(!is.null(r) && is.null(r$error) && !is.null(r$cargas), "Calcule primero el AFC del instrumento."))
    res_validez_cd(yupaq_calcular_validez(r))
  })

  output$estado_validez_cd <- renderUI({
    r <- res_afc(); v <- res_validez_cd()
    if (is.null(r) || !is.null(r$error)) return(div(class="alert alert-warning", "Calcule primero un AFC válido en Estructura."))
    if (is.null(v)) return(div(class="alert alert-info", "El AFC está disponible. Pulse “Calcular evidencias” para obtener AVE, confiabilidad compuesta y la comparación discriminante."))
    conv_bad <- any(!grepl("Alcanza ambos", v$convergente$Lectura_referencia, fixed=TRUE))
    disc_bad <- nrow(v$discriminante) && any(v$discriminante$Criterio_Fornell_Larcker != "Compatible")
    div(class=if(conv_bad || disc_bad) "advertencia-recomendacion" else "diagnostico-ok",
        strong(if(conv_bad || disc_bad) "Evidencias calculadas: hay aspectos para revisar" else "✓ Evidencias calculadas"),
        p("AVE y CR apoyan la convergencia; Fornell y Larcker compara la raíz de AVE con las correlaciones latentes. Ningún criterio aislado demuestra validez."))
  })
  output$tabla_validez_convergente <- renderDT({ v<-res_validez_cd(); req(v); tab<-v$convergente[,setdiff(names(v$convergente),"Clave"),drop=FALSE]; yupaq_dt_apa(tab) |> formatRound(c("AVE","CR"),3) })
  output$tabla_validez_discriminante <- renderDT({ v<-res_validez_cd(); req(v); if(!nrow(v$discriminante)) return(yupaq_dt_apa(data.frame(Mensaje="Se necesitan al menos dos factores con covarianzas latentes estimadas."))); yupaq_dt_apa(v$discriminante) |> formatRound(c("Correlacion_latente","Raiz_AVE_1","Raiz_AVE_2"),3) })


  grafico_validez_obj<-reactive({
    r <- res_validez_cd(); req(r); yupaq_figura_validez(r)
  })
  output$grafico_validez<-renderPlot({print(grafico_validez_obj())})
  output$graficos_validez_ui<-renderUI({
    v<-res_validez_cd();if(is.null(v))return(NULL); revisar<-sum(!grepl("Alcanza ambos",v$convergente$Lectura_referencia,fixed=TRUE)); disc<-if(nrow(v$discriminante))sum(v$discriminante$Criterio_Fornell_Larcker!="Compatible")else 0
    div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("png_validez"),"Descargar PNG")),plotOutput(session$ns("grafico_validez"),height="380px"),allqu_lectura_grafico_ui("La figura compara AVE y confiabilidad compuesta por factor; la discriminación entre pares se mantiene en la tabla para evitar convertir varios criterios distintos en un único semáforo.",paste0(revisar," factor(es) no alcanzan simultáneamente los dos puntos de referencia descriptivos implementados y ",disc," comparación(es) discriminantes están marcadas para revisión."),"Integre cargas, AVE, CR, correlaciones latentes, contenido y propósito de la medición. Revise la evidencia discordante en lugar de promediarla en una decisión única.","AVE, CR o Fornell-Larcker favorables no demuestran por sí solos la validez de las interpretaciones de los puntajes.","pedagogico"))
  })
  output$png_validez<-downloadHandler(filename=function()paste0("Yupaq_validez_convergente_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_validez_obj(), 9, 5.5))
  codigo_r_validez <- reactive({
    v<-res_validez_cd(); req(v)
    modelo_txt<-gsub("\n","\\n",v$modelo,fixed=TRUE); ord<-v$ordinales %||% character(0)
    fit <- if(length(ord)) paste0("ajuste <- lavaan::cfa(modelo, data = datos, ordered = c(",paste(sprintf('"%s"',ord),collapse=", "),"), estimator = \"WLSMV\", std.lv = TRUE)") else "ajuste <- lavaan::cfa(modelo, data = datos, missing = \"fiml\", estimator = \"MLR\", std.lv = TRUE)"
    paste0('modelo <- "',modelo_txt,'"\n',fit,'\n\npe <- lavaan::parameterEstimates(ajuste, standardized = TRUE)\n',
      'cargas <- subset(pe, op == "=~")\n',
      'AVE <- tapply(cargas$std.all^2, cargas$lhs, mean, na.rm = TRUE)\n',
      'CR <- sapply(split(cargas$std.all, cargas$lhs), function(lambda) {\n  theta <- pmax(0, 1 - lambda^2)\n  (sum(lambda)^2) / ((sum(lambda)^2) + sum(theta))\n})\n',
      'AVE\nCR\n',
      '# Para discriminación, compare sqrt(AVE) con el valor absoluto de las correlaciones latentes (Fornell-Larcker).')
  })
  output$codigo_validez_cd <- renderUI({
    v<-res_validez_cd(); if(is.null(v)) return(NULL)
    allqu_reproducir_r_ui(codigo_r_validez(), decision="Reestimar el AFC y derivar AVE, confiabilidad compuesta y la evidencia discriminante con la misma especificación.", analisis="Evidencias convergentes y discriminantes", resultados_clave=tags$ul(tags$li("Compare AVE y CR por factor."),tags$li("Compare la raíz de AVE con las correlaciones latentes; recuerde que es un criterio de evidencia, no una certificación de validez.")))
  })
  output$datos_r_validez_info <- renderUI({v<-res_validez_cd();if(is.null(v))return(NULL);allqu_resumen_dataset_ui(v$datos,c("La base corresponde a los mismos ítems utilizados por el AFC del que se derivan estas evidencias.",if(length(v$ordinales))"El AFC se reestima con WLSMV y los mismos indicadores ordinales." else "El AFC se reestima con MLR y FIML."))})
  output$datos_r_validez_rds <- downloadHandler(filename=function()"datos_validez_cd.rds",content=function(file){v<-res_validez_cd();req(v);saveRDS(v$datos,file)})
  output$datos_r_validez_csv <- downloadHandler(filename=function()"datos_validez_cd.csv",content=function(file){v<-res_validez_cd();req(v);utils::write.csv(v$datos,file,row.names=FALSE,fileEncoding="UTF-8")})
  output$bundle_r_validez <- downloadHandler(filename=function()"Yupaq_Validez_CD_para_R.zip",content = function(file) exportar_replica_yupaq(file, "validez", res_validez_cd()))


  # v1.0.29: invariancia factorial con secuencias diferenciadas para indicadores continuos y ordinales.
  output$selector_grupo_invar <- renderUI({
    r<-res_afc(); d<-datos()
    if(is.null(r) || !is.null(r$error) || is.null(d)) return(div(class="alert alert-warning","Calcule primero el AFC del instrumento."))
    items <- unique(r$mapa$Item)
    cand <- setdiff(names(d), items)
    cand <- cand[vapply(d[cand], function(x) { k<-length(unique(x[!is.na(x)])); k>=2 && k<=8 }, logical(1))]
    if(!length(cand)) return(div(class="alert alert-warning","No se encontraron variables de agrupación con 2 a 8 categorías."))
    selectInput(session$ns("grupo_invar"), "Variable de agrupación", choices=c("Seleccione"="", cand))
  })

  observeEvent(input$calcular_invar, {
    r <- res_afc()
    avisar_validacion(need(!is.null(r) && is.null(r$error), "Calcule primero el AFC del instrumento."),
                      need(nzchar(input$grupo_invar %||% ""), "Seleccione la variable de grupo."))
    d <- datos(); req(d)
    resultado <- yupaq_calcular_invar(d, r$mapa, r$modelo, input$grupo_invar)
    if (is.null(resultado$error)) {
      guardar_replica_yupaq("invar", d[unique(c(r$mapa$Item, input$grupo_invar))],
                           list(mapa = r$mapa, modelo = r$modelo, grupo = input$grupo_invar))
    }
    res_invar(resultado)
  })
  output$estado_invar <- renderUI({
    r<-res_invar(); if(is.null(r)) return(NULL); if(!is.null(r$error)) return(div(class="advertencia-fuerte",strong("No fue posible completar la invariancia"),p(r$error)))
    ok<-all(r$tabla$Lectura_cambio_ajuste[-1]=="Dentro de referencias prácticas")
    alerta_n <- any(r$n_grupos$N < 50)
    alerta_cat <- isTRUE(r$ordinal) && nrow(r$diag_categorias) && any(r$diag_categorias$Frecuencia_minima < 5)
    texto_seq <- if(r$ordinal) "Se compararon el modelo configural, la igualdad de umbrales y la igualdad conjunta de cargas y umbrales." else "Se compararon los niveles configural, métrico y escalar."
    texto_alerta <- if(alerta_n || alerta_cat) " La distribución de casos o categorías presenta una alerta y debe revisarse antes de interpretar comparaciones entre grupos." else ""
    div(class=if(ok && !(alerta_n || alerta_cat)) "diagnostico-ok" else "advertencia-recomendacion",
        strong(if(ok) "Cambios de ajuste dentro de referencias prácticas" else "La secuencia requiere revisión"),
        p(paste0("Agrupación: ",r$grupo,". ",texto_seq,texto_alerta)))
  })
  output$tabla_grupos_invar <- renderDT({
    r<-res_invar(); req(r,is.null(r$error)); yupaq_dt_apa(r$n_grupos)
  })
  output$panel_categorias_invar <- renderUI({
    r<-res_invar(); if(is.null(r)||!is.null(r$error)||!isTRUE(r$ordinal)) return(NULL)
    card(class="card-seccion", card_header("Representación de categorías ordinales por grupo"),
         p(class="text-muted","Se muestran las categorías observadas y la frecuencia mínima de cada ítem dentro de cada grupo. Frecuencias muy pequeñas requieren cautela."),
         DTOutput(session$ns("tabla_categorias_invar")))
  })
  output$tabla_categorias_invar <- renderDT({
    r<-res_invar(); req(r,is.null(r$error),isTRUE(r$ordinal));
    if(!nrow(r$diag_categorias)) return(yupaq_dt_apa(data.frame(Mensaje="No hay diagnóstico categórico disponible.")))
    yupaq_dt_apa(r$diag_categorias)
  })
  output$tabla_invar <- renderDT({ r<-res_invar(); req(r,is.null(r$error)); yupaq_dt_apa(r$tabla) |> formatRound(c("CFI","RMSEA","SRMR","Delta_CFI","Delta_RMSEA"),3) })

  grafico_invar_obj<-reactive({
    r <- res_invar(); req(r, is.null(r$error)); yupaq_figura_invar(r)
  })
  output$grafico_invar<-renderPlot({print(grafico_invar_obj())})
  output$graficos_invar_ui<-renderUI({
    r<-res_invar();if(is.null(r)||!is.null(r$error))return(NULL);d<-r$tabla; cambios<-if(nrow(d)>1)paste(vapply(2:nrow(d),function(i)paste0(d$Modelo[i],": ΔCFI=",sprintf("%.3f",d$Delta_CFI[i]),", ΔRMSEA=",sprintf("%.3f",d$Delta_RMSEA[i])),character(1)),collapse="; ")else "Sin comparaciones sucesivas."
    div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("png_invar"),"Descargar PNG")),plotOutput(session$ns("grafico_invar"),height="390px"),allqu_lectura_grafico_ui("Las líneas muestran cómo cambian CFI, RMSEA y SRMR al imponer restricciones sucesivas entre grupos.",cambios,"Revise los cambios junto con convergencia, tamaño y representación de grupos, categorías ordinales y parámetros específicos que puedan explicar una pérdida de ajuste.","La invariancia no se decide por un único punto de corte ni la similitud visual garantiza comparabilidad completa de los puntajes.","comunicacion"))
  })
  output$png_invar<-downloadHandler(filename=function()paste0("Yupaq_invariancia_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_invar_obj(), 9, 5.5))

  codigo_r_invar <- reactive({
    r<-res_invar(); req(r,is.null(r$error)); modelo_txt<-gsub("\n","\\n",r$modelo,fixed=TRUE); g<-make.names(r$grupo)
    if(r$ordinal) paste0('modelo <- "',modelo_txt,'"\nord <- c(',paste(sprintf('"%s"',r$ordinales),collapse=", "),')\nconfigural <- lavaan::cfa(modelo, data=datos, group="',g,'", ordered=ord, estimator="WLSMV", parameterization="theta", std.lv=TRUE)\numbrales <- lavaan::cfa(modelo, data=datos, group="',g,'", group.equal="thresholds", ordered=ord, estimator="WLSMV", parameterization="theta", std.lv=TRUE)\ncargas_umbrales <- lavaan::cfa(modelo, data=datos, group="',g,'", group.equal=c("loadings","thresholds"), ordered=ord, estimator="WLSMV", parameterization="theta", std.lv=TRUE)\n\nfitMeasures(configural)\nfitMeasures(umbrales)\nfitMeasures(cargas_umbrales)') else paste0('modelo <- "',modelo_txt,'"\nconfigural <- lavaan::cfa(modelo, data=datos, group="',g,'", missing="fiml", estimator="MLR", std.lv=TRUE)\nmetrica <- lavaan::cfa(modelo, data=datos, group="',g,'", group.equal="loadings", missing="fiml", estimator="MLR", std.lv=TRUE)\nescalar <- lavaan::cfa(modelo, data=datos, group="',g,'", group.equal=c("loadings","intercepts"), missing="fiml", estimator="MLR", std.lv=TRUE)\n\nfitMeasures(configural)\nfitMeasures(metrica)\nfitMeasures(escalar)')
  })
  output$codigo_invar <- renderUI({
    r<-res_invar(); if(is.null(r)||!is.null(r$error)) return(NULL)
    allqu_reproducir_r_ui(codigo_r_invar(), decision=paste0("Secuencia de invariancia ",if(r$ordinal)"ordinal" else "continua"," según ",r$grupo,"."), analisis="Invariancia factorial", resultados_clave=tags$ul(tags$li("Compare CFI, RMSEA y SRMR de cada modelo."),tags$li("Calcule los cambios entre modelos y considérelos junto con teoría, tamaño de grupos y representación de categorías.")))
  })
  output$datos_r_invar_info <- renderUI({r<-res_invar();if(is.null(r)||!is.null(r$error))return(NULL);allqu_resumen_dataset_ui(r$datos,c("Se incluyen los ítems del AFC y la variable de agrupación.",paste0("Agrupación: ",r$grupo,"."),if(r$ordinal)"Secuencia ordinal: configural, umbrales, cargas + umbrales." else "Secuencia continua: configural, métrica, escalar."))})
  output$datos_r_invar_rds <- downloadHandler(filename=function()"datos_invariancia.rds",content=function(file){r<-res_invar();req(r,is.null(r$error));saveRDS(r$datos,file)})
  output$datos_r_invar_csv <- downloadHandler(filename=function()"datos_invariancia.csv",content=function(file){r<-res_invar();req(r,is.null(r$error));utils::write.csv(r$datos,file,row.names=FALSE,fileEncoding="UTF-8")})
  output$bundle_r_invar <- downloadHandler(filename=function()"Yupaq_Invariancia_para_R.zip",content = function(file) exportar_replica_yupaq(file, "invar", res_invar()))

  output$condiciones_afe <- renderUI({
    r<-res_afe(); if(is.null(r))return(NULL)
    allqu_tabla_apa_ui(data.frame(
      Condición=c("Factorabilidad e información común","Información disponible","Decisiones analíticas explícitas"),
      `Por qué importa`=c("KMO y Bartlett ayudan a valorar si las relaciones permiten explorar factores comunes; no validan la escala.","La estabilidad depende de la cantidad y calidad de información, no de un N universal.","Número de factores, extracción y rotación modifican la solución y deben integrarse con teoría e interpretabilidad."),
      `Qué hacer ante alertas`=c("Revise correlaciones, calidad de ítems y contenido antes de concluir.","Revise comunalidades, estabilidad de cargas y soluciones alternativas.","No elimine ítems ni cambie factores únicamente para alcanzar un punto de corte."),
      check.names=FALSE), titulo="Supuestos y condiciones del AFE")
  })
  output$condiciones_afc <- renderUI({
    r<-res_afc(); if(is.null(r)||!is.null(r$error))return(NULL)
    allqu_tabla_apa_ui(data.frame(
      Condición=c("Modelo teórico previo","Tratamiento de los indicadores","Evaluación conjunta del ajuste"),
      `Por qué importa`=c("La estructura debe ser identificable y estar definida antes de usar el ajuste para valorarla.",if(length(r$ordinales))"Los indicadores ordinales requieren categorías suficientemente representadas y un estimador coherente como WLSMV." else "Los indicadores se tratan como continuos; MLR aporta robustez y FIML aprovecha información bajo sus supuestos.","Índices, cargas, residuos y teoría aportan evidencia complementaria."),
      `Qué hacer ante alertas`=c("Revise primero especificación y fundamento teórico.","Revise categorías, faltantes y codificación antes de modificar el modelo.","Evite correlacionar errores o eliminar ítems solo para mejorar un índice."),
      check.names=FALSE), titulo="Supuestos y condiciones del AFC")
  })
  output$condiciones_conf <- renderUI({
    r<-res_conf(); if(is.null(r))return(NULL)
    allqu_tabla_apa_ui(data.frame(
      Condición=c("Puntuación sustantivamente justificada","Dimensionalidad y codificación","Datos faltantes y comportamiento por ítem"),
      `Por qué importa`=c("Alfa y omega solo son interpretables para un conjunto de ítems cuya puntuación tiene sentido.","Coeficientes altos no prueban que todos los ítems midan una sola dimensión.","Ítems invertidos, faltantes o relaciones anómalas pueden alterar los coeficientes."),
      `Qué hacer ante alertas`=c("Revise la estructura y el contenido de la puntuación.","Contraste con la estructura factorial y la teoría.","Revise contenido, inversión y pertenencia antes de eliminar un ítem."),
      check.names=FALSE), titulo="Supuestos y condiciones de la confiabilidad")
  })
  output$condiciones_validez <- renderUI({
    v<-res_validez_cd(); if(is.null(v))return(NULL)
    allqu_tabla_apa_ui(data.frame(
      Condición=c("AFC previo interpretable","Criterios como evidencia parcial","Coherencia sustantiva entre factores"),
      `Por qué importa`=c("AVE, CR y relaciones latentes dependen del modelo de medición que los origina.","Los puntos de referencia ayudan a revisar resultados, pero no son fronteras universales de validez.","La discriminación estadística debe corresponder con constructos conceptualmente distinguibles."),
      `Qué hacer ante alertas`=c("Revise primero el AFC y sus cargas.","No modifique automáticamente dimensiones para alcanzar AVE, CR o Fornell-Larcker.","Integre contenido, teoría y otras relaciones con variables externas."),
      check.names=FALSE), titulo="Condiciones para evidencia convergente y discriminante")
  })
  output$condiciones_invar <- renderUI({
    r<-res_invar(); if(is.null(r)||!is.null(r$error))return(NULL)
    allqu_tabla_apa_ui(data.frame(
      Condición=c("Constructo y especificación comparables","Representación de grupos y categorías","Secuencia explícita de restricciones"),
      `Por qué importa`=c("La comparación entre grupos presupone que se está evaluando el mismo constructo con una estructura defendible.","Grupos pequeños o categorías escasas pueden desestabilizar la estimación.","Los cambios de ajuste son criterios prácticos de apoyo y deben leerse en secuencia."),
      `Qué hacer ante alertas`=c("Revise la equivalencia sustantiva antes de interpretar diferencias.","Revise tamaños, frecuencias y convergencia.","Identifique qué parámetros originan el deterioro antes de justificar comparaciones de puntajes."),
      check.names=FALSE), titulo="Condiciones de la invariancia")
  })

  output$interpretacion_afe_resumen <- renderUI({
    r<-res_afe(); if(is.null(r)) return(NULL); pval<-if(is.null(r$bart)) NA_real_ else r$bart$p.value
    div(class="interpretacion-guiada",div(class="interpretacion-bloque interpretacion-evidencia",h5("Lectura inicial"),p(paste0("El AFE examinó ",length(r$vars)," ítems en ",r$n," casos completos y estimó ",r$n_factores," factor(es). KMO y Bartlett informan sobre la adecuación para factorizar, no sobre la validez final del instrumento."))))
  })
  output$interpretacion_afe <- renderUI({
    r<-res_afe(); if(is.null(r)) return(NULL); pval<-if(is.null(r$bart)) NA_real_ else r$bart$p.value
    L<-as.data.frame(unclass(r$fit$loadings)); maxload<-if(nrow(L))apply(abs(as.matrix(L)),1,max,na.rm=TRUE) else numeric(); bajas<-if(length(maxload))sum(maxload<.30,na.rm=TRUE) else 0
    allqu_marco_interpretacion_ui(
      paste0("Se estimó un AFE de ",r$n_factores," factor(es) con rotación ",r$rotacion,". KMO = ",sprintf("%.3f",r$kmo),if(is.finite(pval))paste0(" y Bartlett ", p_texto_apa(pval)) else "."),
      "KMO y Bartlett aportan evidencia sobre si las relaciones entre los ítems permiten explorar factores comunes. El análisis paralelo, cuando se ejecuta, sugiere un punto de partida para el número de factores; no decide por sí solo la estructura.",
      paste0("Revise cargas, comunalidades, ítems con cargas compartidas y coherencia conceptual. ",if(bajas>0)paste0(bajas," ítem(s) presentan una carga máxima menor a .30 y merecen revisión, no eliminación automática.") else "No se detectó con este criterio descriptivo una carga máxima menor a .30."),
      "Puede describir la estructura explorada y las evidencias que la apoyan, manteniendo la decisión vinculada con la teoría y la interpretabilidad.",
      "KMO alto, Bartlett significativo o una carga elevada no demuestran por sí solos validez ni justifican modificar un instrumento sin revisar su contenido.",
      "Reproduzca el AFE en R y contraste la solución con alternativas teóricamente plausibles antes de cerrar una decisión estructural.")
  })
  output$interpretacion_afc_resumen <- renderUI({r<-res_afc();if(is.null(r)||!is.null(r$error))return(NULL);div(class="interpretacion-guiada",div(class="interpretacion-bloque interpretacion-evidencia",h5("Lectura inicial"),p("El ajuste del modelo debe valorarse con varios índices, cargas y coherencia teórica. Yupaq evita convertir un único punto de corte en un veredicto de validez.")))})
  output$interpretacion_afc <- renderUI({
    r<-res_afc(); if(is.null(r)||!is.null(r$error)) return(NULL); fm<-r$fit
    pick<-function(pat){z<-fm[grep(pat,names(fm),ignore.case=TRUE)];z<-z[is.finite(z)];if(length(z))unname(z[1])else NA_real_}
    cfi<-pick("cfi");tli<-pick("tli");rm<-pick("rmsea");sr<-pick("srmr"); cargas<-r$cargas$std.all; bajas<-sum(is.finite(cargas)&abs(cargas)<.40)
    allqu_marco_interpretacion_ui(
      paste0("El modelo de ",length(unique(r$mapa$Dimension))," dimensión(es) fue estimado con ",if(length(r$ordinales))"WLSMV" else "MLR",". CFI = ",ifelse(is.finite(cfi),sprintf("%.3f",cfi),"NA"),", TLI = ",ifelse(is.finite(tli),sprintf("%.3f",tli),"NA"),", RMSEA = ",ifelse(is.finite(rm),sprintf("%.3f",rm),"NA")," y SRMR = ",ifelse(is.finite(sr),sprintf("%.3f",sr),"NA"),"."),
      "Los índices describen aspectos complementarios del ajuste entre el modelo teórico y las relaciones observadas. Deben interpretarse conjuntamente y junto con las cargas, la identificación del modelo y la teoría.",
      paste0("Revise discrepancias entre índices, cargas relativamente pequeñas y posibles problemas de especificación. ",if(bajas>0)paste0(bajas," carga(s) estandarizada(s) son menores a .40 y merecen atención sustantiva.") else "Las cargas no presentan, con este criterio descriptivo, valores menores a .40."),
      "Puede informar qué tan compatible resulta la estructura propuesta con estos datos y qué evidencias apoyan o cuestionan esa lectura.",
      "Un CFI, RMSEA, SRMR o carga favorable no valida por sí solo la escala. Tampoco conviene modificar el modelo mecánicamente solo para mejorar el ajuste.",
      "Reproduzca el modelo en R, inspeccione las cargas y documente cualquier decisión de reespecificación con sustento teórico.")
  })
  output$interpretacion_conf_resumen <- renderUI({r<-res_conf();if(is.null(r))return(NULL);div(class="interpretacion-guiada",div(class="interpretacion-bloque interpretacion-evidencia",h5("Lectura inicial"),p("Alfa y omega resumen aspectos de la consistencia de las puntuaciones. No son pruebas de unidimensionalidad ni certificados de validez.")))})
  output$interpretacion_conf <- renderUI({
    r<-res_conf(); if(is.null(r))return(NULL); neg<-sum(vapply(r$diag,function(d)sum(d$Correlacion_item_resto<0,na.rm=TRUE),numeric(1)))
    allqu_marco_interpretacion_ui(
      paste0("Se estimaron alfa y omega para ",nrow(r$tabla)," nivel(es) de puntuación."),
      "Estos coeficientes informan sobre consistencia bajo supuestos y modelos diferentes. Un valor mayor no equivale automáticamente a mayor validez y omega no es universalmente 'mejor' que alfa.",
      paste0("Revise conjuntamente el patrón de coeficientes, la dimensionalidad y el diagnóstico por ítem. ",if(neg>0)paste0("Hay ",neg," correlación(es) ítem-resto negativa(s) que requieren revisar codificación, inversión o pertenencia conceptual.") else "No se detectaron correlaciones ítem-resto negativas."),
      "Puede describir la consistencia observada de estas puntuaciones en la muestra y compararla con otras evidencias del instrumento.",
      "No puede concluir unidimensionalidad o validez únicamente a partir de alfa u omega, ni eliminar un ítem solo porque cambie un coeficiente.",
      "Reproduzca los coeficientes en R y revise cualquier ítem señalado junto con su contenido antes de modificar la escala.")
  })
  output$interpretacion_validez_resumen <- renderUI({v<-res_validez_cd();if(is.null(v))return(NULL);div(class="interpretacion-guiada",div(class="interpretacion-bloque interpretacion-evidencia",h5("Lectura inicial"),p("AVE, CR y Fornell-Larcker aportan evidencias parciales derivadas del AFC. La interpretación se integra con la estructura, el contenido y otras fuentes de validez.")))})
  output$interpretacion_validez <- renderUI({v<-res_validez_cd();if(is.null(v))return(NULL); revc<-sum(!grepl("Alcanza ambos", v$convergente$Lectura_referencia, fixed=TRUE)); revd<-if(nrow(v$discriminante))sum(v$discriminante$Criterio_Fornell_Larcker!="Compatible") else 0;allqu_marco_interpretacion_ui(paste0("Se calcularon AVE y CR para ",nrow(v$convergente)," factor(es) y ",nrow(v$discriminante)," comparación(es) discriminantes."),"AVE y CR resumen aspectos de la relación entre indicadores y factores; Fornell-Larcker compara la raíz del AVE con correlaciones latentes.",paste0(revc," factor(es) y ",revd," comparación(es) quedan señalados para revisión según los criterios descriptivos implementados."),"Puede utilizar estos indicadores como parte de una argumentación convergente y discriminante.","No puede afirmar validez convergente o discriminante definitiva por superar un punto de corte aislado.","Revise en R los cálculos y contraste estas evidencias con teoría, contenido y otras fuentes disponibles.")})
  output$interpretacion_invar_resumen <- renderUI({r<-res_invar();if(is.null(r)||!is.null(r$error))return(NULL);div(class="interpretacion-guiada",div(class="interpretacion-bloque interpretacion-evidencia",h5("Lectura inicial"),p(paste0("Se comparó una secuencia de modelos entre los grupos definidos por ",r$grupo,". Los cambios de ajuste son criterios de apoyo, no un veredicto automático."))))})
  output$interpretacion_invar <- renderUI({r<-res_invar();if(is.null(r)||!is.null(r$error))return(NULL);rev<-sum(r$tabla$Lectura_cambio_ajuste[-1]!="Dentro de referencias prácticas");allqu_marco_interpretacion_ui(paste0("Se evaluó una secuencia de invariancia ",if(r$ordinal)"ordinal" else "continua"," entre ",nrow(r$n_grupos)," grupos."),"Cada modelo añade restricciones para estudiar si determinados parámetros pueden considerarse comparables entre grupos.",paste0(if(rev>0)paste0(rev," paso(s) requieren revisión según los cambios de ajuste. ") else "Los cambios de ajuste no señalaron un paso para revisión con los criterios implementados. ","Examine también tamaño de grupos, representación de categorías y sentido sustantivo de las comparaciones."),"Puede describir qué niveles de restricción resultan compatibles con los datos bajo esta especificación.","No puede concluir equivalencia total de los grupos por un único ΔCFI o ΔRMSEA, ni ignorar problemas de representación o convergencia.","Reproduzca la secuencia en R y documente qué comparaciones de puntuaciones quedan justificadas por el nivel de invariancia alcanzado.")})

  refs_afe <- reactive({
    req(res_afe())
    ids <- c("kmo","bartlett","efa","factor_rotation")
    if (!is.null(resultado_paralelo())) ids <- c(ids,"parallel")
    unique(ids)
  })
  output$metodo_refs_afe <- renderUI({
    req(res_afe())
    allqu_metodo_referencias_ui(refs_afe(), "El AFE integra adecuación muestral y esfericidad. La referencia de análisis paralelo solo se incorpora cuando ese procedimiento fue ejecutado.", paquetes=c("psych"))
  })
  refs_afc <- reactive({
    r<-res_afc(); req(r); if(!is.null(r$error)) return(character())
    ord <- !is.null(r$mapa) && "Tipo_medicion" %in% names(r$mapa) && any(r$mapa$Tipo_medicion == "Ordinal", na.rm=TRUE)
    if(ord) c("cfa_ordinal","fit_cfa") else c("fit_cfa")
  })
  output$metodo_refs_afc <- renderUI({
    r<-res_afc(); req(r); if(!is.null(r$error)) return(NULL)
    allqu_metodo_referencias_ui(refs_afc(), "El AFC se documenta junto con el estimador utilizado y los índices de ajuste; la implementación se registra desde lavaan.", paquetes=c("lavaan"))
  })
  output$metodo_refs_conf <- renderUI({
    req(res_conf())
    allqu_metodo_referencias_ui(c("alpha","omega"), "La confiabilidad se resume con alfa y omega sin asumir que estos coeficientes demuestren por sí solos unidimensionalidad o validez.", paquetes=c("psych"))
  })
  output$metodo_refs_validez <- renderUI({
    req(res_validez_cd())
    allqu_metodo_referencias_ui(c("ave","composite_reliability"), "Las evidencias convergentes y discriminantes se derivan del modelo confirmatorio ya estimado.", paquetes=c("lavaan"))
  })

  output$metodo_refs_invar <- renderUI({
    r<-res_invar(); req(r); if(!is.null(r$error)) return(NULL)
    allqu_metodo_referencias_ui(c("invariance","invariance_fit","fit_cfa"), "La invariancia se interpreta comparando modelos de medición progresivamente restringidos entre grupos y usando los cambios de índices de ajuste como criterios de apoyo.", paquetes=c("lavaan"))
  })

  output$exportar_validez_word <- downloadHandler(filename=function() paste0("Yupaq_Validez_CD_",Sys.Date(),".docx"),content=function(file){v<-res_validez_cd();req(v);yupaq_word_validez(file, v)})
  output$exportar_validez_excel <- downloadHandler(filename=function() paste0("Yupaq_Validez_CD_",Sys.Date(),".xlsx"),content=function(file){v<-res_validez_cd();req(v); if(requireNamespace("openxlsx",quietly=TRUE)){wb<-openxlsx::createWorkbook();openxlsx::addWorksheet(wb,"Convergente");openxlsx::writeData(wb,"Convergente",v$convergente[,setdiff(names(v$convergente),"Clave"),drop=FALSE]);openxlsx::addWorksheet(wb,"Discriminante");openxlsx::writeData(wb,"Discriminante",v$discriminante);openxlsx::saveWorkbook(wb,file,overwrite=TRUE)} else yupaq_excel(v$convergente,file)})
  output$exportar_invar_word <- downloadHandler(filename=function() paste0("Yupaq_Invariancia_",Sys.Date(),".docx"),content=function(file){r<-res_invar();req(r,is.null(r$error));yupaq_word_invar(file, r)})
  output$exportar_invar_excel <- downloadHandler(filename=function() paste0("Yupaq_Invariancia_",Sys.Date(),".xlsx"),content=function(file){r<-res_invar();req(r,is.null(r$error));z<-list(Modelos=r$tabla,Grupos=r$n_grupos);if(nrow(r$diag_categorias))z$Categorias<-r$diag_categorias;yupaq_excel(z,file)})

  observeEvent(input$calcular_conf, {
    if (is.null(datos())) showNotification("No hay una base activa para calcular confiabilidad.", type="warning", duration=8)
    else if (!nrow(mapa())) showNotification("No hay ítems/dimensiones registrados para calcular confiabilidad.", type="warning", duration=8)
  }, ignoreInit=TRUE)

  observeEvent(input$agregar_estudio, {
    if (!nzchar(trimws(input$cita %||% ""))) {
      showNotification("Escriba la referencia o cita del antecedente antes de agregarlo.", type="warning", duration=7)
      return()
    }
    ev <- input$evidencias_prev %||% character(0)
    row <- data.frame(
      cita=input$cita, pais=input$pais, n=input$n_prev,
      contenido="contenido"%in%ev, afe="afe"%in%ev, afc="afc"%in%ev, confiabilidad="confiabilidad"%in%ev,
      convergente="convergente"%in%ev, discriminante="discriminante"%in%ev, criterio="criterio"%in%ev, invariancia="invariancia"%in%ev,
      jueces=input$jueces_n, aiken=input$aiken_min, ivc=input$ivc, kmo=input$kmo, bartlett_p=input$bartlett_p,
      factores=input$factores_prev, varianza=input$varianza_prev, carga_min=input$carga_min_prev, comunalidad_min=input$comunalidad_min,
      cfi=input$cfi, tli=input$tli, rmsea=input$rmsea, rmsea_lo=input$rmsea_lo, rmsea_hi=input$rmsea_hi, srmr=input$srmr, chisq=input$chisq, gl=input$df, aic=input$aic, bic=input$bic,
      alpha=input$alpha_prev, omega=input$omega_prev, icc=input$icc_prev, retest=input$retest_prev,
      r_conv=input$r_convergente, r_disc=input$r_discriminante, r_crit=input$r_criterio,
      nivel_invar=input$nivel_invar, dcfi=input$dcfi, drmsea=input$drmsea,
      stringsAsFactors=FALSE
    )
    antecedentes(rbind(antecedentes(), row))
    showNotification("Antecedente agregado.", type="message")
  })

  output$tabla_antecedentes <- renderDT({
    d <- antecedentes(); if (!nrow(d)) return(datatable(data.frame(Mensaje="Aún no hay antecedentes registrados."), rownames=FALSE, options=list(dom="t")))
    cols <- c("cita","pais","n","contenido","afe","afc","confiabilidad","convergente","discriminante","criterio","invariancia","alpha","omega","cfi","tli","rmsea","srmr")
    datatable(d[, intersect(cols,names(d)), drop=FALSE], rownames=FALSE, options=list(scrollX=TRUE,pageLength=10))
  })

  output$descargar_prompt <- downloadHandler(filename=function() "Prompt_IA_Yupaq.txt", content=function(file) writeLines(prompt_ia_yupaq, file, useBytes=TRUE))

  output$semaforo_prev_ui <- renderUI({
    s <- semaforo_antecedentes(antecedentes())
    div(class=paste("semaforo-card",s$nivel), h3(s$titulo), p(s$detalle))
  })

  output$matriz_evidencias_prev <- renderUI({
    d <- antecedentes();
    vals <- c(Contenido=any(d$contenido%in%TRUE), `Estructura interna`=any(d$afe%in%TRUE|d$afc%in%TRUE), Confiabilidad=any(d$confiabilidad%in%TRUE), `Relaciones con otras variables`=any(d$convergente%in%TRUE|d$discriminante%in%TRUE|d$criterio%in%TRUE), Invariancia=any(d$invariancia%in%TRUE))
    div(class="matriz-evidencias", lapply(names(vals), function(nm) div(class="evidencia-chip", span(if(vals[[nm]]) "✓" else "○"), strong(nm))))
  })

  observeEvent(input$archivo, {
    req(input$archivo)
    d <- tryCatch(leer_base_yupaq(input$archivo$datapath, input$archivo$name), error=function(e){showNotification(conditionMessage(e),type="error");NULL})
    if (!is.null(d)) { datos(d); mapa(data.frame(Constructo=character(),Dimension=character(),Item=character(),Proposito=character(),Tipo_medicion=character(),stringsAsFactors=FALSE)); updateSelectizeInput(session,"items_dimension",choices=names(d),server=TRUE); }
  })

  observeEvent(input$proyecto_allqu, {
    req(input$proyecto_allqu)
    p <- tryCatch(readRDS(input$proyecto_allqu$datapath), error=function(e){showNotification("No se pudo leer el proyecto Allqucha.",type="error");NULL})
    if (is.null(p)) return()
    d <- p$datos_preparados %||% p$datos_limpios %||% p$datos_originales
    if (!is.null(d)) datos(as.data.frame(d))
    mp <- p$mapa
    if (!is.null(mp) && nrow(mp) && all(c("Dimension","Item")%in%names(mp))) mapa(unique(data.frame(Constructo=if("Constructo"%in%names(mp)) mp$Constructo else "Instrumento", Dimension=mp$Dimension, Item=mp$Item, Proposito=if("Proposito"%in%names(mp)) mp$Proposito else "establecida", Tipo_medicion=if("Tipo_medicion"%in%names(mp)) mp$Tipo_medicion else "", stringsAsFactors=FALSE)))
    if (!is.null(datos())) { updateSelectizeInput(session,"items_dimension",choices=names(datos()),server=TRUE); }
  })

  output$resumen_base <- renderUI({ d<-datos(); if(is.null(d)) return(p(class="text-muted","Aún no hay base cargada.")); div(class="metricas",div(strong(nrow(d)),span("casos")),div(strong(ncol(d)),span("variables")),div(strong(sum(is.na(d))),span("datos perdidos"))) })
  output$resumen_proyecto <- renderUI({ if(is.null(input$proyecto_allqu)) return(p(class="text-muted","Opcional.")); m<-mapa(); p(paste("Mapa recuperado:",length(unique(m$Dimension)),"dimensión(es),",nrow(m),"asignaciones.")) })
  output$vista_base <- renderDT({ d<-datos(); if(is.null(d)) return(datatable(data.frame(Mensaje="Cargue una base o proyecto Allqucha."),rownames=FALSE,options=list(dom="t"))); datatable(head(d,100),rownames=FALSE,options=list(scrollX=TRUE,pageLength=12)) })

  output$advertencia_proposito_psico <- renderUI({
    if ((input$proposito %||% "instrumental") == "sustantivo") div(class="advertencia-recomendacion", strong("Estudio sustantivo"), p("Yupaq desaconseja convertir un estudio sustantivo en un estudio psicométrico sin una justificación clara. Si el instrumento ya está validado para un contexto equivalente, preserve la versión consolidada y continúe en Allqucha.")) else NULL
  })

  banco_variables_yupaq_ui <- function() {
    d <- datos()
    if (is.null(d) || !ncol(d)) return(div(class="alert alert-warning","Yupaq no está recibiendo una base activa."))
    m <- mapa()
    items <- if(nrow(m)) unique(m$Item[m$Item %in% names(d)]) else character(0)
    div(class="aq24-yupaq-bank",
      div(class="aq24-yupaq-bank-head",strong("Variables recibidas"),span(paste(ncol(d),"en la base ·",length(items),"ítem(s) mapeado(s)"))),
      div(class="aq24-yupaq-tags",lapply(names(d),function(v)
        span(class=paste("aq24-yupaq-tag",if(v%in%items)"es-item" else ""),v)))
    )
  }
  output$banco_variables_yupaq <- renderUI({
    banco_variables_yupaq_ui()
  })
  output$banco_variables_yupaq_conf <- renderUI({
    banco_variables_yupaq_ui()
  })

  observe({
    m <- mapa(); cons <- if(nrow(m)) sort(unique(m$Constructo[nzchar(trimws(m$Constructo))])) else character(0)
    updateSelectInput(session, "constructo_yupaq", choices=c("Seleccione"="", stats::setNames(cons,cons)), selected=if((input$constructo_yupaq %||% "") %in% cons) input$constructo_yupaq else if(length(cons)==1) cons else "")
  })
  mapa_por_constructo <- function(con) {
    m <- mapa()
    con <- con %||% ""
    if (!nrow(m) || !nzchar(con)) return(m[0,,drop=FALSE])
    m[m$Constructo == con,,drop=FALSE]
  }
  mapa_activo <- reactive(mapa_por_constructo(input$constructo_yupaq))
  mapa_afe <- reactive(mapa_por_constructo(input$instrumento_afe))
  mapa_afc <- reactive(mapa_por_constructo(input$instrumento_afc))
  mapa_conf <- reactive(mapa_por_constructo(input$instrumento_conf))
  output$ruta_yupaq <- renderUI({ m<-mapa_activo(); if(!nrow(m)) return(NULL); p<-unique(m$Proposito[nzchar(m$Proposito)]); p<-if(length(p)) p[1] else ""; if(p=="afe") div(class="alert alert-info", strong("Ruta AFE. "), "La ausencia de dimensiones es intencional: Yupaq explorará la estructura.") else if(p=="afc") div(class="alert alert-info", strong("Ruta AFC. "), "Yupaq contrastará la estructura teórica declarada en Allqucha.") else div(class="nota-control", "Estructura establecida: puede evaluar su evidencia psicométrica.") })
  observeEvent(input$agregar_dimension, {
    avisar_validacion(need(nzchar(trimws(input$nombre_dimension %||% "")), "Escriba el nombre de la dimensión."),
                      need(length(input$items_dimension %||% character(0)) > 0, "Seleccione los ítems de la dimensión."))
    nuevo <- data.frame(Constructo="Instrumento", Dimension=input$nombre_dimension, Item=input$items_dimension, Proposito="establecida", Tipo_medicion="", stringsAsFactors=FALSE)
    mapa(unique(rbind(mapa(),nuevo)))
    updateTextInput(session,"nombre_dimension",value="")
    updateSelectizeInput(session,"items_dimension",selected=character(0))
  })
  output$tabla_mapa <- renderDT({ m<-if(isTRUE(getOption("allqu.integrated"))) mapa_activo() else mapa(); if(!nrow(m)) return(datatable(data.frame(Mensaje="Seleccione un instrumento o registre su estructura en Allqucha."),rownames=FALSE,options=list(dom="t"))); datatable(m,rownames=FALSE,options=list(pageLength=20,scrollX=TRUE)) })

  instrumentos_yupaq <- reactive({
    m <- mapa()
    cons <- sort(unique(m$Constructo[nzchar(m$Constructo)]))
    afe_cons <- sort(unique(m$Constructo[m$Proposito == "afe" & nzchar(m$Constructo)]))
    afc_cons <- sort(unique(m$Constructo[m$Proposito == "afc" & nzchar(m$Constructo)]))
    if (!length(afe_cons)) afe_cons <- cons
    if (!length(afc_cons)) afc_cons <- cons
    list(todos=cons, afe=afe_cons, afc=afc_cons)
  })

  output$selector_instrumento_afe <- renderUI({
    z <- instrumentos_yupaq()$afe
    if(!length(z)) return(div(class="alert alert-warning","No hay instrumentos mapeados para AFE. Revise la estructura en Allqucha."))
    selectInput(session$ns("instrumento_afe"),"Instrumento para AFE",
                choices=c("Seleccione"="",stats::setNames(z,z)),
                selected=if(length(z)==1) z else "")
  })
  output$selector_instrumento_afc <- renderUI({
    z <- instrumentos_yupaq()$afc
    if(!length(z)) return(div(class="alert alert-warning","No hay instrumentos mapeados para AFC. Revise la estructura en Allqucha."))
    selectInput(session$ns("instrumento_afc"),"Instrumento para AFC",
                choices=c("Seleccione"="",stats::setNames(z,z)),
                selected=if(length(z)==1) z else "")
  })
  output$selector_instrumento_conf <- renderUI({
    z <- instrumentos_yupaq()$todos
    if(!length(z)) return(div(class="alert alert-warning","No hay instrumentos mapeados para confiabilidad."))
    selectInput(session$ns("instrumento_conf"),"Instrumento o constructo",
                choices=c("Seleccione"="",stats::setNames(z,z)),
                selected=if(length(z)==1) z else "")
  })
  output$selector_items_afe <- renderUI({
    m <- mapa_afe()
    d <- datos()
    if(is.null(d)) return(NULL)
    items <- if(nrow(m)) intersect(unique(m$Item),names(d)) else character(0)
    if(!length(items)) {
      # fallback: permitir seleccionar directamente columnas de la base.
      items <- names(d)[vapply(d,function(x) is.numeric(x)||is.integer(x),logical(1))]
    }
    selectizeInput(session$ns("items_afe"),"Ítems para AFE",
                   choices=stats::setNames(items,items),
                   selected=items,multiple=TRUE,
                   options=list(plugins=list("remove_button"),placeholder="Seleccione tres o más ítems"))
  })

  output$resumen_estructura_afc <- renderUI({
    m <- mapa_afc()
    if (!nrow(m)) return(div(class="alert alert-secondary","Seleccione un instrumento."))
    dims <- unique(m$Dimension[nzchar(m$Dimension)])
    if (!length(dims)) return(div(class="alert alert-warning","Este instrumento no tiene dimensiones teóricas registradas. Use AFE o corrija la estructura en Allqucha."))
    div(class="alert alert-info", strong(length(dims)," dimensión(es) · ",nrow(m)," ítems"),
        p(paste(vapply(dims, function(d) paste0(d, ": ", paste(m$Item[m$Dimension==d], collapse=", ")), character(1)), collapse=" | ")))
  })
  output$resumen_escala_conf <- renderUI({
    m <- mapa_conf()
    if (!nrow(m)) return(div(class="alert alert-secondary","Seleccione el instrumento sobre el que desea calcular confiabilidad."))
    dims <- unique(m$Dimension[nzchar(m$Dimension)])
    div(class="alert alert-info", strong(nrow(m)," ítems"), if(length(dims)) paste("·",length(dims),"dimensión(es)") else "")
  })
  
  resultado_paralelo <- reactiveVal(NULL)
  observeEvent(input$analisis_paralelo, {
    req(datos(), nzchar(input$instrumento_afe %||% ""))
    vars <- input$items_afe
    avisar_validacion(need(length(vars) >= 3, "Seleccione un instrumento con al menos tres ítems para AFE."))
    r <- tryCatch(yupaq_calcular_paralelo(datos(), vars),
                  error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    req(r)
    resultado_paralelo(r)
    guardar_replica_yupaq("paralelo", datos()[vars], list(items = vars))
    updateNumericInput(session, "n_factores", value = r$n_factores)
  })
  output$resultado_paralelo <- renderUI({
    r <- resultado_paralelo()
    if (is.null(r)) return(tags$span(class="text-muted", "Aún no calculado."))
    tagList(tags$p(tags$strong("Sugerencia del análisis paralelo: "), r$n_factores,
                   " factor(es). Puede modificar este número si la teoría y la interpretación lo justifican."),
            downloadButton(session$ns("exportar_paralelo_word"), "Word del análisis paralelo"),
            downloadButton(session$ns("bundle_r_paralelo"), "Reproducir análisis paralelo en R"))
  })

  output$exportar_paralelo_word <- downloadHandler(
    filename = function() "Yupaq_Analisis_paralelo.docx",
    content = function(file) { r <- resultado_paralelo(); req(r); yupaq_word_paralelo(file, r) }
  )
  output$bundle_r_paralelo <- downloadHandler(
    filename = function() "Yupaq_Analisis_paralelo_para_R.zip",
    content = function(file) exportar_replica_yupaq(file, "paralelo", resultado_paralelo())
  )

  observeEvent(input$calcular_afe, {
    req(datos())
    avisar_validacion(need(length(input$items_afe) >= 3, "Seleccione al menos tres ítems para el AFE."))
    cfg <- list(items = input$items_afe, n_factores = input$n_factores, rotacion = input$rotacion)
    r <- tryCatch(yupaq_calcular_afe(datos(), cfg),
                  error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    req(r)
    if (r$n < 20L) showNotification("Hay muy pocos casos completos para un AFE estable.", type = "warning")
    previo <- res_afe()
    if (!is.null(previo) && (!identical(as.integer(previo$n_factores), as.integer(r$n_factores)) ||
                             !identical(previo$rotacion, r$rotacion))) afe_anterior(previo)
    guardar_replica_yupaq("afe", datos()[cfg$items], cfg)
    res_afe(r)
  })
  codigo_r_afe <- reactive({
    r <- res_afe(); req(r); vars <- names(r$datos)
    pa <- if (!is.null(resultado_paralelo())) paste0("set.seed(2026)\npsych::fa.parallel(datos, fa = \"fa\", fm = \"minres\", plot = FALSE, n.iter = 50)\n\n") else ""
    paste0(
      pa,
      "R <- cor(datos)\n",
      "psych::KMO(R)\n",
      "psych::cortest.bartlett(R, n = nrow(datos))\n\n",
      "ajuste_afe <- psych::fa(datos, nfactors = ", r$n_factores, ", rotate = \"", r$rotacion, "\", fm = \"minres\")\n",
      "print(ajuste_afe$loadings)\n",
      "ajuste_afe$communality"
    )
  })
  output$codigo_afe <- renderUI({
    r<-res_afe(); if(is.null(r)) return(NULL)
    allqu_reproducir_r_ui(codigo_r_afe(), decision=paste0("AFE de ", length(r$vars), " ítems, ", r$n_factores, " factor(es), rotación ", r$rotacion, "."), analisis="Análisis factorial exploratorio", resultados_clave=tags$ul(tags$li(paste0("KMO mostrado en Yupaq: ", sprintf("%.3f", r$kmo))), tags$li("Compruebe la prueba de Bartlett, las cargas y las comunalidades.")))
  })
  output$datos_r_afe_info <- renderUI({ r<-res_afe(); if(is.null(r)) return(NULL); allqu_resumen_dataset_ui(r$datos, c("Se conservaron los ítems seleccionados.", "Los ítems se convirtieron a numéricos para el AFE.", "El AFE utilizó casos completos en esos ítems.")) })
  output$datos_r_afe_rds <- downloadHandler(filename=function() "datos_afe.rds", content=function(file){r<-res_afe();req(r);saveRDS(r$datos,file)})
  output$datos_r_afe_csv <- downloadHandler(filename=function() "datos_afe.csv", content=function(file){r<-res_afe();req(r);utils::write.csv(r$datos,file,row.names=FALSE,fileEncoding="UTF-8")})
  output$bundle_r_afe <- downloadHandler(filename=function() "Yupaq_AFE_para_R.zip", content = function(file) exportar_replica_yupaq(file, "afe", res_afe()))

  output$resumen_afe <- renderUI({ r<-res_afe(); if(is.null(r)) return(NULL); pval<-if(is.null(r$bart)) NA else r$bart$p.value; div(class="metricas",div(strong(sprintf("%.3f",r$kmo)),span("KMO")),div(strong(if(is.finite(pval)) allqu_p_apa(pval) else "NA"),span("Bartlett p")),div(strong(r$n),span("casos completos"))) })
  output$cargas_afe <- renderDT({ r<-res_afe(); req(r); L<-as.data.frame(unclass(r$fit$loadings)); L$Item<-rownames(L); yupaq_dt_apa(L[,c("Item",setdiff(names(L),"Item"))]) |> formatRound(setdiff(names(L),"Item"),3) })
  output$comunalidades_afe <- renderDT({ r<-res_afe(); req(r); h2<-r$fit$communality; tab<-data.frame(Item=names(h2),Comunalidad=as.numeric(h2),check.names=FALSE); yupaq_dt_apa(tab) |> formatRound("Comunalidad",3) })


  grafico_afe_cargas_obj <- reactive({
    r <- res_afe(); req(r); yupaq_figura_afe(r)
  })
  grafico_afe_paralelo_obj <- reactive({
    pa <- resultado_paralelo(); req(pa, length(pa$fa_values)); yupaq_figura_paralelo(pa)
  })
  output$grafico_afe_cargas<-renderPlot({print(grafico_afe_cargas_obj())})
  output$grafico_afe_paralelo<-renderPlot({print(grafico_afe_paralelo_obj())})
  output$graficos_afe_ui<-renderUI({
    r<-res_afe(); if(is.null(r))return(NULL)
    L<-as.data.frame(unclass(r$fit$loadings)); A<-abs(as.matrix(L)); top<-apply(A,1,max,na.rm=TRUE); second<-if(ncol(A)>=2)apply(A,1,function(z)sort(z,decreasing=TRUE)[2])else rep(0,nrow(A)); complejos<-sum(is.finite(top)&is.finite(second)&top>=.30&second>=.30&(top-second)<.20); salientes<-colSums(A>=.30,na.rm=TRUE); pocos<-names(salientes)[salientes<2]; mayores1<-sum(A>1,na.rm=TRUE)
    comparar_soluciones <- function(z){
      B<-abs(as.matrix(as.data.frame(unclass(z$fit$loadings)))); topz<-apply(B,1,max,na.rm=TRUE); secondz<-if(ncol(B)>=2)apply(B,1,function(q)sort(q,decreasing=TRUE)[2])else rep(0,nrow(B)); salz<-colSums(B>=.30,na.rm=TRUE)
      list(factores=z$n_factores, salientes=salz, complejos=sum(topz>=.30&secondz>=.30&(topz-secondz)<.20,na.rm=TRUE), pocos=sum(salz<2,na.rm=TRUE), mayores1=sum(B>1,na.rm=TRUE))
    }
    ant<-afe_anterior(); comparacion<-NULL
    if(!is.null(ant)){
      a<-comparar_soluciones(ant); b<-comparar_soluciones(r)
      comparacion<-htmltools::tags$details(class="ayuda-plegable",htmltools::tags$summary(htmltools::tags$strong("Comparar con la solución AFE anterior")),htmltools::div(class="ayuda-contenido",htmltools::p(paste0("Solución anterior: ",a$factores," factor(es), ",a$complejos," ítem(s) complejo(s), ",a$pocos," factor(es) con menos de dos ítems salientes y ",a$mayores1," carga(s) > 1.")),htmltools::p(paste0("Solución actual: ",b$factores," factor(es), ",b$complejos," ítem(s) complejo(s), ",b$pocos," factor(es) con menos de dos ítems salientes y ",b$mayores1," carga(s) > 1.")),htmltools::p("La comparación resume estructura e interpretabilidad; no selecciona automáticamente una solución. Integre análisis paralelo, comunalidades, contenido de los ítems y teoría.")))
    }
    tagList(
      comparacion,
      if(!is.null(resultado_paralelo()) && length(resultado_paralelo()$fa_values)) div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("png_afe_paralelo"),"Descargar análisis paralelo PNG")),plotOutput(session$ns("grafico_afe_paralelo"),height="350px")) else div(class="alert alert-secondary","Calcule el análisis paralelo para visualizar la comparación entre valores propios observados y simulados."),
      div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("png_afe_cargas"),"Descargar mapa de cargas PNG")),plotOutput(session$ns("grafico_afe_cargas"),height=max(360,45*nrow(L))),
        allqu_lectura_grafico_ui("Cada celda representa la carga de un ítem en un factor. El color y el valor permiten reconocer cargas principales, secundarias y patrones de agrupamiento.",paste0("Con el criterio descriptivo |carga| ≥ .30, los factores tienen ",paste(salientes,collapse=", ")," ítems salientes. Se detectan ",complejos," ítem(s) con dos cargas ≥ .30 y diferencia < .20",if(length(pocos))paste0("; factor(es) con menos de dos ítems salientes: ",paste(pocos,collapse=", "))else "",if(mayores1)paste0("; además ",mayores1," carga(s) > 1 merecen revisar la solución completa y las comunalidades.")else "."),"Revise contenido de ítems, comunalidades, cargas cruzadas, número de indicadores por factor y coherencia con el análisis paralelo y la teoría.","Una estructura visualmente limpia, KMO alto o Bartlett significativo no demuestran validez ni hacen que un número de factores sea automáticamente correcto.","pedagogico"))
    )
  })
  output$png_afe_cargas<-downloadHandler(filename=function()paste0("Yupaq_AFE_cargas_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_afe_cargas_obj(), 8, max(5,0.38*nrow(unclass(res_afe()$fit$loadings)))))
  output$png_afe_paralelo<-downloadHandler(filename=function()paste0("Yupaq_AFE_paralelo_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_afe_paralelo_obj(), 9, 5.5))

  observeEvent(input$calcular_afc, {
    m <- mapa_afc(); req(datos()); avisar_validacion(need(nrow(m) > 0, "Seleccione un instrumento para AFC."))
    d <- datos()
    r <- yupaq_calcular_afc(d, m)
    if (is.null(r$error)) guardar_replica_yupaq("afc", d[unique(m$Item)], list(mapa = m))
    res_afc(r)
    if (is.null(r$error)) { res_validez_cd(NULL); res_invar(NULL) }
  })
  codigo_r_afc <- reactive({
    r<-res_afc(); req(r,is.null(r$error)); ord<-length(r$ordinales %||% character(0))>0
    modelo_txt <- gsub("\n","\\n",r$modelo,fixed=TRUE)
    ajuste <- if(ord) paste0("ajuste <- lavaan::cfa(modelo, data = datos, ordered = c(", paste(sprintf('"%s"',r$ordinales),collapse=", "), "), estimator = \"WLSMV\", std.lv = TRUE)") else "ajuste <- lavaan::cfa(modelo, data = datos, missing = \"fiml\", estimator = \"MLR\", std.lv = TRUE)"
    paste0("modelo <- \"",modelo_txt,"\"\n",ajuste,"\n\nlavaan::fitMeasures(ajuste)\nlavaan::parameterEstimates(ajuste, standardized = TRUE)")
  })
  output$codigo_afc <- renderUI({
    r<-res_afc(); if(is.null(r)||!is.null(r$error)) return(NULL)
    est<-if(length(r$ordinales %||% character(0))) "WLSMV para ítems ordinales" else "MLR con FIML para datos faltantes"
    allqu_reproducir_r_ui(codigo_r_afc(), decision=paste0("AFC con ",length(unique(r$mapa$Dimension))," dimensión(es) y ",nrow(r$mapa)," ítems; ",est,"."), analisis="Análisis factorial confirmatorio", resultados_clave=tags$ul(tags$li("Compare CFI, TLI, RMSEA y SRMR conjuntamente."),tags$li("Compruebe también las cargas completamente estandarizadas.")))
  })
  output$datos_r_afc_info <- renderUI({ r<-res_afc(); if(is.null(r)||!is.null(r$error)) return(NULL); allqu_resumen_dataset_ui(r$datos, c("Se conservaron únicamente los ítems incluidos en el modelo.", if(length(r$ordinales)) paste0("Ítems tratados como ordinales en lavaan: ",paste(r$ordinales,collapse=", "),".") else "Los indicadores se estimaron como continuos con MLR.", if(length(r$ordinales)) "WLSMV utiliza el tratamiento ordinal configurado; no se aplicó eliminación global de casos desde esta exportación." else "FIML conserva la información disponible según la estimación de lavaan.")) })
  output$datos_r_afc_rds <- downloadHandler(filename=function() "datos_afc.rds", content=function(file){r<-res_afc();req(r,is.null(r$error));saveRDS(r$datos,file)})
  output$datos_r_afc_csv <- downloadHandler(filename=function() "datos_afc.csv", content=function(file){r<-res_afc();req(r,is.null(r$error));utils::write.csv(r$datos,file,row.names=FALSE,fileEncoding="UTF-8")})
  output$bundle_r_afc <- downloadHandler(filename=function() "Yupaq_AFC_para_R.zip", content = function(file) exportar_replica_yupaq(file, "afc", res_afc()))

  output$estado_afc <- renderUI({ r<-res_afc(); if(is.null(r)) return(NULL); if(!is.null(r$error)) return(div(class="advertencia-fuerte",strong("No fue posible calcular el AFC"),p(r$error))); div(class="diagnostico-ok",strong("✓ AFC calculado"),p("Revise conjuntamente CFI, TLI, RMSEA, SRMR, cargas y coherencia teórica. Ningún índice aislado demuestra validez.")) })
  output$ajuste_afc <- renderDT({
    r<-res_afc(); req(r,!is.null(r$fit))
    etiquetas <- c(
      "chisq.scaled"="χ² escalado", "df.scaled"="gl escalados", "pvalue.scaled"="p del χ² escalado",
      "cfi.robust"="CFI robusto", "tli.robust"="TLI robusto", "rmsea.robust"="RMSEA robusto",
      "srmr"="SRMR", "aic"="AIC", "bic"="BIC"
    )
    vals <- as.numeric(r$fit); nms <- names(r$fit); ok <- is.finite(vals)
    tab <- data.frame(Indicador=unname(etiquetas[nms[ok]]), Valor=vals[ok], check.names=FALSE)
    yupaq_dt_apa(tab) |> formatRound("Valor",3)
  })
  output$cargas_afc <- renderDT({
    r<-res_afc(); req(r,!is.null(r$cargas))
    d <- r$cargas
    tab <- data.frame(
      Factor=d$lhs, Ítem=d$rhs, B=d$est, EE=d$se, p=d$pvalue,
      `Carga estandarizada`=d$std.all, check.names=FALSE
    )
    yupaq_dt_apa(tab) |> formatRound(c("B","EE","Carga estandarizada"),3) |> formatSignif("p",3)
  })


  grafico_afc_obj<-reactive({
    r <- res_afc(); req(r, is.null(r$error), nrow(r$cargas)>0); yupaq_figura_afc(r)
  })
  output$grafico_afc<-renderPlot({print(grafico_afc_obj())})
  output$graficos_afc_ui<-renderUI({
    r<-res_afc();if(is.null(r)||!is.null(r$error))return(NULL); cargas<-r$cargas$std.all; bajas<-sum(is.finite(cargas)&abs(cargas)<.40); rango<-range(cargas[is.finite(cargas)],na.rm=TRUE)
    div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("png_afc"),"Descargar PNG")),plotOutput(session$ns("grafico_afc"),height=max(380,35*nrow(r$cargas))),allqu_lectura_grafico_ui("Cada punto representa una carga completamente estandarizada del modelo confirmatorio y se agrupa por factor.",paste0("Las cargas observadas van de ",sprintf("%.2f",rango[1])," a ",sprintf("%.2f",rango[2]),"; ",bajas," carga(s) tienen |λ| < .40 como señal descriptiva para revisión."),"Revise cargas relativamente débiles o inesperadas junto con CFI, TLI, RMSEA, SRMR, residuos y fundamento teórico.","Una carga elevada o un índice de ajuste favorable no valida por sí solo el instrumento ni justifica reespecificaciones automáticas.","comunicacion"))
  })
  output$png_afc<-downloadHandler(filename=function()paste0("Yupaq_AFC_cargas_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_afc_obj(), 9, max(5,0.32*nrow(res_afc()$cargas))))

  observeEvent(input$calcular_conf, {
    m <- mapa_conf(); req(datos()); avisar_validacion(need(nrow(m) > 0, "Seleccione un instrumento para confiabilidad."))
    r <- yupaq_calcular_conf(datos(), m)
    guardar_replica_yupaq("conf", r$datos, list(mapa = m))
    res_conf(r)
    updateSelectInput(session, "escala_diag", choices = names(r$diag), selected = names(r$diag)[1])
  })
  output$estado_conf <- renderUI({ r<-res_conf(); if(is.null(r)) return(NULL); div(class="diagnostico-ok",strong("✓ Confiabilidad calculada"),p("Alfa y omega no demuestran unidimensionalidad ni validez. Interprételos junto con la estructura interna y el sustento teórico.")) })
  output$tabla_conf <- renderDT({ r<-res_conf(); req(r); yupaq_dt_apa(r$tabla) |> formatRound(c("Alfa","Omega"),3) })
  output$tabla_items_diag <- renderDT({ r<-res_conf(); req(r,input$escala_diag); d<-r$diag[[input$escala_diag]]; yupaq_dt_apa(d) |> formatRound("Correlacion_item_resto",3) })


  grafico_conf_obj<-reactive({
    r <- res_conf(); req(r, input$escala_diag); yupaq_figura_conf(r, input$escala_diag)
  })
  output$grafico_conf<-renderPlot({print(grafico_conf_obj())})
  output$graficos_conf_ui<-renderUI({
    r<-res_conf();if(is.null(r)||is.null(input$escala_diag)||!nzchar(input$escala_diag))return(NULL);d<-r$diag[[input$escala_diag]];neg<-sum(d$Correlacion_item_resto<0,na.rm=TRUE);bajo<-if(nrow(d))d$Item[which.min(d$Correlacion_item_resto)]else ""
    div(class="aq-plot-panel",div(class="aq-plot-download",downloadButton(session$ns("png_conf"),"Descargar PNG")),plotOutput(session$ns("grafico_conf"),height=max(360,30*nrow(d))),allqu_lectura_grafico_ui("Cada punto muestra cuánto se relaciona un ítem con el puntaje construido a partir de los demás ítems de la escala seleccionada.",paste0(neg," ítem(s) tienen correlación ítem-resto negativa; el valor más bajo corresponde a ",bajo,"."),"Revise primero codificación, inversión, pertenencia conceptual y dimensionalidad. Compare cualquier señal estadística con el contenido del ítem.","Una correlación ítem-resto baja o un aumento de alfa al retirar un ítem no es una orden automática para eliminarlo; alfa u omega tampoco demuestran validez.","diagnostico"))
  })
  output$png_conf<-downloadHandler(filename=function()paste0("Yupaq_confiabilidad_items_",Sys.Date(),".png"),content=function(file)allqu_guardar_png_r(file, grafico_conf_obj(), 9, max(5,0.28*nrow(res_conf()$diag[[input$escala_diag]]))))
  for (nm in c("png_afe_paralelo","png_afe_cargas","png_afc","png_conf","png_validez","png_invar")) outputOptions(output,nm,suspendWhenHidden=FALSE)

  codigo_r_conf <- reactive({
    r<-res_conf(); req(r); m<-r$mapa
    alpha_fun <- paste0(
      "alpha_allqu <- function(dat) {\n",
      "  x <- as.data.frame(lapply(dat, function(z) suppressWarnings(as.numeric(as.character(z)))))\n",
      "  x <- x[complete.cases(x), , drop = FALSE]\n",
      "  k <- ncol(x); if (k < 2 || nrow(x) < 3) return(NA_real_)\n",
      "  vars <- vapply(x, var, numeric(1), na.rm = TRUE)\n",
      "  total <- rowSums(x); vt <- var(total, na.rm = TRUE)\n",
      "  if (!is.finite(vt) || vt <= 0) return(NA_real_)\n",
      "  (k/(k-1)) * (1 - sum(vars, na.rm=TRUE)/vt)\n",
      "}\n\n")
    bloques <- lapply(unique(m$Dimension), function(di) {
      vars <- unique(m$Item[m$Dimension==di]); vars <- vars[vars %in% names(r$datos)]; if(length(vars)<2) return(NULL)
      paste0("# Dimensión: ",di,"\nitems <- datos[c(",paste(sprintf('"%s"',vars),collapse=", "),")]\nalpha_allqu(items)\npsych::omega(as.data.frame(lapply(items, function(z) as.numeric(as.character(z)))), plot = FALSE)$omega.tot")
    })
    totalvars<-unique(m$Item); totalvars<-totalvars[totalvars%in%names(r$datos)]
    total<-if(length(totalvars)>=2) paste0("# Constructo completo\nitems_total <- datos[c(",paste(sprintf('"%s"',totalvars),collapse=", "),")]\nalpha_allqu(items_total)\npsych::omega(as.data.frame(lapply(items_total, function(z) as.numeric(as.character(z)))), plot = FALSE)$omega.tot") else NULL
    paste(c(alpha_fun,Filter(Negate(is.null),bloques),total),collapse="\n\n")
  })
  output$codigo_conf <- renderUI({
    r<-res_conf(); if(is.null(r)) return(NULL)
    allqu_reproducir_r_ui(codigo_r_conf(), decision="Recalcular alfa y omega para las mismas dimensiones y el constructo analizados en Yupaq.", analisis="Confiabilidad", resultados_clave=tags$ul(lapply(seq_len(nrow(r$tabla)),function(i) tags$li(paste0(r$tabla$Nivel[i]," · ",r$tabla$Escala[i],": α = ",sprintf("%.3f",r$tabla$Alfa[i]),"; ω = ",ifelse(is.finite(r$tabla$Omega[i]),sprintf("%.3f",r$tabla$Omega[i]),"NA"))))))
  })
  output$datos_r_conf_info <- renderUI({r<-res_conf();if(is.null(r))return(NULL);allqu_resumen_dataset_ui(r$datos,c("Se conservaron los ítems del instrumento seleccionado.","El alfa interno de Yupaq usa casos completos dentro de cada conjunto de ítems; omega usa la preparación numérica mostrada en el script."))})
  output$datos_r_conf_rds <- downloadHandler(filename=function() "datos_confiabilidad.rds",content=function(file){r<-res_conf();req(r);saveRDS(r$datos,file)})
  output$datos_r_conf_csv <- downloadHandler(filename=function() "datos_confiabilidad.csv",content=function(file){r<-res_conf();req(r);utils::write.csv(r$datos,file,row.names=FALSE,fileEncoding="UTF-8")})
  output$bundle_r_conf <- downloadHandler(filename=function() "Yupaq_Confiabilidad_para_R.zip",content = function(file) exportar_replica_yupaq(file, "conf", res_conf()))


  output$semaforo_integrado <- renderUI({
    s<-semaforo_antecedentes(antecedentes()); mensajes<-c(s$detalle)
    if(!is.null(res_conf())) mensajes<-c(mensajes,"La confiabilidad fue estimada; interprete alfa y omega junto con estructura y contenido, sin usarlos como certificados de validez.")
    if(!is.null(res_afc()) && is.null(res_afc()$error)) mensajes<-c(mensajes,"El AFC está disponible; valore conjuntamente índices de ajuste, cargas y sustento teórico.")
    if(!is.null(res_validez_cd())) mensajes<-c(mensajes,"Se calcularon evidencias convergentes y discriminantes; los criterios implementados señalan aspectos para revisar, no validan por sí solos el instrumento.")
    if(!is.null(res_invar()) && is.null(res_invar()$error)) mensajes<-c(mensajes,"La invariancia fue evaluada como una secuencia de modelos; los cambios de ajuste son evidencia de apoyo y requieren interpretación contextual.")
    div(class="semaforo-card",h3("Panorama de evidencias"),p(paste(mensajes,collapse=" ")),p(class="text-muted","Esta síntesis organiza evidencias y vacíos. No convierte puntos de corte aislados en una decisión automática de validez."))
  })


  output$riesgos_ui <- renderUI({
    riesgos<-list();
    if(isTRUE(input$mismo_contexto)) riesgos<-c(riesgos,"Modificar un instrumento consolidado puede descalibrarlo y romper la comparabilidad con la evidencia previa.")
    if((input$proposito%||%"instrumental")=="sustantivo") riesgos<-c(riesgos,"Yupaq desaconseja una revalidación psicométrica completa en un estudio sustantivo cuando el instrumento ya está validado para un contexto equivalente.")
    if(!is.null(res_conf())){ d<-do.call(rbind,res_conf()$diag); if(any(d$Posible_inverso,na.rm=TRUE)) riesgos<-c(riesgos,"Se detectaron correlaciones ítem-resto negativas. Revise posibles ítems inversos o problemas de correspondencia con la dimensión.") }
    if(!length(riesgos)) riesgos<-"No se han identificado riesgos adicionales con la información actualmente registrada. Esto no equivale a certificar validez."
    tags$ul(lapply(riesgos,tags$li))
  })

  output$tabla_usos <- renderDT({
    nivel_prev<-semaforo_antecedentes(antecedentes())$nivel
    base_r<-if(nivel_prev=="verde") c("Bajo","Bajo","Moderado","Moderado","Moderado","Alto","Alto","Alto") else if(nivel_prev=="amarillo") c("Bajo","Moderado","Alto","Alto","Alto","Alto","Alto","Muy alto") else c("Moderado","Alto","Muy alto","Muy alto","Muy alto","Muy alto","Muy alto","Muy alto")
    usos<-c("Descriptivos","Correlaciones","Comparaciones entre grupos","Regresión","Modelos estructurales","Perfiles latentes","Medición longitudinal","Decisiones individuales")
    yupaq_dt_apa(data.frame(Uso=usos,Riesgo=base_r))
  })

  output$ficha_ui <- renderUI({
    ant<-antecedentes(); conf<-res_conf(); afc<-res_afc();
    tagList(
      h4("Antecedentes registrados"), p(paste(nrow(ant),"estudio(s)")),
      if(nrow(ant)) tags$ul(lapply(seq_len(nrow(ant)),function(i) tags$li(paste(ant$cita[i],"n =",ant$n[i],if(is.finite(ant$alpha[i]))paste0("; α = ",sprintf("%.3f",ant$alpha[i])) else "",if(is.finite(ant$cfi[i]))paste0("; CFI = ",sprintf("%.3f",ant$cfi[i])) else "",if(is.finite(ant$rmsea[i]))paste0("; RMSEA = ",sprintf("%.3f",ant$rmsea[i])) else "")))) else NULL,
      h4("Resultados actuales"),
      if(!is.null(conf)) tags$ul(lapply(seq_len(nrow(conf$tabla)),function(i) tags$li(paste(conf$tabla$Nivel[i],conf$tabla$Escala[i],": α =",round(conf$tabla$Alfa[i],3),"; ω =",round(conf$tabla$Omega[i],3))))) else p("Confiabilidad no calculada."),
      if(!is.null(afc) && is.null(afc$error)) p("AFC calculado. Consulte la tabla de ajuste, las cargas y la interpretación para construir su propia comunicación de resultados.") else p("AFC no calculado."),
      if(!is.null(res_validez_cd())) p("Evidencias convergentes/discriminantes calculadas: consulte AVE, CR y Fornell y Larcker.") else NULL,
      if(!is.null(res_invar()) && is.null(res_invar()$error)) p(if(inv$ordinal) "Invariancia factorial ordinal evaluada hasta igualdad conjunta de cargas y umbrales." else "Invariancia factorial continua evaluada hasta el nivel escalar.") else NULL,
      h4("Aspectos para discutir"), tags$ul(tags$li("Comparar la evidencia actual con los antecedentes registrados."),tags$li("Justificar cualquier diferencia en la estructura factorial."),tags$li("No interpretar mejoras estadísticas como mejoras automáticas del instrumento."),tags$li("Explicitar evidencias no evaluadas y sus implicancias."))
    )
  })
  observeEvent(resultado_paralelo(), {
    r <- resultado_paralelo()
    if (!is.null(r) && is.null(r$error) && !is.null(contextos_replica()$paralelo)) {
      allqu_anotar_receta_r(session, exportar_replica_yupaq(NULL, "paralelo", r))
    }
  }, ignoreInit = TRUE)
  observeEvent(res_afe(), {
    r <- res_afe()
    if (!is.null(r) && is.null(r$error) && !is.null(contextos_replica()$afe)) {
      allqu_anotar_receta_r(session, exportar_replica_yupaq(NULL, "afe", r))
    }
  }, ignoreInit = TRUE)
  observeEvent(res_afc(), {
    r <- res_afc()
    if (!is.null(r) && is.null(r$error) && !is.null(contextos_replica()$afc)) {
      allqu_anotar_receta_r(session, exportar_replica_yupaq(NULL, "afc", r))
    }
  }, ignoreInit = TRUE)
  observeEvent(res_conf(), {
    r <- res_conf()
    if (!is.null(r) && is.null(r$error) && !is.null(contextos_replica()$conf)) {
      allqu_anotar_receta_r(session, exportar_replica_yupaq(NULL, "conf", r))
    }
  }, ignoreInit = TRUE)
  observeEvent(res_validez_cd(), {
    r <- res_validez_cd()
    if (!is.null(r) && is.null(r$error) && !is.null(contextos_replica()$afc)) {
      allqu_anotar_receta_r(session, exportar_replica_yupaq(NULL, "validez", r))
    }
  }, ignoreInit = TRUE)
  observeEvent(res_invar(), {
    r <- res_invar()
    if (!is.null(r) && is.null(r$error) && !is.null(contextos_replica()$invar)) {
      allqu_anotar_receta_r(session, exportar_replica_yupaq(NULL, "invar", r))
    }
  }, ignoreInit = TRUE)

  output$exportar_afe_word <- downloadHandler(filename=function() paste0("Yupaq_AFE_",Sys.Date(),".docx"), content=function(file){r<-res_afe();req(r);yupaq_word_afe(file, r, !is.null(resultado_paralelo()))})
  output$exportar_afe_excel <- downloadHandler(filename=function() paste0("Yupaq_AFE_",Sys.Date(),".xlsx"), content=function(file){r<-res_afe();req(r);L<-as.data.frame(unclass(r$fit$loadings));L$Item<-rownames(L);h<-r$fit$communality;com<-data.frame(Item=names(h),Comunalidad=as.numeric(h),check.names=FALSE);yupaq_excel(list(Cargas=L,Comunalidades=com),file)})
  output$exportar_afc_word <- downloadHandler(filename=function() paste0("Yupaq_AFC_",Sys.Date(),".docx"), content=function(file){r<-res_afc();req(r,!is.null(r$cargas));yupaq_word_afc(file, r)})
  output$exportar_afc_excel <- downloadHandler(filename=function() paste0("Yupaq_AFC_",Sys.Date(),".xlsx"), content=function(file){r<-res_afc();req(r,!is.null(r$cargas));aj<-data.frame(Indicador=names(r$fit),Valor=as.numeric(r$fit));yupaq_excel(list(Cargas=r$cargas,Ajuste=aj),file)})
  output$exportar_conf_word <- downloadHandler(filename=function() paste0("Yupaq_Confiabilidad_",Sys.Date(),".docx"), content=function(file){r<-res_conf();req(r);yupaq_word_conf(file, r)})
  output$exportar_conf_excel <- downloadHandler(filename=function() paste0("Yupaq_Confiabilidad_",Sys.Date(),".xlsx"), content=function(file){r<-res_conf();req(r);dg<-do.call(rbind,lapply(names(r$diag),function(nm)cbind(Escala=nm,r$diag[[nm]])));yupaq_excel(list(Confiabilidad=r$tabla,Diagnostico_items=dg),file)})
  output$descargar_ficha <- downloadHandler(filename=function()"Ficha_Yupaq.csv",content=function(file){ ant<-antecedentes(); if(!nrow(ant)) ant<-data.frame(Mensaje="Sin antecedentes registrados"); utils::write.csv(ant,file,row.names=FALSE,fileEncoding="UTF-8") })

  output$estado_lateral <- renderUI({
    d<-datos(); a<-antecedentes(); tagList(strong("Estado"),p(paste(nrow(a),"antecedente(s) registrados")),p(if(is.null(d))"Base actual no cargada" else paste(nrow(d),"casos ·",ncol(d),"variables")),hr(),strong("Principio"),p(class="text-muted","Evidencia acumulada → análisis actual → integración del riesgo"))
  })
}

