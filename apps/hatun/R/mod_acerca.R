# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_acerca_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    div(
      class = "barra-contextual",
      div(
        h2("Acerca de Hatun Allqu"),
        p("Autoría, propósito, motor estadístico y principios metodológicos.")
      )
    ),

    bslib::card(
      fill = FALSE,
      class = "card-seccion tarjeta-destacada",
      bslib::card_header("Hatun Allqu"),
      p(tags$strong("Desarrollo de la propuesta y diseño metodológico")),
      p("Dirección: Geraldo César Flores Suárez. Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic)."),
      p(tags$strong("Motor estadístico")),
      p("R, Shiny y paquetes especializados de software libre"),
      p(tags$strong("Asistencia y revisión del código")),
      p("Allqu Ayllu fue concebido y dirigido por Geraldo César Flores Suárez. El código y los documentos (textos de ayuda, guías, bases de ejemplo y documentación) fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo su dirección, revisión y validación. Estas revisiones mediante IA no sustituyen una revisión humana externa independiente."),
      p("Allqu Ayllu nació para que estudiantes y docentes no tengan que pedir código cada vez que necesitan un análisis, sobre todo a una inteligencia artificial, como hoy es frecuente. Un código generado a pedido no siempre es correcto, cambia de una consulta a otra y rara vez queda revisado. Aquí cada resultado viene acompañado de un proyecto en R que lo reproduce paso a paso. Ese código es abierto y está pensado para ser examinado: invitamos a especialistas en estadística y psicometría a revisarlo, validarlo y reportar cualquier error o mejora. Allqu Ayllu nació también para ser mejorado: cualquier persona puede estudiar su código, corregirlo o ampliarlo, con o sin ayuda de una IA, conforme a la licencia GPL-3."),
      p(tags$strong("Propósito")),
      p("Guiar la construcción, diagnóstico e interpretación de modelos estadísticos avanzados y acompañar su reproducción progresiva en R"),
      div(
        class = "mensaje-inicial",
        "Hatun Allqu utiliza un algoritmo explícito de reglas para orientar la construcción de modelos. No sustituye el juicio metodológico, la interpretación sustantiva ni la responsabilidad del investigador."
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ ¿Qué es Hatun Allqu y cómo funciona?"),
      div(
        class = "ayuda-contenido",
        p("Hatun Allqu es una aplicación de modelamiento estadístico avanzado orientada principalmente a la investigación cuantitativa en Psicología y Educación."),
        p("En lugar de exigir que el usuario conozca previamente la sintaxis o el nombre exacto del modelo, reconstruye la estructura del estudio mediante preguntas claras y aplica reglas metodológicas transparentes."),
        p("Los cálculos son realizados mediante R y paquetes especializados de software libre. Hatun Allqu organiza la construcción del modelo, el diagnóstico, las tablas, los gráficos y las orientaciones metodológicas."),
        p("Los procedimientos hacen visible su traducción a R para que el usuario pueda reproducirlos, comprender el código y continuar con mayor autonomía fuera de la interfaz.")
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Familia Allqu"),
      div(
        class = "ayuda-contenido",
        tags$dl(
          tags$dt("Allqucha"),
          tags$dd("Preparación de bases, libros de códigos, cálculo de puntajes por dimensiones o puntajes totales y evaluación de confiabilidad de las variables derivadas."),
          tags$dt("Allqu"),
          tags$dd("Análisis estadísticos habituales, tablas, gráficos y apoyo para la comunicación de resultados."),
          tags$dt("Hatun Allqu"),
          tags$dd("Modelamiento avanzado guiado: modelos mixtos y multinivel, perfiles latentes, mediación, moderación y trayectorias longitudinales."),
          tags$dt("Yupaq Allqu"),
          tags$dd("Evaluación de validez y confiabilidad para instrumentos adaptados, traducidos o desarrollados con experiencia teórica amplia. También incluirá advertencias explícitas cuando el proceso de creación presente menor solidez metodológica.")
        )
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Filosofía"),
      div(
        class = "ayuda-contenido",
        tags$ul(
          tags$li("La estadística está al servicio de las preguntas de investigación"),
          tags$li("El modelo debe derivarse de la estructura real del estudio y no de la familiaridad del usuario con una técnica"),
          tags$li("Las decisiones metodológicas corresponden al investigador"),
          tags$li("Las reglas de orientación deben ser explícitas, revisables y comprensibles"),
          tags$li("La complejidad del modelo solo debe aumentar cuando el diseño y la evidencia lo justifican"),
          tags$li("La comunicación de los resultados debe ser clara, precisa y parsimoniosa"),
          tags$li("La estadística constituye un medio para responder preguntas de investigación, no un fin en sí misma")
        )
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Alcance de la versión"),
      div(
        class = "ayuda-contenido",
        p("Esta versión incorpora rutas iniciales para modelos lineales mixtos, perfiles con indicadores continuos, mediación y moderación simples, y trayectorias longitudinales lineales."),
        p("Todavía no incluye GLMM completos, LCA, mediación multinivel, crecimiento no lineal, estructuras residuales complejas ni metaanálisis.")
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Privacidad"),
      div(
        class = "ayuda-contenido",
        p("Los análisis son ejecutados mediante R dentro de la sesión activa de Hatun Allqu. La aplicación no incorpora funciones destinadas a conservar permanentemente la base ni la envía a servicios externos de inteligencia artificial."),
        p("La orientación del modelo se basa en reglas programadas en la aplicación. Cualquier función futura de asistencia externa requerirá autorización explícita y se limitará al contenido que el usuario decida compartir.")
      )
    ),

    div(
      class = "lema-allqu",
      strong("Hatun Allqu no elige por el investigador; reconstruye el diseño, muestra las razones y proporciona evidencia para decidir con mayor fundamento.")
    )
  )
}

mod_acerca_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {})
}
