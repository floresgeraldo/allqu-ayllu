# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ==========================================================
# MÓDULO: ACERCA DE ALLQU
# ==========================================================
mod_acerca_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "barra-contextual",
      div(
        h2("Acerca de Allqu"),
        p("Autoría, propósito, motor estadístico y principios metodológicos.")
      )
    ),

    card(
      class = "card-seccion tarjeta-destacada",
      fill = FALSE,
      card_header("Allqu"),
      p(tags$strong("Desarrollo de la propuesta y diseño metodológico")),
      p("Dirección: Geraldo César Flores Suárez. Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic)."),
      p(tags$strong("Motor estadístico")),
      p("R, Shiny y paquetes de software libre"),
      p(tags$strong("Asistencia y revisión del código")),
      p("Allqu Ayllu fue concebido y dirigido por Geraldo César Flores Suárez. El código y los documentos (textos de ayuda, guías, bases de ejemplo y documentación) fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo su dirección, revisión y validación. Estas revisiones mediante IA no sustituyen una revisión humana externa independiente."),
      p("Allqu Ayllu nació para que estudiantes y docentes no tengan que pedir código cada vez que necesitan un análisis, sobre todo a una inteligencia artificial, como hoy es frecuente. Un código generado a pedido no siempre es correcto, cambia de una consulta a otra y rara vez queda revisado. Aquí cada resultado viene acompañado de un proyecto en R que lo reproduce paso a paso. Ese código es abierto y está pensado para ser examinado: invitamos a especialistas en estadística y psicometría a revisarlo, validarlo y reportar cualquier error o mejora. Allqu Ayllu nació también para ser mejorado: cualquier persona puede estudiar su código, corregirlo o ampliarlo, con o sin ayuda de una IA, conforme a la licencia GPL-3."),
      p(tags$strong("Propósito")),
      p("Guiar la comprensión, ejecución e interpretación de análisis estadísticos y acompañar su reproducción progresiva en R"),
      div(
        class = "mensaje-inicial",
        "Allqu facilita la ejecución técnica de los análisis, pero no sustituye el juicio metodológico, la interpretación sustantiva ni la responsabilidad del investigador."
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ ¿Qué es Allqu y cómo funciona?"),
      div(
        class = "ayuda-contenido",
        p("Allqu es una aplicación para el análisis estadístico orientado a la investigación cuantitativa."),
        p("Los cálculos son realizados mediante R y paquetes especializados de software libre. Allqu proporciona la interfaz, la organización de los análisis, la generación de tablas y orientaciones metodológicas para apoyar el trabajo del investigador."),
        p("Los análisis hacen visible su traducción a R para que el usuario pueda reproducirlos, comprender el código y continuar con mayor autonomía fuera de la interfaz.")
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
          tags$dd("Análisis avanzados: modelos multinivel, bootstrapping, conglomerados y perfiles latentes."),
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
          tags$li("Las decisiones metodológicas corresponden al investigador"),
          tags$li("Las sugerencias opcionales de Allqu son breves y no sustituyen la formación estadística ni el juicio del investigador"),
          tags$li("La comunicación de los resultados debe ser clara, precisa y parsimoniosa"),
          tags$li("La estructura de un instrumento no debe determinar, por sí sola, la estructura metodológica de una investigación"),
          tags$li("La estadística constituye un medio para responder preguntas de investigación, no un fin en sí misma")
        )
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Privacidad"),
      div(
        class = "ayuda-contenido",
        p("Los análisis son ejecutados mediante R dentro de la sesión activa de Allqu. La aplicación no incorpora funciones destinadas a conservar permanentemente la base ni la envía a servicios externos de inteligencia artificial. Cualquier función futura de asistencia requerirá autorización explícita y se limitará al contenido que el usuario decida compartir.")
      )
    ),

    div(
      class = "lema-allqu",
      strong("Allqu no toma decisiones por el investigador; le proporciona evidencia para tomarlas con mayor fundamento.")
    )
  )
}

mod_acerca_server <- function(id) {
  moduleServer(id, function(input, output, session) {})
}
