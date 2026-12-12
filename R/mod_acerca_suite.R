# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU ACERCA DE GLOBAL
# v1.0.44
# ============================================================

suite_acerca_ui <- function() {
  tagList(
    tags$style(HTML("
      .suite-acerca-page{max-width:1120px;margin:0 auto;padding:28px 30px 48px;line-height:1.58;}
      .suite-acerca-page .barra-contextual{background:#f7f9fb;border:1px solid #dfe6ec;border-radius:14px;padding:24px 26px;margin:0 0 26px;}
      .suite-acerca-page .barra-contextual h2{margin:0 0 10px!important;font-size:2rem!important;line-height:1.18!important;font-weight:750!important;color:#202b35!important;}
      .suite-acerca-page .barra-contextual p{margin:0!important;font-size:1.04rem!important;color:#27323c!important;}
      .suite-acerca-page .card-seccion{border:1px solid #dfe5ea!important;border-radius:12px!important;box-shadow:none!important;margin-bottom:18px!important;background:#fff!important;}
      .suite-acerca-page .card-header{background:#f7f9fb!important;color:#23313d!important;font-size:1.18rem!important;font-weight:750!important;border-bottom:1px solid #dfe6ec!important;}
      .suite-acerca-page .ayuda-plegable{border:1px solid #e0e6eb!important;border-radius:9px!important;padding:10px 13px!important;margin:9px 0!important;background:#fff!important;}
      .suite-acerca-page .ayuda-plegable summary{font-size:.98rem!important;font-weight:700!important;color:#27343f!important;cursor:pointer;}
      .sueno-allqu{margin:30px 0 24px;padding:0;background:#fff;}
      .sueno-allqu h3{margin:0 0 18px!important;padding:12px 15px!important;font-size:1.38rem!important;font-weight:780!important;color:#23313d!important;background:#f7f9fb!important;border:1px solid #dfe6ec!important;border-left:5px solid #315C7D!important;border-radius:9px!important;}
      .sueno-imagen{display:block;width:100%;height:auto;border:1px solid #dfe6ec;border-radius:14px;margin:0 0 22px;box-shadow:0 4px 18px rgba(32,63,89,.08);}
      .acerca-perrito{width:30px;height:30px;border-radius:50%;margin-right:8px;vertical-align:middle;border:2px solid #e3eaef;}
      .sueno-texto{font-size:1.02rem;color:#293640;margin:0 0 14px!important;}
      .sueno-cierre{margin:20px 0 0;padding:17px 19px;border-left:5px solid #20B89A;background:#f2fbf9;border-radius:9px;color:#203F59;font-size:1.03rem;}
      .suite-acerca-page .lema-allqu{margin-top:26px;padding:16px 18px;border-radius:10px;background:#f0f5f8;border:1px solid #d7e2e9;color:#203F59;text-align:center;}
      @media(max-width:800px){.suite-acerca-page{padding:14px}.sueno-allqu h3{font-size:1.22rem!important;}}
    ")),
    div(
    class = "suite-acerca-page",
    div(
      class = "barra-contextual",
      h2("Acerca de Allqu Ayllu"),
      p("Autoría, propósito, motor estadístico, filosofía, privacidad y alcance de la familia Allqu.")
    ),

    bslib::card(
      class = "card-seccion tarjeta-destacada",
      fill = FALSE,
      bslib::card_header("Allqu Ayllu"),
      p(tags$strong("Desarrollo de la propuesta y diseño metodológico"), tags$br(), "Dirección: Geraldo César Flores Suárez. Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic)."),
      p(tags$strong("Motor estadístico"), tags$br(), "R, Shiny y paquetes especializados de software libre"),
      div(
        class = "mensaje-inicial",
        "Allqu Ayllu facilita la ejecución técnica de los análisis, pero no sustituye el juicio metodológico, la interpretación sustantiva ni la responsabilidad del investigador."
      ),
      # v1.2.0: textos largos en desplegables.
      tags$details(class = "ayuda-plegable", tags$summary("Por qué existe Allqu Ayllu"),
        div(class = "ayuda-contenido", p("Allqu Ayllu nació para que estudiantes y docentes no tengan que pedir código cada vez que necesitan un análisis, sobre todo a una inteligencia artificial, como hoy es frecuente. Un código generado a pedido no siempre es correcto, cambia de una consulta a otra y rara vez queda revisado. Aquí cada resultado viene acompañado de un proyecto en R que lo reproduce paso a paso. Ese código es abierto y está pensado para ser examinado: invitamos a especialistas en estadística y psicometría a revisarlo, validarlo y reportar cualquier error o mejora. Allqu Ayllu nació también para ser mejorado: cualquier persona puede estudiar su código, corregirlo o ampliarlo, con o sin ayuda de una IA, conforme a la licencia GPL-3."), p("Allqu Ayllu ofrece herramientas de análisis estadístico para fines de aprendizaje, exploración, acompañamiento metodológico y desarrollo de investigaciones. Para trabajos destinados a la comunicación académica formal, se recomienda reproducir los análisis finales directamente en R y conservar el código y los datos analíticos correspondientes. Allqu Ayllu facilita y acompaña esa transición."), p("Allqu Ayllu está concebido como un entorno de formación y análisis guiado que busca desarrollar progresivamente la comprensión y el criterio estadísticos. La suite acompaña al usuario en la formulación de decisiones analíticas, la evaluación de sus supuestos y condiciones, la interpretación crítica de los resultados y el reconocimiento de los límites de sus conclusiones. Cuando resulte pertinente, facilita además la reproducción de los análisis y la continuidad del trabajo directamente en R."))),
      tags$details(class = "ayuda-plegable", tags$summary("Uso de inteligencia artificial"),
        div(class = "ayuda-contenido", p("Allqu Ayllu fue concebido y dirigido por Geraldo César Flores Suárez. El código y los documentos (textos de ayuda, guías, bases de ejemplo y documentación) fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo su dirección, revisión y validación. Estas revisiones mediante IA no sustituyen una revisión humana externa independiente."))),
      tags$details(class = "ayuda-plegable", tags$summary("Para quién es"),
        div(class = "ayuda-contenido", p("Allqu Ayllu está orientado principalmente a docentes, investigadores y profesionales de la educación y la psicología, con especial énfasis en la investigación educativa."), p("Puede ser útil en otros campos, pero no pretende sustituir herramientas especializadas cuando una disciplina requiere procedimientos analíticos específicos.")))
    ),

    tags$details(
      class = "ayuda-plegable",
      open = "open",
      tags$summary("ⓘ Familia Allqu Ayllu (cada programa tiene su perrito)"),
      div(
        class = "ayuda-contenido",
        tags$dl(
          tags$dt(tags$img(src = "perritos/allqucha.png", class = "acerca-perrito", alt = ""), "Allqucha"),
          tags$dd("Preparación de bases, caracterización de variables, construcción de puntajes y evaluación de confiabilidad cuando corresponde."),
          tags$dt(tags$img(src = "perritos/allqu.png", class = "acerca-perrito", alt = ""), "Allqu"),
          tags$dd("Análisis estadísticos habituales, revisión de supuestos, tablas, gráficos e interpretación."),
          tags$dt(tags$img(src = "perritos/hatun.png", class = "acerca-perrito", alt = ""), "Hatun Allqu"),
          tags$dd("Modelamiento avanzado: modelos mixtos y multinivel, perfiles, mediación, moderación y trayectorias longitudinales."),
          tags$dt(tags$img(src = "perritos/yupaq.png", class = "acerca-perrito", alt = ""), "Yupaq Allqu"),
          tags$dd("Evaluación de evidencias de validez, estructura interna y confiabilidad de instrumentos."),
          tags$dt(tags$img(src = "perritos/tariq.png", class = "acerca-perrito", alt = ""), "Allqu Tariq"),
          tags$dd(
            "Conversión de archivos de datos compatibles a proyectos Allqu y salida hacia otros formatos. ",
            tags$a(href = "#", onclick = "Shiny.setInputValue('suite_ir_tariq', Date.now(), {priority: 'event'}); return false;", "Abrir Allqu Tariq (pestaña 5, funciona sin internet)")
          )
        )
      )
    ),

    div(
      class = "sueno-allqu",
      h3("El sueño que se hace realidad en Allqu Ayllu"),
      tags$img(
        src = "sueno_allqu_ayllu.jpg",
        alt = "El sueño que se hace realidad en Allqu Ayllu: del aula, los datos y el análisis a decisiones basadas en evidencia.",
        class = "sueno-imagen"
      ),
      tags$details(class = "ayuda-plegable", tags$summary("Leer el sueño completo"), p(
        class = "sueno-texto",
        "Confío en que habrá un día en que un o una docente, al notar que algunos estudiantes avanzan más que otros, se planteará una pregunta, recopilará datos, abrirá Allqu Ayllu y organizará la información. A partir de ahí, tal vez analizará descriptivamente rasgos de la clase, o tal vez comparará trayectorias, o quién sabe explorará posibles factores asociados. De repente, analizará modelos en los que otros factores median o moderan algunos resultados. Lo más importante será que podrá saber qué ocurre y tomar decisiones sobre la base de la evidencia. Tal vez, de esa respuesta inicial, surja una publicación o tal vez surja la experiencia de decidir con datos. Ambas rutas valen mucho."
      ),
      p(
        class = "sueno-texto",
        "Sueño con que esto empiece en el pregrado: que investigar no sea solo un acto burocrático transformado en una tesis. Anhelo que se convierta en la búsqueda continua de respuestas para mejorar la práctica pedagógica. Desde las Humanidades en las que fui formado, mi mejor aporte puede ser que nunca se cansen de buscar respuestas, porque de ellas vendrá un futuro en el que responderemos tú a tú a todo aquel o aquello empoderado que nos quiera alejar del conocimiento."
      )),
      div(
        class = "sueno-cierre",
        strong("Tus preguntas importan. Tu evidencia transforma. Tu comunidad avanza.")
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Filosofía"),
      div(
        class = "ayuda-contenido",
        tags$ul(
          tags$li("La estadística está al servicio de las preguntas de investigación."),
          tags$li("Las decisiones metodológicas corresponden al investigador."),
          tags$li("La complejidad analítica solo debe aumentar cuando el diseño y la evidencia lo justifican."),
          tags$li("Las sugerencias de la suite no sustituyen la formación estadística ni el juicio del investigador."),
          tags$li("Los análisis deben ser reproducibles, transparentes y comunicados con claridad."),
          tags$li("La interfaz funciona como andamiaje: comprender, reproducir en R y avanzar hacia mayor autonomía es parte explícita del recorrido."),
          tags$li("La estadística constituye un medio para responder preguntas de investigación, no un fin en sí misma.")
        )
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Reportar errores o enviar sugerencias"),
      div(
        class = "ayuda-contenido",
        p("Si encuentra un error, un resultado que no coincide o una explicación confusa, cuéntenos en ",
          if (nzchar(get0("ALLQU_FORMULARIO_REPORTES", ifnotfound = "")))
            tags$a(href = ALLQU_FORMULARIO_REPORTES, target = "_blank", "el formulario de reportes")
          else "el formulario de reportes (enlace en la página del proyecto)",
          ". Toma unos minutos y puede ser anónimo. Las críticas y revisiones metodológicas son bienvenidas.")
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Privacidad"),
      div(
        class = "ayuda-contenido",
        p("Los análisis se ejecutan mediante R dentro de la sesión activa de Allqu Ayllu. La suite no incorpora funciones destinadas a enviar la base a servicios externos de inteligencia artificial."),
        p("Allqu Ayllu se instala y se ejecuta en su computadora: los datos no se envían a ningún servidor. Aun así, utilice datos anonimizados y evite identificadores personales o información sensible.")
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Referencias metodológicas verificadas"),
      div(
        class = "ayuda-contenido",
        p("La bibliografía de Allqu Ayllu se mantiene en un registro central. Las referencias de paquetes R se obtienen dinámicamente mediante citation() cuando se genera un informe."),
        if (exists("allqu_refs", mode="function")) lapply(allqu_refs(names(allqu_referencias)), function(z) p(class="allqu-ref-apa", z)) else p("El registro metodológico no está disponible en esta sesión.")
      )
    ),

    tags$details(
      class = "ayuda-plegable",
      tags$summary("ⓘ Alcance"),
      div(
        class = "ayuda-contenido",
        p("Allqu Ayllu integra preparación de datos, análisis estadístico habitual, modelamiento avanzado y evaluación psicométrica. Cada componente conserva un propósito específico dentro de una misma base y un mismo proyecto."),
        p("Para comunicación académica formal, la suite recomienda reproducir y conservar los análisis finales en R; Allqu Ayllu acompaña esa transición sin presentar sus salidas como una validación final por sí sola.")
      )
    ),

    div(
      class = "lema-allqu",
      strong("Allqu Ayllu no toma decisiones por el investigador; organiza evidencia para que pueda tomarlas con mayor fundamento.")
    )
    )
  )
}
