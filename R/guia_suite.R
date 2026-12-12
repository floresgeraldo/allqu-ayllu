# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Guía general de Allqu Ayllu v1.0.35
# Contenido estático. No ejecuta análisis ni modifica datos.

suite_guia_ui <- function() {
  tagList(
    tags$style(HTML("
      .guia-wrap{
        max-width:1120px;
        margin:0 auto;
        padding:28px 30px 48px;
        line-height:1.58;
      }

      .guia-hero{
        background:#f7f9fb;
        border:1px solid #dfe6ec;
        border-radius:14px;
        padding:24px 26px;
        margin:0 0 34px;
      }

      .guia-wrap .guia-hero h2{
        margin:0 0 10px!important;
        font-size:2rem!important;
        line-height:1.18!important;
        font-weight:750!important;
        letter-spacing:-0.01em!important;
        color:#202b35!important;
      }

      .guia-wrap .guia-hero > p{
        margin:0 0 14px!important;
        font-size:1.04rem!important;
        color:#27323c!important;
      }

      /* Nivel 1: secciones principales */
      .guia-wrap > h3{
        margin:42px 0 18px!important;
        padding:12px 15px!important;
        font-size:1.38rem!important;
        line-height:1.25!important;
        font-weight:780!important;
        color:#23313d!important;
        background:#f7f9fb!important;
        border:1px solid #dfe6ec!important;
        border-left:5px solid #315C7D!important;
        border-radius:9px!important;
      }

      /* Nivel 2: subsecciones */
      .guia-wrap > h4{
        margin:30px 0 12px!important;
        padding:0 0 7px!important;
        font-size:1.14rem!important;
        line-height:1.3!important;
        font-weight:750!important;
        color:#315C7D!important;
        border-bottom:1px solid #d9e2e8!important;
      }

      /* Texto corriente */
      .guia-wrap > p{
        margin:0 0 14px!important;
        font-size:.98rem!important;
        color:#293640!important;
      }

      /* Tarjetas solo donde aportan estructura */
      .guia-grid{
        display:grid;
        grid-template-columns:repeat(2,minmax(0,1fr));
        gap:14px;
        margin:14px 0 24px;
      }

      .guia-card{
        border:1px solid #dfe5ea;
        border-radius:12px;
        padding:16px 18px;
        background:#fff;
      }

      .guia-card h4{
        margin:0 0 6px!important;
        font-size:1.06rem!important;
        font-weight:750!important;
        color:#263746!important;
      }

      .guia-card p{
        margin:0;
      }

      /* Desplegables: subordinados a las secciones, no compiten con ellas */
      .guia-wrap details{
        border:1px solid #e0e6eb!important;
        border-radius:9px!important;
        padding:10px 13px!important;
        margin:9px 0!important;
        background:#fff!important;
      }

      .guia-wrap details:last-of-type{
        border-bottom:1px solid #e0e6eb!important;
      }

      .guia-wrap summary{
        font-size:.98rem!important;
        line-height:1.4!important;
        font-weight:700!important;
        color:#27343f!important;
        cursor:pointer;
        padding:2px 0!important;
      }

      .guia-wrap details[open] summary{
        margin-bottom:8px;
      }

      .guia-wrap details p,
      .guia-wrap details ul,
      .guia-wrap details ol{
        margin-top:8px;
        margin-bottom:10px;
      }

      /* Listas visuales: la guía evita tablas para mantener una lectura uniforme */
      .guia-lista{display:grid;gap:10px;margin:12px 0 22px;}
      .guia-item{border:1px solid #dfe5ea;border-radius:10px;padding:12px 14px;background:#fff;}
      .guia-item strong{color:#315C7D;}
      .guia-item p{margin:4px 0 0!important;}
      .guia-ruta-img{display:block;width:min(100%,900px);height:auto;margin:18px auto 24px;border:1px solid #dfe6ec;border-radius:14px;background:#fff;}

      /* Avisos */
      .guia-note,
      .guia-ok{
        border-radius:10px!important;
        padding:14px 16px!important;
        margin:18px 0 22px!important;
      }

      .guia-note{
        background:#fff9ea;
        border:1px solid #ead69c;
      }

      .guia-ok{
        background:#f0f8f3;
        border:1px solid #bddbc7;
      }

      /* Si quedara algún bloque de paso en la Guía, que no parezca botón */
      .guia-step{
        border-left:3px solid #315C7D;
        padding:5px 0 5px 12px;
        margin:12px 0;
        background:transparent;
      }



      /* v1.0.9: la Guía se organiza como un acordeón de secciones principales. */
      .guia-wrap > details.guia-section{
        border:1px solid #d9e2e8!important;
        border-left:5px solid #315C7D!important;
        border-radius:10px!important;
        margin:14px 0!important;
        padding:0!important;
        background:#fff!important;
        overflow:hidden!important;
      }

      .guia-wrap > details.guia-section > summary{
        list-style:none!important;
        position:relative;
        display:block!important;
        padding:15px 48px 15px 17px!important;
        margin:0!important;
        font-size:1.26rem!important;
        line-height:1.28!important;
        font-weight:780!important;
        color:#23313d!important;
        background:#f7f9fb!important;
        cursor:pointer!important;
        user-select:none;
      }
      .guia-wrap > details.guia-section > summary::-webkit-details-marker{display:none!important;}
      .guia-wrap > details.guia-section > summary::after{
        content:'▾';
        position:absolute;
        right:18px;
        top:50%;
        transform:translateY(-50%) rotate(-90deg);
        transition:transform .15s ease;
        color:#315C7D;
        font-size:1rem;
      }
      .guia-wrap > details.guia-section[open] > summary::after{
        transform:translateY(-50%) rotate(0deg);
      }
      .guia-wrap > details.guia-section[open] > summary{
        border-bottom:1px solid #d9e2e8!important;
      }

      .guia-section-body{
        padding:18px 18px 22px;
        overflow-x:auto;
      }
      .guia-section-body > p:first-child{margin-top:0!important;}
      .guia-section-body > p{margin-bottom:14px!important;}
      .guia-section-body > h4{
        margin:24px 0 12px!important;
        padding:0 0 7px!important;
        font-size:1.12rem!important;
        line-height:1.3!important;
        font-weight:750!important;
        color:#315C7D!important;
        border-bottom:1px solid #d9e2e8!important;
      }

      /* Los desplegables internos son un tercer nivel y deben verse más ligeros. */
      .guia-section-body details{
        border:0!important;
        border-top:1px solid #e5eaee!important;
        border-radius:0!important;
        padding:8px 0!important;
        margin:0!important;
        background:transparent!important;
      }
      .guia-section-body details:first-of-type{border-top:0!important;}
      .guia-section-body details summary{
        font-size:.98rem!important;
        font-weight:680!important;
        color:#2a3741!important;
        padding:3px 0!important;
      }

      @media(max-width:800px){
        .guia-grid{grid-template-columns:1fr;}
        .guia-wrap{padding:18px 16px 36px;}
        .guia-wrap .guia-hero h2{font-size:1.7rem!important;}
        .guia-wrap > h3{font-size:1.24rem!important;}
      }
")),
    div(class="guia-wrap",
      div(class="guia-hero",
        h2("Guía de usuario"),
        p("Esta guía está pensada para quien sabe qué quiere averiguar, pero no necesariamente conoce estadística."),
        div(class="guia-ok",
          strong("No necesita empezar eligiendo una prueba estadística. "),
          "Primero prepare correctamente su base en Allqucha y piense qué quiere averiguar. Allqu Ayllu le mostrará las rutas y, cuando corresponda, le propondrá una prueba."
        )
      ),

      tags$details(class="guia-section", open=NA,
        tags$summary("1. Antes de comenzar"),
        div(class="guia-section-body",
          p("Una base de datos suele tener una fila por caso y una columna por variable. Un caso puede ser una persona, un aula, una institución u otra unidad que usted estudia."),
          p("Si abre un archivo Excel, CSV u otro archivo de datos, comience en Allqucha. Allí le indicará al programa qué significa cada columna. Si abre un proyecto .allqu ya preparado, la caracterización guardada viaja con el proyecto."),
          div(class="guia-note",
            strong("Allqucha no adivina el significado de su investigación. "),
            "Puede reconocer características del archivo, pero usted debe confirmar qué representa cada variable."
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("2. ¿Qué hace cada programa?"),
        div(class="guia-section-body",
          div(class="guia-grid",
            div(class="guia-card", h4("Allqucha"), p("Prepare la base. Caracterice variables, trate códigos de datos perdidos, organice ítems, construya puntajes y revise confiabilidad.")),
            div(class="guia-card", h4("Allqu"), p("Realice análisis habituales: descriptivos, comparaciones, relaciones, asociaciones y regresiones.")),
            div(class="guia-card", h4("Hatun Allqu"), p("Realice análisis avanzados: modelos mixtos, mediación, moderación, perfiles y análisis longitudinales.")),
            div(class="guia-card", h4("Yupaq Allqu"), p("Trabaje con instrumentos: análisis factorial exploratorio (AFE), análisis factorial confirmatorio (AFC) y otros procesos psicométricos."))
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("3. Preparar la base en Allqucha"),
        div(class="guia-section-body",
          tags$details(open=NA,
            tags$summary("Datos perdidos: ¿qué hago con 99, 999, -1 u otros códigos?"),
            p("Algunas bases usan números especiales para indicar que una persona no respondió. Si 99 significa 'sin respuesta', no debe analizarse como si fuera un puntaje real."),
            p("Escriba esos códigos en la opción correspondiente de Preparar datos. Hágalo solo si está seguro de que ese valor representa ausencia de información en la base."),
            div(class="guia-note", strong("Ejemplo: "), "si una escala va de 1 a 5 y 99 significa 'no respondió', registre 99 como código de dato perdido.")
          ),
          tags$details(
            tags$summary("Filas vacías y duplicados"),
            p("Una fila completamente vacía no aporta información y puede eliminarse. Un duplicado exacto es una fila idéntica a otra. Antes de eliminar duplicados, compruebe que realmente sean errores y no dos casos distintos con los mismos valores.")
          ),
          tags$details(
            tags$summary("¿Debo eliminar casos que tienen algunas respuestas vacías?"),
            p("No necesariamente. Tener uno o varios datos perdidos no significa que deba eliminarse toda la fila. Allqucha permite establecer un criterio, pero esa decisión debe responder a su estudio y no aplicarse de forma mecánica.")
          ),
          tags$details(
            tags$summary("¿Qué hace ", strong("Volver a la base original"), "?"),
            p("Permite regresar a la base cargada antes de aplicar la preparación. Es útil si aplicó una limpieza y quiere reconsiderarla.")
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("4. Caracterizar variables: primero diga qué significa cada columna"),
        div(class="guia-section-body",
          p("La misma apariencia puede esconder significados distintos. Un número puede ser una nota, un código de grupo o un identificador. Por eso Allqucha separa dos preguntas: qué función cumple la variable y cómo está medida."),

          h4("4.1 ", strong("¿Qué función cumple?")),
          div(class="guia-lista",
            div(class="guia-item", strong("Identifica cada caso"), p("Para códigos que reconocen a cada participante sin analizarlos como cantidades. Ejemplos: ID, código del estudiante.")),
            div(class="guia-item", strong("Describe a las personas"), p("Para características del participante. Ejemplos: edad, carrera, ciclo de estudios.")),
            div(class="guia-item", strong("Describe el contexto"), p("Para características del entorno. Ejemplos: aula, sede, institución o centro educativo.")),
            div(class="guia-item", strong("Indica grupo, condición o intervención"), p("Para control, experimental, metodología A, B o C y otras condiciones del diseño.")),
            div(class="guia-item", strong("Momento (longitudinal)"), p("Para T1, T2, T3 o T4 cuando las mediciones sucesivas están registradas en una sola columna de una base larga.")),
            div(class="guia-item", strong("Es un resultado o rendimiento"), p("Para aquello que quiere comparar, explicar o predecir: nota, rendimiento, satisfacción, Pretest o Postest.")),
            div(class="guia-item", strong("Es un puntaje de constructo o dimensión"), p("Para puntajes ya calculados con sustento teórico y reglas de puntuación.")),
            div(class="guia-item", strong("Es un ítem de instrumento"), p("Para cada pregunta o afirmación individual de una escala o cuestionario.")),
            div(class="guia-item", strong("Otra función"), p("Úsela solo cuando ninguna de las opciones anteriores describa razonablemente la variable."))
          ),

          tags$details(open=NA,
            tags$summary("¿Qué significa ", strong("Es un resultado o rendimiento"), "?"),
            p("No se refiere únicamente al rendimiento académico. Es la variable que funciona como resultado en su pregunta: aquello que quiere comparar, explicar o predecir."),
            p("Ejemplos: nota final, puntaje de bienestar, nivel de estrés, tiempo de respuesta, satisfacción, Pretest o Postest cuando son columnas de puntajes.")
          ),
          tags$details(
            tags$summary("¿Qué diferencia hay entre ", strong("Describe a las personas"), " y ", strong("Describe el contexto"), "?"),
            p(strong("Describe a las personas"), " se usa para características del participante, como edad o carrera. ", strong("Describe el contexto"), " se usa para características del entorno, como aula, sede o institución.")
          ),
          tags$details(
            tags$summary("¿Qué diferencia hay entre un puntaje de constructo, un puntaje de dimensión y un ítem?"),
            p("Un ítem es una pregunta individual. Una dimensión reúne una parte del constructo. Un puntaje de constructo resume el constructo completo cuando la teoría y las reglas del instrumento permiten hacerlo."),
            p("Ejemplo: AE1, AE2 y AE3 pueden ser ítems. Autoeficacia académica puede ser una dimensión. Autoeficacia_total puede ser el puntaje del constructo completo.")
          ),

          h4("4.2 ", strong("¿Cómo está medida?")),
          p("Ahora mire los valores de la columna y piense qué representan, no solo cómo se ven."),
          div(class="guia-lista",
            div(class="guia-item", strong("Categorías sin orden"), p("Grupos sin jerarquía. Ejemplos: carrera, sexo, metodología A/B/C.")),
            div(class="guia-item", strong("Categorías con orden"), p("Categorías con una secuencia sustantiva. Ejemplos: bajo/medio/alto; nunca/a veces/siempre.")),
            div(class="guia-item", strong("Número entero o conteo"), p("Cantidades contadas en enteros. Ejemplos: número de errores o de cursos.")),
            div(class="guia-item", strong("Número continuo"), p("Medidas o puntajes expresados numéricamente. Ejemplos: edad, nota, puntaje de escala, tiempo.")),
            div(class="guia-item", strong("Fecha o tiempo"), p("Fechas u horas que representan un momento temporal.")),
            div(class="guia-item", strong("Texto o identificador"), p("Códigos o textos que no representan una cantidad, aunque contengan números."))
          ),
          div(class="guia-note",
            strong("No se guíe solo por los números. "),
            "Si 1 = Control, 2 = Metodología A y 3 = Metodología B, los valores son categorías sin orden. El número es solo un código."
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("5. Dudas frecuentes al caracterizar"),
        div(class="guia-section-body",
          tags$details(open=NA,
            tags$summary("Mi variable tiene 1, 2 y 3. ¿Es numérica?"),
            p("Depende de lo que signifiquen esos números. Si representan grupos, son categorías. Si representan una cantidad real, pueden ser numéricos. Pregúntese siempre qué significa cada valor.")
          ),
          tags$details(
            tags$summary("Tengo Pretest y Postest en dos columnas"),
            p("Si ambas columnas contienen puntajes, en ", strong("¿Qué función cumple?"), " seleccione ", strong("Es un resultado o rendimiento"), ". En ", strong("¿Cómo está medida?"), ", seleccione ", strong("Número continuo"), "."),
            p("No las caracterice como Momento: cada columna ya representa un resultado medido en un momento distinto.")
          ),
          tags$details(
            tags$summary("Tengo una columna Momento con T1, T2, T3 y T4"),
            p("Si cada participante aparece en varias filas y una columna indica cuándo fue observado, seleccione ", strong("Momento (longitudinal)"), ". Si T1, T2, T3 y T4 son categorías ordenadas, en ", strong("¿Cómo está medida?"), " seleccione ", strong("Categorías con orden"), "."),
            p("En esta estructura, el resultado permanece en una sola columna, por ejemplo Rendimiento, y Momento indica cuándo fue medido.")
          ),
          tags$details(
            tags$summary("¿Qué es la etiqueta de una variable?"),
            p("Allqucha conserva el encabezado original de la base para no romper la trazabilidad. La etiqueta se usa solo para presentar nombres legibles en tablas, gráficos y reportes."),
            p("Cuando una variable representa un puntaje de dimensión, la etiqueta toma el nombre de la dimensión. Si representa un puntaje de constructo y no tiene dimensión, toma el nombre del constructo. La dimensión se muestra sola, sin concatenarla con el constructo."),
            p("Los ítems conservan su encabezado original como etiqueta para evitar que varios ítems de una misma dimensión terminen con nombres idénticos.")
          ),
          tags$details(
            tags$summary("Tengo una nota de 0 a 20"),
            p("Si la nota es un resultado de su estudio, en ", strong("¿Qué función cumple?"), " seleccione ", strong("Es un resultado o rendimiento"), ". En ", strong("¿Cómo está medida?"), ", seleccione ", strong("Número continuo"), ".")
          ),
          tags$details(
            tags$summary("Mi código de estudiante está formado solo por números"),
            p("Si su única función es identificar a la persona, en ", strong("¿Qué función cumple?"), " seleccione ", strong("Identifica cada caso"), ". No lo trate como una cantidad aunque tenga solo dígitos.")
          ),
          tags$details(
            tags$summary("Tengo respuestas de 1 a 5 en una escala Likert"),
            p("Si cada columna es una pregunta individual del instrumento, en ", strong("¿Qué función cumple?"), " seleccione ", strong("Es un ítem de instrumento"), ". Si las alternativas tienen un orden, en ", strong("¿Cómo está medida?"), " seleccione ", strong("Categorías con orden"), ".")
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("6. Instrumentos: ítems, constructos y dimensiones"),
        div(class="guia-section-body",
          p("Esta sección importa cuando su base contiene preguntas individuales de una escala o cuestionario."),
          tags$details(open=NA,
            tags$summary("¿Qué es un constructo?"),
            p("Es la característica que el instrumento intenta medir, por ejemplo autoeficacia, engagement, ansiedad o apoyo a la autonomía.")
          ),
          tags$details(
            tags$summary("¿Qué es una dimensión?"),
            p("Algunos constructos se dividen en partes. Por ejemplo, un instrumento puede medir un constructo general mediante varias dimensiones. No invente dimensiones: use las definidas por el instrumento o por el modelo que está evaluando.")
          ),
          tags$details(
            tags$summary("¿Qué debo registrar en cada ítem?"),
            tags$ul(
              tags$li("Función: Es un ítem de instrumento."),
              tags$li("Constructo al que pertenece."),
              tags$li("Dimensión, solo si corresponde."),
              tags$li("Si es inverso, únicamente cuando las reglas del instrumento lo indiquen."),
              tags$li("Valor mínimo y máximo posibles de respuesta.")
            )
          ),
          tags$details(
            tags$summary("¿Qué es un ítem inverso?"),
            p("Es un ítem cuya dirección de puntuación debe invertirse antes de combinarlo con los demás. No lo marque como inverso solo porque correlacione negativamente: confirme primero las reglas del instrumento.")
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("7. ¿Qué quiero hacer con el instrumento?"),
        div(class="guia-section-body",
          tags$details(open=NA,
            tags$summary(strong("Estructura establecida en estudio empírico")),
            p("Elija esta opción cuando ya existe una forma definida de organizar y puntuar los ítems y usted quiere utilizar esos puntajes en su investigación."),
            p("Allqucha puede ayudar a invertir ítems, construir puntajes y revisar confiabilidad.")
          ),
          tags$details(
            tags$summary(strong("AFE y otros procesos psicométricos")),
            p("Úselo cuando quiere explorar cómo parecen agruparse los ítems en sus datos y no desea imponer desde el inicio una estructura de dimensiones."),
            p("La continuación del análisis se realiza en Yupaq Allqu.")
          ),
          tags$details(
            tags$summary(strong("AFC y otros procesos psicométricos")),
            p("Úselo cuando ya tiene una estructura teórica definida y quiere evaluar si sus datos son compatibles con ella. En este caso debe registrar correctamente qué ítems pertenecen a cada dimensión."),
            p("La continuación del análisis se realiza en Yupaq Allqu.")
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("8. Construir puntajes"),
        div(class="guia-section-body",
          tags$details(open=NA,
            tags$summary("¿Media o suma?"),
            p("Use la forma de puntuación indicada por el instrumento o justificada en su estudio. La media conserva una escala parecida a la de los ítems; la suma produce un total. No elija solo por comodidad.")
          ),
          tags$details(
            tags$summary("¿Qué significa porcentaje mínimo de respuestas?"),
            p("Indica cuántos ítems debe haber respondido una persona para que Allqucha calcule su puntaje."),
            p("Ejemplo: si una dimensión tiene 5 ítems y exige 80 %, necesita al menos 4 respuestas válidas. Con 3 respuestas, el puntaje queda como dato perdido.")
          ),
          tags$details(
            tags$summary("¿Puntajes por dimensión o puntaje global?"),
            p("Cree puntajes por dimensión cuando el instrumento define dimensiones que deben interpretarse por separado. Cree un puntaje global solo si existe una justificación teórica y de puntuación para combinar todo el instrumento.")
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("9. Confiabilidad"),
        div(class="guia-section-body",
          p("La confiabilidad ayuda a examinar si los ítems que se combinan funcionan de manera suficientemente coherente entre sí. Allqucha puede calcular alfa y omega."),
          div(class="guia-note",
            strong("No convierta alfa u omega en una nota de aprobado o desaprobado. "),
            "Interprételos junto con la estructura del instrumento, el número de ítems, la población y el propósito de la medición."
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("10. Ya preparé la base. ¿Adónde voy?"),
        div(class="guia-section-body",
          p("Elija la ruta por la pregunta que quiere responder:"),
          div(class="guia-lista",
            div(class="guia-item", strong("Describir"), p("Allqu > Descriptivos. Ejemplo: ¿cómo se distribuyen los puntajes?")),
            div(class="guia-item", strong("Comparar"), p("Allqu > Comparaciones. Ejemplo: ¿cambió el puntaje del pretest al postest?")),
            div(class="guia-item", strong("Relacionar"), p("Allqu > Relaciones. Ejemplo: ¿mayor autoeficacia se relaciona con mayor rendimiento?")),
            div(class="guia-item", strong("Asociar categorías"), p("Allqu > Asociaciones. Ejemplo: ¿aprobar se relaciona con el turno?")),
            div(class="guia-item", strong("Explicar o predecir"), p("Allqu > Regresión. Puede usar modelos lineales, logísticos binarios, ordinales o multinomiales según el tipo de resultado.")),
            div(class="guia-item", strong("Estudiar datos repetidos o agrupados"), p("Hatun Allqu > Mixtos o Longitudinal, según la pregunta y la estructura de los datos.")),
            div(class="guia-item", strong("Estudiar mecanismos, condiciones o perfiles"), p("Hatun Allqu > Mediación, Moderación o Perfiles.")),
            div(class="guia-item", strong("Evaluar un instrumento"), p("Yupaq Allqu > AFE, AFC, validez convergente y discriminante, confiabilidad e invariancia factorial."))
          ),
          tags$img(src="ruta_supuestos_allqu.svg", class="guia-ruta-img", alt="Ruta de decisión cuando un supuesto requiere atención")

        )
      ),
      tags$details(class="guia-section",
        tags$summary("11. Cómo usar Allqu"),
        div(class="guia-section-body",
          p("Allqu reúne los análisis habituales. Entre por la pregunta que quiere responder, no por el nombre de una prueba estadística."),
          tags$details(open=NA,
            tags$summary("Descriptivos: conocer una variable antes de analizarla"),
            p("Vaya a Descriptivos cuando quiera conocer el comportamiento general de una variable."),
            p("Después de seleccionar la variable, revise Resumen e Interpretación. Cuando estén disponibles, Histograma y Caja permiten observar visualmente la distribución. Reproducir en R muestra el procedimiento ejecutado.")
          ),
          tags$details(
            tags$summary("Supuestos: revisar las condiciones de los datos"),
            p("La sección Supuestos ayuda a revisar características de los datos que pueden influir en la prueba que conviene utilizar. No necesita memorizar todos los supuestos antes de empezar."),
            p("Cuando aparezcan, revise Resumen, Supuestos, Histograma, Q-Q y Reproducir en R. La finalidad es comprender por qué Allqu propone una determinada ruta o prueba."),
            p("La pestaña Supuestos indica también qué opciones existen dentro de Allqu Ayllu cuando una condición requiere atención. Si la prueba utilizada no necesita ese supuesto, la aplicación lo aclara para evitar cambios innecesarios de análisis."),
            p("Ejemplos: Welch no exige igualdad de varianzas; Spearman y las pruebas de rangos no exigen normalidad como sus alternativas paramétricas; chi-cuadrado y Fisher trabajan con frecuencias; los modelos logístico, ordinal y multinomial no exigen normalidad residual como la regresión lineal.")
          ),
          tags$details(
            tags$summary("Relaciones: saber si variables numéricas cambian juntas"),
            p("Use Relaciones cuando quiera estudiar si dos o más variables numéricas se relacionan."),
            p("Puede encontrar Dos variables, Matriz múltiple y Matriz por constructos. Después del análisis revise Resumen, Supuestos, Tabla, Interpretación, Gráfico y Reproducir en R, según lo que muestre su recorrido.")
          ),
          tags$details(
            tags$summary("Comparaciones: saber si grupos o mediciones difieren"),
            p("Primero elija el diseño que corresponde a su estudio."),
            tags$ul(
              tags$li(strong("Grupos independientes"), ": cada persona pertenece a un solo grupo. Ejemplo: tres metodologías aplicadas a tres grupos distintos."),
              tags$li(strong("Medidas relacionadas"), ": las mismas personas aportan más de una medición. Ejemplo: Pretest y Postest."),
              tags$li(strong("Relacionadas por grupos"), ": combina mediciones relacionadas con grupos diferentes.")
            ),
            p("En los recorridos en que aparezca Prueba que se ejecutará y reportará, revise la propuesta antes de pulsar Comparar. Allqu puede orientar la elección entre pruebas según el diseño y las características de los datos."),
            p("Después revise Resumen, Supuestos, Resultados, Post-hoc cuando corresponda, Gráfico, Interpretación y Reproducir en R. Cuando Allqu evalúe normalidad de diferencias o residuos, puede desplegar el gráfico Q-Q correspondiente dentro de Supuestos.")
          ),
          tags$details(
            tags$summary("Asociaciones: estudiar dos variables categóricas"),
            p("Use Asociaciones cuando ambas variables representan categorías, por ejemplo Turno y Aprobado."),
            p("Después revise Resumen, Supuestos, Contingencia, Tabla, Gráfico, Interpretación y Reproducir en R. La tabla de contingencia muestra cómo se distribuyen conjuntamente las categorías.")
          ),
          tags$details(
            tags$summary("Regresión: explicar o predecir un resultado"),
            p("Use Regresión cuando quiera evaluar si una o varias variables ayudan a explicar o predecir un resultado."),
            tags$ul(
              tags$li(strong("Regresión lineal"), ": se utiliza cuando el resultado es numérico, por ejemplo una nota o un puntaje."),
              tags$li(strong("Regresión logística binaria"), ": cuando el resultado tiene dos categorías, por ejemplo Aprobado/Desaprobado."),
              tags$li(strong("Regresión ordinal"), ": cuando el resultado tiene categorías con orden, por ejemplo Inicio, En proceso, Logro esperado y Logro destacado. Revise el orden sustantivo y la proporcionalidad de odds."),
              tags$li(strong("Regresión multinomial"), ": cuando el resultado tiene tres o más categorías sin un orden sustantivo. Revise especialmente la representación de las categorías y la información disponible para la complejidad del modelo.")
            ),
            p("Después revise Resumen, Supuestos, Coeficientes, Diagnósticos, Gráfico, Interpretación y Reproducir en R, según corresponda.")
          ),

          p("Para instrucciones concretas de Allqu, consulte ", strong("6. Casos paso a paso"), ".")

        )
      ),
      tags$details(class="guia-section",
        tags$summary("12. Cómo usar Hatun Allqu"),
        div(class="guia-section-body",
          p("Hatun Allqu está pensado para preguntas que requieren modelos más avanzados. Antes de entrar, conviene haber preparado y caracterizado correctamente la base."),
          tags$details(open=NA,
            tags$summary("Datos y Orientación"),
            p("Use Datos para comprobar qué información llegó al estudio. Orientación ayuda a ubicar la familia de análisis adecuada antes de entrar a un modelo avanzado.")
          ),
          tags$details(
            tags$summary("Mixtos"),
            p("Use Mixtos cuando las observaciones están vinculadas por una estructura que debe formar parte del análisis, por ejemplo varias observaciones de una misma persona o estudiantes agrupados en aulas."),
            p("Antes de ejecutar, Hatun muestra el nombre del modelo lineal mixto y la fórmula que construirá con las variables seleccionadas. Revise esa fórmula antes de continuar."),
            p("Después revise Modelo y razones, Supuestos, Tabla APA, Interpretación, Gráfico y Reproducir en R.")
          ),
          tags$details(
            tags$summary("Perfiles"),
            p("Use Perfiles cuando quiera averiguar si varias variables permiten identificar grupos de participantes con patrones semejantes. Los perfiles no son categorías que ya existían en la base: se obtienen del patrón conjunto de los indicadores incluidos."),
            p("Revise Modelo y razones, Condiciones, Tabla APA, Interpretación, Gráfico y Reproducir en R.")
          ),
          tags$details(
            tags$summary("Mediación / moderación"),
            p("En Mediación, la pregunta es si la relación entre una variable y un resultado puede entenderse a través de una tercera variable. En Moderación, la pregunta es si una relación cambia según otra variable."),
            p("En Mediación, el gráfico principal representa las rutas X → M → Y y conserva la distribución bootstrap del efecto indirecto como diagnóstico complementario. En Moderación, revise el gráfico de interacción y las pendientes simples."),
            p("Elija Mediación o Moderación según su pregunta y modelo teórico. Después revise Modelo y razones, Supuestos, Tabla APA, Interpretación, Gráfico y Reproducir en R.")
          ),
          tags$details(
            tags$summary("Longitudinal"),
            p("Use Longitudinal cuando su pregunta estudia la evolución de un resultado a través de varias observaciones y esa trayectoria es parte central del análisis."),
            p("En una base larga, caracterice la columna temporal como ", strong("Momento (longitudinal)"), ". Hatun mostrará antes de ejecutar si estimará momentos diferenciados o una trayectoria continua, junto con la fórmula del modelo lineal mixto longitudinal."),
            p("La opción para permitir que el cambio varíe entre participantes se ofrece cuando el tiempo se modela como trayectoria continua."),
            p("Revise Modelo y razones, Supuestos, Tabla APA, Interpretación, Gráfico y Reproducir en R.")
          ),
          div(class="guia-note", strong("En Hatun Allqu: "), "no elija un análisis solo porque parece más avanzado. La ruta debe corresponder a la estructura de sus datos y a su pregunta de investigación."),

          p("Para instrucciones concretas de Hatun Allqu, consulte ", strong("6. Casos paso a paso"), ".")

        )
      ),
      tags$details(class="guia-section",
        tags$summary("13. Cómo usar Yupaq Allqu"),
        div(class="guia-section-body",
          p("Yupaq Allqu acompaña la evaluación psicométrica de un instrumento. Su recorrido integra la evidencia previa con lo que encuentra en su estudio actual."),
          tags$details(open=NA,
            tags$summary("Antecedentes psicométricos"),
            p("Registre la evidencia previa relevante del instrumento. Esta información permite interpretar los resultados actuales dentro de lo que ya se conoce sobre la medida.")
          ),
          tags$details(
            tags$summary("Diagnóstico previo"),
            p("Revise las condiciones de los datos y de los ítems antes de estudiar la estructura interna. El objetivo es detectar problemas que puedan afectar los análisis posteriores.")
          ),
          tags$details(
            tags$summary("Estudio actual"),
            p("Esta sección organiza la información del estudio con el que está evaluando el instrumento: muestra, variables e información necesaria para contextualizar los resultados psicométricos.")
          ),
          tags$details(
            tags$summary("Estructura interna: AFE o AFC"),
            p("La ruta debe ser coherente con la decisión registrada previamente en Allqucha."),
            tags$ul(
              tags$li("Si en Allqucha eligió ", strong("AFE y otros procesos psicométricos"), ", utilice AFE para explorar cómo se organizan los ítems en sus datos."),
              tags$li("Si en Allqucha eligió ", strong("AFC y otros procesos psicométricos"), ", utilice AFC para evaluar una estructura teórica previamente definida."),
              tags$li("Si eligió ", strong("Estructura establecida en estudio empírico"), ", Allqucha puede preparar los puntajes conforme a esa estructura; no necesita realizar AFE o AFC solo porque esas opciones existan.")
            )
          ),
          tags$details(
            tags$summary("Validez convergente y discriminante"),
            p("Después de un AFC compatible con el modelo, Yupaq puede calcular AVE y confiabilidad compuesta (CR) a partir de las cargas estandarizadas. Allqu Ayllu usa AVE como el promedio de las cargas estandarizadas al cuadrado y muestra explícitamente la fórmula utilizada."),
            p("El criterio de Fornell y Larcker compara la raíz cuadrada del AVE de cada factor con sus correlaciones latentes. Ningún criterio aislado demuestra validez; la decisión debe integrar cargas, estructura, teoría y otras evidencias.")
          ),
          tags$details(
            tags$summary("Invariancia factorial"),
            p("Use Invariancia cuando necesite estudiar si un instrumento funciona de manera suficientemente comparable entre grupos antes de interpretar diferencias entre ellos."),
            p("Con indicadores continuos, Yupaq revisa progresivamente modelos configural, métrico y escalar. Con indicadores ordinales, diferencia la secuencia de umbrales y cargas y revisa además categorías observadas por grupo."),
            p("Los cambios de CFI y RMSEA se presentan como criterios prácticos, no como reglas automáticas de aprobado o desaprobado.")
          ),
          tags$details(
            tags$summary("Confiabilidad"),
            p("Revise la consistencia de los puntajes del instrumento o de sus dimensiones. Interprete alfa y omega junto con la estructura, los ítems y el propósito de la medición; no como una aprobación automática.")
          ),
          tags$details(
            tags$summary("Integración de evidencias"),
            p("Integra antecedentes, resultados del estudio actual y riesgos para la interpretación. Utilícelo como síntesis de la evidencia reunida, no como sustituto de la decisión metodológica del investigador.")
          ),
          tags$details(
            tags$summary("Ficha de análisis"),
            p("Organiza las evidencias que debe comprender antes de escribir. No genera una redacción final para copiar: contraste cada afirmación con los resultados, sus condiciones y sus límites.")
          )

        )
      ),
      tags$details(class="guia-section",
        tags$summary("14. Casos paso a paso"),
        div(class="guia-section-body",
          p("Si necesita instrucciones para realizar una tarea concreta, consulte ", strong("6. Casos paso a paso"), ". Allí encontrará recorridos organizados por Allqucha, Allqu, Hatun Allqu y Yupaq Allqu."),
          p("También puede descargar la guía completa en PDF y proporcionársela a una herramienta de inteligencia artificial para que lo acompañe mientras trabaja con Allqu Ayllu."),
          tags$a(href="Guia_de_usuario_Allqu_Ayllu.pdf", target="_blank", download=NA, class="btn btn-outline-primary", strong("Descargar Guía de usuario en PDF"))

        )
      ),
      tags$details(class="guia-section",
        tags$summary("15. Antes de reportar un resultado"),
        div(class="guia-section-body",
          tags$ol(
            tags$li("Compruebe que seleccionó las variables correctas."),
            tags$li("Compruebe que cada variable fue bien caracterizada en Allqucha."),
            tags$li("Revise el diseño del análisis, por ejemplo si son grupos distintos o las mismas personas medidas varias veces."),
            tags$li("Revise la prueba que Allqu propone cuando esa ruta permita elegirla."),
            tags$li("Lea Resultados y, si aparece, Post-hoc."),
            tags$li("Use Interpretación como apoyo para comprender la salida, no como sustituto del razonamiento sobre su investigación."),
            tags$li("Revise Reproducir en R si necesita documentar o reproducir el procedimiento.")
          ),
          div(class="guia-ok",
            strong("Si no sabe por dónde empezar, formule su objetivo sin términos estadísticos: "),
            "¿quiere describir, comparar, relacionar, estudiar una asociación, explicar o predecir, identificar perfiles, estudiar varias observaciones o evaluar un instrumento? Esa pregunta suele indicar la ruta."
          )
        )
      ),
      tags$details(class="guia-section",
        tags$summary("16. Métodos y referencias"),
        div(class="guia-section-body",
          p("Allqu Ayllu mantiene un registro metodológico central para documentar los procedimientos estadísticos empleados. Cada entrada conserva la cita autor-año, la referencia APA y una fuente de verificación."),
          p("En los análisis que lo incorporan, la pestaña Método y referencias muestra únicamente los procedimientos pertinentes. Los informes Word pueden añadir esas mismas referencias y las citas de los paquetes R utilizados se obtienen dinámicamente mediante citation()."),
          if (exists("allqu_refs", mode="function"))
            tags$details(
              tags$summary("Ver bibliografía metodológica completa"),
              lapply(allqu_refs(names(allqu_referencias)), function(z) p(class="allqu-ref-apa", z))
            )
          else p("El registro metodológico no está disponible en esta sesión.")
        )
      )
    )
  )
}
