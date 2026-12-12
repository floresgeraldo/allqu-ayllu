# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Casos paso a paso de Allqu Ayllu v1.0.44
# Contenido estático. Los desplegables y el scroll se recuerdan solo durante la sesión del navegador.

suite_case <- function(id, title, ...) {
  tags$details(class="suite-case", id=paste0("case-", id),
    tags$summary(title),
    div(class="suite-case-body", ...)
  )
}

suite_step <- function(n, title, ...) {
  div(class="guia-step", h5(paste0("Paso ", n, ". ", title)), ...)
}

suite_cases_ui <- function(){
  tagList(
    tags$style(HTML("
      .cases-wrap{max-width:1180px;margin:0 auto;padding:22px 24px 48px;}
      .cases-hero{background:#f5f8fb;border:1px solid #dce5ec;border-radius:16px;padding:22px;margin-bottom:18px;}
      .cases-section{margin:24px 0 32px;}
      .cases-section>h3{margin-bottom:5px;}
      .cases-section>p{color:#5b6570;}
      .suite-case{border:1px solid #dfe5ea;border-radius:12px;padding:11px 14px;margin:10px 0;background:#fff;}
      .suite-case>summary{font-weight:700;cursor:pointer;font-size:1.02rem;}
      .suite-case-body{padding-top:8px;}
      .suite-case-body p{margin:5px 0 8px;}
      .guia-step{border:0!important;background:transparent!important;padding:0!important;margin:12px 0 14px!important;}
      .guia-step h5{margin:0 0 4px!important;font-size:1rem;font-weight:700;}
      .cases-actions{display:flex;gap:8px;flex-wrap:wrap;margin:12px 0 4px;align-items:center;}
      .cases-actions .cases-action-btn{border:1px solid #315C7D!important;background:#fff!important;color:#315C7D!important;border-radius:7px!important;padding:5px 10px!important;min-height:0!important;line-height:1.2!important;cursor:pointer;font-weight:700!important;font-size:.88rem!important;box-shadow:none!important;}
      .cases-actions .cases-action-btn:hover{background:#eef4f8!important;}
      .cases-actions .cases-action-btn:focus-visible{outline:3px solid rgba(49,92,125,.22);outline-offset:2px;}
      .case-vars{width:100%;border-collapse:collapse;margin:10px 0 15px;}
      .case-vars th,.case-vars td{border:1px solid #dfe5ea;padding:8px 10px;vertical-align:top;}
      .case-vars th{background:#f3f6f8;}
      .case-note{background:#fff8e6;border:1px solid #efd28a;border-radius:10px;padding:11px 13px;margin:10px 0;}
      .case-ok{background:#eef8f2;border:1px solid #b9ddc5;border-radius:10px;padding:11px 13px;margin:10px 0;}
      @media(max-width:800px){.cases-wrap{padding:14px;}}
    ")),
    div(class="cases-wrap", id="suite-cases-root",
      div(class="cases-hero",
        h2("Casos paso a paso"),
        p("Busque una situación parecida a la suya y siga el recorrido. No necesita conocer de antemano el nombre de la prueba estadística. Esta versión incluye las rutas recientes de regresión ordinal y multinomial, configuración de categorías, AVE, confiabilidad compuesta, Fornell-Larcker e invarianza."),
        p("Si prefiere trabajar con una IA, puede descargar la guía completa en PDF y adjuntarla para que la orientación se base en Allqu Ayllu."),
        tags$a(href="Guia_de_usuario_Allqu_Ayllu.pdf", target="_blank", download=NA, class="btn btn-outline-primary", strong("Descargar Guía de usuario en PDF")),
        div(class="case-ok", strong("Cómo usar esta pestaña: "), "abra solo los casos que necesite. Puede desplazarse verticalmente y abrir varios a la vez. Durante esta sesión, Allqu Ayllu recordará cuáles dejó abiertos y su posición de lectura.")
      ),

      div(class="cases-section", h3("🐶 Allqucha: preparar la base"),
        p("Estos casos empiezan antes del análisis. Sirven para que los demás programas interpreten correctamente sus variables."),

        suite_case("ac-base-nueva", "Tengo una base nueva y no sé cómo empezar.",
          p(strong("Situación: "), "tiene un Excel, CSV u otro archivo con una fila por caso y varias columnas, pero todavía no ha preparado un proyecto Allqu Ayllu."),
          suite_step(1,"Abra Allqucha.", p("Cargue la base. Antes de analizar, revise qué representa cada columna.")),
          suite_step(2,"Revise Datos.", p("Si existen códigos especiales para respuestas perdidas, filas vacías o duplicados, use las opciones de preparación solo cuando correspondan a su base.")),
          suite_step(3,"Abra Variables.", p("Para cada columna responda las dos preguntas de la aplicación: ", strong("¿Qué función cumple?"), " y ", strong("¿Cómo está medida?"), ".")),
          suite_step(4,"Caracterice por significado.", p("Un código numérico no es necesariamente una cantidad. Por ejemplo, si 1, 2 y 3 identifican grupos, la variable contiene categorías.")),
          suite_step(5,"Revise antes de continuar.", p("Compruebe especialmente identificadores, variables de grupo, resultados e ítems de instrumentos. Luego continúe al programa que corresponda a su pregunta."))
        ),

        suite_case("ac-prepost", "Tengo Pretest y Postest en dos columnas.",
          p(strong("Situación: "), "cada persona tiene un puntaje antes y otro después, en columnas separadas."),
          suite_step(1,"Caracterice el identificador.", p("En ", strong("¿Qué función cumple?"), ", seleccione ", strong("Identifica cada caso"), ". Si es un código, en ", strong("¿Cómo está medida?"), " seleccione ", strong("Texto o identificador"), ".")),
          suite_step(2,"Caracterice Pretest.", p("En ", strong("¿Qué función cumple?"), " seleccione ", strong("Es un resultado o rendimiento"), ". Si contiene un puntaje cuantitativo, en ", strong("¿Cómo está medida?"), " seleccione ", strong("Número continuo"), ".")),
          suite_step(3,"Caracterice Postest.", p("Haga lo mismo: ", strong("Es un resultado o rendimiento"), " + ", strong("Número continuo"), ".")),
          div(class="case-note", strong("Importante: "), "Pretest y Postest son resultados en este formato. No necesitan una categoría especial de tiempo."),
          suite_step(4,"Continúe.", p("Para comparar ambos puntajes de las mismas personas, vaya después a Allqu y abra ", strong("4. Comparar grupos"), "."))
        ),

        suite_case("ac-items", "Tengo una escala con varios ítems y quiero obtener puntajes.",
          p(strong("Situación: "), "su base contiene columnas como AE1, AE2, AE3... que pertenecen a un mismo instrumento."),
          suite_step(1,"Seleccione los ítems.", p("En ", strong("Variables"), ", caracterice cada reactivo como ", strong("Es un ítem de instrumento"), ".")),
          suite_step(2,"Registre el instrumento.", p("Escriba el mismo constructo para los ítems que pertenecen a la misma escala. Registre una dimensión solo cuando el instrumento realmente la tenga.")),
          suite_step(3,"Revise inversión y rango.", p("Marque los ítems inversos únicamente según las reglas del instrumento y registre sus valores mínimo y máximo posibles.")),
          suite_step(4,"Abra Instrumentos.", p("En ", strong("¿Para qué utilizará este instrumento?"), " elija la opción que corresponda a su objetivo. Si usará una estructura ya definida para obtener puntajes, seleccione ", strong("Estructura establecida en estudio empírico"), ".")),
          suite_step(5,"Defina la puntuación.", p("Use media o suma según el instrumento. Defina el porcentaje mínimo de ítems respondidos y cree puntajes por dimensión o global solo cuando exista sustento.")),
          suite_step(6,"Revise confiabilidad.", p("Examine alfa y omega como información sobre la coherencia de las puntuaciones. No los trate como una nota automática de aprobado o desaprobado.")),
          suite_step(7,"Continúe.", p("Los puntajes creados podrán utilizarse después en Allqu o Hatun Allqu."))
        ),

        suite_case("ac-afe-afc", "Quiero preparar un instrumento para AFE o AFC.",
          p(strong("Situación: "), "su objetivo es estudiar la estructura interna del instrumento, no solamente calcular un puntaje."),
          suite_step(1,"Caracterice los reactivos.", p("Registre cada columna como ", strong("Es un ítem de instrumento"), " y asigne el constructo.")),
          suite_step(2,"Si hará AFE.", p("En ", strong("¿Para qué utilizará este instrumento?"), " seleccione ", strong("AFE y otros procesos psicométricos"), ". No invente dimensiones para forzar una estructura que justamente quiere explorar.")),
          suite_step(3,"Si hará AFC.", p("Seleccione ", strong("AFC y otros procesos psicométricos"), " y registre las dimensiones que forman parte de la estructura teórica que desea evaluar.")),
          suite_step(4,"Continúe en Yupaq.", p("Abra Yupaq Allqu y siga el recorrido hasta ", strong("Estructura interna"), ". Allí encontrará ", strong("AFE"), " y ", strong("AFC"), "."))
        )
      ),

      div(class="cases-section", h3("📊 Allqu: análisis habituales"),
        p("Use estos casos cuando su pregunta es describir, comparar, relacionar, asociar o modelar variables."),

        suite_case("al-describir", "Quiero describir una variable.",
          p(strong("Ejemplo: "), "quiere conocer el promedio, dispersión y forma de distribución de un puntaje."),
          suite_step(1,"Prepare la variable.", p("En Allqucha, asegúrese de que la variable esté caracterizada de acuerdo con su significado y medición.")),
          suite_step(2,"Abra Allqu.", p("Vaya a ", strong("2. Explorar datos y diagnóstico de supuestos"), ".")),
          suite_step(3,"Explore.", p("En ", strong("Explorar datos"), " seleccione la variable y revise los descriptivos y gráficos disponibles.")),
          suite_step(4,"Revise supuestos cuando sea pertinente.", p("Abra ", strong("Diagnóstico de supuestos"), " si el análisis posterior requiere conocer el comportamiento de la variable.")),
          suite_step(5,"Conserve el procedimiento.", p("Revise el código disponible si necesita documentar o reproducir el análisis."))
        ),

        suite_case("al-dos-grupos", "Quiero comparar dos grupos diferentes.",
          p(strong("Ejemplo: "), "quiere comparar el rendimiento entre un grupo control y un grupo experimental."),
          suite_step(1,"En Allqucha.", p("Resultado: ", strong("Es un resultado o rendimiento"), " + ", strong("Número continuo"), ". Grupo: ", strong("Indica grupo, condición o intervención"), " + ", strong("Categorías sin orden"), ".")),
          suite_step(2,"Abra Comparaciones.", p("En Allqu vaya a ", strong("4. Comparar grupos"), " y seleccione ", strong("Grupos independientes"), ".")),
          suite_step(3,"Seleccione variables.", p("En ", strong("Variable cuantitativa"), " elija el resultado. En ", strong("Variable de agrupación"), " elija el grupo.")),
          suite_step(4,"Revise la prueba.", p("Allqu mostrará la prueba que se ejecutará y reportará. Revísela antes de pulsar ", strong("Comparar"), ".")),
          suite_step(5,"Lea la salida.", p("Revise ", strong("Resumen"), ", ", strong("Supuestos"), ", ", strong("Resultados"), ", ", strong("Gráfico"), ", ", strong("Interpretación"), " y ", strong("Reproducir en R"), ". Con solo dos grupos, normalmente no necesita una comparación post hoc entre múltiples pares."))
        ),

        suite_case("al-tres-grupos", "Quiero comparar tres o más grupos diferentes.",
          p(strong("Ejemplo: "), "quiere comparar el rendimiento entre tres metodologías."),
          suite_step(1,"En Allqucha.", p("Rendimiento: ", strong("Es un resultado o rendimiento"), " + ", strong("Número continuo"), ". Metodología: ", strong("Indica grupo, condición o intervención"), " + ", strong("Categorías sin orden"), ".")),
          suite_step(2,"Abra la ruta.", p("En Allqu vaya a ", strong("4. Comparar grupos"), " > ", strong("Grupos independientes"), ".")),
          suite_step(3,"Seleccione.", p("Elija Rendimiento en ", strong("Variable cuantitativa"), " y Metodología en ", strong("Variable de agrupación"), ".")),
          suite_step(4,"Revise antes de ejecutar.", p("Allqu propondrá la prueba apropiada según el diseño y los supuestos. No necesita llegar sabiendo si corresponde ANOVA clásico, Welch o Kruskal-Wallis.")),
          suite_step(5,"Pulse Comparar.", p("Pulse ", strong("Comparar"), " solo después de revisar la prueba propuesta.")),
          suite_step(6,"Revise Resultados.", p("Abra ", strong("Resultados"), " y determine primero si existe evidencia de una diferencia global entre los grupos.")),
          suite_step(7,"Revise Post-hoc.", p("Si corresponde, abra ", strong("Post-hoc"), " para identificar entre qué pares de grupos aparecen las diferencias. El post hoc debe corresponder a la prueba global ejecutada.")),
          suite_step(8,"Complete la lectura.", p("Revise ", strong("Gráfico"), ", ", strong("Interpretación"), " y ", strong("Reproducir en R"), "."))
        ),

        suite_case("al-prepost", "Quiero comparar Pretest y Postest de las mismas personas.",
          p(strong("Ejemplo: "), "cada estudiante fue evaluado antes y después de una intervención."),
          suite_step(1,"En Allqucha.", p("Caracterice Pretest y Postest como ", strong("Es un resultado o rendimiento"), " + ", strong("Número continuo"), ".")),
          suite_step(2,"Abra Comparaciones.", p("En Allqu vaya a ", strong("4. Comparar grupos"), " y seleccione ", strong("Medidas relacionadas"), ".")),
          suite_step(3,"Seleccione las mediciones.", p("En ", strong("Mediciones del mismo resultado"), " seleccione Pretest y Postest.")),
          suite_step(4,"Revise la prueba propuesta.", p("Allqu decidirá la ruta de contraste de acuerdo con las características de las mediciones. Revise la propuesta antes de pulsar ", strong("Comparar"), ".")),
          suite_step(5,"Interprete.", p("Revise ", strong("Resumen"), ", ", strong("Supuestos"), ", ", strong("Resultados"), ", ", strong("Gráfico"), ", ", strong("Interpretación"), " y ", strong("Reproducir en R"), "."))
        ),

        suite_case("al-cambio-grupos", "Quiero comparar el cambio Pretest-Postest entre grupos.",
          p(strong("Ejemplo: "), "tiene grupo control y experimental, y ambos tienen Pretest y Postest."),
          suite_step(1,"En Allqucha.", p("Pretest y Postest son resultados cuantitativos. La variable Grupo se caracteriza como ", strong("Indica grupo, condición o intervención"), " + ", strong("Categorías sin orden"), ".")),
          suite_step(2,"Abra Comparaciones.", p("En Allqu vaya a ", strong("4. Comparar grupos"), " y seleccione ", strong("Relacionadas por grupos"), ".")),
          suite_step(3,"Seleccione las mediciones y el grupo.", p("Indique las mediciones repetidas y, en ", strong("Variable de agrupación"), " seleccione el grupo.")),
          suite_step(4,"Revise el objetivo.", p("Esta ruta permite estudiar conjuntamente la medición repetida y la pertenencia a grupos. No la sustituya por dos comparaciones separadas solo porque sean más familiares.")),
          suite_step(5,"Revise la salida completa.", p("Examine supuestos, resultados, comparaciones adicionales cuando correspondan, gráfico, interpretación y código."))
        ),

        suite_case("al-relacion", "Quiero saber si dos variables numéricas se relacionan.",
          p(strong("Ejemplo: "), "quiere saber si mayor autoeficacia se asocia con mayor rendimiento."),
          suite_step(1,"Prepare los puntajes.", p("Si Autoeficacia proviene de varios ítems, prepare primero el puntaje en Allqucha. Rendimiento debe estar correctamente caracterizado.")),
          suite_step(2,"Abra Relaciones.", p("En Allqu vaya a ", strong("3. Analizar relaciones"), " y seleccione ", strong("Dos variables"), ".")),
          suite_step(3,"Seleccione.", p("Elija las variables en ", strong("Variable X"), " y ", strong("Variable Y"), ".")),
          suite_step(4,"Pulse Analizar.", p("Allqu revisará la información necesaria para la estrategia de correlación.")),
          suite_step(5,"Lea.", p("Revise ", strong("Resumen"), ", ", strong("Supuestos"), ", ", strong("Tabla"), ", ", strong("Gráfico"), ", ", strong("Interpretación"), " y ", strong("Reproducir en R"), ". Una relación no demuestra por sí sola causalidad."))
        ),

        suite_case("al-asociacion", "Quiero saber si dos variables categóricas están asociadas.",
          p(strong("Ejemplo: "), "quiere saber si aprobar Sí/No está asociado con el turno Mañana/Tarde."),
          suite_step(1,"En Allqucha.", p("Asegúrese de que ambas variables estén medidas como ", strong("Categorías sin orden"), " cuando no exista orden entre sus categorías.")),
          suite_step(2,"Abra Asociaciones.", p("En Allqu vaya a ", strong("5. Asociar categorías"), ".")),
          suite_step(3,"Seleccione.", p("Elija las variables en ", strong("Variable 1"), " y ", strong("Variable 2"), ".")),
          suite_step(4,"Ejecute.", p("Pulse ", strong("Analizar asociación"), ". Allqu elegirá χ² o Fisher según las frecuencias esperadas.")),
          suite_step(5,"Revise.", p("Examine ", strong("Resumen"), ", ", strong("Supuestos"), ", ", strong("Contingencia"), ", ", strong("Tabla"), ", ", strong("Gráfico"), ", ", strong("Interpretación"), " y ", strong("Reproducir en R"), "."))
        ),

        suite_case("al-regresion", "Quiero explicar o predecir un resultado.",
          p(strong("Ejemplo: "), "quiere evaluar si autoeficacia y apoyo a la autonomía ayudan a explicar el rendimiento."),
          suite_step(1,"Prepare las variables.", p("Construya primero los puntajes de escalas cuando corresponda. Identifique claramente cuál es el resultado que desea explicar.")),
          suite_step(2,"Abra Regresión.", p("En Allqu vaya a ", strong("6. Modelar y predecir"), ".")),
          suite_step(3,"Elija el tipo.", p("Use ", strong("Regresión lineal"), " para un resultado cuantitativo; ", strong("logística"), " para un resultado binario; ", strong("ordinal"), " para categorías con un orden sustantivo; y ", strong("multinomial"), " para un resultado categórico con más de dos categorías sin un orden que deba modelarse.")),
          suite_step(4,"Seleccione.", p("Elija el resultado en ", strong("Variable dependiente"), " y las variables explicativas en ", strong("Predictores"), ".")),
          suite_step(5,"Ejecute.", p("Pulse ", strong("Ejecutar modelo"), ".")),
          suite_step(6,"Revise.", p("Lea ", strong("Resumen"), ", ", strong("Supuestos"), ", ", strong("Coeficientes"), ", ", strong("Diagnósticos"), ", ", strong("Gráfico"), ", ", strong("Interpretación"), " y ", strong("Reproducir en R"), "."))
        ),

        suite_case("al-logistica-evento", "Tengo un resultado Sí/No y necesito controlar qué categoría es el evento.",
          p(strong("Situación: "), "en una regresión logística, la interpretación cambia según cuál categoría se modele como evento."),
          suite_step(1,"Seleccione Regresión logística.", p("Elija la variable dependiente binaria y sus predictores.")),
          suite_step(2,"Revise el evento.", p("Antes de ejecutar, use ", strong("Evento de interés"), " para indicar explícitamente qué categoría representa el resultado cuya probabilidad u odds desea modelar.")),
          suite_step(3,"Ejecute.", p("Allqu conservará esa elección en el análisis y la mostrará en los resultados.")),
          suite_step(4,"Interprete con esa referencia.", p("Lea coeficientes y odds ratios recordando cuál fue el evento seleccionado. No interprete un OR sin verificar primero esta configuración."))
        ),

        suite_case("al-ordinal", "Mi resultado tiene categorías ordenadas.",
          p(strong("Ejemplo: "), "Etapa = Inicial, Intermedia y Avanzada."),
          suite_step(1,"Seleccione Regresión ordinal.", p("Elija la variable dependiente y los predictores.")),
          suite_step(2,"Revise todas las categorías.", p("Allqu mostrará las categorías observadas. Ordénelas según la progresión sustantiva real, no según el alfabeto ni el código con el que llegaron a la base.")),
          suite_step(3,"Confirme el orden.", p("Marque la confirmación únicamente cuando el orden represente correctamente la variable. Por ejemplo: ", strong("Inicial < Intermedia < Avanzada"), ".")),
          suite_step(4,"Ejecute.", p("Allqu utilizará exactamente ese orden y lo reportará en los resultados.")),
          suite_step(5,"Interprete.", p("Los coeficientes y odds ratios se leen en relación con la probabilidad acumulada de avanzar hacia categorías superiores según el orden confirmado.")),
          div(class="case-note", "Si las categorías no tienen un orden sustantivo defendible, no fuerce una regresión ordinal. Considere la ruta multinomial.")
        ),

        suite_case("al-multinomial", "Mi resultado tiene tres o más categorías sin orden.",
          p(strong("Ejemplo: "), "tipo de estrategia elegida: A, B o C, sin una progresión natural entre ellas."),
          suite_step(1,"Seleccione Regresión multinomial.", p("Elija la variable dependiente categórica y los predictores.")),
          suite_step(2,"Revise la categoría de referencia.", p("Allqu permite elegir explícitamente la categoría contra la que se compararán las demás.")),
          suite_step(3,"Elija por sentido sustantivo.", p("Seleccione una referencia que haga comprensibles las comparaciones, no simplemente la primera categoría disponible.")),
          suite_step(4,"Ejecute y revise.", p("La salida indicará la referencia utilizada. Interprete cada contraste respecto de ella y revise también ajuste, diagnósticos y código R."))
        )
      ),

      div(class="cases-section", h3("🐕 Hatun Allqu: análisis avanzados"),
        p("Use Hatun cuando la estructura de la pregunta o de los datos exige un análisis que va más allá de las rutas habituales de Allqu."),

        suite_case("ha-orientacion", "No sé cuál análisis avanzado necesito.",
          suite_step(1,"Abra Hatun Allqu.", p("Empiece por ", strong("2. Conocer los datos"), " para revisar la base disponible.")),
          suite_step(2,"Abra Orientación.", p("Vaya a ", strong("3. Comprender el estudio"), ". Describa mentalmente la estructura de su pregunta antes de elegir una técnica.")),
          suite_step(3,"Elija por el problema.", tags$ul(
            tags$li(strong("4A. Datos repetidos o agrupados"), ": varias observaciones por persona o casos agrupados."),
            tags$li(strong("4B. Descubrir perfiles"), ": identificar grupos a partir de patrones de varios indicadores."),
            tags$li(strong("4C. Mecanismos y condiciones"), ": mediación o moderación."),
            tags$li(strong("4D. Cambios y trayectorias"), ": evolución a través de varias observaciones.")))
        ),

        suite_case("ha-mixtos", "Tengo estudiantes agrupados en aulas o varias observaciones por persona.",
          p(strong("Situación: "), "los datos tienen una estructura de agrupamiento que puede hacer que algunas observaciones se parezcan más entre sí."),
          suite_step(1,"Prepare la base.", p("Necesita identificar correctamente el resultado, los predictores y la variable que identifica persona, aula u otra unidad de agrupamiento según su diseño.")),
          suite_step(2,"Abra Hatun.", p("Vaya a ", strong("4A. Datos repetidos o agrupados"), ".")),
          suite_step(3,"Configure Mixtos.", p("En ", strong("Mixtos"), ", seleccione las variables que representan el resultado, los efectos que desea estudiar y el agrupamiento requerido por su diseño.")),
          suite_step(4,"Ejecute y revise.", p("No se limite a los coeficientes. Revise la información del modelo, supuestos o condiciones, tabla de resultados, interpretación, gráfico y código que la ruta muestre.")),
          div(class="case-note", "La elección de efectos fijos y aleatorios depende del diseño del estudio. La guía orienta el recorrido de la aplicación, pero no reemplaza la justificación metodológica del modelo.")
        ),

        suite_case("ha-mediacion", "Quiero estudiar mediación.",
          p(strong("Pregunta típica: "), "¿X se relaciona con Y a través de una variable intermedia M?"),
          suite_step(1,"Defina las funciones.", p("Antes de abrir el análisis, identifique X, el mediador M y el resultado Y de acuerdo con su modelo teórico.")),
          suite_step(2,"Abra Hatun.", p("Vaya a ", strong("4C. Mecanismos y condiciones"), " y luego a ", strong("Mediación / moderación"), ".")),
          suite_step(3,"Seleccione Mediación.", p("En ", strong("Mediación / moderación"), ", seleccione la ruta de mediación y configure X, M y Y según la pregunta planteada.")),
          suite_step(4,"Revise el efecto indirecto.", p("La mediación se centra en la evidencia del camino indirecto. Revise el procedimiento de estimación, los intervalos y la interpretación que presenta Hatun.")),
          suite_step(5,"Documente.", p("Revise también el gráfico y ", strong("Reproducir en R"), " cuando estén disponibles."))
        ),

        suite_case("ha-moderacion", "Quiero estudiar moderación.",
          p(strong("Pregunta típica: "), "¿la relación entre X e Y cambia según Z?"),
          suite_step(1,"Defina X, Y y Z.", p("Z es la variable que representa la condición bajo la cual la relación puede cambiar.")),
          suite_step(2,"Abra la ruta.", p("En Hatun vaya a ", strong("4C. Mecanismos y condiciones"), " > ", strong("Mediación / moderación"), ".")),
          suite_step(3,"Seleccione Moderación.", p("En ", strong("Mediación / moderación"), ", seleccione la ruta de moderación y configure predictor, resultado y moderador.")),
          suite_step(4,"Revise la interacción.", p("La evidencia principal de moderación está vinculada al término de interacción. Use el gráfico y la interpretación para comprender cómo cambia la relación.")),
          suite_step(5,"No confunda.", p("Mediación y moderación responden preguntas diferentes; no elija entre ellas solo por cuál produce significación estadística."))
        ),

        suite_case("ha-perfiles", "Quiero identificar perfiles de participantes.",
          p(strong("Situación: "), "tiene varios indicadores y quiere saber si existen grupos de personas con patrones diferentes."),
          suite_step(1,"Prepare indicadores.", p("Use variables que tengan sentido sustantivo para definir los perfiles. No incluya variables solo porque estén disponibles.")),
          suite_step(2,"Abra Hatun.", p("Vaya a ", strong("4B. Descubrir perfiles"), ".")),
          suite_step(3,"Seleccione indicadores.", p("Incluya las variables con las que desea que se formen los perfiles.")),
          suite_step(4,"Compare soluciones.", p("Revise los criterios que presenta Hatun para decidir cuántos perfiles retener; no elija automáticamente la solución con más grupos.")),
          suite_step(5,"Interprete perfiles.", p("Describa cada perfil a partir del patrón conjunto de indicadores y revise tamaños, estabilidad y utilidad sustantiva antes de asignarle un nombre."))
        ),

        suite_case("ha-longitudinal", "Quiero estudiar cambios o trayectorias a través de varias observaciones.",
          p(strong("Situación: "), "tiene varias observaciones de un resultado y su pregunta se centra en cómo evoluciona."),
          p(strong("Estructura longitudinal: "), "si la base está en formato largo, caracterice la columna T1/T2/T3/T4 como ", strong("Momento (longitudinal)"), ". Si Pretest y Postest son columnas de puntajes, ambas siguen siendo resultados continuos y no deben registrarse como Momento."),
          suite_step(1,"Revise la estructura.", p("Asegúrese de que la base permita identificar los casos y las observaciones necesarias para el seguimiento.")),
          suite_step(2,"Abra Hatun.", p("Vaya a ", strong("4D. Cambios y trayectorias"), ".")),
          suite_step(3,"Configure Longitudinal.", p("En ", strong("Longitudinal"), ", seleccione las variables que la interfaz solicite para representar el resultado y la estructura del seguimiento.")),
          suite_step(4,"Revise el modelo.", p("Examine la forma del cambio, la variabilidad entre casos y los supuestos o condiciones que Hatun presente.")),
          suite_step(5,"Interprete la trayectoria.", p("No reduzca un análisis longitudinal a comparar pares de momentos si la pregunta es sobre la evolución completa."))
        )
      ),

      div(class="cases-section", h3("📐 Yupaq Allqu: instrumentos"),
        p("Use Yupaq cuando la pregunta se refiere a la calidad, estructura o evidencia psicométrica de un instrumento."),

        suite_case("yu-inicio", "Quiero evaluar un instrumento y no sé por dónde empezar.",
          suite_step(1,"Prepare los ítems en Allqucha.", p("Registre constructo, dimensiones cuando correspondan, inversión y rango de respuesta.")),
          suite_step(2,"Abra Yupaq.", p("Empiece por ", strong("Antecedentes psicométricos"), " para organizar qué evidencia previa existe.")),
          suite_step(3,"Revise Diagnóstico previo.", p("Use ", strong("Diagnóstico previo"), " para revisar las condiciones iniciales antes de interpretar análisis más complejos.")),
          suite_step(4,"Registre el Estudio actual.", p("En ", strong("Estudio actual"), " sitúe el análisis que está realizando y la evidencia que necesita producir.")),
          suite_step(5,"Continúe por la evidencia necesaria.", p("Use ", strong("Estructura interna"), ", ", strong("Confiabilidad"), " y finalmente ", strong("Integración de evidencias"), " según corresponda.")),
          suite_step(6,"Reproduzca en R.", p("Use ", strong("Reproducir en R"), " para ejecutar el análisis fuera de Allqu Ayllu, comparar los resultados y comenzar a trabajar con mayor autonomía."))
        ),

        suite_case("yu-afe", "Quiero explorar la estructura de mi instrumento (AFE).",
          p(strong("Situación: "), "quiere explorar cómo se agrupan los ítems sin imponer desde el inicio una estructura confirmatoria."),
          suite_step(1,"En Allqucha.", p("En ", strong("¿Para qué utilizará este instrumento?"), " seleccione ", strong("AFE y otros procesos psicométricos"), ".")),
          suite_step(2,"En Yupaq.", p("Revise ", strong("Antecedentes psicométricos"), ", ", strong("Diagnóstico previo"), " y ", strong("Estudio actual"), ".")),
          suite_step(3,"Abra Estructura interna.", p("Abra ", strong("Estructura interna"), " y seleccione ", strong("AFE"), ".")),
          suite_step(4,"Configure.", p("Seleccione los ítems y las opciones que corresponden al estudio. Revise las condiciones previas que presenta Yupaq antes de interpretar factores.")),
          suite_step(5,"Interprete.", p("Examine cuántos factores resultan defendibles y cómo cargan los ítems. No conserve una solución únicamente porque sea la primera que produce el programa.")),
          suite_step(6,"Continúe.", p("Revise ", strong("Confiabilidad"), " de las puntuaciones pertinentes e integre la evidencia en ", strong("Integración de evidencias"), "."))
        ),

        suite_case("yu-afc", "Quiero confirmar una estructura teórica (AFC).",
          p(strong("Situación: "), "tiene una estructura previamente definida y quiere evaluar su compatibilidad con los datos."),
          suite_step(1,"En Allqucha.", p("Seleccione ", strong("AFC y otros procesos psicométricos"), " y registre correctamente qué ítems pertenecen a cada dimensión.")),
          suite_step(2,"En Yupaq.", p("Revise antecedentes, diagnóstico y estudio actual antes de llegar a ", strong("Estructura interna"), ".")),
          suite_step(3,"Seleccione AFC.", p("Abra ", strong("AFC"), " y configure el modelo que corresponde a la estructura teórica registrada.")),
          suite_step(4,"Revise el ajuste.", p("Examine conjuntamente los indicadores de ajuste, parámetros y posibles problemas. No decida la validez del modelo con un único índice.")),
          suite_step(5,"Evite modificar solo por ajuste.", p("Una modificación del modelo necesita justificación teórica; no agregue relaciones únicamente porque mejoren un índice estadístico.")),
          suite_step(6,"Integre y reproduzca.", p("Revise ", strong("Confiabilidad"), ", luego ", strong("Integración de evidencias"), " y finalmente lleve el análisis a ", strong("Reproducir en R"), "."))
        ),

        suite_case("yu-validez-convergente", "Quiero revisar validez convergente y discriminante después del AFC.",
          p(strong("Situación: "), "ya estimó un AFC y quiere aprovechar sus cargas estandarizadas para examinar evidencia adicional sobre los constructos."),
          suite_step(1,"Estime primero el AFC.", p("AVE, confiabilidad compuesta y Fornell-Larcker requieren una estructura confirmatoria estimada; no sustituyen al AFC.")),
          suite_step(2,"Revise AVE.", p("La ", strong("varianza media extraída (AVE)"), " resume cuánta varianza de los indicadores es explicada por el factor a partir de las cargas estandarizadas.")),
          suite_step(3,"Revise confiabilidad compuesta.", p("Interprétela como evidencia complementaria sobre la consistencia de las puntuaciones del factor, junto con la estructura y otros coeficientes disponibles.")),
          suite_step(4,"Revise Fornell-Larcker.", p("Compare la raíz cuadrada del AVE de cada factor con sus correlaciones con otros factores. Úselo como una pieza de evidencia discriminante, no como un veredicto aislado.")),
          suite_step(5,"Integre.", p("Lleve estas evidencias a la interpretación general del instrumento junto con ajuste, cargas, confiabilidad, teoría y antecedentes."))
        ),

        suite_case("yu-invarianza", "Quiero saber si la medición es comparable entre grupos.",
          p(strong("Ejemplo: "), "quiere examinar si una escala funciona de manera comparable entre grupos definidos por sexo, turno, cohorte u otra variable pertinente."),
          suite_step(1,"Asegure un AFC defendible.", p("La invarianza parte de una estructura factorial previamente especificada y razonablemente sustentada.")),
          suite_step(2,"Seleccione la variable de grupo.", p("Use una agrupación con sentido para su pregunta y con información suficiente en sus categorías.")),
          suite_step(3,"Elija el tratamiento de los ítems.", p("Yupaq distingue la ruta para indicadores continuos de la ruta para indicadores ordinales. La secuencia de restricciones no es idéntica.")),
          suite_step(4,"Revise la secuencia.", p("Para indicadores continuos, examine configural, métrica y escalar. Para ordinales, revise la secuencia correspondiente de umbrales y cargas que presenta Yupaq.")),
          suite_step(5,"Compare modelos.", p("No decida solo por un p valor. Revise los cambios en los índices de ajuste, la magnitud de las diferencias y la plausibilidad sustantiva.")),
          suite_step(6,"Concluya con precisión.", p("La invarianza aporta evidencia sobre comparabilidad de la medición entre grupos; no demuestra por sí sola igualdad de medias o ausencia de diferencias entre grupos."))
        ),

        suite_case("yu-conf", "Quiero revisar la confiabilidad de las puntuaciones.",
          suite_step(1,"Asegure la estructura.", p("La confiabilidad debe calcularse sobre conjuntos de ítems que tenga sentido combinar. No demuestra por sí sola que el instrumento sea unidimensional.")),
          suite_step(2,"Abra Confiabilidad.", p("En Yupaq vaya a ", strong("Confiabilidad"), ".")),
          suite_step(3,"Seleccione el nivel pertinente.", p("Revise dimensiones y, cuando exista sustento, el constructo completo.")),
          suite_step(4,"Lea alfa y omega.", p("Interprételos junto con la estructura interna, el número de ítems, la población y el uso previsto de las puntuaciones.")),
          suite_step(5,"Integre.", p("Lleve esta evidencia a ", strong("Integración de evidencias"), " junto con la evidencia estructural y teórica disponible."))
        ),

        suite_case("yu-integrar", "Quiero saber qué evidencia psicométrica tengo y qué me falta.",
          suite_step(1,"Complete lo que corresponda.", p("Registre antecedentes y resultados del estudio actual. Ejecute únicamente los análisis que responden a su objetivo psicométrico.")),
          suite_step(2,"Abra Integración.", p("Vaya a ", strong("Integración de evidencias"), ".")),
          suite_step(3,"Lea por tipo de evidencia.", p("Distinga evidencia de contenido, estructura interna, confiabilidad, relaciones con otras variables e invariancia cuando correspondan.")),
          suite_step(4,"No convierta el semáforo en veredicto.", p("Úselo como organizador de la evidencia disponible y faltante. La conclusión psicométrica requiere integrar resultados y sustento teórico.")),
          suite_step(5,"Reproduzca en R.", p("Lleve los datos y la especificación a ", strong("Reproducir en R"), " y compruebe que obtiene los mismos resultados antes de continuar directamente en R."))
        )
      )
    )
  )
}
