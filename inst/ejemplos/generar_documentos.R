# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU · Libro de códigos y guía explicativa de las bases de ejemplo
# Genera: libro_de_codigos_bases_ejemplo.xlsx / .docx y guia_bases_ejemplo.docx
#   Rscript inst/ejemplos/generar_documentos.R
# Los ítems son ilustrativos, redactados para esta práctica; no provienen de
# instrumentos publicados y no deben usarse en investigación real.
# ============================================================
dir_out <- if (dir.exists("inst/ejemplos")) "inst/ejemplos" else "."
raiz <- if (dir.exists("inst/ejemplos")) "." else "../.."
source(file.path(raiz, "R", "formato_apa.R"))
library(officer)

frec5 <- "1 = Nunca; 2 = Pocas veces; 3 = A veces; 4 = Muchas veces; 5 = Siempre"
acu5 <- "1 = Totalmente en desacuerdo; 2 = En desacuerdo; 3 = Ni de acuerdo ni en desacuerdo; 4 = De acuerdo; 5 = Totalmente de acuerdo"
acu6 <- "1 = Totalmente en desacuerdo; 2 = En desacuerdo; 3 = Ligeramente en desacuerdo; 4 = Ligeramente de acuerdo; 5 = De acuerdo; 6 = Totalmente de acuerdo"

items <- data.frame(
  Variable = c(paste0("AE", 1:9), paste0("AUT", 1:6), paste0("BP", 1:8)),
  Constructo = c(rep("Ansiedad ante exámenes", 9), rep("Autoeficacia académica", 6), rep("Bienestar psicológico", 8)),
  Dimensión = c(rep("Cognitiva", 3), rep("Fisiológica", 3), rep("Evitación", 3), rep("—", 6), rep("Propósito", 4), rep("Relaciones positivas", 4)),
  Texto = c(
    "Antes de un examen pienso que voy a olvidar lo que estudié.",
    "Durante un examen me preocupa obtener una nota baja.",
    "Cuando rindo un examen, mantengo la mente tranquila y enfocada.",
    "Antes de un examen siento el corazón acelerado.",
    "Durante un examen me sudan las manos o tiemblo.",
    "La noche anterior a un examen me cuesta dormir.",
    "Postergo el estudio para no pensar en el examen.",
    "Me organizo con tiempo para preparar mis exámenes.",
    "He pensado en no presentarme a un examen por nerviosismo.",
    "Puedo comprender los temas más difíciles de mis cursos si me esfuerzo.",
    "Soy capaz de organizar mi tiempo para cumplir con mis trabajos.",
    "Confío en que puedo obtener buenas notas este ciclo.",
    "Cuando un curso se complica, siento que no podré aprobarlo.",
    "Puedo resolver los problemas académicos que se me presentan.",
    "Me siento capaz de participar en clase y exponer mis ideas.",
    "Tengo claro hacia dónde quiero llevar mi vida.",
    "Lo que hago cada día tiene sentido para mí.",
    "Tengo metas que me motivan.",
    "Siento que mi carrera se relaciona con lo que quiero lograr.",
    "Cuento con personas en quienes confiar.",
    "Mis amistades me apoyan cuando lo necesito.",
    "Me resulta fácil mantener relaciones cercanas.",
    "Siento que las personas que me rodean me valoran."),
  Inverso = c("No","No","Sí","No","No","No","No","Sí","No", "No","No","No","Sí","No","No", rep("No", 8)),
  Opciones = c(rep(frec5, 9), rep(acu5, 6), rep(acu6, 8)),
  Rango = c(rep("1–5", 15), rep("1–6", 8)),
  Perdidos = c(rep("Celda vacía", 15), rep("99 = no respondió", 8)),
  stringsAsFactors = FALSE, check.names = FALSE)

b1 <- data.frame(
  Variable = c("id", "sexo", "edad", "ciclo", "carrera", "trabaja", "turno", "AE1–AE9", "AUT1–AUT6", "BP1–BP8", "horas_estudio", "promedio"),
  Etiqueta = c("Código del estudiante", "Sexo", "Edad", "Ciclo académico", "Carrera profesional", "Trabaja actualmente", "Turno de estudio",
               "Ítems de ansiedad ante exámenes", "Ítems de autoeficacia académica", "Ítems de bienestar psicológico",
               "Horas de estudio por semana", "Promedio ponderado del ciclo anterior"),
  `Tipo de medida` = c("Identificador", "Categórica nominal", "Numérica continua", "Ordinal", "Categórica nominal", "Categórica dicotómica", "Categórica nominal",
                       "Ordinal (Likert)", "Ordinal (Likert)", "Ordinal (Likert)", "Numérica discreta", "Numérica continua"),
  `Valores o códigos` = c("E001–E300", "1 = Mujer; 2 = Hombre; 3 = Prefiero no decir", "Años cumplidos", "1 a 10",
                          "Psicología; Educación; Ingeniería; Administración", "Sí; No", "Mañana; Tarde; Noche",
                          "Frecuencia de 1 a 5 (ver nota)", "Acuerdo de 1 a 5 (ver nota)", "Acuerdo de 1 a 6 (ver nota)", "Horas", "Escala vigesimal (0–20)"),
  Rango = c("—", "1–3", "17–61", "1–10", "—", "—", "—", "1–5", "1–5", "1–6", "1–80", "6–20"),
  Perdidos = c("—", "—", "—", "—", "—", "—", "—", "Celda vacía", "Celda vacía", "99 = no respondió", "—", "Celda vacía (14 casos)"),
  stringsAsFactors = FALSE, check.names = FALSE)

b2 <- data.frame(
  Variable = c("id", "aula", "grupo", "sexo", "edad", "autorregulacion_pre", "autorregulacion_post", "autorregulacion_seg",
               "ansiedad_pre", "ansiedad_post", "ansiedad_seg", "momento (largo)", "mes (largo)", "autorregulacion (largo)", "ansiedad (largo)"),
  Etiqueta = c("Código del estudiante", "Aula o sección", "Condición", "Sexo", "Edad",
               "Autorregulación del aprendizaje, pretest", "Autorregulación, postest (mes 3)", "Autorregulación, seguimiento (mes 6)",
               "Ansiedad, pretest", "Ansiedad, postest (mes 3)", "Ansiedad, seguimiento (mes 6)",
               "Momento de la medición", "Meses desde el inicio", "Autorregulación en ese momento", "Ansiedad en ese momento"),
  `Tipo de medida` = c("Identificador", "Categórica nominal (agrupación)", "Categórica dicotómica (condición)", "Categórica dicotómica", "Numérica discreta",
                       rep("Numérica (puntaje total)", 6), "Ordinal (temporal)", "Numérica (temporal)", "Numérica (puntaje total)", "Numérica (puntaje total)"),
  `Valores o códigos` = c("T001–T120", "Aula 1 a Aula 8", "Tutoría (aulas 1–4); Comparación (aulas 5–8)", "Mujer; Hombre", "Años cumplidos",
                          rep("Suma de 10 ítems de 1 a 5", 3), rep("Suma de 6 ítems de 1 a 5", 3),
                          "Pre; Post; Seguimiento", "0; 3; 6", "Suma de 10 ítems", "Suma de 6 ítems"),
  Rango = c("—", "—", "—", "—", "16–21", rep("10–50", 3), rep("6–30", 3), "—", "0–6", "10–50", "6–30"),
  Perdidos = c(rep("—", 7), "Celda vacía (8 casos sin seguimiento)", "—", "—", "Celda vacía (8 casos)", "—", "—", "—", "—"),
  stringsAsFactors = FALSE, check.names = FALSE)

puntuacion <- data.frame(
  Puntaje = c("Ansiedad ante exámenes (total)", "Ansiedad cognitiva", "Ansiedad fisiológica", "Evitación",
              "Autoeficacia académica", "Bienestar psicológico (total)", "Propósito", "Relaciones positivas"),
  Ítems = c("AE1–AE9", "AE1, AE2, AE3", "AE4, AE5, AE6", "AE7, AE8, AE9", "AUT1–AUT6", "BP1–BP8", "BP1–BP4", "BP5–BP8"),
  `Ítems inversos` = c("AE3, AE8", "AE3", "—", "AE8", "AUT4", "—", "—", "—"),
  `Cómo invertir` = c("6 − valor", "6 − valor", "—", "6 − valor", "6 − valor", "—", "—", "—"),
  `Puntaje sugerido` = rep("Media de los ítems (permite comparar dimensiones con distinto número de ítems)", 8),
  `Interpretación` = c("Mayor = más ansiedad", "Mayor = más preocupación", "Mayor = más activación física", "Mayor = más evitación",
                       "Mayor = más autoeficacia", "Mayor = más bienestar", "Mayor = más sentido de propósito", "Mayor = mejores relaciones"),
  stringsAsFactors = FALSE, check.names = FALSE)

# --- Excel ---------------------------------------------------------
writexl::write_xlsx(list(
  `Léame` = data.frame(Nota = c(
    "Libro de códigos de las bases de ejemplo de Allqu Ayllu.",
    "Datos SIMULADOS con fines de enseñanza: no corresponden a personas reales.",
    "Los ítems fueron redactados para esta práctica; no provienen de instrumentos publicados.",
    "Base 1: ejemplo1_encuesta_universitarios (302 filas; 2 son duplicados por doble envío).",
    "Base 2: ejemplo2_tutoria_ancho (una fila por estudiante) y ejemplo2_tutoria_largo (una fila por medición).")),
  `Base 1 · variables` = b1,
  `Base 1 · ítems` = items,
  `Base 1 · puntuación` = puntuacion,
  `Base 2 · variables` = b2),
  file.path(dir_out, "libro_de_codigos_bases_ejemplo.xlsx"))

# --- Word: libro de códigos -----------------------------------------
titulo <- function(doc, txt, nivel = 1) {
  officer::body_add_fpar(doc, officer::fpar(officer::ftext(txt, allqu_fp_texto(bold = TRUE, size = if (nivel == 1) 14 else 12)),
                                            fp_p = officer::fp_par(text.align = if (nivel == 1) "center" else "left", padding.top = 10, padding.bottom = 6)))
}
parrafo <- function(doc, txt) officer::body_add_fpar(doc, allqu_fpar_con_cursivas(txt, size = 12, fp_p = officer::fp_par(padding.bottom = 6, line_spacing = 1.15)))
vineta <- function(doc, txt) officer::body_add_fpar(doc, allqu_fpar_con_cursivas(paste0("•  ", txt), size = 12, fp_p = officer::fp_par(padding.left = 18, padding.bottom = 3)))

doc <- officer::read_docx()
doc <- officer::body_set_default_section(doc, officer::prop_section(page_margins = officer::page_mar(left = 0.8, right = 0.8)))
doc <- titulo(doc, "Libro de códigos · Bases de ejemplo de Allqu Ayllu")
doc <- parrafo(doc, "Este libro de códigos describe cada variable de las bases de ejemplo: qué mide, cómo está codificada, su rango y cómo se registran los datos perdidos. Las bases son simuladas y los ítems fueron redactados para la práctica; no provienen de instrumentos publicados. Las bases, este libro de códigos y la guía fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo la dirección y revisión de Geraldo César Flores Suárez.")
doc <- titulo(doc, "Base 1. Encuesta a universitarios", 2)
doc <- parrafo(doc, "Archivo: ejemplo1_encuesta_universitarios (.xlsx o .csv). 302 filas: 300 estudiantes y 2 registros duplicados por doble envío del formulario.")
doc <- allqu_word_tabla_apa(doc, b1, 1, "Variables de la base 1",
  paste0("Las celdas vacías indican datos perdidos, salvo en los ítems de bienestar, donde 99 indica que la persona no respondió. Opciones de respuesta. Ansiedad ante exámenes: ", frec5, ". Autoeficacia académica: ", acu5, ". Bienestar psicológico: ", acu6, "."),
  alinear_izquierda = 1:4, anchos = c(1.0, 1.45, 1.1, 1.55, 0.6, 0.9))
doc <- allqu_word_tabla_apa(doc, items[, c("Variable", "Constructo", "Dimensión", "Texto", "Inverso")], 2, "Ítems de los tres instrumentos",
  "Los ítems marcados como inversos se recodifican antes de calcular el puntaje (ver Tabla 3).",
  alinear_izquierda = 1:4, anchos = c(0.75, 1.3, 1.05, 2.85, 0.6))
doc <- allqu_word_tabla_apa(doc, puntuacion[, c("Puntaje", "Ítems", "Ítems inversos", "Cómo invertir", "Interpretación")], 3,
  "Reglas de puntuación", "Se sugiere usar la media de los ítems de cada puntaje. En las escalas de 1 a 5, un ítem inverso se recodifica como 6 menos el valor marcado.",
  alinear_izquierda = c(1, 2, 3, 5), anchos = c(1.8, 1.1, 1.0, 0.9, 1.7))
doc <- titulo(doc, "Base 2. Programa de tutoría", 2)
doc <- parrafo(doc, "Archivos: ejemplo2_tutoria_ancho (120 filas, una por estudiante) y ejemplo2_tutoria_largo (352 filas, una por medición; no incluye las 8 mediciones de seguimiento faltantes).")
doc <- allqu_word_tabla_apa(doc, b2, 4, "Variables de la base 2",
  "Las variables marcadas «(largo)» solo existen en el formato largo. Los puntajes ya están calculados como suma de ítems; la base no incluye los ítems.",
  alinear_izquierda = 1:4, anchos = c(1.45, 1.5, 1.2, 1.35, 0.55, 0.95))
print(doc, target = file.path(dir_out, "libro_de_codigos_bases_ejemplo.docx"))

# --- Word: guía explicativa -----------------------------------------
paso <- function(doc, titulo_paso, hacer, observar, reportar = NULL) {
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(titulo_paso, allqu_fp_texto(bold = TRUE, size = 12)), fp_p = officer::fp_par(padding.top = 8, padding.bottom = 3)))
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext("Qué hacer en la app: ", allqu_fp_texto(italic = TRUE, size = 12)), officer::ftext(hacer, allqu_fp_texto(size = 12)), fp_p = officer::fp_par(padding.bottom = 3, line_spacing = 1.15)))
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext("Qué debería observar: ", allqu_fp_texto(italic = TRUE, size = 12)), officer::ftext(observar, allqu_fp_texto(size = 12)), fp_p = officer::fp_par(padding.bottom = 3, line_spacing = 1.15)))
  if (!is.null(reportar)) doc <- officer::body_add_fpar(doc, allqu_fpar_con_cursivas(paste0("Cómo se reportaría: ", reportar), size = 12, fp_p = officer::fp_par(padding.bottom = 6, line_spacing = 1.15)))
  doc
}

g <- officer::read_docx()
g <- titulo(g, "Guía explicativa · Practicar con las bases de ejemplo de Allqu Ayllu")
g <- parrafo(g, "Esta guía acompaña a las dos bases de ejemplo. Presenta el estudio ficticio que dio origen a cada base, sus preguntas de investigación y un recorrido paso a paso por la app: qué hacer, qué debería observar y cómo se reportaría el resultado. Use el libro de códigos para consultar cada variable.")
g <- parrafo(g, "Importante: los datos son simulados. Los resultados sirven para aprender el procedimiento, no para sacar conclusiones sobre estudiantes reales. Esta guía, las bases y el libro de códigos fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo la dirección y revisión de Geraldo César Flores Suárez.")
g <- titulo(g, "Cómo empezar", 2)
for (x in c("Abra Allqu Ayllu y, en el menú de la izquierda, elija Preparar datos › Cargar y limpiar la base.",
            "Despliegue «¿Quiere practicar? Use una base de ejemplo», elija la base y pulse Cargar ejemplo.",
            "Con Descargar obtiene el mismo archivo en Excel, por si quiere abrirlo fuera de la app o entregarlo a sus estudiantes."))
  g <- vineta(g, x)

g <- titulo(g, "Base 1. Ansiedad ante exámenes, autoeficacia y bienestar en universitarios", 2)
g <- parrafo(g, "Estudio ficticio. Una universidad quiere saber por qué algunos estudiantes rinden por debajo de lo esperado. Se aplicó una encuesta en línea a 300 estudiantes de cuatro carreras, con tres instrumentos (ansiedad ante exámenes, autoeficacia académica y bienestar psicológico), datos sociodemográficos, horas de estudio y el promedio del ciclo anterior.")
g <- parrafo(g, "Preguntas de investigación:")
for (x in c("¿Cómo se relacionan la ansiedad ante exámenes, la autoeficacia y el bienestar?",
            "¿Difieren la ansiedad o las horas de estudio según el sexo o según si el estudiante trabaja?",
            "¿Qué variables predicen el promedio?",
            "¿La ansiedad explica parte de la relación entre autoeficacia y promedio?",
            "¿Existen grupos de estudiantes con patrones distintos en estas tres variables?"))
  g <- vineta(g, x)
g <- paso(g, "Paso 1. Preparar la base (Preparar datos › Cargar y limpiar la base)",
  "en «¿Su base usa códigos para indicar ‘sin respuesta’?» escriba 99, deje marcada la opción de eliminar duplicados exactos y pulse Aplicar preparación.",
  "la base pasa de 302 a 300 casos, y los valores 99 de los ítems de bienestar se convierten en datos perdidos.")
g <- paso(g, "Paso 2. Caracterizar las variables (Preparar datos › Variables)",
  "seleccione las variables por grupos y use el panel de la derecha. id: «Identifica cada caso». sexo, edad, ciclo, carrera, trabaja y turno: «Describe a las personas»; sexo como «Categorías sin orden» y ciclo como «Categorías con orden». AE1 a AE9, AUT1 a AUT6 y BP1 a BP8: «Es un ítem de instrumento», con su constructo, dimensión, mínimo y máximo según el libro de códigos. Al marcar los ítems de un instrumento aparece la lista «¿Cuáles de estos ítems son inversos?»: tilde AE3 y AE8 (y AUT4 en autoeficacia) y deje «todavía tienen la puntuación original: recodificarlos». promedio y horas_estudio: «Es un resultado o rendimiento».",
  "el recuadro «Revise antes de continuar» va desapareciendo a medida que caracteriza. sexo deja de tratarse como número. Si se omite este paso, la app permitiría calcular una media de sexo, que no tiene sentido.")
g <- paso(g, "Paso 3. Construir los puntajes (Preparar datos › Instrumentos y puntajes)",
  "para cada instrumento elija «Sí, usando la media de los ítems» y active los puntajes de dimensión y el total.",
  "alfa aproximado de .85 en ansiedad, .87 en autoeficacia y .85 en bienestar. Si no se recodifican los ítems inversos, el alfa baja. Pruébelo para ver por qué importa.")
g <- paso(g, "Paso 4. Revisar casos atípicos (Preparar datos › Casos atípicos)",
  "revise edad y horas_estudio.",
  "dos edades extremas (58 y 61), que son posibles, y un valor de 80 horas semanales, que probablemente es un error de digitación. La decisión se justifica caso por caso: no todo atípico se elimina.")
g <- paso(g, "Paso 5. Evidencia de validez y confiabilidad (Evaluar instrumentos › Estructura › Exploratorio (AFE), y Confiabilidad)",
  "ejecute un AFE con los nueve ítems de ansiedad y luego la confiabilidad por dimensión.",
  "el análisis paralelo sugiere tres factores, y los ítems se agrupan en Cognitiva, Fisiológica y Evitación.")
g <- paso(g, "Paso 6. Describir (Analizar › Descriptivos)",
  "describa promedio agrupado por sexo, y carrera como variable categórica.",
  "14 estudiantes no tienen promedio, y la categoría «Prefiero no decir» tiene solo 5 casos. Decida y justifique cómo tratarla antes de comparar.")
g <- paso(g, "Paso 7. Relacionar (Analizar › Relaciones › Matriz múltiple y Por constructos)",
  "pida la matriz de ansiedad, autoeficacia, bienestar y promedio, y luego el modo por constructos.",
  "correlación negativa moderada entre ansiedad y autoeficacia (r ≈ −.36), y positivas entre autoeficacia y bienestar (r ≈ .50) y entre autoeficacia y promedio (r ≈ .52). La app no permite correlacionar un total con su propia dimensión.",
  "«La autoeficacia académica se relacionó positivamente con el promedio, *r*(284) = .52, *p* < .001.»")
g <- paso(g, "Paso 8. Comparar (Analizar › Comparaciones y Asociaciones)",
  "compare ansiedad por sexo, horas_estudio según trabaja y promedio por carrera. En Asociaciones cruce trabaja con turno.",
  "la diferencia de ansiedad por sexo es pequeña y no significativa. Quienes trabajan estudian menos horas. La carrera muestra un efecto estadísticamente significativo pero muy pequeño, útil para discutir significación frente a relevancia. Trabaja y turno no se asocian.")
g <- paso(g, "Paso 9. Predecir (Analizar › Regresión › Lineal)",
  "regresión lineal de promedio con autoeficacia, ansiedad y horas_estudio como predictores.",
  "R² aproximado de .32. La autoeficacia predice positivamente el promedio y la ansiedad negativamente; las horas de estudio no aportan de forma clara.")
g <- paso(g, "Paso 10. Mecanismos y perfiles (Modelos avanzados › Mediación y moderación, y Perfiles)",
  "en Mediación / moderación use X = autoeficacia, M = ansiedad, Y = promedio. En Perfiles use ansiedad, autoeficacia y bienestar como indicadores, de 1 a 4 perfiles.",
  "un efecto indirecto pequeño y distinto de cero. Con datos transversales esto no demuestra causalidad. En perfiles, la base se simuló con tres grupos, pero el BIC suele preferir dos: la estadística propone soluciones y la decisión es del investigador.")

g <- titulo(g, "Base 2. Programa de tutoría", 2)
g <- parrafo(g, "Estudio ficticio. Una facultad implementó un programa de tutoría en cuatro aulas y usó otras cuatro como comparación. Se midió la autorregulación del aprendizaje y la ansiedad al inicio (Pre), a los tres meses (Post) y a los seis meses (Seguimiento). Ocho estudiantes no completaron la última medición.")
g <- parrafo(g, "Pregunta de investigación: ¿la autorregulación aumenta más en las aulas con tutoría que en las de comparación, y se mantiene a los seis meses?")
g <- paso(g, "Paso 1. Medidas repetidas (Analizar › Comparaciones › Medidas relacionadas, base 2a en formato ancho)",
  "elija comparar mediciones del mismo grupo con autorregulacion_pre, autorregulacion_post y autorregulacion_seg. Luego use el diseño mixto con grupo como variable de agrupación.",
  "la autorregulación sube en ambos grupos, más en Tutoría (de 27.9 a 34.0) que en Comparación (de 26.6 a 29.0). Las medidas repetidas excluyen a los 8 estudiantes sin seguimiento.")
g <- paso(g, "Paso 2. Modelos mixtos y longitudinal (Modelos avanzados › Longitudinal y Modelos mixtos, base 2b en formato largo)",
  "en Longitudinal use id como identificador, mes como tiempo, autorregulacion como resultado y grupo como grupo de comparación. En Mixtos añada aula como agrupación adicional.",
  "la autorregulación aumenta con el tiempo y aumenta más en Tutoría (interacción tiempo × grupo significativa). El modelo conserva a los estudiantes sin seguimiento. La asignación fue por aula y no individual, por eso conviene considerar el aula.")

g <- titulo(g, "Errores incluidos a propósito", 2)
for (x in c("Sexo codificado con números (1, 2 y 3).", "Ítems inversos sin recodificar: AE3, AE8 y AUT4.",
            "Código 99 como «no respondió» en los ítems de bienestar.", "Dos filas duplicadas.",
            "Valores extremos en edad y en horas de estudio.", "Una categoría con muy pocos casos («Prefiero no decir»).",
            "Pérdida de participantes en el seguimiento (base 2)."))
  g <- vineta(g, x)
g <- parrafo(g, "Cada error, si no se detecta, cambia los resultados. Por eso conviene que los estudiantes comparen lo que obtienen antes y después de corregirlo.")
print(g, target = file.path(dir_out, "guia_bases_ejemplo.docx"))
message("Documentos generados en ", normalizePath(dir_out))
