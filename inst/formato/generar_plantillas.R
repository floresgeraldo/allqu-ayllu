# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU · Plantilla del formato Allqu (Excel con diccionario)
# Genera:
#   plantilla_formato_allqu.xlsx : hojas «datos» y «diccionario» vacías,
#                                  con menús desplegables.
#   ejemplo_formato_allqu.xlsx   : la base de ejemplo 1 ya lista para Tariq.
# Ejecutar desde esta carpeta:  Rscript generar_plantillas.R
# ============================================================
library(openxlsx)

REPRESENTA <- c("Identificador", "Sociodemográfica", "Contexto", "Condición/intervención",
                "Temporal", "Resultado/rendimiento", "Constructo/puntaje", "Dimensión/puntaje",
                "Ítem", "Otra")
TIPO <- c("Categórica nominal", "Categórica dicotómica", "Ordinal", "Numérica discreta",
          "Numérica continua", "Fecha/tiempo", "Texto")
SINO <- c("Sí", "No")
COLS <- c("Variable", "Representa", "Tipo", "Constructo", "Dimensión", "Inverso",
          "Mínimo", "Máximo", "Etiqueta")

estilo_cab <- createStyle(textDecoration = "bold", fgFill = "#DCE8F0", border = "Bottom")

libro_base <- function(datos, dic, leeme) {
  wb <- createWorkbook()
  addWorksheet(wb, "datos")
  writeData(wb, "datos", datos, headerStyle = estilo_cab)
  freezePane(wb, "datos", firstRow = TRUE)
  addWorksheet(wb, "diccionario")
  writeData(wb, "diccionario", dic, headerStyle = estilo_cab)
  freezePane(wb, "diccionario", firstRow = TRUE)
  setColWidths(wb, "diccionario", 1:9, c(16, 24, 22, 26, 22, 9, 9, 9, 40))
  addWorksheet(wb, "Léame")
  writeData(wb, "Léame", data.frame(Instrucciones = leeme))
  setColWidths(wb, "Léame", 1, 120)
  # Listas para los menús desplegables (hoja oculta).
  addWorksheet(wb, "valores", visible = FALSE)
  writeData(wb, "valores", data.frame(Representa = REPRESENTA))
  writeData(wb, "valores", data.frame(Tipo = TIPO), startCol = 2)
  writeData(wb, "valores", data.frame(SiNo = SINO), startCol = 3)
  filas <- 2:1000
  dataValidation(wb, "diccionario", cols = 2, rows = filas, type = "list",
                 value = sprintf("'valores'!$A$2:$A$%d", length(REPRESENTA) + 1))
  dataValidation(wb, "diccionario", cols = 3, rows = filas, type = "list",
                 value = sprintf("'valores'!$B$2:$B$%d", length(TIPO) + 1))
  dataValidation(wb, "diccionario", cols = 6, rows = filas, type = "list",
                 value = "'valores'!$C$2:$C$3")
  wb
}

leeme <- c(
  "FORMATO ALLQU · cómo preparar su base para convertirla con Allqu Tariq",
  "",
  "1. En la hoja «datos» ponga su base: una fila por caso y una columna por variable. La primera fila son los nombres de las variables (sin espacios ni tildes es lo más seguro).",
  "2. En la hoja «diccionario» escriba una fila por cada variable de «datos», con el MISMO nombre en la columna Variable.",
  "3. Representa, Tipo e Inverso tienen menús desplegables: elija de la lista en lugar de escribir.",
  "4. Constructo: nombre del instrumento al que pertenece el ítem (igual en todos sus ítems). Dimensión: subescala del ítem; déjela vacía si el instrumento es unidimensional.",
  "5. Inverso = Sí solo si el ítem está redactado en sentido contrario Y en esta base todavía tiene su puntuación original (Allqu Ayllu lo recodificará). Si ya viene invertido, ponga No.",
  "6. Mínimo y Máximo: el rango de respuesta posible del ítem (por ejemplo, 1 y 5 en una escala Likert de 5 puntos).",
  "7. Etiqueta: nombre legible que aparecerá en las tablas (opcional).",
  "8. Guarde el archivo y ábralo en Allqu Ayllu › Convertir archivos › Importar. Tariq detecta la hoja «diccionario» automáticamente y avisa si algún valor no se reconoce.",
  "",
  "Use solo datos anonimizados: sin nombres, documentos de identidad, correos ni direcciones.",
  "Más detalles: FORMATO_ALLQU.md, en la carpeta inst/formato de Allqu Ayllu."
)

# ---- Plantilla vacía con tres filas de muestra ----
datos_plantilla <- data.frame(id = c("C001", "C002"), sexo = c("Mujer", "Hombre"),
                              item1 = c(4, 2), item2 = c(1, 5), nota = c(15, 12))
dic_plantilla <- data.frame(
  Variable   = c("id", "sexo", "item1", "item2", "nota"),
  Representa = c("Identificador", "Sociodemográfica", "Ítem", "Ítem", "Resultado/rendimiento"),
  Tipo       = c("Texto", "Categórica nominal", "Ordinal", "Ordinal", "Numérica continua"),
  Constructo = c("", "", "Nombre del instrumento", "Nombre del instrumento", ""),
  `Dimensión`= c("", "", "Dimensión A", "Dimensión A", ""),
  Inverso    = c("", "", "No", "Sí", ""),
  `Mínimo`   = c(NA, NA, 1, 1, NA),
  `Máximo`   = c(NA, NA, 5, 5, NA),
  Etiqueta   = c("Código", "Sexo", "Ítem 1", "Ítem 2", "Nota final"),
  check.names = FALSE, stringsAsFactors = FALSE)
saveWorkbook(libro_base(datos_plantilla, dic_plantilla, leeme), "plantilla_formato_allqu.xlsx", overwrite = TRUE)

# ---- Ejemplo completo: base 1 de los ejemplos ----
b1 <- read.csv("../ejemplos/ejemplo1_encuesta_universitarios.csv", check.names = FALSE, stringsAsFactors = FALSE)
items <- function(pref, n, con, dims, inv, mn, mx) {
  data.frame(Variable = paste0(pref, seq_len(n)), Representa = "Ítem", Tipo = "Ordinal",
             Constructo = con, `Dimensión` = dims, Inverso = ifelse(seq_len(n) %in% inv, "Sí", "No"),
             `Mínimo` = mn, `Máximo` = mx, Etiqueta = paste0(pref, seq_len(n)),
             check.names = FALSE, stringsAsFactors = FALSE)
}
fila <- function(v, r, t, et) data.frame(Variable = v, Representa = r, Tipo = t, Constructo = "", `Dimensión` = "",
                                         Inverso = "", `Mínimo` = NA, `Máximo` = NA, Etiqueta = et,
                                         check.names = FALSE, stringsAsFactors = FALSE)
dic1 <- rbind(
  fila("id", "Identificador", "Texto", "Código del estudiante"),
  fila("sexo", "Sociodemográfica", "Categórica nominal", "Sexo"),
  fila("edad", "Sociodemográfica", "Numérica continua", "Edad"),
  fila("ciclo", "Sociodemográfica", "Ordinal", "Ciclo académico"),
  fila("carrera", "Sociodemográfica", "Categórica nominal", "Carrera profesional"),
  fila("trabaja", "Sociodemográfica", "Categórica dicotómica", "Trabaja actualmente"),
  fila("turno", "Contexto", "Categórica nominal", "Turno de estudio"),
  items("AE", 9, "Ansiedad ante exámenes", rep(c("Cognitiva", "Fisiológica", "Evitación"), each = 3), c(3, 8), 1, 5),
  items("AUT", 6, "Autoeficacia académica", "", 4, 1, 5),
  items("BP", 8, "Bienestar psicológico", rep(c("Propósito", "Relaciones positivas"), each = 4), integer(), 1, 6),
  fila("horas_estudio", "Resultado/rendimiento", "Numérica discreta", "Horas de estudio por semana"),
  fila("promedio", "Resultado/rendimiento", "Numérica continua", "Promedio ponderado")
)
stopifnot(setequal(dic1$Variable, names(b1)))
dic1 <- dic1[match(names(b1), dic1$Variable), ]
saveWorkbook(libro_base(b1, dic1, c(leeme[1], "", "Ejemplo resuelto: base 1 de las bases de ejemplo de Allqu Ayllu (datos simulados).",
                                    "Observe cómo se completa el diccionario. Nota: en BP el código 99 significa «no respondió»; márquelo como dato perdido en Preparar datos.")),
             "ejemplo_formato_allqu.xlsx", overwrite = TRUE)
message("Plantillas generadas en ", normalizePath("."))
