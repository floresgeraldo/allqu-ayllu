# Bases de ejemplo de Allqu Ayllu

Datos **simulados** para aprender y enseñar. No corresponden a personas reales.
Las bases, el libro de códigos y la guía fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo la dirección y revisión de Geraldo César Flores Suárez.
Se cargan desde el menú Preparar datos › Cargar y limpiar la base › «¿Quiere practicar? Use una base de ejemplo».
`generar_bases.R` las regenera exactamente (semilla 20261211).
El libro de códigos completo (con el texto de cada ítem) y la guía explicativa están en
`libro_de_codigos_bases_ejemplo.xlsx/.docx` y `guia_bases_ejemplo.docx` (se regeneran con `generar_documentos.R`).

## Base 1 · Encuesta a universitarios (`ejemplo1_encuesta_universitarios`)
302 filas (300 estudiantes + 2 duplicados por doble envío). Diseño transversal.

| Variable | Contenido |
| --- | --- |
| id | Código del estudiante (E001…) |
| sexo | 1 = Mujer, 2 = Hombre, 3 = Prefiero no decir (código numérico: caracterizar como categórica) |
| edad | Años (17–35; dos valores extremos: 58 y 61) |
| ciclo | Ciclo académico 1–10 (ordinal) |
| carrera | Psicología, Educación, Ingeniería, Administración |
| trabaja | Sí / No |
| turno | Mañana / Tarde / Noche |
| AE1–AE9 | Ansiedad ante exámenes, 1 = Nunca … 5 = Siempre. Dimensiones: Cognitiva (AE1–AE3), Fisiológica (AE4–AE6), Evitación (AE7–AE9). **AE3 y AE8 son inversos.** |
| AUT1–AUT6 | Autoeficacia académica, 1–5, unidimensional. **AUT4 es inverso.** |
| BP1–BP8 | Bienestar psicológico, 1 = Totalmente en desacuerdo … 6 = Totalmente de acuerdo. Propósito (BP1–BP4), Relaciones positivas (BP5–BP8). **99 = no respondió.** |
| horas_estudio | Horas de estudio por semana (un valor de 80, probable error de digitación) |
| promedio | Promedio ponderado, escala vigesimal 0–20 (14 casos sin dato) |

## Base 2 · Programa de tutoría (`ejemplo2_tutoria_ancho` y `ejemplo2_tutoria_largo`)
120 estudiantes en 8 aulas. Las aulas 1–4 recibieron tutoría; las aulas 5–8 son el grupo de comparación.
Tres mediciones: Pre (mes 0), Post (mes 3) y Seguimiento (mes 6). Ocho estudiantes no tienen seguimiento.

| Variable | Contenido |
| --- | --- |
| id, aula, grupo, sexo, edad | Identificación y características |
| autorregulacion_pre / _post / _seg | Autorregulación del aprendizaje (10–50) |
| ansiedad_pre / _post / _seg | Ansiedad (6–30) |
| momento, mes | Solo en formato largo: momento de medición y meses transcurridos |
| autorregulacion, ansiedad | Solo en formato largo: puntaje en ese momento |

Use el formato **ancho** para comparaciones de medidas repetidas y diseño mixto en Allqu.
Use el formato **largo** para modelos mixtos y análisis longitudinal en Hatun.
