# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. En una instalación nueva, ejecute instalar.R antes de comenzar.
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/asociacion_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Abra el archivo con el lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita las decisiones de preparación en el mismo orden.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4. Revise las frecuencias observadas y los casos válidos de ambas variables.
cfg <- referencia$configuracion
print(table(datos[[cfg$filas]], datos[[cfg$columnas]], useNA = "ifany"))

# 5. Revise los recuentos esperados. Si más del 20 % son menores que cinco,
# o hay alguno menor que uno, Allqu intenta Fisher.
# En tablas de más de cuatro celdas, Fisher usa 20 000 réplicas y una semilla fija.
message("Semilla de Fisher Monte Carlo: ", cfg$semilla)

# 6. Calcule la prueba y V de Cramér con los mismos casos completos.
r <- allqu_calcular_asociacion(datos, cfg)
print(r$chi$expected)
print(allqu_prueba_asociacion(r))
message("V de Cramér: ", r$v)

# 7. Compare la tabla, los residuos, las pruebas y el tamaño del efecto.
allqu_verificar_replica(referencia$estadisticos, allqu_referencia_asociacion(r))

# 8. Guarde el Word y el mosaico con los mismos generadores de la app.
dir.create("resultados", showWarnings = FALSE)
allqu_word_asociacion("resultados/tabla.docx", r)
allqu_png_asociacion("resultados/mosaico.png", r)
