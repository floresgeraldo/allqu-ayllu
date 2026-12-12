# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Prepare R. Si es su primera vez, abra instalar.R y pulse Source.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/descriptivos_reproducibles.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Abra el archivo original con el mismo lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita las decisiones registradas, en el mismo orden que en la app.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4 y 5. Revise los casos y el tipo elegido. Una descripción no aplica una prueba inferencial.
configuracion <- referencia$configuracion
message("Filas disponibles: ", nrow(datos), ". Variable: ", configuracion$nombre)
message(if (configuracion$cuantitativa) "Se calcularán medias, dispersión y cuartiles."
        else "Se calcularán frecuencias y porcentajes.")

# 6. Calcule la descripción y muestre los resultados que puede comparar con la app.
r <- allqu_calcular_descriptivos(datos, configuracion)
obtenido <- allqu_referencia_descriptivos(r)
print(obtenido)

# 7. Compruebe tanto los recuentos como los estadísticos y las tablas por grupo.
allqu_verificar_replica(referencia$estadisticos, obtenido)

# 8. Genere el Word y las figuras con las mismas funciones de Allqu.
dir.create("resultados", showWarnings = FALSE)
allqu_word_descriptivos("resultados/tabla.docx", r)
allqu_guardar_png_r("resultados/distribucion.png", allqu_grafico_descriptivos(r), 10, 6.2)
if (identical(r$tipo, "cuantitativa")) {
  allqu_guardar_png_r("resultados/caja.png", allqu_caja_descriptivos(r), 8, 6.2)
}
message("Abra la tabla y las figuras en la carpeta resultados.")
