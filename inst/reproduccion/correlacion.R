# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Preparar R. En una computadora nueva ejecute primero instalar.R.
# Si falta un paquete, la consola le indicará cuál antes de iniciar el análisis.
paquetes <- c("ggplot2", "psych", "officer", "flextable", "ragg", "fontLiberation", "systemfonts")
faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) stop("Ejecute instalar.R. Faltan: ", paste(faltantes, collapse = ", "))
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/supuestos.R", local = TRUE)
source("funciones/version.R", local = TRUE)
library(ggplot2)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/salidas_correlacion.R", local = TRUE)
referencia <- readRDS("referencia.rds")
configuracion <- referencia$configuracion

# 2. Cargar los datos con el lector de Allqucha cuando se incluye el archivo original.
# En proyectos sin un original verificable, la consola informa desde qué base parte.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita las decisiones registradas y conserve los casos completos.
source("funciones/preparacion_reproducible.R", local = TRUE)
preparados <- allqu_leer_proyecto_r(referencia)
datos <- preparados[configuracion$variables]
datos[] <- lapply(datos, function(columna) {
  if (inherits(columna, "haven_labelled")) as.numeric(columna) else columna
})
datos <- datos[complete.cases(datos), , drop = FALSE]
message("Casos completos: ", nrow(datos), " de ", nrow(preparados))

# 4. Revisar la media, la desviación estándar y el rango de las puntuaciones.
print(psych::describe(datos)[, c("n", "mean", "sd", "min", "max")])

# 5. Revisar la forma de cada distribución. Se conserva el método elegido en Allqu.
# La normalidad por sí sola no decide entre Pearson y Spearman.
normas <- lapply(datos, normalidad_simple)
print(normas)
message("Método elegido en Allqu: ", configuracion$metodo)

# 6. Calcular las correlaciones y sus valores p con los mismos casos completos.
coeficientes <- stats::cor(datos, method = configuracion$metodo)
valores_p <- matrix(0, ncol(datos), ncol(datos), dimnames = dimnames(coeficientes))
for (i in seq_len(ncol(datos) - 1L)) {
  for (j in seq.int(i + 1L, ncol(datos))) {
    prueba <- stats::cor.test(datos[[i]], datos[[j]], method = configuracion$metodo, exact = FALSE)
    valores_p[i, j] <- valores_p[j, i] <- prueba$p.value
    if (identical(configuracion$modo, "dos")) print(prueba)
  }
}
if (!identical(configuracion$modo, "dos")) {
  print(coeficientes)
  print(valores_p)
}

# 7. Comparar todos los números con los que se guardaron al descargar el proyecto.
comprobar <- function(esperado, observado, nombre) {
  if (isTRUE(all.equal(esperado, observado, tolerance = 1e-10))) return(invisible())
  message("Diferencia en ", nombre, " (R menos Allqu):")
  print(observado - esperado)
  stop("La réplica difiere. Revise los pasos indicados en LEEME.txt.")
}
comprobar(referencia$estadisticos[["n"]], nrow(datos), "casos completos")
comprobar(referencia$coeficientes, coeficientes, "coeficientes")
comprobar(referencia$valores_p, valores_p, "valores p")
allqu_verificar_replica(referencia$normas, normas)

# 8. Crear el documento Word y la figura con los mismos formatos de Allqu.
r <- c(configuracion, list(datos = datos, n = nrow(datos), matriz = coeficientes, pmat = valores_p, normas = normas))
dir.create("resultados", showWarnings = FALSE)
allqu_word_correlaciones("resultados/tabla.docx", allqu_tablas_correlaciones(r), r$metodo)
figura <- allqu_figura_correlaciones(r, referencia$ecuacion)
if (!is.null(figura)) {
  allqu_png_correlaciones("resultados/figura.png", figura)
  message("Abra resultados/tabla.docx y resultados/figura.png.")
} else {
  message("Abra resultados/tabla.docx. La configuración elegida no produce un mapa de correlaciones.")
}

allqu_word_supuestos_correlacion("resultados/diagnostico.docx", r, referencia$incluir_graficos)
