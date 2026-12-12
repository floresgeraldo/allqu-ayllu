# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU · Bases de ejemplo para la enseñanza
# Datos SIMULADOS. No corresponden a personas reales.
# Este guion regenera exactamente las bases distribuidas:
#   Rscript inst/ejemplos/generar_bases.R
# Requiere: writexl (solo para regenerar; la app no lo necesita).
# ============================================================
set.seed(20261211)
dir_out <- if (dir.exists("inst/ejemplos")) "inst/ejemplos" else "."

likert <- function(latente, cortes) {
  # Discretiza una puntuación continua en categorías 1..k.
  as.integer(cut(latente, c(-Inf, cortes, Inf), labels = FALSE))
}
item <- function(factor, carga, cortes, inverso = FALSE) {
  z <- carga * factor + sqrt(1 - carga^2) * rnorm(length(factor))
  x <- likert(z, cortes)
  if (inverso) x <- (length(cortes) + 2L) - x
  x
}
mvn <- function(n, R) matrix(rnorm(n * ncol(R)), n) %*% chol(R)

# ------------------------------------------------------------
# BASE 1 · Encuesta transversal a universitarios (n = 300)
# Ansiedad ante exámenes (3 dimensiones), autoeficacia académica,
# bienestar psicológico (2 dimensiones) y rendimiento.
# ------------------------------------------------------------
n <- 300
perfil <- sample(1:3, n, TRUE, prob = c(.50, .30, .20))  # adaptado, ansioso, desmotivado
centro <- rbind(c(-0.4,  0.5,  0.5),   # ansiedad, autoeficacia, bienestar
                c( 1.0, -0.3, -0.2),
                c( 0.2, -1.0, -1.0))
R <- matrix(c(1, -.25, -.15,
              -.25, 1, .35,
              -.15, .35, 1), 3)
lat <- centro[perfil, ] + 0.75 * mvn(n, R)
sexo <- sample(c(1, 2, 3), n, TRUE, prob = c(.57, .40, .03))
ans <- lat[, 1] + ifelse(sexo == 1, .25, 0)
aut <- lat[, 2]; bie <- lat[, 3]
d_cog <- .85 * ans + sqrt(1 - .85^2) * rnorm(n)
d_fis <- .75 * ans + sqrt(1 - .75^2) * rnorm(n)
d_evi <- .65 * ans + sqrt(1 - .65^2) * rnorm(n)
d_pro <- .85 * bie + sqrt(1 - .85^2) * rnorm(n)
d_rel <- .75 * bie + sqrt(1 - .75^2) * rnorm(n)
c5 <- c(-1.3, -.4, .4, 1.3); c6 <- c(-1.6, -.8, 0, .8, 1.6)

b1 <- data.frame(
  id = sprintf("E%03d", seq_len(n)),
  sexo = sexo,
  edad = pmin(35, pmax(17, round(17 + rgamma(n, 2.2, .55)))),
  ciclo = sample(1:10, n, TRUE, prob = c(.14,.13,.12,.11,.10,.10,.09,.08,.07,.06)),
  carrera = sample(c("Psicología", "Educación", "Ingeniería", "Administración"), n, TRUE, prob = c(.35,.25,.22,.18)),
  trabaja = sample(c("Sí", "No"), n, TRUE, prob = c(.38, .62)),
  turno = sample(c("Mañana", "Tarde", "Noche"), n, TRUE, prob = c(.5, .3, .2)),
  stringsAsFactors = FALSE
)
# Ansiedad ante exámenes: 9 ítems (1 = Nunca ... 5 = Siempre); AE3 y AE8 están redactados en sentido inverso.
for (k in 1:3) b1[[paste0("AE", k)]] <- item(d_cog, .78, c5, inverso = k == 3)
for (k in 4:6) b1[[paste0("AE", k)]] <- item(d_fis, .74, c5)
for (k in 7:9) b1[[paste0("AE", k)]] <- item(d_evi, .70, c5, inverso = k == 8)
# Autoeficacia académica: 6 ítems (1 a 5); AUT4 inverso.
for (k in 1:6) b1[[paste0("AUT", k)]] <- item(aut, .76, c5, inverso = k == 4)
# Bienestar psicológico: 8 ítems (1 = Totalmente en desacuerdo ... 6 = Totalmente de acuerdo).
for (k in 1:4) b1[[paste0("BP", k)]] <- item(d_pro, .77, c6)
for (k in 5:8) b1[[paste0("BP", k)]] <- item(d_rel, .72, c6)
b1$horas_estudio <- pmax(1, round(10 + 2.5 * aut + ifelse(b1$trabaja == "Sí", -3, 0) + rnorm(n, 0, 3.5)))
b1$promedio <- round(pmin(20, pmax(6, 13.6 + .55 * aut - .45 * ans + .08 * (b1$horas_estudio - 10) + rnorm(n, 0, 1.3))), 2)

# Problemas reales para practicar la preparación de datos:
items <- grep("^(AE|AUT|BP)", names(b1), value = TRUE)
for (v in items) b1[[v]][sample(n, 4)] <- NA          # ~1.3 % de omisiones por ítem
for (v in grep("^BP", names(b1), value = TRUE)) b1[[v]][is.na(b1[[v]])] <- 99  # en Bienestar, 99 = no respondió
b1$promedio[sample(n, 14)] <- NA                       # promedio no reportado
b1$edad[c(41, 187)] <- c(58, 61)                       # edades atípicas (posibles, pero extremas)
b1$horas_estudio[233] <- 80                            # valor atípico plausible de error de digitación
b1 <- rbind(b1, b1[c(12, 150), ])                      # dos filas duplicadas por doble envío
rownames(b1) <- NULL

# ------------------------------------------------------------
# BASE 2 · Programa de tutoría con tres mediciones (120 estudiantes, 8 aulas)
# Autorregulación del aprendizaje (puntaje 10-50) y ansiedad (puntaje 6-30).
# Las aulas 1-4 reciben tutoría; las aulas 5-8 son el grupo de comparación.
# ------------------------------------------------------------
na <- 8; por_aula <- 15; m <- na * por_aula
aula <- rep(sprintf("Aula %d", 1:na), each = por_aula)
grupo <- ifelse(as.integer(sub("Aula ", "", aula)) <= 4, "Tutoría", "Comparación")
efecto_aula <- rnorm(na, 0, 2)[as.integer(sub("Aula ", "", aula))]
base_ind <- rnorm(m, 0, 4.5)
pend_ind <- rnorm(m, 0, 1.2)
tiempo <- c(Pre = 0, Post = 1, Seguimiento = 2)
ganancia <- ifelse(grupo == "Tutoría", 4.2, 0.8)
ar <- sapply(tiempo, function(t) {
  mu <- 27 + efecto_aula + base_ind + (ganancia + pend_ind) * t - ifelse(grupo == "Tutoría" & t == 2, 1.5, 0)
  round(pmin(50, pmax(10, mu + rnorm(m, 0, 2.6))))
})
an <- sapply(tiempo, function(t) {
  mu <- 19 - .35 * (ar[, names(tiempo)[t + 1]] - 27) + rnorm(m, 0, 2.2)
  round(pmin(30, pmax(6, mu)))
})
sexo2 <- sample(c("Mujer", "Hombre"), m, TRUE, prob = c(.55, .45))
edad2 <- sample(16:21, m, TRUE, prob = c(.15, .3, .25, .15, .1, .05))
# Abandono: ~10 % sin seguimiento, algo más frecuente con autorregulación baja.
pierde <- runif(m) < plogis(-2.4 - .08 * (ar[, "Pre"] - 27))
ar[pierde, "Seguimiento"] <- NA; an[pierde, "Seguimiento"] <- NA

b2_ancho <- data.frame(
  id = sprintf("T%03d", seq_len(m)), aula = aula, grupo = grupo, sexo = sexo2, edad = edad2,
  autorregulacion_pre = ar[, "Pre"], autorregulacion_post = ar[, "Post"], autorregulacion_seg = ar[, "Seguimiento"],
  ansiedad_pre = an[, "Pre"], ansiedad_post = an[, "Post"], ansiedad_seg = an[, "Seguimiento"],
  stringsAsFactors = FALSE
)
b2_largo <- do.call(rbind, lapply(seq_along(tiempo), function(k) data.frame(
  id = b2_ancho$id, aula = b2_ancho$aula, grupo = b2_ancho$grupo, sexo = b2_ancho$sexo, edad = b2_ancho$edad,
  momento = names(tiempo)[k], mes = c(0, 3, 6)[k],
  autorregulacion = ar[, k], ansiedad = an[, k], stringsAsFactors = FALSE)))
b2_largo <- b2_largo[order(b2_largo$id, b2_largo$mes), ]
b2_largo <- b2_largo[!is.na(b2_largo$autorregulacion), ]
rownames(b2_largo) <- NULL

writexl::write_xlsx(b1, file.path(dir_out, "ejemplo1_encuesta_universitarios.xlsx"))
writexl::write_xlsx(b2_ancho, file.path(dir_out, "ejemplo2_tutoria_ancho.xlsx"))
writexl::write_xlsx(b2_largo, file.path(dir_out, "ejemplo2_tutoria_largo.xlsx"))
utils::write.csv(b1, file.path(dir_out, "ejemplo1_encuesta_universitarios.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
utils::write.csv(b2_ancho, file.path(dir_out, "ejemplo2_tutoria_ancho.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
utils::write.csv(b2_largo, file.path(dir_out, "ejemplo2_tutoria_largo.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
message("Bases de ejemplo generadas en ", normalizePath(dir_out))
