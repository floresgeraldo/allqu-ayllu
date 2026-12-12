# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# v1.2.0 · Menú lateral único de la suite.
# Reúne en un solo lugar los programas (nivel 1), sus pantallas (nivel 2) y,
# cuando existen, las variantes de cada pantalla (nivel 3). Las pestañas
# originales siguen en la página para Shiny/Bootstrap, pero quedan ocultas:
# el menú solo las activa (www/menu_lateral.js).

suite_menu_spec <- list(
  list(id = "allqucha", grupo = "Preparar datos", programa = "Allqucha", items = list(
    list("Datos", "Cargar y limpiar la base"),
    list("Variables", "Variables"),
    list("Instrumentos", "Instrumentos y puntajes"),
    list("Casos atípicos", "Casos atípicos"),
    list("Preparar para R", "Preparar para R"),
    list("Continuar", "Siguiente paso")
  )),
  list(id = "allqu", grupo = "Analizar", programa = "Allqu", items = list(
    list("como_usar", "Cómo usar"),
    list("descriptivos", "Descriptivos"),
    list("tablas_tesis", "Tablas para la tesis", hijos = list(
      list("muestra", "Características de la muestra"), list("varias", "Varias variables con α y ω"))),
    list("normalidad", "Supuestos"),
    list("correlaciones", "Relaciones", hijos = list(
      list("dos", "Dos variables"), list("matriz", "Matriz múltiple"), list("estructurada", "Por constructos"))),
    list("comparaciones", "Comparaciones", hijos = list(
      list("independientes", "Grupos independientes"), list("relacionadas", "Medidas relacionadas"),
      list("mixto", "Relacionadas por grupos"))),
    list("asociaciones", "Asociaciones"),
    list("regresion", "Regresión", hijos = list(
      list("lineal", "Lineal"), list("logistica", "Logística binaria"),
      list("ordinal", "Ordinal"), list("multinomial", "Multinomial")))
  )),
  list(id = "hatun", grupo = "Modelos avanzados", programa = "Hatun Allqu", items = list(
    list("como_usar", "Cómo usar"),
    list("conocer", "Datos"),
    list("comprender", "Orientación"),
    list("mixtos", "Modelos mixtos"),
    list("perfiles", "Perfiles"),
    list("mecanismos", "Mediación y moderación", hijos = list(
      list("mediacion", "Mediación"), list("moderacion", "Moderación"))),
    list("longitudinal", "Longitudinal")
  )),
  list(id = "yupaq", grupo = "Evaluar instrumentos", programa = "Yupaq Allqu", items = list(
    list("como_usar", "Cómo usar"),
    list("antecedentes", "Antecedentes"),
    list("diagnostico_previo", "Diagnóstico"),
    list("estudio_actual", "Estudio actual"),
    list("estructura", "Estructura", hijos = list(
      list("AFE", "Exploratorio (AFE)"), list("AFC", "Confirmatorio (AFC)"))),
    list("confiabilidad", "Confiabilidad"),
    list("validez_cd", "Convergente y discriminante"),
    list("invariancia", "Invariancia"),
    list("integracion", "Integración"),
    list("ficha", "Ficha")
  )),
  list(id = "tariq", grupo = "Convertir archivos", programa = "Allqu Tariq", items = list(
    list("importar", "Importar"),
    list("revisar", "Revisar"),
    list("crear", "Crear proyecto"),
    list("exportar", "Exportar"),
    list("formatos", "Formatos admitidos")
  )),
  list(id = "ayuda", grupo = "Ayuda", programa = NULL, items = list(
    list("guia", "Guía de usuario", nivel1 = TRUE),
    list("casos", "Casos paso a paso", nivel1 = TRUE),
    list("acerca", "Acerca de", nivel1 = TRUE)
  ))
)

suite_menu_lateral_ui <- function(spec = suite_menu_spec) {
  enlace <- function(ruta, texto, clase) {
    tags$a(href = "#", class = clase, `data-ruta` = ruta, texto)
  }
  grupos <- lapply(spec, function(g) {
    items <- lapply(g$items, function(it) {
      ruta <- if (isTRUE(it$nivel1)) it[[1]] else paste(g$id, it[[1]], sep = "|")
      hijos <- it$hijos
      tags$li(
        class = "suite-menu-item",
        enlace(ruta, it[[2]], "suite-menu-link"),
        if (length(hijos)) tags$ul(
          class = "suite-menu-hijos",
          lapply(hijos, function(h) tags$li(enlace(paste(ruta, h[[1]], sep = "|"), h[[2]], "suite-menu-link suite-menu-hijo")))
        )
      )
    })
    tags$li(
      class = "suite-menu-grupo", `data-grupo` = g$id,
      tags$button(type = "button", class = "suite-menu-grupo-titulo",
                  tags$img(src = paste0("perritos/", g$id, ".png"), class = "suite-menu-perrito", alt = ""),
                  tags$span(class = "suite-menu-grupo-nombre", g$grupo),
                  if (!is.null(g$programa)) tags$span(class = "suite-menu-grupo-programa", g$programa)),
      tags$ul(class = "suite-menu-items", items)
    )
  })
  tagList(
    tags$nav(
      class = "suite-menu-lateral", `aria-label` = "Menú principal",
      tags$ul(class = "suite-menu-grupos", grupos),
      tags$p(class = "suite-menu-autoria",
             "Código y documentos: ChatGPT y Claude.", tags$br(), "Dirección: Geraldo César Flores Suárez.")
    ),
    tags$button(type = "button", class = "suite-menu-toggle", `aria-label` = "Mostrar u ocultar el menú",
                title = "Mostrar u ocultar el menú", HTML("&#9776;"))
  )
}
