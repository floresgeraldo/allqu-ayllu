# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU v1.2.0
# 1. Allqucha · 2. Allqu · 3. Hatun Allqu · 4. Yupaq Allqu
# ============================================================

library(shiny)
library(bslib)
library(htmltools)


# v1.0.0. portabilidad UTF-8.
# Los nombres internos nuevos son ASCII; se conserva una comprobación explícita
# porque las etiquetas visibles contienen español.
if (!grepl("UTF-8|utf8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE)) {
  candidatos_utf8 <- c("C.UTF-8", "en_US.UTF-8", "es_PE.UTF-8")
  for (loc in candidatos_utf8) {
    ok <- tryCatch(!is.na(Sys.setlocale("LC_CTYPE", loc)), warning=function(w) FALSE, error=function(e) FALSE)
    if (isTRUE(ok)) break
  }
}

# v1.2.0: los archivos de la suite están en UTF-8; se leen siempre así,
# aunque la configuración regional de la computadora sea otra.
options(encoding = "UTF-8")

options(shiny.maxRequestSize = 100 * 1024^2)

# v1.2.0: todas las tablas interactivas en español.
options(DT.options = list(language = list(
  search = "Buscar:", lengthMenu = "Mostrar _MENU_ filas",
  info = "Filas _START_ a _END_ de _TOTAL_", infoEmpty = "Sin filas para mostrar",
  infoFiltered = "(filtrado de _MAX_ filas)", zeroRecords = "No se encontraron coincidencias",
  emptyTable = "No hay datos en la tabla", loadingRecords = "Cargando…", processing = "Procesando…",
  paginate = list(first = "Primera", last = "Última", `next` = "Siguiente", previous = "Anterior")
)))
options(allqu.integrated = TRUE, allqu.lock_proyecto_r = normalizePath("renv.lock", mustWork = FALSE))

`%||%` <- function(x, y) if (is.null(x)) y else x

# v1.2.0: antes Shiny cargaba R/ automáticamente, antes de fijar UTF-8.
# Ahora se cargan aquí, en el mismo orden y entorno, ya con UTF-8 activo.
for (archivo_r in sort(list.files("R", pattern = "[.][Rr]$", full.names = TRUE))) {
  if (!startsWith(basename(archivo_r), "_")) sys.source(archivo_r, envir = globalenv(), keep.source = FALSE)
}
rm(archivo_r)

source("R/version.R", local = TRUE)
source("R/guia_suite.R", local = TRUE)
source("R/contrato_allqu_ayllu.R", local = TRUE)
source("R/puente_r.R", local = TRUE)
source("R/referencias_metodologicas.R", local = TRUE)
source("R/mod_acerca_suite.R", local = TRUE)
source("R/menu_lateral.R", local = TRUE)


# ------------------------------------------------------------
# Carga aislada de cada aplicación original.
# Los servidores se conservan; la suite añade un espacio de
# nombres a sus interfaces para evitar colisiones de IDs.
# ------------------------------------------------------------
# En la suite NO se anidan page_sidebar() de bslib. Al cargar cada
# aplicación sustituimos page_sidebar() y sidebar() por contenedores
# simples controlados por la suite.
integrated_sidebar <- function(..., id = NULL, open = NULL, width = NULL,
                               class = NULL, bg = NULL, fg = NULL) {
  ancho <- if (is.null(width)) "280px" else if (is.numeric(width)) paste0(width, "px") else as.character(width)
  div(
    id = id,
    class = paste("suite-manual-sidebar", class %||% ""),
    style = paste0("--suite-sidebar-width:", ancho, ";"),
    ...
  )
}

suite_project_strip <- function() {
  div(
    class = "suite-project-strip",
    div(
      class = "suite-project-summary",
      uiOutput("suite_project_summary_live", inline = TRUE)
    ),
    tags$button(
      type = "button",
      class = "btn btn-outline-primary suite-open-project",
      "Proyecto"
    )
  )
}


suite_active_program_strip <- function() {
  div(
    class = "suite-active-program-strip",
    div(
      class = "suite-active-program-identity",
      tags$img(src = "perritos/allqucha.png", class = "suite-top-mascot", alt = ""),
      tags$strong(class = "suite-active-program-name", "Allqucha"),
      tags$span(class = "suite-active-program-description", "Preparación de datos y construcción de variables")
    ),
    div(
      class = "suite-program-actions",
      tags$button(
        type = "button",
        class = "btn btn-outline-light btn-sm suite-open-project suite-open-project-compact",
        `aria-label` = "Abrir panel Proyecto",
        "Proyecto"
      )
    )
  )
}

integrated_project_entry <- function(programa = NULL) {
  div(
    class = "suite-project-entry suite-project-entry-compact",
    tags$p(
      class = "mb-0",
      tags$strong("Empiece aquí: "),
      "cargue una base o abra un proyecto .allqu. Solo tendrá que hacerlo una vez."
    )
  )
}

integrated_page_sidebar <- function(..., title = NULL, sidebar = NULL,
                                    theme = NULL, fillable = TRUE,
                                    fillable_mobile = FALSE,
                                    window_title = NULL, lang = NULL) {
  # En Allqu Ayllu la cabecera del programa y el estado del proyecto
  # pertenecen al shell común. Cada módulo conserva únicamente su
  # recorrido, contenido y navegación guiada.
  div(
    class = "suite-module-page",
    div(
      class = "suite-module-layout",
      sidebar,
      div(
        class = "suite-module-main",
        ...
      )
    )
  )
}

load_allqu_app <- function(path) {
  e <- new.env(parent = globalenv())

  # IMPORTANTE: cada aplicación debe conservar sus propias funciones de módulos.
  # source() usa globalenv() por defecto; al cargar varias apps eso hacía que,
  # por ejemplo, Hatun sobrescribiera mod_importar_server() de Allqu.
  # Esta envoltura obliga a que todos los source("R/...") del app original
  # se evalúen dentro del entorno aislado de ESA aplicación.
  e$source <- function(file, local = e, chdir = FALSE, ...) {
    base::source(file = file, local = local, chdir = chdir, ...)
  }

  # Estas dos funciones locales prevalecen sobre las exportadas por bslib
  # únicamente durante la carga dentro de la suite. Los apps originales
  # siguen pudiendo ejecutarse por separado con su page_sidebar nativo.
  e$page_sidebar <- integrated_page_sidebar
  e$sidebar <- integrated_sidebar

  sys.source(file.path(path, "app.R"), envir = e, chdir = TRUE)
  stopifnot(exists("legacy_ui", envir = e, inherits = FALSE),
            exists("legacy_server", envir = e, inherits = FALSE))
  list(ui = get("legacy_ui", envir = e, inherits = FALSE),
       server = get("legacy_server", envir = e, inherits = FALSE),
       env = e)
}

collect_ids <- function(x) {
  ids <- character(0)
  walk <- function(z) {
    if (inherits(z, "shiny.tag")) {
      id <- z$attribs$id
      if (!is.null(id) && nzchar(id)) ids <<- c(ids, id)
      if (length(z$children)) lapply(z$children, walk)
    } else if (inherits(z, "shiny.tag.list") || (is.list(z) && is.null(class(z)))) {
      lapply(z, walk)
    }
    invisible(NULL)
  }
  walk(x)
  unique(ids)
}

namespace_ui_tree <- function(x, module_id) {
  ids <- collect_ids(x)
  prefix <- paste0(module_id, "-")
  id_map <- setNames(ifelse(startsWith(ids, prefix), ids, paste0(prefix, ids)), ids)

  rewrite_ref <- function(value) {
    if (is.null(value) || length(value) != 1 || !is.character(value)) return(value)
    if (startsWith(value, "#")) {
      key <- substring(value, 2)
      if (key %in% names(id_map)) return(paste0("#", id_map[[key]]))
    }
    if (value %in% names(id_map)) return(id_map[[value]])
    value
  }

  rewrite_js_refs <- function(value) {
    if (is.null(value) || length(value) != 1 || !is.character(value)) return(value)
    out <- value
    # Los drawers de Allqu guardan el id objetivo dentro de onclick.
    # Reescribir solo el atributo id dejaba botones visibles que no abrían nada.
    for (key in names(id_map)) {
      out <- gsub(paste0("'", key, "'"), paste0("'", id_map[[key]], "'"), out, fixed = TRUE)
      out <- gsub(paste0('"', key, '"'), paste0('"', id_map[[key]], '"'), out, fixed = TRUE)
    }
    out
  }

  walk <- function(z) {
    if (inherits(z, "shiny.tag")) {
      if (!is.null(z$attribs$id) && z$attribs$id %in% names(id_map)) {
        z$attribs$id <- unname(id_map[[z$attribs$id]])
      }
      for (a in c("for", "aria-controls", "data-target", "data-bs-target", "data-for", "href")) {
        if (!is.null(z$attribs[[a]])) z$attribs[[a]] <- rewrite_ref(z$attribs[[a]])
      }
      if (!is.null(z$attribs[["onclick"]])) z$attribs[["onclick"]] <- rewrite_js_refs(z$attribs[["onclick"]])
      # En la suite los estilos de cada programa se cargan ya prefijados
      # por su contenedor. Se elimina el link original no acotado.
      if (identical(z$name, "link") && identical(z$attribs$href, "estilos.css")) {
        return(tagList())
      }
      # Equivale al argumento ns= de conditionalPanel().
      if (!is.null(z$attribs[["data-display-if"]])) {
        # v1.0.0: preservar el namespace interno del módulo.
        # Ej.: "correlaciones-" debe convertirse en
        # "allqu-correlaciones-", NO simplemente "allqu-".
        ns_interno <- z$attribs[["data-ns-prefix"]] %||% ""
        if (nzchar(ns_interno) && !startsWith(ns_interno, prefix)) {
          z$attribs[["data-ns-prefix"]] <- paste0(prefix, ns_interno)
        } else if (!nzchar(ns_interno)) {
          z$attribs[["data-ns-prefix"]] <- prefix
        }

        # Los pasos principales se controlan también desde la suite. Esto evita
        # que un fallo de conditionalPanel() deje todos los procesos apilados.
        cond <- z$attribs[["data-display-if"]]
        m <- regexec("^input\\.(seccion|paso)\\s*===\\s*['\"]([^'\"]+)['\"]$", cond)
        mm <- regmatches(cond, m)[[1]]
        if (length(mm) == 3) {
          z$attribs$class <- paste(z$attribs$class %||% "", "suite-route-panel")
          z$attribs[["data-suite-route-control"]] <- mm[[2]]
          z$attribs[["data-suite-route-value"]] <- mm[[3]]
          # v1.0.0: una ruta principal tiene UN solo controlador de visibilidad.
          # En la suite lo controla suite.js; dejar también conditionalPanel()
          # producía pantallas blancas cuando el input namespaced aún no había
          # sido inicializado o cuando ambos controladores discrepaban.
          z$attribs[["data-display-if"]] <- NULL
          z$attribs[["data-ns-prefix"]] <- NULL
          if ((module_id == "allqucha" && mm[[3]] == "abrir") ||
              (module_id == "allqu" && mm[[3]] == "importar") ||
              (module_id == "hatun" && mm[[3]] == "abrir") ||
              (module_id == "yupaq" && mm[[3]] == "estudio_actual")) {
            z$children <- c(list(integrated_project_entry(module_id)), z$children)
          }
        }
      }
      if (length(z$children)) z$children <- lapply(z$children, walk)
      return(z)
    }
    if (inherits(z, "shiny.tag.list")) return(tagList(lapply(z, walk)))
    if (is.list(z) && is.null(class(z))) return(lapply(z, walk))
    z
  }
  walk(x)
}

apps <- list(
  allqucha = load_allqu_app("apps/allqucha"),
  allqu    = load_allqu_app("apps/allqu"),
  hatun    = load_allqu_app("apps/hatun"),
  yupaq    = load_allqu_app("apps/yupaq")
)

tariq <- new.env(parent = environment())
tariq$raiz_proyecto_r <- normalizePath(".", mustWork = TRUE)
sys.source("apps/tariq/app.R", envir = tariq, chdir = TRUE)

ui_allqucha <- apps$allqucha$env$allqucha_ui("allqucha")
ui_allqu    <- apps$allqu$env$allqu_ui("allqu")
ui_hatun    <- apps$hatun$env$hatun_ui("hatun")
ui_yupaq    <- apps$yupaq$env$yupaq_ui("yupaq")

# v1.2.0: bienvenida con la acción arriba. Las tres rutas de entrada son
# botones visibles en la primera pantalla; la lectura formativa queda en
# desplegables para quien quiera profundizar.
welcome_screen <- div(
  class = "suite-welcome-screen",
  div(
    class = "suite-welcome-page",
    div(
      class = "suite-welcome-hero",
      tags$img(src = "allqu-ayllu-mascotas.png", class = "suite-welcome-mascot",
               alt = "Allqu Ayllu, los perros estadísticos"),
      div(
        class = "suite-welcome-hero-text",
        h1(class = "suite-welcome-title", "Allqu Ayllu"),
        p(class = "suite-welcome-lead",
          "Analice los datos de su investigación paso a paso, entienda cada resultado y llévelo a R cuando esté listo."),
        span(class = "suite-welcome-version", paste0("Versión ", ALLQU_AYLLU_VERSION, " · beta"))
      )
    ),
    div(
      class = "suite-start-guide",
      h2(class = "suite-start-title", "¿Cómo desea comenzar?"),
      div(
        class = "suite-start-grid",
        div(class = "suite-start-option suite-start-main",
            h4("Tengo una base de datos"),
            p("Excel, CSV, SPSS o Stata. La cargará en Allqucha para revisarla y prepararla."),
            actionButton("suite_empezar_base", "Cargar mi base de datos", class = "btn btn-primary w-100")),
        div(class = "suite-start-option",
            h4("Ya tengo un proyecto Allqu"),
            p("Retome un trabajo guardado antes como archivo .allqu."),
            actionButton("suite_empezar_proyecto", "Abrir mi proyecto", class = "btn btn-outline-primary w-100")),
        div(class = "suite-start-option",
            h4("Necesito convertir otro formato"),
            p("Convierta archivos de datos en proyectos Allqu, o al revés."),
            actionButton("suite_abrir_tariq", "Abrir Allqu Tariq", class = "btn btn-outline-primary w-100"))
      ),
      div(class = "suite-start-secondary",
          actionLink("suite_aceptar_bienvenida", "Prefiero explorar los programas sin cargar datos"))
    ),
    div(
      class = "suite-save-note",
      strong("Antes de empezar: guarde su proyecto de vez en cuando."),
      p("Al cerrar la pestaña, el trabajo en memoria se pierde. Desde el botón Proyecto puede descargar un archivo .allqu y retomarlo otro día."),
      div(class = "suite-security-warning",
        strong("Sus datos no salen de su computadora. "),
        span("Aun así, trabaje con datos anonimizados, sin nombres ni documentos de identidad.")
      )
    ),
    tags$details(
      class = "suite-welcome-more",
      tags$summary("Conozca los cuatro programas"),
      div(
        class = "suite-welcome-grid",
        div(class = "suite-program-card", div(class = "suite-program-number", "1 · ALLQUCHA"), h4("Preparar los datos"), p("Revise la base, caracterice variables, prepare datos, construya puntajes y compruebe la confiabilidad cuando corresponda.")),
        div(class = "suite-program-card", div(class = "suite-program-number", "2 · ALLQU"), h4("Analizar los datos"), p("Realice análisis estadísticos habituales, comprenda sus supuestos y condiciones, interprete los resultados y prepárese para reproducirlos en R.")),
        div(class = "suite-program-card", div(class = "suite-program-number", "3 · HATUN ALLQU"), h4("Realizar análisis avanzados"), p("Trabaje con modelos mixtos, perfiles, mediación o moderación y trayectorias longitudinales, haciendo visible su especificación en R.")),
        div(class = "suite-program-card", div(class = "suite-program-number", "4 · YUPAQ ALLQU"), h4("Examinar evidencias psicométricas"), p("Explore evidencias psicométricas comprendiendo qué aporta cada indicador y cómo reproducir el procedimiento en R."))
      )
    ),
    tags$details(
      class = "suite-welcome-more",
      tags$summary("Qué es Allqu Ayllu y para quién está pensado"),
      div(class="suite-bridge-note", p("Allqu Ayllu está concebido como un entorno de formación y análisis guiado que busca desarrollar progresivamente la comprensión y el criterio estadísticos. La suite acompaña al usuario en la formulación de decisiones analíticas, la evaluación de sus supuestos y condiciones, la interpretación crítica de los resultados y el reconocimiento de los límites de sus conclusiones. Cuando resulte pertinente, facilita además la reproducción de los análisis y la continuidad del trabajo directamente en R."), p("Para trabajos destinados a la comunicación académica formal, se recomienda reproducir los análisis finales directamente en R y conservar el código y los datos analíticos correspondientes. Allqu Ayllu facilita y acompaña esa transición.")),
      div(class = "suite-audience-note",
        p("Allqu Ayllu está orientado principalmente a docentes, investigadores, tesistas y profesionales de la educación y la psicología."),
        p("Puede ser útil en otros campos, pero no busca sustituir herramientas especializadas cuando una disciplina requiere procedimientos analíticos específicos."),
        p("Durante la sesión puede pasar libremente de un programa a otro sin volver a cargar los datos. Todo se ejecuta en su computadora.")
      )
    )
  )
)

project_drawer <- div(
  id = "suite-project-drawer",
  class = "suite-project-drawer",
  div(
    class = "suite-project-drawer-header",
    div(
      tags$small("ALLQU AYLLU"),
      tags$h3("Proyecto")
    ),
    tags$button(type = "button", class = "suite-close-project", `aria-label` = "Cerrar Proyecto", "×")
  ),
  div(
    class = "suite-project-drawer-body",
    div(
      class = "suite-project-section",
      tags$h5("Nombre del proyecto"),
      textInput("suite_nombre_proyecto", NULL, value = "Proyecto sin nombre", placeholder = "Nombre del proyecto"),
      tags$p(class = "suite-help", "El nombre se conserva dentro del archivo .allqu.")
    ),
    div(
      class = "suite-project-section",
      tags$h5("Bases del proyecto"),
      tags$p(class = "suite-help", "La base se carga una sola vez desde Allqucha. Aquí puede revisar la fuente, la base preparada y las bases derivadas que genere Hatun."),
      uiOutput("suite_bases_proyecto_ui"),
      actionButton("suite_usar_base_seleccionada", "Usar como base activa", class = "btn btn-outline-primary w-100 suite-project-action"),
      downloadButton("suite_exportar_base_activa", "Exportar base activa (.csv)", class = "btn btn-outline-secondary w-100 suite-project-action")
    ),
    div(
      class = "suite-project-section",
      tags$h5("Reproducción de la sesión"),
      uiOutput("suite_replica_sesion_ui")
    ),
    div(
      class = "suite-project-section",
      tags$h5("Conservar o recuperar el proyecto"),
      passwordInput("suite_clave_guardar", "Contraseña de protección (opcional)", placeholder = "Déjela vacía para guardar sin contraseña"),
      passwordInput("suite_clave_guardar_confirmar", "Repita la contraseña", placeholder = "Solo si utiliza contraseña"),
      tags$p(class = "suite-help", "Si escribe una contraseña, el proyecto se guarda cifrado y protegido con ella. Si la deja vacía, se guarda sin cifrado de archivo. Allqu Ayllu no conserva ni recupera contraseñas."),
      downloadButton("suite_guardar_proyecto", "Guardar proyecto Allqu (.allqu)", class = "btn btn-primary w-100 suite-project-action"),
      fileInput(
        "suite_abrir", NULL,
        accept = c(".allqu", ".rds"),
        buttonLabel = "Abrir proyecto Allqu",
        placeholder = "Ningún proyecto seleccionado"
      ),
      uiOutput("suite_estado_proyecto_panel")
    ),
    div(
      class = "suite-project-explanation",
      tags$strong("Un proyecto para toda la familia."),
      tags$p("Allqucha carga y prepara la base una sola vez. Proyecto conserva la fuente, la versión preparada y las bases derivadas que decida guardar."),
      tags$p("Guarde el proyecto .allqu para conservar la base activa y el estado de trabajo y retomarlo otro día. Para bases sensibles, protéjalo con contraseña."),
      div(class = "suite-risk-box",
        tags$strong("Riesgos y uso responsable"),
        tags$ul(
          tags$li("Allqu Ayllu se ejecuta en su computadora: los datos no se envían a ningún servidor."),
          tags$li("Aun así, use datos anonimizados: un archivo puede copiarse o compartirse por error."),
          tags$li("Un proyecto protegido con contraseña cifra el archivo descargado; no protege una computadora comprometida ni una contraseña débil."),
          tags$li("Los proyectos antiguos sin cifrar siguen siendo compatibles, pero deben tratarse como archivos sensibles."),
          tags$li("Para información sensible, prefiera la ejecución local en R.")
        )
      )
    )
  )
)

suite_head <- tags$head(
  tags$link(rel = "stylesheet", type = "text/css", href = "modules/allqucha.css"),
  tags$link(rel = "stylesheet", type = "text/css", href = "modules/allqu.css"),
  tags$link(rel = "stylesheet", type = "text/css", href = "modules/hatun.css"),
  tags$link(rel = "stylesheet", type = "text/css", href = "modules/yupaq.css"),
  tags$link(rel = "stylesheet", type = "text/css", href = "suite.css"),
  tags$script(HTML("document.addEventListener('DOMContentLoaded', function(){ document.body.classList.add('suite-integrated'); document.body.classList.add('suite-en-bienvenida'); });")),
  tags$script(src = "suite.js"),
  tags$script(src = "menu_lateral.js")
)

workspace_ui <- page_navbar(
  id = "suite_programa",
  title = div(strong("Allqu Ayllu"), tags$small(paste0(" · v", ALLQU_AYLLU_VERSION))),
  header = div(
    class = "suite-shell-secondary",
    suite_active_program_strip()
  ),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#315C7D"),
  nav_panel("1. Allqucha", value = "allqucha",
    div(class = "suite-program-pane", `data-program` = "allqucha", ui_allqucha)
  ),
  nav_panel("2. Allqu", value = "allqu",
    div(class = "suite-program-pane", `data-program` = "allqu", ui_allqu)
  ),
  nav_panel("3. Hatun Allqu", value = "hatun",
    div(class = "suite-program-pane", `data-program` = "hatun", ui_hatun)
  ),
  nav_panel("4. Yupaq Allqu", value = "yupaq",
    div(class = "suite-program-pane", `data-program` = "yupaq", ui_yupaq)
  ),
  nav_panel("5. Allqu Tariq", value = "tariq",
    div(class = "suite-program-pane", `data-program` = "tariq", tariq$tariq_ui("tariq"))
  ),
  nav_panel("6. Guía de usuario", value = "guia",
    div(class = "suite-program-pane suite-guia-pane", `data-program` = "guia", suite_guia_ui())
  ),
  nav_panel("7. Casos paso a paso", value = "casos",
    div(class = "suite-program-pane suite-cases-pane", `data-program` = "casos", suite_cases_ui())
  ),
  nav_panel("Acerca de", value = "acerca",
    div(class = "suite-program-pane suite-acerca-pane", `data-program` = "acerca", suite_acerca_ui())
  )
)


# La bienvenida y el espacio de trabajo son vistas normales y excluyentes.
# No se usa ninguna capa flotante para ocultar la aplicación.
ui <- tagList(
  suite_head,
  conditionalPanel(
    condition = "!input.suite_aceptar_bienvenida && !input.suite_abrir_tariq && !input.suite_empezar_base && !input.suite_empezar_proyecto",
    welcome_screen
  ),
  conditionalPanel(
    condition = "input.suite_aceptar_bienvenida > 0 || input.suite_abrir_tariq > 0 || input.suite_empezar_base > 0 || input.suite_empezar_proyecto > 0",
    tagList(suite_menu_lateral_ui(), workspace_ui, project_drawer)
  )
)



safe_project_filename <- function(x) {
  x <- trimws(x %||% "")
  if (!nzchar(x)) x <- "Proyecto_Allqu"
  x <- iconv(x, to = "ASCII//TRANSLIT", sub = "")
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  if (!nzchar(x)) x <- "Proyecto_Allqu"
  x
}


# ------------------------------------------------------------
# Seguridad 0.10: proyecto .allqu cifrado y validación de entradas
# ------------------------------------------------------------
ALLQU_MAGIC <- charToRaw("ALLQU103")
ALLQU_MAGIC_V102 <- charToRaw("ALLQU10C")
ALLQU_MAGIC_V100 <- charToRaw("ALLQU10E")
allqu_project_key <- function(password, salt) {
  if (!requireNamespace("openssl", quietly = TRUE)) {
    stop("Falta el paquete 'openssl', necesario para abrir o guardar proyectos cifrados.")
  }
  openssl::bcrypt_pbkdf(password, salt = salt, rounds = 64L, size = 32L)
}

allqu_encrypt_project <- function(object, password, path) {
  if (nchar(password, type = "chars") < 10L) stop("La contraseña debe tener al menos 10 caracteres.")
  if (!requireNamespace("openssl", quietly = TRUE)) stop("Falta el paquete 'openssl'. Instálelo antes de guardar proyectos cifrados.")

  # 0.10.3: dos KDF independientes de 32 bytes. Evita depender de una salida
  # PBKDF de 64 bytes y mantiene separadas las claves de cifrado y autenticación.
  salt_enc <- openssl::rand_bytes(16)
  salt_mac <- openssl::rand_bytes(16)
  iv <- openssl::rand_bytes(16)
  key_enc <- allqu_project_key(password, salt_enc)
  key_mac <- allqu_project_key(password, salt_mac)

  plain <- serialize(object, NULL, xdr = TRUE)
  cipher_obj <- openssl::aes_cbc_encrypt(plain, key = key_enc, iv = iv)
  cipher <- as.raw(unclass(cipher_obj))
  mac_data <- c(ALLQU_MAGIC, salt_enc, salt_mac, iv, cipher)
  mac <- as.raw(unclass(openssl::sha256(mac_data, key = key_mac)))

  con <- base::file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(ALLQU_MAGIC, con)
  writeBin(salt_enc, con)
  writeBin(salt_mac, con)
  writeBin(iv, con)
  writeBin(mac, con)
  writeBin(cipher, con)
  invisible(TRUE)
}

allqu_is_encrypted <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  hdr <- readBin(con, what = "raw", n = length(ALLQU_MAGIC))
  identical(hdr, ALLQU_MAGIC) || identical(hdr, ALLQU_MAGIC_V102) || identical(hdr, ALLQU_MAGIC_V100)
}

allqu_decrypt_project <- function(path, password) {
  if (!nzchar(password %||% "")) stop("Este proyecto está cifrado. Ingrese su contraseña en Proyecto y vuelva a abrirlo.")
  if (!requireNamespace("openssl", quietly = TRUE)) stop("Falta el paquete 'openssl'. Instálelo antes de abrir proyectos cifrados.")
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  hdr <- readBin(con, what = "raw", n = length(ALLQU_MAGIC))

  # Formato 0.10.3.
  if (identical(hdr, ALLQU_MAGIC)) {
    salt_enc <- readBin(con, what = "raw", n = 16)
    salt_mac <- readBin(con, what = "raw", n = 16)
    iv <- readBin(con, what = "raw", n = 16)
    mac <- readBin(con, what = "raw", n = 32)
    remaining <- file.info(path)$size - length(ALLQU_MAGIC) - 16 - 16 - 16 - 32
    if (remaining <= 0) stop("El proyecto cifrado está incompleto o dañado.")
    cipher <- readBin(con, what = "raw", n = remaining)
    key_enc <- allqu_project_key(password, salt_enc)
    key_mac <- allqu_project_key(password, salt_mac)
    expected <- as.raw(unclass(openssl::sha256(c(ALLQU_MAGIC, salt_enc, salt_mac, iv, cipher), key = key_mac)))
    if (!identical(mac, expected)) stop("No se pudo verificar el proyecto. La contraseña es incorrecta o el archivo fue alterado.")
    plain <- tryCatch(openssl::aes_cbc_decrypt(cipher, key = key_enc, iv = iv), error = function(e) NULL)
    if (is.null(plain)) stop("No se pudo descifrar el proyecto.")
    return(tryCatch(unserialize(plain), error = function(e) stop("El proyecto descifrado no tiene una estructura válida.")))
  }

  # Compatibilidad con 0.10.1/0.10.2: AES-CBC + HMAC con KDF de 64 bytes.
  if (identical(hdr, ALLQU_MAGIC_V102)) {
    salt <- readBin(con, what = "raw", n = 16)
    iv <- readBin(con, what = "raw", n = 16)
    mac <- readBin(con, what = "raw", n = 32)
    remaining <- file.info(path)$size - length(ALLQU_MAGIC_V102) - 16 - 16 - 32
    if (remaining <= 0) stop("El proyecto cifrado está incompleto o dañado.")
    cipher <- readBin(con, what = "raw", n = remaining)
    keymat <- openssl::bcrypt_pbkdf(password, salt = salt, rounds = 64L, size = 64L)
    key_enc <- keymat[1:32]
    key_mac <- keymat[33:64]
    expected <- as.raw(unclass(openssl::sha256(c(ALLQU_MAGIC_V102, salt, iv, cipher), key = key_mac)))
    if (!identical(mac, expected)) stop("No se pudo verificar el proyecto. La contraseña es incorrecta o el archivo fue alterado.")
    plain <- tryCatch(openssl::aes_cbc_decrypt(cipher, key = key_enc, iv = iv), error = function(e) NULL)
    if (is.null(plain)) stop("No se pudo descifrar el proyecto.")
    return(tryCatch(unserialize(plain), error = function(e) stop("El proyecto descifrado no tiene una estructura válida.")))
  }

  # Compatibilidad con el formato experimental 0.10.0 (AES-GCM).
  if (identical(hdr, ALLQU_MAGIC_V100)) {
    salt <- readBin(con, what = "raw", n = 16)
    iv <- readBin(con, what = "raw", n = 12)
    remaining <- file.info(path)$size - length(ALLQU_MAGIC_V100) - 16 - 12
    if (remaining <= 0) stop("El proyecto cifrado está incompleto o dañado.")
    cipher <- readBin(con, what = "raw", n = remaining)
    key <- openssl::bcrypt_pbkdf(password, salt = salt, rounds = 64L, size = 32L)
    plain <- tryCatch(openssl::aes_gcm_decrypt(cipher, key = key, iv = iv), error = function(e) NULL)
    if (is.null(plain)) stop("No se pudo abrir este proyecto cifrado. Verifique la contraseña.")
    return(tryCatch(unserialize(plain), error = function(e) stop("El proyecto descifrado no tiene una estructura válida.")))
  }

  stop("El archivo no corresponde al formato cifrado de Allqu Ayllu.")
}

allqu_validate_project <- function(p) {
  if (!is.list(p)) stop("El archivo no contiene un proyecto Allqu reconocible.")
  allowed <- c("allqu_suite_project", NULL)
  if (!is.null(p$formato) && !identical(p$formato, "allqu_suite_project")) stop("Formato de proyecto no reconocido.")
  p
}

server <- function(input, output, session) {
  replicas <- allqu_conectar_registro_r(session)
  raiz_replica <- dirname(getOption("allqu.lock_proyecto_r"))
  output$suite_replica_sesion_ui <- renderUI({
    estudios <- replicas()
    if (!length(estudios)) return(tags$p(class = "suite-help", "Ejecute un análisis para añadirlo a esta sesión."))
    tagList(
      tags$ol(lapply(estudios, function(r) {
        prueba <- r$referencia$prueba
        tags$li(sub("_", " ", r$nombre, fixed = TRUE), if (!is.null(prueba)) paste("·", prueba))
      })),
      downloadButton("suite_reproducir_sesion", "Reproducir toda la sesión",
                     class = "btn btn-outline-primary w-100")
    )
  })
  output$suite_reproducir_sesion <- downloadHandler(
    filename = function() paste0("Allqu_Sesion_para_R_", Sys.Date(), ".zip"),
    content = function(file) {
      estudios <- replicas(); req(length(estudios))
      allqu_proyecto_sesion_r(file, estudios, raiz_replica)
    }
  )
  shared <- reactiveValues(
    formato = "allqu_suite_project",
    version_formato = 3L,
    datos_originales = NULL,
    archivo_fuente_r = NULL,
    datos_activos = NULL,
    bases = list(),
    base_activa_id = NULL,
    load_snapshot = NULL,
    nombre_archivo = NULL,
    metadatos_variables = NULL,
    nombre_proyecto = "Proyecto sin nombre",
    allqucha_state = NULL,
    allqu_state = NULL,
    hatun_state = NULL,
    yupaq_state = NULL,
    dirty = TRUE,
    restoring = FALSE,
    base_revision = 0L,
    restore_token = 0L,
    ultimo_guardado = NULL
  )

  proyecto_preparado <- reactiveVal(NULL)
  nombre_proyecto_preparado <- reactiveVal(NULL)
  session$userData$allqu_shared <- shared
  # v1.0.0. puente transversal:
  # todos los módulos consumen exactamente el mismo reactiveValues de la sesión raíz.
  # base_revision permite forzar invalidación cuando Allqucha sustituye/actualiza la base.
  observe({
    shared$base_revision
    invisible(shared$datos_activos)
    invisible(shared$metadatos_variables)
  })

  registrar_base_suite <- function(id, etiqueta, datos, origen = NULL, metadatos = NULL, activar = FALSE) {
    if (is.null(datos)) return(invisible(FALSE))
    d <- as.data.frame(datos, check.names = FALSE)
    bases <- isolate(shared$bases %||% list())
    bases[[id]] <- list(
      id = id,
      etiqueta = etiqueta,
      datos = d,
      origen = origen %||% etiqueta,
      metadatos = metadatos,
      actualizado = as.character(Sys.time())
    )
    shared$bases <- bases
    if (isTRUE(activar)) {
      shared$base_activa_id <- id
      shared$datos_activos <- d
      if (!is.null(metadatos)) shared$metadatos_variables <- metadatos
    }
    invisible(TRUE)
  }

  output$suite_bases_proyecto_ui <- renderUI({
    bases <- shared$bases %||% list()
    if (!length(bases)) {
      return(tags$p(class = "suite-help", "Todavía no hay bases registradas. Cargue una base desde Allqucha o abra un proyecto .allqu."))
    }
    ids <- names(bases)
    labels <- vapply(ids, function(id) {
      b <- bases[[id]]
      d <- b$datos
      paste0(b$etiqueta %||% id, " · ", nrow(d), "×", ncol(d), if (identical(id, shared$base_activa_id)) " · ACTIVA" else "")
    }, character(1))
    choices <- ids
    names(choices) <- labels
    tagList(
      selectInput("suite_base_activa_select", "Base disponible", choices = choices, selected = shared$base_activa_id %||% ids[[1]]),
      if (!is.null(shared$base_activa_id) && shared$base_activa_id %in% ids) {
        b <- bases[[shared$base_activa_id]]
        tags$p(class = "suite-help", paste0("Origen: ", b$origen %||% b$etiqueta, "."))
      }
    )
  })

  observeEvent(input$suite_usar_base_seleccionada, {
    id <- input$suite_base_activa_select
    bases <- isolate(shared$bases %||% list())
    req(nzchar(id %||% ""), !is.null(bases[[id]]))
    if (!identical(id, shared$base_activa_id)) shared$archivo_fuente_r <- NULL
    shared$base_activa_id <- id
    shared$datos_activos <- as.data.frame(bases[[id]]$datos, check.names = FALSE)
    shared$metadatos_variables <- bases[[id]]$metadatos %||% NULL
    shared$restore_token <- isolate(shared$restore_token) + 1L
    shared$dirty <- TRUE
    showNotification(paste0("Base activa: ", bases[[id]]$etiqueta %||% id), type = "message")
  })

  output$suite_exportar_base_activa <- downloadHandler(
    filename = function() {
      id <- shared$base_activa_id %||% "base_activa"
      paste0(gsub("[^A-Za-z0-9_-]+", "_", id), ".csv")
    },
    content = function(file) {
      req(!is.null(shared$datos_activos))
      utils::write.csv(as.data.frame(shared$datos_activos, check.names = FALSE), file, row.names = FALSE, na = "")
    }
  )

  # ----------------------------------------------------------
  # Proyecto común
  # ----------------------------------------------------------
  output$suite_estado_proyecto_panel <- renderUI({
    estado <- if (isTRUE(shared$dirty)) "● Cambios sin guardar" else "✓ Guardado"
    tags$p(class = "suite-project-panel-state", estado)
  })

  output$suite_resumen_base <- renderUI({
    d <- shared$datos_activos
    if (is.null(d)) return(tags$p(class = "suite-help", "Todavía no hay una base activa."))
    tags$p(
      class = "suite-project-base-summary",
      strong(shared$nombre_archivo %||% "Base activa"),
      tags$br(),
      paste0(format(nrow(d), big.mark = ","), " casos · ", ncol(d), " variables")
    )
  })

  output$suite_project_summary_live <- renderUI({
    d <- shared$datos_activos
    tagList(
      tags$strong("Proyecto: "),
      tags$span(class = "suite-project-name", shared$nombre_proyecto %||% "Proyecto sin nombre"),
      tags$span(class = "suite-project-separator", " · "),
      tags$span(class = "suite-project-save-state", if (isTRUE(shared$dirty)) "● Cambios sin guardar" else "✓ Guardado"),
      tags$span(class = "suite-project-separator", " · "),
      tags$span(class = "suite-project-base", if (is.null(d)) "Sin base cargada" else paste0(format(nrow(d), big.mark = ","), " casos · ", ncol(d), " variables"))
    )
  })

  observeEvent(input$suite_nombre_proyecto, {
    nuevo <- trimws(input$suite_nombre_proyecto %||% "")
    if (!nzchar(nuevo)) nuevo <- "Proyecto sin nombre"
    if (!identical(nuevo, isolate(shared$nombre_proyecto))) {
      shared$nombre_proyecto <- nuevo
      if (!isTRUE(isolate(shared$restoring))) shared$dirty <- TRUE
    }
  }, ignoreInit = TRUE)


  normalizar_proyecto <- function(p) {
    if (!is.list(p)) stop("El archivo no contiene un proyecto Allqu reconocible.")
    if (identical(p$formato, "allqu_suite_project")) return(p)

    d_original <- p$datos_originales
    d_activa <- p$datos_activos %||% p$datos_preparados %||% p$datos_limpios %||% p$datos_originales
    if (is.null(d_activa)) stop("El proyecto no contiene una base recuperable.")

    list(
      formato = "allqu_suite_project",
      version_formato = 2L,
      datos_originales = d_original %||% d_activa,
      datos_activos = d_activa,
      bases = p$bases %||% list(),
      base_activa_id = p$base_activa_id %||% NULL,
      nombre_archivo = p$nombre_archivo %||% "proyecto_allqu",
      nombre_proyecto = p$nombre_proyecto %||% tools::file_path_sans_ext(basename(p$nombre_archivo %||% "Proyecto sin nombre")),
      allqucha_state = if (!is.null(p$mapa) || identical(p$aplicacion, "allqucha")) p else NULL,
      allqu_state = if (!is.null(p$metadatos_variables)) p else NULL,
      yupaq_state = NULL,
      hatun_state = NULL
    )
  }

  restaurar_proyecto_suite <- function(path, nombre_archivo, clave = NULL, cifrado = FALSE) {
    tryCatch({
      p <- if (isTRUE(cifrado)) {
        allqu_decrypt_project(path, clave %||% "")
      } else {
        showNotification("Proyecto antiguo sin cifrar: ábralo solo si confía en su origen. Si contiene información sensible, vuelva a guardarlo con contraseña.", type = "warning", duration = 10)
        readRDS(path)
      }
      p <- allqu_validate_project(p)
      p <- normalizar_proyecto(p)
      shared$restoring <- TRUE
      shared$archivo_fuente_r <- NULL
      shared$datos_originales <- allqu_validate_data(as.data.frame(p$datos_originales))
      shared$datos_activos <- allqu_validate_data(as.data.frame(p$datos_activos))
      shared$bases <- p$bases %||% list()
      if (!length(shared$bases)) {
        registrar_base_suite("fuente", "Base fuente", shared$datos_originales, origen = "Proyecto restaurado", activar = FALSE)
        registrar_base_suite("activa_restaurada", "Base activa restaurada", shared$datos_activos, origen = "Proyecto restaurado", activar = TRUE)
      } else {
        shared$base_activa_id <- p$base_activa_id %||% names(shared$bases)[[1]]
      }
      shared$load_snapshot <- shared$datos_activos
      shared$nombre_archivo <- p$nombre_archivo %||% nombre_archivo
      shared$nombre_proyecto <- p$nombre_proyecto %||% tools::file_path_sans_ext(basename(nombre_archivo))
      updateTextInput(session, "suite_nombre_proyecto", value = shared$nombre_proyecto)
      shared$allqucha_state <- p$allqucha_state
      shared$metadatos_variables <- p$metadatos_variables %||% (p$allqu_state$metadatos_variables %||% NULL)
      shared$allqu_state <- p$allqu_state
      shared$hatun_state <- p$hatun_state
      shared$yupaq_state <- p$yupaq_state
      shared$base_revision <- isolate(shared$base_revision) + 1L
      shared$restore_token <- isolate(shared$restore_token) + 1L
      shared$dirty <- FALSE
      shared$ultimo_guardado <- Sys.time()
      shared$restoring <- FALSE
      removeModal()
      showNotification("Proyecto Allqu restaurado para toda la familia.", type = "message")
      TRUE
    }, error = function(e) {
      shared$restoring <- FALSE
      showNotification(paste("No se pudo abrir el proyecto:", conditionMessage(e)), type = "error", duration = 10)
      FALSE
    })
  }

  proyecto_cifrado_pendiente <- reactiveVal(NULL)

  observeEvent(input$suite_abrir, {
    req(input$suite_abrir)
    path <- input$suite_abrir$datapath
    nombre <- input$suite_abrir$name
    if (allqu_is_encrypted(path)) {
      proyecto_cifrado_pendiente(list(path = path, nombre = nombre))
      showModal(modalDialog(
        title = "Proyecto protegido con contraseña",
        tags$p("Este proyecto Allqu está cifrado. Ingrese la contraseña con la que fue guardado para continuar."),
        passwordInput("suite_clave_modal_abrir", "Contraseña", placeholder = "Ingrese la contraseña del proyecto"),
        footer = tagList(
          modalButton("Cancelar"),
          actionButton("suite_confirmar_abrir_cifrado", "Aceptar", class = "btn btn-primary")
        ),
        easyClose = FALSE
      ))
    } else {
      proyecto_cifrado_pendiente(NULL)
      restaurar_proyecto_suite(path, nombre, cifrado = FALSE)
    }
  })

  observeEvent(input$suite_confirmar_abrir_cifrado, {
    pendiente <- proyecto_cifrado_pendiente()
    req(!is.null(pendiente))
    clave <- input$suite_clave_modal_abrir %||% ""
    if (!nzchar(clave)) {
      showNotification("Ingrese la contraseña del proyecto y pulse Aceptar.", type = "warning", duration = 6)
      return()
    }
    if (isTRUE(restaurar_proyecto_suite(pendiente$path, pendiente$nombre, clave = clave, cifrado = TRUE))) {
      proyecto_cifrado_pendiente(NULL)
    }
  })

  construir_proyecto_suite <- function() {
    list(
      formato = "allqu_suite_project",
      version_formato = ALLQU_FORMAT_VERSION,
      version_suite = ALLQU_AYLLU_VERSION,
      guardado_en = as.character(Sys.time()),
      nombre_archivo = shared$nombre_archivo,
      nombre_proyecto = shared$nombre_proyecto,
      datos_originales = shared$datos_originales %||% shared$datos_activos,
      datos_activos = shared$datos_activos,
      bases = shared$bases,
      base_activa_id = shared$base_activa_id,
      allqucha_state = shared$allqucha_state,
      metadatos_variables = shared$metadatos_variables,
      allqu_state = shared$allqu_state,
      hatun_state = shared$hatun_state,
      yupaq_state = shared$yupaq_state
    )
  }

  # v1.0.14: descarga robusta del proyecto Allqu.
  # Primero comprobamos que todo el estado sea serializable. Si algún resultado
  # contiene un objeto técnico no serializable, se conserva el resto del estado
  # y se descarta únicamente ese componente problemático.
  sanitizar_estado_allqu <- function(x, profundidad = 0L) {
    if (profundidad > 25L || is.null(x)) return(NULL)
    if (is.atomic(x) || is.factor(x) || inherits(x, c("Date", "POSIXt", "difftime"))) return(x)
    if (is.data.frame(x)) return(as.data.frame(lapply(x, sanitizar_estado_allqu, profundidad = profundidad + 1L), check.names = FALSE, stringsAsFactors = FALSE))
    if (is.matrix(x) || is.array(x) || is.table(x)) return(x)
    if (is.list(x)) {
      y <- lapply(x, sanitizar_estado_allqu, profundidad = profundidad + 1L)
      names(y) <- names(x)
      return(y)
    }
    if (is.environment(x) || is.function(x) || typeof(x) == "externalptr") return(NULL)
    ok <- tryCatch({ serialize(x, NULL, xdr = TRUE); TRUE }, error = function(e) FALSE)
    if (isTRUE(ok)) x else NULL
  }

  preparar_proyecto_descarga <- function() {
    proyecto <- construir_proyecto_suite()
    ok <- tryCatch({ serialize(proyecto, NULL, xdr = TRUE); TRUE }, error = function(e) FALSE)
    if (isTRUE(ok)) return(proyecto)
    proyecto$allqucha_state <- sanitizar_estado_allqu(proyecto$allqucha_state)
    proyecto$allqu_state <- sanitizar_estado_allqu(proyecto$allqu_state)
    proyecto$hatun_state <- sanitizar_estado_allqu(proyecto$hatun_state)
    proyecto$yupaq_state <- sanitizar_estado_allqu(proyecto$yupaq_state)
    proyecto$bases <- sanitizar_estado_allqu(proyecto$bases)
    serialize(proyecto, NULL, xdr = TRUE)
    proyecto
  }

  output$suite_guardar_proyecto <- downloadHandler(
    filename = function() paste0(safe_project_filename(shared$nombre_proyecto), ".allqu"),
    content = function(file) {
      proyecto <- preparar_proyecto_descarga()
      clave <- isolate(input$suite_clave_guardar %||% "")
      confirmar <- isolate(input$suite_clave_guardar_confirmar %||% "")

      # v1.0.20: escritura atómica. El archivo que Shiny sirve al navegador
      # no se abre para lectura/verificación mientras se está construyendo.
      tmp <- tempfile(pattern = "allqu_project_", fileext = ".allqu")
      on.exit(unlink(tmp), add = TRUE)

      if (nzchar(clave)) {
        if (nchar(clave, type = "chars") < 10L) stop("Si utiliza contraseña, debe tener al menos 10 caracteres.")
        if (!identical(clave, confirmar)) stop("Las contraseñas no coinciden.")
        allqu_encrypt_project(proyecto, clave, tmp)
        comprobado <- allqu_decrypt_project(tmp, clave)
      } else {
        if (nzchar(confirmar)) stop("Escribió una confirmación, pero no una contraseña.")
        saveRDS(proyecto, tmp, compress = FALSE, version = 3)
        comprobado <- readRDS(tmp)
      }

      if (!is.list(comprobado) || !identical(comprobado$formato, "allqu_suite_project"))
        stop("La verificación interna del proyecto guardado no fue satisfactoria.")
      tam <- file.info(tmp)$size
      if (!file.exists(tmp) || is.na(tam) || tam <= 0)
        stop("El archivo del proyecto no pudo generarse correctamente.")

      # Solo después de validar se entrega el archivo terminado a Shiny.
      copiado <- file.copy(tmp, file, overwrite = TRUE, copy.mode = FALSE, copy.date = FALSE)
      if (!isTRUE(copiado) || !file.exists(file) || is.na(file.info(file)$size) || file.info(file)$size != tam)
        stop("No se pudo entregar el proyecto al navegador.")

      shared$dirty <- FALSE
      shared$ultimo_guardado <- Sys.time()
    },
    contentType = "application/octet-stream"
  )
  outputOptions(output, "suite_guardar_proyecto", suspendWhenHidden = FALSE)

  session$onSessionEnded(function() {
    tmp <- isolate(proyecto_preparado())
    if (!is.null(tmp) && file.exists(tmp)) unlink(tmp)
  })

  # ----------------------------------------------------------
  # Navegación guiada 0.7: vive DENTRO de cada módulo.
    # ----------------------------------------------------------
    # los controles forman parte fija del HTML y suite.js activa el paso
  # anterior/siguiente de la barra lateral. No dependen de renderUI().

  # Servidores originales, ahora dentro de un namespace común.
  moduleServer("allqucha", function(input, output, session) {
    # v1.0.0: Allqucha recibe el estado común como argumento explícito.
    # La ruta crítica Proyecto → Allqucha deja de depender de rootScope()/userData.
    apps$allqucha$server(input, output, session, shared = shared)
  })
  # v1.0.0: Allqu se monta como módulo Shiny real, sin reescritura manual de IDs.
  apps$allqu$env$allqu_server("allqu", shared = shared)
  # v1.0.0: Hatun se monta como módulo Shiny real.
  apps$hatun$env$hatun_server("hatun", shared = shared)
  # v1.0.0: Yupaq se monta como módulo Shiny real.
  apps$yupaq$env$yupaq_server("yupaq", shared = shared)

  tariq$tariq_server("tariq")
  observeEvent(input$suite_ir_tariq, {
    bslib::nav_select("suite_programa", selected = "tariq", session = session)
  }, ignoreInit = TRUE)
  observeEvent(input$suite_abrir_tariq, {
    bslib::nav_select("suite_programa", selected = "tariq", session = session)
  })
  # v1.2.0: entradas directas desde la bienvenida.
  observeEvent(input$suite_empezar_base, {
    bslib::nav_select("suite_programa", selected = "allqucha", session = session)
    bslib::nav_select("allqucha-aq_tab", selected = "Datos", session = session)
    session$sendCustomMessage("allqu-suite-focus-importador", list())
  })
  observeEvent(input$suite_empezar_proyecto, {
    bslib::nav_select("suite_programa", selected = "allqucha", session = session)
    session$sendCustomMessage("allqu-suite-open-project-drawer", list())
  })

  # Reiniciar cada programa en su explicación inicial al seleccionarlo.
  observeEvent(input$suite_programa, {
    session$sendCustomMessage("allqu-suite-close-sidebars", list())
    prog <- input$suite_programa %||% "allqucha"
    # Allqucha usa su nav real `allqucha-aq_tab`; suite.js selecciona Datos
    # y coloca la guía inicial bajo las tres barras fijas al entrar.
    # v1.2.0: el menú lateral elige programa y pantalla a la vez; ya no se
    # fuerza «Cómo usar» al cambiar de programa (anulaba la pantalla elegida).
  }, ignoreInit = FALSE)

}

shinyApp(ui, server)
