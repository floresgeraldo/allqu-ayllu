# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU · Instalar y abrir en su computadora
# ------------------------------------------------------------
# Forma fácil: use la aplicación «Allqu Ayllu» (Windows o Mac),
# que ejecuta este archivo por usted. No necesita RStudio.
#
# Forma manual (con RStudio):
# 1. Instale R 4.5 o 4.6 (https://cloud.r-project.org) y RStudio.
# 2. Descomprima la carpeta allqu-ayllu en un lugar fijo
#    (por ejemplo, Documentos). No la deje dentro del .zip.
# 3. Haga doble clic en Allqu-Ayllu.Rproj para abrirla en RStudio.
# 4. En la Console (panel de abajo) escriba source("iniciar_allqu_ayllu.R")
#    y pulse Enter. No use el botón «Run App».
#
# La primera vez descarga los paquetes (puede tardar 10-30 minutos).
# Las siguientes veces solo abre la aplicación.
# ============================================================

# La aplicación de escritorio indica la carpeta y la biblioteca con
# variables de entorno; en RStudio se usa la carpeta del proyecto.
carpeta <- Sys.getenv("ALLQU_CARPETA", getwd())
if (!file.exists(file.path(carpeta, "app.R")) || !file.exists(file.path(carpeta, "DESCRIPTION"))) {
  stop("Abra primero Allqu-Ayllu.Rproj (doble clic) y luego ejecute este archivo con Source.\n",
       "Así R sabrá en qué carpeta está Allqu Ayllu.", call. = FALSE)
}

if (getRversion() < "4.5.0" || getRversion() >= "4.7.0") {
  message("Aviso: Allqu Ayllu se probó con R 4.5 y 4.6, y usted tiene R ", getRversion(), ".\n",
          "Puede continuar, pero si algo falla instale R 4.5 o 4.6 desde https://cloud.r-project.org.")
}

# Paquetes en una biblioteca propia: no toca sus otros proyectos de R.
# Se separa por versión de R para que una actualización de R no la rompa.
biblioteca <- Sys.getenv("ALLQU_BIBLIOTECA", file.path(carpeta, "renv", "library-allqu"))
biblioteca <- file.path(biblioteca, paste0("R-", R.version$major, ".", sub("\\..*", "", R.version$minor)))
dir.create(biblioteca, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(biblioteca, .libPaths()))

# Paquetes que necesita la suite (campos Imports y Suggests de DESCRIPTION).
desc <- read.dcf(file.path(carpeta, "DESCRIPTION"), fields = c("Imports", "Suggests"))
necesarios <- unlist(strsplit(paste(desc[1, !is.na(desc[1, ])], collapse = ","), ","))
necesarios <- trimws(sub("\\(.*", "", necesarios))
necesarios <- unique(necesarios[nzchar(necesarios)])

faltantes <- function() {
  necesarios[!vapply(necesarios, function(p) nzchar(system.file(package = p, lib.loc = .libPaths())), logical(1))]
}

pendientes <- faltantes()
if (length(pendientes)) {
  message("\nInstalando los paquetes de Allqu Ayllu (", length(pendientes), " y sus dependencias).\n",
          "Esto solo ocurre la primera vez y puede tardar 10 a 30 minutos. No cierre esta ventana.\n")
  # Versiones ya compiladas para Windows y macOS: no hace falta instalar
  # herramientas de compilación. Si un espejo falla, se prueba el otro.
  es_binario <- .Platform$OS.type == "windows" || Sys.info()[["sysname"]] == "Darwin"
  tipo <- if (es_binario) "binary" else getOption("pkgType")
  espejos <- c("https://cloud.r-project.org", "https://packagemanager.posit.co/cran/latest")
  for (espejo in espejos) {
    pendientes <- faltantes()
    if (!length(pendientes)) break
    try(utils::install.packages(pendientes, lib = biblioteca, repos = espejo, type = tipo,
                                dependencies = c("Depends", "Imports", "LinkingTo")))
  }
  pendientes <- faltantes()
  if (length(pendientes)) {
    stop("No se pudieron instalar estos paquetes: ", paste(pendientes, collapse = ", "), ".\n",
         "Revise su conexión a internet y vuelva a abrir Allqu Ayllu. Si el problema sigue,\n",
         "envíe una foto de este mensaje para que podamos ayudarle.", call. = FALSE)
  }
  message("\nPaquetes instalados correctamente.\n")
}

if (nzchar(Sys.getenv("ALLQU_SOLO_INSTALAR"))) quit(save = "no", status = 0)

if (nzchar(Sys.getenv("ALLQU_CARPETA"))) {
  message("\nAbriendo Allqu Ayllu en su navegador. Para cerrarlo, cierre esta ventana.\n")
} else {
  message("Abriendo Allqu Ayllu en su navegador. Para cerrarlo, pulse el botón rojo «Stop» en RStudio.")
}
shiny::runApp(carpeta, launch.browser = TRUE)
