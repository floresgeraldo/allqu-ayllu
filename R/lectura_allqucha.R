# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
read_allqucha_data <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  x <- tryCatch(
    switch(ext,
      xlsx = readxl::read_excel(path),
      xls  = readxl::read_excel(path),
      csv  = vroom::vroom(path, delim = ",", show_col_types = FALSE, progress = FALSE),
      sav  = haven::read_sav(path),
      dta  = haven::read_dta(path),
      stop("Formato no compatible: ", ext)
    ),
    error = function(e) {
      stop(
        paste0(
          "No se pudo leer el archivo '", name,
          "'. Verifique que el formato corresponda a su extensión y que el archivo no esté dañado."
        ),
        call. = FALSE
      )
    }
  )
  as.data.frame(x, check.names = FALSE)
}
