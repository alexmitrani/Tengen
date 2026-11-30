# Correcciones de nombres. Contienen nombres de personas, así que no se escriben
# en el código: vienen del repositorio privado (config/name_fixes.csv) o, en la
# aplicación, de la variable de entorno TENGEN_NAME_FIXES.

#' Tabla de correcciones de nombres vacía
#'
#' @param variant nombres tal como aparecen.
#' @param canonical nombres que los reemplazan.
#' @return un data frame con las columnas `variant` y `canonical`.
#' @keywords internal
new_name_fixes <- function(variant = character(), canonical = character()) {
  data.frame(variant = variant, canonical = canonical, stringsAsFactors = FALSE)
}

#' Leer las correcciones de nombres de un archivo CSV
#'
#' Si el archivo no existe, la función se detiene: sin las correcciones, los
#' jugadores se unirían de otra manera sin aviso. Un archivo con solo el
#' encabezado significa que no hay correcciones.
#'
#' @param path ruta de un CSV en UTF-8 con las columnas `variant` y `canonical`.
#' @return un data frame con esas dos columnas.
#' @keywords internal
read_name_fixes <- function(path) {
  if (!file.exists(path)) {
    stop("No se encontr\u00f3 el archivo de correcciones de nombres: ", path,
         " (columnas 'variant' y 'canonical'; solo el encabezado si no hay correcciones).",
         call. = FALSE)
  }
  d <- utils::read.csv(path, colClasses = "character", fileEncoding = "UTF-8-BOM",
                       strip.white = TRUE, check.names = FALSE)
  if (!all(c("variant", "canonical") %in% names(d))) {
    stop("El archivo ", path, " debe tener las columnas 'variant' y 'canonical'.", call. = FALSE)
  }
  if (any(!nzchar(d$variant) | !nzchar(d$canonical))) {
    stop("El archivo ", path, " tiene filas incompletas.", call. = FALSE)
  }
  new_name_fixes(d$variant, d$canonical)
}

#' Leer las correcciones de nombres de un texto
#'
#' Es el formato de la variable de entorno `TENGEN_NAME_FIXES`.
#'
#' @param x texto de la forma `"variante=nombre;variante=nombre"`. Un texto vacío
#'   significa que no hay correcciones.
#' @return un data frame con las columnas `variant` y `canonical`.
#' @keywords internal
parse_name_fixes <- function(x) {
  parts <- trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) return(new_name_fixes())
  pairs <- lapply(strsplit(parts, "=", fixed = TRUE), trimws)
  if (!all(vapply(pairs, function(p) length(p) == 2 && all(nzchar(p)), logical(1)))) {
    stop("TENGEN_NAME_FIXES debe tener el formato 'variante=nombre;variante=nombre'.", call. = FALSE)
  }
  new_name_fixes(vapply(pairs, `[`, character(1), 1), vapply(pairs, `[`, character(1), 2))
}

#' Convertir las correcciones a claves para comparar nombres
#'
#' Se normalizan los dos nombres y se descartan las correcciones en que quedan
#' iguales (por ejemplo, las que solo agregan una tilde): esos nombres ya se
#' reconocen como iguales, y mantenerlas cambiaría la elección del nombre
#' recomendado.
#'
#' @param fixes data frame con las columnas `variant` y `canonical`.
#' @return un vector de caracteres: los nombres son las variantes normalizadas y
#'   los valores, los nombres normalizados que las reemplazan.
#' @keywords internal
normalize_name_fixes <- function(fixes) {
  from <- normalize_name(fixes$variant)
  to <- normalize_name(fixes$canonical)
  setNames(to[from != to], from[from != to])
}

#' Aplicar las correcciones a los nombres de las partidas
#'
#' Solo se reemplazan los nombres idénticos a una variante.
#'
#' @param x vector de nombres.
#' @inheritParams normalize_name_fixes
#' @return el vector con los nombres reemplazados.
#' @keywords internal
apply_name_fixes <- function(x, fixes) {
  i <- match(x, fixes$variant)
  x[!is.na(i)] <- fixes$canonical[i[!is.na(i)]]
  x
}
