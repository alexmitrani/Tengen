# Datos de la aplicacion.

#' Preparar los comentarios para mostrarlos como HTML
#'
#' Los comentarios los escribe cualquier persona en el formulario, así que todo
#' el texto se escapa. Si el comentario comienza con una dirección web
#' (`http://` o `https://`), esa dirección se convierte en un enlace y el texto
#' que sigue se muestra como texto normal.
#'
#' @param x vector de comentarios.
#' @return vector de caracteres con HTML seguro; los valores faltantes se
#'   mantienen como `NA`.
#' @keywords internal
format_comment <- function(x) {
  x <- as.character(x)
  escapar <- function(s) as.character(htmltools::htmlEscape(s, attribute = TRUE))
  vapply(x, function(comentario) {
    if (is.na(comentario)) return(NA_character_)
    enlace <- regmatches(comentario, regexpr("^https?://[^[:space:]]+", comentario, ignore.case = TRUE))
    if (length(enlace) == 0) return(escapar(comentario))
    resto <- substring(comentario, nchar(enlace) + 1)
    paste0("<a href='", escapar(enlace), "' target='_blank' rel='noopener noreferrer'>",
           escapar(enlace), "</a>", escapar(resto))
  }, character(1), USE.NAMES = FALSE)
}

#' Agregar el oponente a cada fila de persona-partida
#'
#' Las partidas se identifican por `partida` y no por la fecha y hora, porque dos
#' partidas distintas pueden tener la misma (p. ej. filas pegadas a mano en la
#' Google Sheet).
#'
#' @param partidas data frame con dos filas por partida y las columnas `partida`
#'   (identificador único), `color` (1 = negro, 2 = blanco) y `persona`.
#' @return el mismo data frame, con las filas en el mismo orden, más la columna
#'   `oponente`. Se detiene con un error si el identificador no permite encontrar
#'   exactamente un oponente.
#' @keywords internal
add_opponents <- function(partidas) {
  oponentes <- dplyr::transmute(partidas, partida, color = 3 - color, oponente = persona)
  dplyr::left_join(partidas, oponentes, by = c("partida", "color"), relationship = "one-to-one")
}

#' Quitar las partidas de una persona contra sí misma
#'
#' Son errores de ingreso: no se muestran ni entran en el cálculo de rating.
#'
#' @param partidas data frame con las columnas `persona` y `oponente`.
#' @return las filas en que `persona` y `oponente` no son la misma. Las filas sin
#'   alguno de los dos nombres se mantienen.
#' @keywords internal
remove_self_games <- function(partidas) {
  dplyr::filter(partidas, !dplyr::coalesce(persona == oponente, FALSE))
}

#' Descargar las partidas de la Google Sheet
#'
#' El enlace a la planilla es privado y no se escribe en el repositorio.
#'
#' @param sheet_url enlace a la Google Sheet.
#' @return la planilla de respuestas.
#' @keywords internal
read_games_sheet <- function(sheet_url) {
  if (!nzchar(sheet_url)) {
    stop("Falta la variable de entorno TENGEN_SHEET_URL con el enlace a la Google Sheet (ver README.md).",
         call. = FALSE)
  }
  gsheet::gsheet2tbl(sheet_url)
}

#' Preparar las partidas
#'
#' Transforma la planilla (una fila por partida) en una fila por persona y
#' partida. Las columnas se identifican por su posición.
#'
#' @param raw planilla con las 8 columnas de la Google Sheet y la fecha y hora
#'   como texto (`dd/mm/aaaa hh:mm:ss`).
#' @param name_fixes data frame con las columnas `variant` y `canonical`.
#' @inheritParams rating_to_rank
#' @return las filas por persona y partida, de la más reciente a la más antigua,
#'   con los comentarios listos para mostrarse como HTML.
#' @keywords internal
prepare_games <- function(raw, name_fixes = new_name_fixes(), params = rating_parameters()) {
  names(raw)[c(1, 3:8)] <- c("fecha_hora", "persona.1", "persona.2", "tablero", "handicap",
                             "victoria", "comentario")
  partidas <- raw %>%
    dplyr::select(fecha_hora, persona.1, persona.2, tablero, handicap, victoria, comentario)

  partidas$fecha_hora <- as.POSIXct(partidas$fecha_hora, format = "%d/%m/%Y %H:%M:%S", tz = "UTC")

  # identificador de cada partida (una por fila de la Google Sheet)
  partidas$partida <- seq_len(nrow(partidas))

  partidas <- partidas %>%
    dplyr::mutate(victoria = ifelse(victoria == "Negro", 1, 2)) %>%
    tidyr::pivot_longer(cols = c(persona.1, persona.2), names_to = "color", values_to = "persona") %>%
    dplyr::mutate(color = ifelse(color == "persona.1", 1, 2)) %>%
    dplyr::mutate(victoria = ifelse(color == victoria, 1, 0)) %>%
    dplyr::mutate(persona = apply_name_fixes(persona, name_fixes))

  # las partidas de una persona contra sí misma se quitan de todos los datos
  partidas <- add_opponents(partidas) %>%
    remove_self_games() %>%
    dplyr::mutate(color = ifelse(color == 1, "negro", "blanco")) %>%
    dplyr::mutate(comentario = format_comment(comentario)) %>%
    dplyr::select(fecha_hora, tablero, handicap, persona, color, oponente, victoria, comentario)

  # equivalencia de las piedras de handicap según el tamaño del tablero
  partidas %>%
    dplyr::mutate(handicap_factor = unname(params$handicap_factor[as.character(tablero)])) %>%
    dplyr::mutate(handicap_rating = handicap * handicap_factor * params$rating_por_unidad_handicap) %>%
    dplyr::arrange(dplyr::desc(fecha_hora))
}

#' Cargar todos los datos de la aplicación
#'
#' Descarga las partidas, las prepara y calcula los ratings.
#'
#' @inheritParams read_games_sheet
#' @inheritParams prepare_games
#' @param raw planilla ya cargada; por defecto se descarga de `sheet_url`.
#' @return una lista con `gamesdf` (una fila por persona y partida), `mydf` (una
#'   fila por partida, la de negras), `resultados` (ratings) y `history_long2`
#'   (evolución de los rangos).
#' @keywords internal
load_app_data <- function(sheet_url = Sys.getenv("TENGEN_SHEET_URL"),
                          name_fixes = parse_name_fixes(Sys.getenv("TENGEN_NAME_FIXES")),
                          raw = read_games_sheet(sheet_url)) {
  params <- rating_parameters()
  partidas <- prepare_games(raw, name_fixes, params)

  gamesdf <- partidas %>%
    dplyr::select(fecha_hora, tablero, handicap, persona, color, oponente, victoria, comentario)
  mydf <- dplyr::filter(partidas, color == "negro")

  calculo <- calculate_ratings(mydf, params)

  list(gamesdf = gamesdf, mydf = mydf, resultados = calculo$resultados,
       history_long2 = rating_history(calculo, params))
}
