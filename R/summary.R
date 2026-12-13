# Resumen de una actualización.

#' Partidas previas para contar como persona establecida
#' @keywords internal
ESTABLISHED_GAMES <- 50

#' Convertir rangos en grados
#'
#' Un rango 0 o mayor es dan (rango 0.5 es 1d); los menores son kyu.
#'
#' @param rango vector de rangos.
#' @return grados como `"3k"` o `"1d"`; `NA` si no hay rango.
#' @keywords internal
rank_to_grade <- function(rango) {
  ifelse(is.na(rango), NA_character_,
         ifelse(rango >= 0, paste0(floor(rango) + 1, "d"), paste0(ceiling(-rango), "k")))
}

#' Comparar los ratings antes y después de una actualización
#'
#' @param before,after tablas de ratings, como `resultados` de [load_app_data()].
#' @param identify función que entrega el identificador de cada nombre.
#' @return una fila por persona, con `z` (cambio de rating / desviación anterior),
#'   `lectura` (`normal` hasta 1, `notable` hasta 2, `inusual`; `nueva`) y
#'   `cambia_grado`.
#' @keywords internal
compare_ratings <- function(before, after, identify) {
  # una fila por persona; con varias variantes, la que tiene más partidas
  prepare <- function(res) {
    res <- as.data.frame(res)
    res$posicion <- rank(-res$rating, ties.method = "min")
    res$id <- identify(res$persona)
    res <- res[order(res$id, -res$partidos), ]
    others <- tapply(res$persona, res$id, function(v) paste(v[-1], collapse = "; "))
    res <- res[!duplicated(res$id), ]
    res$others <- unname(others[res$id])
    res
  }
  a <- prepare(before)
  d <- prepare(after)
  ids <- union(d$id, a$id)
  i <- match(ids, a$id)
  j <- match(ids, d$id)
  dev <- "desviaci\u00f3n"
  r <- data.frame(
    player_id = ids,
    nombre = ifelse(is.na(j), a$persona[i], d$persona[j]),
    otras_variantes_antes = a$others[i],
    partidas_antes = a$partidos[i], rating_antes = a$rating[i], desviacion_antes = a[[dev]][i],
    rango_antes = a$rango[i], grado_antes = rank_to_grade(a$rango[i]), posicion_antes = a$posicion[i],
    partidas_despues = d$partidos[j], rating_despues = d$rating[j], desviacion_despues = d[[dev]][j],
    rango_despues = d$rango[j], grado_despues = rank_to_grade(d$rango[j]),
    posicion_despues = d$posicion[j], stringsAsFactors = FALSE)
  r$cambio_partidas <- r$partidas_despues - r$partidas_antes
  r$cambio_rating <- r$rating_despues - r$rating_antes
  r$cambio_rango <- round(r$rango_despues - r$rango_antes, 1)
  r$z <- round(r$cambio_rating / r$desviacion_antes, 2)
  r$lectura <- ifelse(is.na(r$z), ifelse(is.na(r$partidas_antes), "nueva", "ya no aparece"),
                      ifelse(abs(r$z) <= 1, "normal", ifelse(abs(r$z) <= 2, "notable", "inusual")))
  r$cambia_grado <- ifelse(is.na(r$z), NA, ifelse(r$grado_antes == r$grado_despues, "no", "si"))
  r[order(-r$rating_despues), ]
}

#' Resumir una actualización de los datos
#'
#' Compara la planilla de entrada (`data/`) con la consolidada (`outputs/`) y
#' escribe `outputs/AAAAMMDDHHMM_resumen_actualizacion.xlsx` con las hojas
#' `resumen`, `partidas_por_torneo`, `jugadores_nuevos` y `ratings` (rating, grado
#' y posición antes y después, y cambios inusuales). La fecha y hora del nombre
#' evitan pisar un resumen anterior. Antes hay que ejecutar
#' [import_tournaments()].
#'
#' @inheritParams tengen_paths
#' @param name_fixes_before archivo de correcciones de nombres para los datos de
#'   entrada; por defecto, `config/name_fixes.csv`.
#' @return de forma invisible, las tablas escritas, con la ruta en el atributo
#'   `path`.
#' @examples
#' \dontrun{
#' summarize_update("ruta/a/Tengen-Go")
#' }
#' @export
summarize_update <- function(root = ".", ratings_file = NULL, name_fixes_before = NULL) {
  paths <- tengen_paths(root, ratings_file)
  if (!file.exists(paths$output)) stop("Run import_tournaments() first.", call. = FALSE)
  check_inputs(paths$ratings, paths$index, paths$report)
  path <- file.path(paths$outputs_dir,
                    paste0(format(Sys.time(), "%Y%m%d%H%M"), "_resumen_actualizacion.xlsx"))
  if (file.exists(path)) stop("Ya existe ", path, ": esperar un minuto y repetir.", call. = FALSE)
  if (is.null(name_fixes_before)) name_fixes_before <- paths$name_fixes

  before_raw <- read_ratings(paths$ratings)
  after_raw <- read_ratings(paths$output)
  calculate <- function(raw, fixes) {
    raw[[1]] <- format(raw[[1]], "%d/%m/%Y %H:%M:%S", tz = "UTC")
    load_app_data(name_fixes = read_name_fixes(fixes), raw = raw)$resultados
  }

  lookup <- as.data.frame(readxl::read_excel(paths$index, sheet = "lookup", col_types = "text"))
  keys <- normalize_name_fixes(read_name_fixes(paths$name_fixes))
  identify <- function(x) {
    l <- lookup[lookup$source == "ratings", ]
    id <- l$player_id[match(x, l$name_variant)]
    miss <- is.na(id)
    id[miss] <- lookup$player_id[match(x[miss], lookup$recommended_name)]
    miss <- is.na(id)
    id[miss] <- lookup$player_id[match(name_key(x[miss], keys), name_key(lookup$recommended_name, keys))]
    ifelse(is.na(id), x, id)
  }
  ratings <- compare_ratings(calculate(before_raw, name_fixes_before),
                             calculate(after_raw, paths$name_fixes), identify)

  report <- utils::read.csv(paths$report, fileEncoding = "UTF-8")
  if (is.null(report$title)) report$title <- report$sheet
  tournaments <- unique(report[, c("sheet", "title", "date")])
  count <- function(status) {
    vapply(tournaments$sheet, function(s) sum(report$sheet == s & report$status %in% status),
           integer(1), USE.NAMES = FALSE)
  }
  tournaments <- data.frame(
    hoja = tournaments$sheet, torneo = tournaments$title, fecha = as.Date(tournaments$date),
    en_la_fuente = count(unique(report$status)), agregadas = count("new"),
    excluidas = count("excluded"), conflictos = count("conflict"),
    ya_registradas = count("duplicate"))
  tournaments <- tournaments[order(tournaments$fecha), ]

  added <- report[report$status == "new", ]
  new_players <- ratings[ratings$lectura == "nueva", c("player_id", "nombre", "partidas_despues")]
  new_players$torneos <- vapply(new_players$nombre, function(n) {
    paste(unique(added$title[added$black == n | added$white == n]), collapse = "; ")
  }, character(1))
  new_players <- new_players[order(new_players$nombre), ]
  names(new_players)[3] <- "partidas_agregadas"

  established <- ratings[!is.na(ratings$z) & ratings$partidas_antes >= ESTABLISHED_GAMES, ]
  drawn <- if (is.null(report$colour)) 0L else
    sum(report$recoloured | (report$colour == "drawn" & report$status == "new"))
  overview <- data.frame(
    indicador = c("Partidas antes", "Partidas despu\u00e9s", "Partidas de torneo agregadas",
                  "Filas de la planilla quitadas (jugadores excluidos)", "Personas antes",
                  "Personas despu\u00e9s", "Personas nuevas", "Cambios notables (1 < |z| <= 2)",
                  "Cambios inusuales (|z| > 2)", "Personas que cambian de grado",
                  sprintf("Mediana del cambio de rating (%d+ partidas previas)", ESTABLISHED_GAMES),
                  "Partidas con colores sorteados en esta actualizaci\u00f3n"),
    valor = c(nrow(before_raw), nrow(after_raw), nrow(added),
              nrow(before_raw) + nrow(added) - nrow(after_raw),
              sum(!is.na(ratings$partidas_antes)), sum(!is.na(ratings$partidas_despues)),
              nrow(new_players), sum(ratings$lectura == "notable"), sum(ratings$lectura == "inusual"),
              sum(ratings$cambia_grado == "si", na.rm = TRUE),
              if (nrow(established)) stats::median(established$cambio_rating) else NA,
              drawn))

  sheets <- list(resumen = overview, partidas_por_torneo = tournaments,
                 jugadores_nuevos = new_players, ratings = ratings)
  wb <- openxlsx::createWorkbook()
  for (s in names(sheets)) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, sheets[[s]],
                        headerStyle = openxlsx::createStyle(textDecoration = "bold"))
    openxlsx::setColWidths(wb, s, cols = seq_len(ncol(sheets[[s]])), widths = "auto")
    openxlsx::freezePane(wb, s, firstRow = TRUE)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = FALSE)
  print(overview, row.names = FALSE)
  cat(sprintf("Details in %s\n", path))
  attr(sheets, "path") <- path
  invisible(sheets)
}
