# Flujo de trabajo con los datos del repositorio privado.

#' Rutas de los archivos de trabajo
#'
#' @param root carpeta de los datos (con las carpetas `data/`, `outputs/` y
#'   `config/`).
#' @param ratings_file nombre, dentro de `data/`, de la copia en Excel de la
#'   Google Sheet. Con `NULL` se usa la que exista con alguno de los nombres que
#'   Google le da (en inglés o en español); si están las dos, hay que indicarlo.
#' @param tournaments_file uno o más libros de torneos: rutas absolutas, o relativas
#'   a `data/` o a `root`. Con `NULL` se usan los de la columna `file` de
#'   `config/tournaments.csv` y, si no hay, `Torneos CMM 2026.xlsx`.
#' @return una lista con las rutas.
#' @keywords internal
tengen_paths <- function(root = ".", ratings_file = NULL, tournaments_file = NULL) {
  config <- file.path(root, "config", "tournaments.csv")
  if (is.null(tournaments_file)) {
    files <- unique(read_tournament_config(config)$file)
    files <- files[nzchar(files)]
    tournaments_file <- if (length(files)) files else "Torneos CMM 2026.xlsx"
  }
  locate <- function(f) {
    if (grepl("^([A-Za-z]:|/|~|\\\\)", f)) return(f)
    in_data <- file.path(root, "data", f)
    if (!file.exists(in_data) && file.exists(file.path(root, f))) file.path(root, f) else in_data
  }
  base <- "Club Tengen de Go - Registro de Partidas "
  # el archivo de salida tiene siempre el mismo nombre, para que la proteccion
  # contra descargas antiguas compare con la salida anterior
  output_name <- paste0(base, "(Responses).xlsx")
  if (is.null(ratings_file)) {
    candidates <- c(output_name, paste0(base, "(Respuestas).xlsx"))
    found <- candidates[file.exists(file.path(root, "data", candidates))]
    if (length(found) > 1) {
      stop("En data/ hay m\u00e1s de una copia de la planilla de partidas (",
           paste(found, collapse = "; "),
           "). Indicar cu\u00e1l usar con el argumento ratings_file.", call. = FALSE)
    }
    ratings_file <- if (length(found)) found else output_name
  }
  out <- function(f) file.path(root, "outputs", f)
  list(
    ratings = file.path(root, "data", ratings_file),
    tournaments = vapply(tournaments_file, locate, character(1), USE.NAMES = FALSE),
    tournaments_config = config,
    duplicates = file.path(root, "config", "duplicates.csv"),
    duplicates_report = out("posibles_duplicados.csv"),
    name_fixes = file.path(root, "config", "name_fixes.csv"),
    outputs_dir = file.path(root, "outputs"),
    index = out("player_index.xlsx"),
    output = out(output_name),
    archive = out("excluded_games.xlsx"),   # filas quitadas por jugadores excluidos
    log = out("consolidation_log.csv"),
    report = out("tournament_import_report.csv")
  )
}

#' Detenerse si falta un archivo de entrada
#'
#' @param ... rutas que deben existir.
#' @return se usa por su efecto.
#' @keywords internal
check_inputs <- function(...) {
  paths <- c(...)
  if (any(!file.exists(paths))) {
    stop("No se encontr\u00f3: ", paste(paths[!file.exists(paths)], collapse = "; "),
         ". Revisar el argumento root y los nombres de los archivos.", call. = FALSE)
  }
}

#' Construir o actualizar el índice de jugadores
#'
#' Crea o actualiza `outputs/player_index.xlsx`, con las hojas `index`,
#' `decisions`, `renames`, `excluded` y `lookup`. Se mantienen los
#' identificadores, las decisiones y los cambios de nombre anteriores. Las
#' correcciones de nombres se leen de `config/name_fixes.csv`.
#'
#' @inheritParams tengen_paths
#' @return de forma invisible, las tablas del índice. Escribe el índice e imprime
#'   un resumen.
#' @examples
#' \dontrun{
#' update_player_index("ruta/a/Tengen-Go")
#' }
#' @export
update_player_index <- function(root = ".", ratings_file = NULL, tournaments_file = NULL) {
  paths <- tengen_paths(root, ratings_file, tournaments_file)
  check_inputs(paths$ratings, paths$tournaments)
  fixes <- normalize_name_fixes(read_name_fixes(paths$name_fixes))

  ratings <- read_ratings(paths$ratings)
  if (file.exists(paths$archive)) {
    ratings <- combine_ratings_archive(ratings, read_ratings(paths$archive))
  }
  name_table <- read_name_fixes(paths$name_fixes)
  config <- read_tournament_config(paths$tournaments_config)
  games <- read_all_tournaments(paths$tournaments, config = config, name_fixes = name_table)
  t_names <- tournament_names_in(paths$tournaments, config, name_table)
  t_full <- attr(t_names, "full")
  duplicates <- read_duplicates(paths$duplicates)

  # se mantienen los identificadores, decisiones y cambios de nombre anteriores
  prior <- list(lookup = NULL, decisions = NULL, renames = NULL)
  if (file.exists(paths$index)) {
    sheets <- readxl::excel_sheets(paths$index)
    rd <- function(s) as.data.frame(readxl::read_excel(paths$index, sheet = s, col_types = "text"))
    for (s in names(prior)) if (s %in% sheets) prior[[s]] <- rd(s)
  }

  r_names <- c(ratings[[3]], ratings[[4]])
  # La primera pasada (sin exclusiones) da un identificador a cada nombre, para
  # saber qué partidas de torneo son nuevas. La segunda cuenta las partidas de
  # cada jugador y excluye a quienes tienen un solo nombre y pocas partidas.
  pass1 <- build_player_index(r_names, t_names, prior$lookup, prior$decisions, prior$renames,
                              min_games = 0, name_fixes = fixes, full_names = t_full)
  # import_tournaments() avisa de las filas de duplicates.csv sin partida
  t_games <- suppressWarnings(new_tournament_names(ratings, games, pass1$lookup, duplicates))
  # las decisiones de la primera pasada ya tienen anotadas las que no se pudieron aplicar
  decisions <- if (is.null(prior$decisions)) NULL else pass1$decisions
  res <- build_player_index(r_names, t_names, pass1$lookup, decisions, prior$renames,
                            tournament_games = t_games, name_fixes = fixes, full_names = t_full)

  dir.create(paths$outputs_dir, showWarnings = FALSE)
  wb <- openxlsx::createWorkbook()
  for (s in c("index", "decisions", "renames", "excluded", "lookup")) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, res[[s]])
    openxlsx::setColWidths(wb, s, cols = seq_len(ncol(res[[s]])), widths = "auto")
    openxlsx::freezePane(wb, s, firstRow = TRUE)
  }
  openxlsx::saveWorkbook(wb, paths$index, overwrite = TRUE)

  cat(sprintf("%d players excluded (a single name and fewer than %d games): see sheet 'excluded'. Add a surname in sheet 'renames' to bring one back.\n",
              nrow(res$excluded), MIN_GAMES_ONE_NAME))
  n_review <- sum(res$index$needs_review)
  cat(sprintf("Player index written to %s: %d players (%d linked, %d ratings only, %d tournament only).\n",
              paths$index, nrow(res$index), sum(res$index$status == "linked"),
              sum(res$index$status == "ratings_only"), sum(res$index$status == "tournament_only")))
  if (n_review > 0) {
    cat(sprintf("%d tournament players have possible matches to review: open sheet 'decisions', fill 'merge_into' where they are the same person, then run update_player_index() again.\n", n_review))
  }
  invisible(res)
}

#' Agregar los torneos a las partidas
#'
#' Escribe en `outputs/` la planilla consolidada (misma hoja y columnas que la
#' Google Sheet), las filas excluidas (`excluded_games.xlsx`), el reporte de las
#' partidas de torneo (`tournament_import_report.csv`) y una línea en
#' `consolidation_log.csv`. Antes hay que ejecutar [update_player_index()].
#'
#' @inheritParams tengen_paths
#' @param allow_unresolved si es `TRUE`, los jugadores de torneo con
#'   coincidencias posibles sin resolver se tratan como personas distintas; si no,
#'   la función se detiene.
#' @param force si es `TRUE`, sobrescribe la salida anterior aunque tenga filas
#'   que no están en los datos de entrada.
#' @return de forma invisible, una lista con `output` (las filas escritas),
#'   `report` y `dropped` (las filas excluidas).
#' @examples
#' \dontrun{
#' import_tournaments("ruta/a/Tengen-Go")
#' }
#' @export
import_tournaments <- function(root = ".", ratings_file = NULL, tournaments_file = NULL,
                               allow_unresolved = FALSE, force = FALSE) {
  paths <- tengen_paths(root, ratings_file, tournaments_file)
  if (!file.exists(paths$index)) stop("Run update_player_index() first.", call. = FALSE)
  check_inputs(paths$ratings, paths$tournaments)
  # las correcciones ya estan en el indice; se comprueba que el archivo exista y sea valido
  read_name_fixes(paths$name_fixes)

  lookup <- as.data.frame(readxl::read_excel(paths$index, sheet = "lookup", col_types = "text"))
  index  <- as.data.frame(readxl::read_excel(paths$index, sheet = "index"))

  # revision de nombres: los jugadores con un solo nombre y pocas partidas ya deben
  # estar excluidos (si no, el indice esta desactualizado); el resto solo da aviso
  one_word_rows <- !grepl(" ", trimws(index$recommended_name))
  if (any(one_word_rows & index$n_games_total < MIN_GAMES_ONE_NAME)) {
    stop("The index has single-name players with fewer than ", MIN_GAMES_ONE_NAME,
         " games: run update_player_index() again.", call. = FALSE)
  }
  one_word <- index$recommended_name[one_word_rows]
  if (length(one_word) > 0) {
    warning(sprintf("%d players have a recommended name without a surname (fill in 'new_name' in sheet 'renames'): %s%s",
                    length(one_word), paste(head(one_word, 15), collapse = ", "),
                    if (length(one_word) > 15) ", ..." else ""), call. = FALSE)
  }
  rk <- normalize_name(index$recommended_name)
  if (anyDuplicated(rk) > 0) {
    warning("Different player_ids share the same recommended name (merge them in sheet 'decisions'): ",
            paste(unique(index$recommended_name[rk %in% rk[duplicated(rk)]]), collapse = ", "), call. = FALSE)
  }

  ratings <- read_ratings(paths$ratings)
  n_input <- nrow(ratings)
  if (file.exists(paths$archive)) {
    ratings <- combine_ratings_archive(ratings, read_ratings(paths$archive))
  }
  n_archive <- nrow(ratings) - n_input
  games <- read_all_tournaments(paths$tournaments,
                                config = read_tournament_config(paths$tournaments_config),
                                name_fixes = read_name_fixes(paths$name_fixes))

  # jugadores que todavia esperan una decision
  pending <- index[index$needs_review %in% c(TRUE, "TRUE"), ]
  used <- unique(c(games$black_name, games$white_name))
  pending <- pending[vapply(pending$tournament_names, function(x) any(strsplit(x, "; ")[[1]] %in% used), logical(1)), ]
  if (nrow(pending) > 0 && !allow_unresolved) {
    stop(sprintf(paste0("%d players in the tournament data have possible matches still unresolved ",
                        "(sheet 'decisions' of %s): %s.\nResolve them and run update_player_index() again, ",
                        "or use allow_unresolved = TRUE to treat them as separate players."),
                 nrow(pending), paths$index, paste(pending$recommended_name, collapse = ", ")), call. = FALSE)
  }

  res <- merge_tournament_games(ratings, games, lookup, read_duplicates(paths$duplicates))
  drop <- ratings_excluded_rows(ratings, lookup)
  dropped <- ratings[drop, ]                      # nombres originales, se guardan en el archivo
  # res$ratings trae los colores corregidos de importaciones anteriores
  old <- apply_recommended_names(res$ratings[!drop, ], lookup)
  unknown <- attr(resolve_names(c(ratings[[3]], ratings[[4]]), "ratings", lookup), "unknown")
  if (length(unknown)) {
    warning("Names in the ratings data missing from the index (run update_player_index() again): ",
            paste(unknown, collapse = ", "), call. = FALSE)
  }
  out <- rbind(old, res$new_rows)
  out <- out[order(out[[1]]), ]

  # Proteccion: no sobrescribir una salida anterior con datos a los que les faltan
  # filas (que no son de torneos), p. ej. si se usa por error una descarga antigua.
  if (file.exists(paths$output) && !force) {
    prev <- read_ratings(paths$output)
    prev <- prev[!grepl("^torneo", normalize_name(ifelse(is.na(prev[[8]]), "", prev[[8]]))), ]
    lost <- prev[time_missing(prev[[1]], c(out[[1]], ratings[[1]])), ]
    if (nrow(lost) > 0) {
      stop(sprintf(paste0("%d rows of the existing %s are not in the input data (is the input an older ",
                          "download?). Nothing was written. Use force = TRUE to overwrite anyway."),
                   nrow(lost), paths$output), call. = FALSE)
    }
  }

  dir.create(paths$outputs_dir, showWarnings = FALSE)
  write_ratings_workbook(out, paths$output)
  write_ratings_workbook(dropped, paths$archive)
  log_row <- data.frame(date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), input_rows = n_input,
                        archive_rows_used = n_archive, output_rows = nrow(out),
                        dropped_historical_rows = nrow(dropped),
                        dropped_tournament_games = sum(res$report$status == "excluded"),
                        added_tournament_rows = nrow(res$new_rows))
  utils::write.table(log_row, paths$log, sep = ",", row.names = FALSE,
                     col.names = !file.exists(paths$log), append = file.exists(paths$log),
                     fileEncoding = "UTF-8")
  utils::write.csv(res$report, paths$report, row.names = FALSE, fileEncoding = "UTF-8")

  tab <- table(res$report$status)
  cat(sprintf("Wrote %s: %d historical rows + %d new tournament rows.\n", paths$output, nrow(old), nrow(res$new_rows)))
  print(tab)
  if (any(res$report$colour == "drawn")) {
    cat(sprintf("Unknown colours drawn: %d games, %d rows from earlier imports corrected.\n",
                sum(res$report$colour == "drawn"), sum(res$report$recoloured)))
  }
  cat(sprintf("Dropped %d historical rows and %d tournament games involving excluded players (single name, fewer than %d games).\nHistorical rows are saved in %s: keep that file. A player comes back when they get a surname ('renames') or %d games.\n",
              nrow(dropped), sum(res$report$status == "excluded"), MIN_GAMES_ONE_NAME, paths$archive, MIN_GAMES_ONE_NAME))
  cat(sprintf("Details per game: %s\n", paths$report))
  if ("conflict" %in% names(tab)) cat("WARNING: games flagged 'conflict' were NOT added; check them in the report.\n")
  invisible(list(output = out, report = res$report, dropped = dropped))
}

#' Revisar los jugadores nuevos o por formalizar
#'
#' Las personas nuevas se agregan registrando sus partidas con nombre y apellido
#' en el formulario habitual. Esta función muestra los nombres de las partidas
#' que todavía hay que formalizar en el índice. No escribe ningún archivo.
#'
#' @inheritParams tengen_paths
#' @return un data frame con una fila por nombre pendiente: `name`; `games`
#'   (partidas en que aparece); `status` (`"not_in_index"`: no está en el índice;
#'   `"excluded"`: jugador excluido; `"one_word"`: falta el apellido);
#'   `player_id`; y `same_as` (para un nombre que no está en el índice, el
#'   identificador del jugador con el que se uniría automáticamente).
#' @examples
#' \dontrun{
#' report_new_players("ruta/a/Tengen-Go")
#' }
#' @export
report_new_players <- function(root = ".", ratings_file = NULL) {
  paths <- tengen_paths(root, ratings_file)
  if (!file.exists(paths$index)) stop("Run update_player_index() first.", call. = FALSE)
  check_inputs(paths$ratings)
  fixes <- normalize_name_fixes(read_name_fixes(paths$name_fixes))

  ratings <- read_ratings(paths$ratings)
  if (file.exists(paths$archive)) {
    ratings <- combine_ratings_archive(ratings, read_ratings(paths$archive))
  }
  lookup <- as.data.frame(readxl::read_excel(paths$index, sheet = "lookup", col_types = "text"))

  used <- trimws(c(ratings[[3]], ratings[[4]]))
  counts <- table(used[!is.na(used) & nzchar(used)])
  name <- as.character(names(counts))

  l <- lookup[lookup$source == "ratings", ]
  i <- match(name, l$name_variant)
  # despues de consolidar, la planilla usa los nombres recomendados
  by_recommended <- match(name, lookup$recommended_name)
  row <- lookup[by_recommended, c("player_id", "recommended_name", "excluded")]
  row[!is.na(i), ] <- l[i[!is.na(i)], c("player_id", "recommended_name", "excluded")]

  status <- rep(NA_character_, length(name))
  status[!is.na(row$player_id) & !grepl(" ", trimws(row$recommended_name))] <- "one_word"
  status[row$excluded %in% c(TRUE, "TRUE")] <- "excluded"
  status[is.na(row$player_id)] <- "not_in_index"

  keys <- name_key(lookup$name_variant[lookup$source == "ratings"], fixes)
  same <- l$player_id[match(name_key(name, fixes), keys)]
  same[!is.na(row$player_id)] <- NA

  res <- data.frame(name = name, games = as.integer(counts), status = status,
                    player_id = row$player_id, same_as = same, stringsAsFactors = FALSE)
  res <- res[!is.na(res$status), ]
  res <- res[order(res$status, -res$games, res$name), ]
  rownames(res) <- NULL
  res
}

#' Buscar partidas de torneo que pueden estar ya registradas
#'
#' Algunas partidas se ingresan en la planilla días o meses después, sin la etiqueta
#' del torneo. Entre las partidas de torneo que [import_tournaments()] agregaría,
#' busca filas de la planilla del mismo par de personas a no más de `window_days`
#' días, y escribe `outputs/posibles_duplicados.csv`. Quien usa la función decide y
#' anota en `config/duplicates.csv` las filas que correspondan, con la columna
#' `decision` en `duplicate` (ya registrada) o `distinct` (otra partida). Antes hay
#' que ejecutar [update_player_index()].
#'
#' @inheritParams tengen_paths
#' @param window_days diferencia máxima en días entre el torneo y la fila.
#' @return de forma invisible, la tabla escrita: una fila por candidata, con
#'   `suggestion` (`duplicate`: mismo ganador y tablero, hasta 1 día; `review`:
#'   revisar).
#' @examples
#' \dontrun{
#' find_duplicate_games("ruta/a/Tengen-Go")
#' }
#' @export
find_duplicate_games <- function(root = ".", ratings_file = NULL, tournaments_file = NULL,
                                 window_days = 21) {
  paths <- tengen_paths(root, ratings_file, tournaments_file)
  if (!file.exists(paths$index)) stop("Run update_player_index() first.", call. = FALSE)
  check_inputs(paths$ratings, paths$tournaments)
  ratings <- read_ratings(paths$ratings)
  if (file.exists(paths$archive)) {
    ratings <- combine_ratings_archive(ratings, read_ratings(paths$archive))
  }
  games <- read_all_tournaments(paths$tournaments,
                                config = read_tournament_config(paths$tournaments_config),
                                name_fixes = read_name_fixes(paths$name_fixes))
  lookup <- as.data.frame(readxl::read_excel(paths$index, sheet = "lookup", col_types = "text"))
  res <- possible_duplicates(ratings, games, lookup, read_duplicates(paths$duplicates), window_days)
  dir.create(paths$outputs_dir, showWarnings = FALSE)
  utils::write.csv(res, paths$duplicates_report, row.names = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("%d possible duplicates written to %s.\n", nrow(res), paths$duplicates_report))
  invisible(res)
}
