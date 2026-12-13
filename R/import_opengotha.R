# Lectura de torneos.
#
# Expected layout of every sheet: a header row whose first cell is "Num" (columns
# Num, Name or Nombre + Apellido, "R 1", "R 2", ...) and one row per player.
# OpenGotha also writes the title in cell A1 and, below the table, a cell
# starting with "OpenGotha" with the date directly below it (Excel date/time or
# text like "24/01/2026 18:32:00"). Title and date can also come from
# config/tournaments.csv.

#' Leer una celda de resultado de OpenGotha
#'
#' @param x contenido de la celda, p. ej. `"12+"`, `"4-/w0"` o `"0+"` (descanso).
#' @return `NULL` si la celda está vacía; si no, una lista con `opponent`,
#'   `result`, `colour` y `handicap`. Se detiene con celdas no reconocidas y con
#'   empates. Con oponente 0 no hay partida, así que `"0="` no es un empate.
#' @keywords internal
parse_result_cell <- function(x) {
  x <- trimws(as.character(x))
  if (is.na(x) || x == "") return(NULL)
  m <- regmatches(x, regexec("^(\\d+)([+=-])(?:/([bw])(\\d+))?$", x))[[1]]
  if (length(m) == 0) stop(sprintf("Unrecognised result cell: '%s'", x), call. = FALSE)
  if (m[3] == "=" && as.integer(m[2]) != 0) {
    stop(sprintf("Draws are not supported (cell '%s')", x), call. = FALSE)
  }
  list(opponent = as.integer(m[2]), result = m[3],
       colour = if (m[4] == "") NA_character_ else m[4],
       handicap = if (m[5] == "") NA_integer_ else as.integer(m[5]))
}

#' Encontrar la fecha del torneo
#'
#' @param raw matriz con el contenido de una hoja de torneo.
#' @return la fecha escrita debajo de la celda que comienza con `OpenGotha`, o `NA`.
#' @keywords internal
find_opengotha_date <- function(raw) {
  hit <- which(grepl("^OpenGotha", raw))
  if (length(hit) == 0) return(as.Date(NA))
  pos <- arrayInd(hit[1], dim(raw))
  if (pos[1, 1] + 1 > nrow(raw)) return(as.Date(NA))
  v <- raw[pos[1, 1] + 1, pos[1, 2]]
  if (is.na(v)) return(as.Date(NA))
  num <- suppressWarnings(as.numeric(v))
  if (!is.na(num)) return(as.Date(floor(num), origin = "1899-12-30"))
  as.Date(as.POSIXct(v, format = "%d/%m/%Y %H:%M:%S", tz = "UTC"))
}

#' Determinar el tamaño del tablero
#'
#' @param ... textos donde buscar (nombre de la hoja y título del torneo).
#' @return `"9 x 9"`, `"13 x 13"` o `"19 x 19"` (este último si no se encuentra).
#' @keywords internal
detect_board <- function(...) {
  for (s in c(...)) {
    m <- regmatches(s, regexec("(9|13|19) ?x ?(9|13|19)", s))[[1]]
    if (length(m) && m[2] == m[3]) return(sprintf("%s x %s", m[2], m[2]))
  }
  "19 x 19"
}

#' Leer la tabla de una hoja de torneo
#'
#' La tabla necesita una fila de encabezado cuya primera celda es `Num`, con las
#' columnas `R 1`, `R 2`, ... y los nombres en `Nombre` y `Apellido` o en `Name`
#' (`APELLIDO NOMBRE`). Si están `Nombre` y `Apellido`, se usan esas columnas, con
#' las correcciones de `name_fixes`.
#'
#' @param path ruta del libro de Excel.
#' @param sheet nombre de la hoja.
#' @param name_fixes data frame con las columnas `variant` y `canonical`.
#' @return `NULL` (con un aviso) si la hoja está vacía; si no, una lista con `raw`,
#'   `header_row`, `header`, `rows` (filas de jugadores), `name` (en formato
#'   `APELLIDO NOMBRE`) y `full` (`Nombre Apellido`; `NA` si no se conoce la
#'   división).
#' @keywords internal
read_tournament_table <- function(path, sheet, name_fixes = new_name_fixes()) {
  raw <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal"))
  raw <- as.matrix(raw)
  if (all(is.na(raw))) {
    warning(sprintf("Sheet '%s' is empty: skipped", sheet), call. = FALSE)
    return(NULL)
  }
  hdr <- which(raw[, 1] == "Num")[1]
  if (is.na(hdr)) stop(sprintf("Sheet '%s': header row (first cell 'Num') not found", sheet), call. = FALSE)
  header <- trimws(raw[hdr, ])
  split <- all(c("Nombre", "Apellido") %in% header)
  if ((!split && !"Name" %in% header) || !any(grepl("^R ?[0-9]+$", header))) {
    stop(sprintf("Sheet '%s': columns 'Name' (or 'Nombre' and 'Apellido') and 'R 1'... not found", sheet),
         call. = FALSE)
  }
  rows <- integer()
  r <- hdr + 1
  while (r <= nrow(raw) && !is.na(suppressWarnings(as.numeric(raw[r, 1])))) {
    rows <- c(rows, r)
    r <- r + 1
  }
  if (split) {
    nombre <- trimws(raw[rows, which(header == "Nombre")[1]])
    apellido <- trimws(raw[rows, which(header == "Apellido")[1]])
    completo <- paste(nombre, apellido)
    corregido <- apply_name_fixes(completo, name_fixes)
    cambia <- corregido != completo
    nombre[cambia] <- sub(" [^ ]+$", "", corregido[cambia])
    apellido[cambia] <- sub("^.* ", "", corregido[cambia])
    name <- paste(apellido, nombre)
    full <- stringi::stri_trans_totitle(paste(nombre, apellido))
  } else {
    name <- trimws(raw[rows, which(header == "Name")[1]])
    full <- rep(NA_character_, length(name))
  }
  list(raw = raw, header_row = hdr, header = header, rows = rows, name = name, full = full)
}

#' Leer una hoja de torneo
#'
#' @inheritParams read_tournament_table
#' @param title,date título y fecha del torneo; si son `NA` se toman de la hoja (la
#'   celda A1, o el nombre de la hoja si no hay título; la fecha bajo `OpenGotha`).
#' @return un data frame con una fila por partida, o `NULL` si no hay partidas.
#' @keywords internal
read_opengotha_sheet <- function(path, sheet, title = NA_character_, date = as.Date(NA),
                                 name_fixes = new_name_fixes()) {
  t <- read_tournament_table(path, sheet, name_fixes)
  if (is.null(t)) return(NULL)
  raw <- t$raw
  rows <- t$rows
  header <- t$header
  r_cols <- which(grepl("^R ?[0-9]+$", header))
  if (is.na(title)) title <- if (t$header_row > 1 && !is.na(raw[1, 1])) raw[1, 1] else sheet
  if (is.na(date)) date <- find_opengotha_date(raw)
  if (is.na(date)) {
    stop(sprintf(paste0("Sheet '%s': tournament date not found (expected below the 'OpenGotha' cell, ",
                        "or in config/tournaments.csv)"), sheet), call. = FALSE)
  }
  players <- data.frame(num = as.integer(as.numeric(raw[rows, 1])), name = t$name,
                        stringsAsFactors = FALSE)

  ent <- list()
  for (k in seq_along(rows)) for (cc in r_cols) {
    p <- parse_result_cell(raw[rows[k], cc])
    if (is.null(p) || p$opponent == 0) next   # empty cell or bye
    rnd <- as.integer(sub("^R ?", "", header[cc]))
    ent[[length(ent) + 1]] <- data.frame(num = players$num[k], round = rnd, opp = p$opponent,
                                         result = p$result, colour = p$colour, handicap = p$handicap,
                                         stringsAsFactors = FALSE)
  }
  if (length(ent) == 0) return(NULL)
  ent <- do.call(rbind, ent)
  ent$lo <- pmin(ent$num, ent$opp); ent$hi <- pmax(ent$num, ent$opp)
  ent$key <- paste(ent$round, ent$lo, ent$hi)
  ent <- ent[order(ent$key, ent$num != ent$lo), ]   # lower-numbered player's entry first

  board <- detect_board(sheet, title)
  games <- list()
  for (key in unique(ent$key)) {
    e <- ent[ent$key == key, ]
    a <- e[1, ]
    if (nrow(e) > 1) {
      b <- e[2, ]
      if (a$result == b$result) {
        warning(sprintf("Sheet '%s' round %d: players %d and %d have inconsistent results", sheet, a$round, a$lo, a$hi), call. = FALSE)
      }
    } else {
      warning(sprintf("Sheet '%s' round %d: game %d-%d has no reciprocal cell", sheet, a$round, a$lo, a$hi), call. = FALSE)
      b <- NULL
    }
    lo_wins <- if (a$num == a$lo) a$result == "+" else a$result == "-"
    # colour of the lower-numbered player ("b"/"w"/NA)
    col_lo <- NA_character_
    for (x in list(a, b)) if (!is.null(x) && is.na(col_lo) && !is.na(x$colour)) {
      col_lo <- if (x$num == x$lo) x$colour else c(b = "w", w = "b")[[x$colour]]
    }
    colour_known <- !is.na(col_lo)
    # sin color: orientación provisional (número menor con negras), independiente
    # del resultado; merge_tournament_games() sortea los colores
    lo_black <- !colour_known || col_lo == "b"
    hc <- c(a$handicap, if (!is.null(b)) b$handicap)
    hc <- if (all(is.na(hc))) 0L else hc[!is.na(hc)][1]
    black <- if (lo_black) a$lo else a$hi
    white <- if (lo_black) a$hi else a$lo
    black_wins <- (black == a$lo) == lo_wins
    games[[length(games) + 1]] <- data.frame(
      sheet = sheet, title = title, date = date, round = a$round,
      black_num = black, white_num = white,
      black_name = players$name[match(black, players$num)],
      white_name = players$name[match(white, players$num)],
      winner = if (black_wins) "Negro" else "Blanco", board = board,
      handicap = hc, colour_known = colour_known, stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, games)
  out[order(out$round, out$black_num), ]
}

#' Leer la configuración de los torneos
#'
#' @param path ruta de `config/tournaments.csv` (opcional), con la columna `sheet` y,
#'   si se quiere, `file` (nombre del libro), `title` y `date` (`aaaa-mm-dd` o
#'   `dd/mm/aaaa`).
#' @return un data frame con las columnas `file`, `sheet`, `title` y `date`; sin
#'   filas si el archivo no existe.
#' @keywords internal
read_tournament_config <- function(path) {
  empty <- data.frame(file = character(), sheet = character(), title = character(),
                      date = as.Date(character()), stringsAsFactors = FALSE)
  if (!file.exists(path)) return(empty)
  d <- utils::read.csv(path, colClasses = "character", fileEncoding = "UTF-8-BOM",
                       strip.white = TRUE, check.names = FALSE)
  if (!"sheet" %in% names(d)) stop("El archivo ", path, " debe tener la columna 'sheet'.", call. = FALSE)
  if (nrow(d) == 0) return(empty)
  for (col in c("file", "title", "date")) if (is.null(d[[col]])) d[[col]] <- ""
  date <- as.Date(d$date, format = "%Y-%m-%d")
  slash <- grepl("/", d$date)
  date[slash] <- as.Date(d$date[slash], format = "%d/%m/%Y")
  if (any(nzchar(d$date) & is.na(date))) {
    stop("El archivo ", path, " tiene fechas no reconocidas.", call. = FALSE)
  }
  d$title[!nzchar(d$title)] <- NA_character_
  data.frame(file = d$file, sheet = d$sheet, title = d$title, date = date, stringsAsFactors = FALSE)
}

#' Hojas que se leen de uno o más libros
#'
#' De un libro que figura en la columna `file` de la configuración se leen solo sus
#' hojas listadas; de los demás, todas.
#'
#' @param paths rutas de los libros.
#' @param config configuración, como la entrega [read_tournament_config()].
#' @return un data frame con `path`, `sheet`, `title`, `date` y `row` (fila en la
#'   configuración).
#' @keywords internal
tournament_sheets <- function(paths, config = read_tournament_config("")) {
  res <- do.call(rbind, lapply(paths, function(path) {
    listed <- config[config$file == basename(path), ]
    sheets <- if (nrow(listed)) listed$sheet else readxl::excel_sheets(path)
    # las filas sin `file` valen para cualquier libro
    conf <- if (nrow(listed)) listed else config[!nzchar(config$file), ]
    i <- match(sheets, conf$sheet)
    data.frame(path = path, sheet = sheets, title = conf$title[i], date = conf$date[i],
               row = match(paste(basename(path), sheets), paste(config$file, config$sheet)),
               stringsAsFactors = FALSE)
  }))
  if (anyDuplicated(res$sheet)) {
    stop("Hay hojas con el mismo nombre en distintos libros de torneos: ",
         paste(unique(res$sheet[duplicated(res$sheet)]), collapse = ", "), call. = FALSE)
  }
  res
}

#' Leer todos los torneos
#'
#' @param paths rutas de uno o más libros de Excel.
#' @param sheets hojas que se leen; por defecto, las que indica [tournament_sheets()].
#' @inheritParams tournament_sheets
#' @inheritParams read_tournament_table
#' @return las partidas de todas las hojas, ordenadas por la fecha del torneo, con la
#'   columna `sheet_order`.
#' @keywords internal
read_all_tournaments <- function(paths, sheets = NULL, config = read_tournament_config(""),
                                 name_fixes = new_name_fixes()) {
  s <- tournament_sheets(paths, config)
  if (!is.null(sheets)) s <- s[s$sheet %in% sheets, ]
  res <- lapply(seq_len(nrow(s)), function(k) {
    read_opengotha_sheet(s$path[k], s$sheet[k], s$title[k], s$date[k], name_fixes)
  })
  found <- !vapply(res, is.null, logical(1))
  res <- res[found]
  first <- do.call(c, lapply(res, function(g) g$date[1]))
  res <- res[order(first, s$row[found], seq_along(res))]
  out <- do.call(rbind, res)
  out$sheet_order <- match(out$sheet, unique(out$sheet))
  rownames(out) <- NULL
  out
}

#' Nombres que aparecen en los torneos
#'
#' @inheritParams read_all_tournaments
#' @return los nombres distintos de todas las hojas, con el atributo `full`: un
#'   vector con `Nombre Apellido` para los nombres cuya división se conoce.
#' @keywords internal
tournament_names_in <- function(paths, config = read_tournament_config(""),
                                name_fixes = new_name_fixes()) {
  s <- tournament_sheets(paths, config)
  tables <- lapply(seq_len(nrow(s)), function(k) {
    suppressWarnings(read_tournament_table(s$path[k], s$sheet[k], name_fixes))
  })
  name <- unlist(lapply(tables, `[[`, "name"))
  full <- unlist(lapply(tables, `[[`, "full"))
  full <- full[!is.na(name)]
  name <- name[!is.na(name)]
  out <- unique(name)
  known <- !is.na(full) & !duplicated(name)
  attr(out, "full") <- stats::setNames(full[known], name[known])
  out
}
