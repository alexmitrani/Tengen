# Agregar las partidas de torneos a las partidas.

#' Nombre de la hoja de partidas
#'
#' Es el nombre de la hoja de respuestas de la Google Sheet.
#' @keywords internal
RATINGS_SHEET <- "Form responses 1"

#' Leer el libro de partidas
#'
#' @param path ruta de la copia en Excel de la Google Sheet.
#' @return la hoja de respuestas, que debe tener 8 columnas.
#' @keywords internal
read_ratings <- function(path) {
  d <- readxl::read_excel(path, sheet = RATINGS_SHEET)
  if (ncol(d) != 8) stop("Unexpected ratings workbook: expected 8 columns", call. = FALSE)
  d
}

#' Identificadores de los jugadores excluidos
#'
#' @param lookup tabla `lookup` del índice de jugadores.
#' @return los identificadores con `excluded = TRUE`.
#' @keywords internal
excluded_ids <- function(lookup) {
  if (!"excluded" %in% names(lookup)) return(character())
  unique(lookup$player_id[lookup$excluded %in% c(TRUE, "TRUE")])
}

#' Partidas en que participa un jugador excluido
#'
#' @param ratings data frame con las 8 columnas de la planilla de partidas.
#' @inheritParams excluded_ids
#' @return un vector lógico, uno por fila.
#' @keywords internal
ratings_excluded_rows <- function(ratings, lookup) {
  ex <- excluded_ids(lookup)
  l <- lookup[lookup$source == "ratings", ]
  id_of <- function(x) l$player_id[match(trimws(x), l$name_variant)]
  id_of(ratings[[3]]) %in% ex | id_of(ratings[[4]]) %in% ex
}

#' Clave para comparar fechas y horas
#'
#' Al escribir y volver a leer un libro de Excel, una fecha y hora puede cambiar en
#' fracciones de segundo, así que se comparan redondeadas al segundo.
#'
#' @param x vector de fechas y horas.
#' @return los segundos transcurridos desde 1970, sin decimales.
#' @keywords internal
time_key <- function(x) round(as.numeric(as.POSIXct(x, tz = "UTC")))

#' Fechas y horas que no están en otros datos
#'
#' Al pasar por la Google Sheet se pierden las fracciones de segundo, así que dos
#' horas separadas por menos de un segundo son la misma.
#'
#' @param x,known vectores de fechas y horas.
#' @return un vector lógico: `TRUE` si no hay ninguna hora de `known` a menos de un
#'   segundo.
#' @keywords internal
time_missing <- function(x, known) {
  known <- as.numeric(as.POSIXct(known, tz = "UTC"))
  vapply(as.numeric(as.POSIXct(x, tz = "UTC")),
         function(t) !any(abs(known - t) < 1, na.rm = TRUE), logical(1))
}

#' Sumar las partidas archivadas
#'
#' Las filas del archivo de partidas excluidas se agregan a los datos, salvo cuando
#' la planilla ya tiene una fila con la misma fecha y hora (vale la planilla). Así
#' el índice ve todas las partidas y un jugador excluido puede volver.
#'
#' @inheritParams ratings_excluded_rows
#' @param archive filas archivadas, con las mismas 8 columnas.
#' @return los datos combinados.
#' @keywords internal
combine_ratings_archive <- function(ratings, archive) {
  if (is.null(archive) || nrow(archive) == 0) return(ratings)
  names(archive) <- names(ratings)
  archive[[1]] <- as.POSIXct(archive[[1]], tz = "UTC")
  keep <- !time_key(archive[[1]]) %in% time_key(ratings[[1]])
  rbind(ratings, archive[keep, ])
}

#' Leer las decisiones sobre posibles duplicados
#'
#' @param path ruta de `config/duplicates.csv` (opcional), con las columnas `sheet`,
#'   `round`, `player1`, `player2` (nombres como en el torneo) y, si se quiere,
#'   `existing_date` (fecha de la fila de la planilla) y `decision` (`duplicate`,
#'   por defecto, o `distinct`).
#' @return un data frame con esas columnas; sin filas si el archivo no existe.
#' @keywords internal
read_duplicates <- function(path) {
  empty <- data.frame(sheet = character(), round = integer(), player1 = character(),
                      player2 = character(), existing_date = as.Date(character()),
                      decision = character(), stringsAsFactors = FALSE)
  if (!file.exists(path)) return(empty)
  d <- utils::read.csv(path, colClasses = "character", fileEncoding = "UTF-8-BOM",
                       strip.white = TRUE, check.names = FALSE)
  if (!all(c("sheet", "round", "player1", "player2") %in% names(d))) {
    stop("El archivo ", path, " debe tener las columnas 'sheet', 'round', 'player1' y 'player2'.",
         call. = FALSE)
  }
  if (nrow(d) == 0) return(empty)
  if (is.null(d$existing_date)) d$existing_date <- ""
  if (is.null(d$decision)) d$decision <- ""
  d$decision[!nzchar(d$decision)] <- "duplicate"
  if (any(!d$decision %in% c("duplicate", "distinct"))) {
    stop("En ", path, " la columna 'decision' debe ser 'duplicate' o 'distinct'.", call. = FALSE)
  }
  date <- as.Date(d$existing_date, format = "%Y-%m-%d")
  if (any(nzchar(d$existing_date) & is.na(date))) {
    stop("En ", path, " la columna 'existing_date' debe tener fechas aaaa-mm-dd.", call. = FALSE)
  }
  data.frame(sheet = d$sheet, round = as.integer(d$round), player1 = d$player1, player2 = d$player2,
             existing_date = date, decision = d$decision, stringsAsFactors = FALSE)
}

#' Días en que la etiqueta de un torneo identifica sus partidas
#'
#' Desde 90 días antes del torneo (la fecha de la hoja puede ser la de exportación,
#' posterior al juego) hasta 300 días después, antes de la edición siguiente.
#' @keywords internal
TAG_WINDOW <- c(-90, 300)

#' Nombres de las partidas de torneo nuevas
#'
#' @inheritParams merge_tournament_games
#' @return los nombres (negras y blancas, uno por uso) de las partidas que se
#'   agregarían.
#' @keywords internal
new_tournament_names <- function(ratings, games, lookup, duplicates = NULL) {
  res <- merge_tournament_games(ratings, games, lookup, duplicates)
  new <- games[res$report$status == "new", ]
  c(new$black_name, new$white_name)
}

#' Etiqueta de un torneo
#'
#' @param title título del torneo.
#' @return el título, comenzando con la palabra `Torneo`.
#' @keywords internal
tournament_tag <- function(title) {
  if (grepl("^torneo", normalize_name(title))) title else paste("Torneo", title)
}

#' Comentario de las partidas con colores sorteados
#' @keywords internal
COLOUR_NOTE <- "Colores desconocidos - asignados por sorteo reproducible."

#' Sortear los colores de una partida
#'
#' Sorteo reproducible para las partidas de torneo sin color conocido. Depende
#' solo de la hoja, la ronda y los dos nombres (sin tildes ni mayúsculas), no del
#' resultado ni del orden en que se entregan los nombres.
#'
#' @param sheet,round hoja y ronda de cada partida.
#' @param black,white nombres en la orientación provisional.
#' @return un vector lógico: `TRUE` si hay que intercambiar los colores.
#' @keywords internal
draw_colours <- function(sheet, round, black, white) {
  vapply(seq_along(sheet), function(i) {
    pair <- c(black[i], white[i])
    o <- order(normalize_name(pair), pair, method = "radix")
    key <- enc2utf8(paste(sheet[i], round[i], normalize_name(pair[o[1]]), normalize_name(pair[o[2]]),
                          sep = "|"))
    hash <- digest::digest(key, algo = "md5", serialize = FALSE)
    # con paridad par, juega con blancas el primer nombre en orden alfabético
    white_first <- strtoi(substr(hash, 1, 1), 16L) %% 2L == 0L
    white_first != (o[1] == 2L)
  }, logical(1))
}

#' Agregar partidas de torneo a las partidas
#'
#' Una partida ya registrada (mismo par de personas y mismo ganador, con la etiqueta
#' del torneo o en el mismo día) no se agrega. Una partida con la misma etiqueta y
#' otro ganador se marca como `conflict` y tampoco se agrega. La etiqueta solo vale
#' para filas fechadas cerca del torneo ([TAG_WINDOW]), para no confundir las
#' ediciones de años distintos. Las decisiones de `duplicates` mandan.
#'
#' Si no se conoce el color (`colour_known = FALSE`), se sortea con
#' [draw_colours()] y el comentario lo indica. Las filas que una importación
#' anterior agregó (sin correo, a las 12 h y con el comentario exacto
#' `Torneo <título> R<n>`) se corrigen con el mismo sorteo. Las filas registradas
#' por personas no se tocan.
#'
#' @inheritParams ratings_excluded_rows
#' @param games partidas de torneo, como las entrega [read_all_tournaments()].
#' @param duplicates decisiones de la persona usuaria, como las entrega
#'   [read_duplicates()].
#' @return una lista con `new_rows` (filas nuevas, con el formato de la planilla),
#'   `report` (el estado de cada partida de torneo, con `colour`, `known` o
#'   `drawn`, y `recoloured`) y `ratings` (las filas de entrada, con los colores
#'   corregidos).
#' @keywords internal
merge_tournament_games <- function(ratings, games, lookup, duplicates = NULL) {
  id_of <- function(x, source) {
    l <- lookup[lookup$source == source, ]
    l$player_id[match(trimws(x), l$name_variant)]
  }
  r_black <- id_of(ratings[[3]], "ratings"); r_white <- id_of(ratings[[4]], "ratings")
  r_winner <- ifelse(ratings[[7]] == "Negro", r_black, r_white)
  r_comment <- normalize_name(ifelse(is.na(ratings[[8]]), "", ratings[[8]]))
  r_day <- as.Date(ratings[[1]])
  used <- rep(FALSE, nrow(ratings))

  g_black <- id_of(games$black_name, "tournament"); g_white <- id_of(games$white_name, "tournament")
  if (anyNA(c(g_black, g_white))) {
    stop("Tournament names missing from the player index; re-run update_player_index(): ",
         paste(unique(c(games$black_name[is.na(g_black)], games$white_name[is.na(g_white)])), collapse = ", "),
         call. = FALSE)
  }
  g_winner <- ifelse(games$winner == "Negro", g_black, g_white)
  ex <- excluded_ids(lookup)
  g_excl <- g_black %in% ex | g_white %in% ex
  g_black_name <- resolve_names(games$black_name, "tournament", lookup)
  g_white_name <- resolve_names(games$white_name, "tournament", lookup)
  g_black_name <- as.character(g_black_name); g_white_name <- as.character(g_white_name)

  # sorteo de colores, sobre los nombres recomendados
  drawn <- if (is.null(games$colour_known)) rep(FALSE, nrow(games)) else !games$colour_known
  swap <- drawn
  swap[drawn] <- draw_colours(games$sheet[drawn], games$round[drawn],
                              g_black_name[drawn], g_white_name[drawn])
  exchange <- function(a, b) list(replace(a, swap, b[swap]), replace(b, swap, a[swap]))
  x <- exchange(g_black, g_white); g_black <- x[[1]]; g_white <- x[[2]]
  x <- exchange(g_black_name, g_white_name); g_black_name <- x[[1]]; g_white_name <- x[[2]]
  x <- exchange(games$black_name, games$white_name); games$black_name <- x[[1]]; games$white_name <- x[[2]]
  x <- exchange(games$black_num, games$white_num); games$black_num <- x[[1]]; games$white_num <- x[[2]]
  games$winner[swap] <- ifelse(games$winner[swap] == "Negro", "Blanco", "Negro")

  status <- character(nrow(games)); reason <- character(nrow(games)); match_row <- integer(nrow(games))
  rows_of_pair <- function(i) {
    !is.na(r_black) & !is.na(r_white) &
      ((r_black == g_black[i] & r_white == g_white[i]) | (r_black == g_white[i] & r_white == g_black[i]))
  }

  # primero las decisiones de la persona usuaria, que reservan sus filas
  distinct_days <- vector("list", nrow(games))
  any_day <- logical(nrow(games))
  for (k in seq_len(NROW(duplicates))) {
    d <- duplicates[k, ]
    i <- which(games$sheet == d$sheet & games$round == d$round &
                 ((games$black_name == d$player1 & games$white_name == d$player2) |
                    (games$black_name == d$player2 & games$white_name == d$player1)))
    if (length(i) == 0) {
      if (d$sheet %in% games$sheet) {
        warning(sprintf("duplicates.csv: game not found: %s R%d %s - %s", d$sheet, d$round,
                        d$player1, d$player2), call. = FALSE)
      }
      next
    }
    i <- i[1]
    if (d$decision == "distinct") {
      if (is.na(d$existing_date)) any_day[i] <- TRUE
      else distinct_days[[i]] <- c(distinct_days[[i]], as.numeric(d$existing_date))
    } else if (!g_excl[i]) {
      status[i] <- "duplicate"; reason[i] <- "confirmed by user"
      if (!is.na(d$existing_date)) {
        cand <- which(rows_of_pair(i) & !used & r_day == d$existing_date)
        if (length(cand)) {
          cand <- cand[order(!(!is.na(r_winner[cand]) & r_winner[cand] == g_winner[i]))]
          match_row[i] <- cand[1]; used[cand[1]] <- TRUE
        }
      }
    }
  }

  for (i in seq_len(nrow(games))) {
    if (status[i] != "") next
    if (g_excl[i]) { status[i] <- "excluded"; reason[i] <- "player with a single name and too few games"; next }
    same_pair <- rows_of_pair(i) & !used
    tkey <- normalize_name(games$title[i])
    has_title <- grepl(tkey, r_comment, fixed = TRUE)
    has_round <- grepl(paste0("\\br", games$round[i], "\\b"), r_comment)
    no_round <- !grepl("\\br[0-9]+\\b", r_comment)
    days <- as.numeric(r_day - games$date[i])
    tag <- has_title & (has_round | no_round) & !is.na(days) & days >= TAG_WINDOW[1] & days < TAG_WINDOW[2]
    # filas que la persona usuaria marcó como otra partida
    same_pair <- same_pair & (tag | !(any_day[i] | as.numeric(r_day) %in% distinct_days[[i]]))
    same_day <- r_day == games$date[i]
    same_winner <- !is.na(r_winner) & r_winner == g_winner[i]
    cand <- which(same_pair & same_winner & (tag | same_day))
    conf <- which(same_pair & !same_winner & tag)
    if (length(cand)) {
      k <- cand[order(!tag[cand])][1]
      status[i] <- "duplicate"; reason[i] <- if (tag[k]) "same tournament tag" else "same pair, winner and day"
      match_row[i] <- k; used[k] <- TRUE
    } else if (length(conf)) {
      status[i] <- "conflict"; reason[i] <- "same pair and tournament tag but different winner"
      match_row[i] <- conf[1]; used[conf[1]] <- TRUE
    } else status[i] <- "new"
  }

  # filas de una importación anterior: se les aplican los colores sorteados
  recoloured <- logical(nrow(games))
  for (i in which(drawn & status == "duplicate" & match_row > 0)) {
    k <- match_row[i]
    imported <- (is.na(ratings[[2]][k]) || !nzchar(ratings[[2]][k])) &&
      identical(as.character(ratings[[8]][k]),
                paste0(tournament_tag(games$title[i]), " R", games$round[i])) &&
      format(ratings[[1]][k], "%H", tz = "UTC") == "12"
    if (!imported || !isTRUE(r_winner[k] == g_winner[i])) next
    ratings[[3]][k] <- g_black_name[i]
    ratings[[4]][k] <- g_white_name[i]
    ratings[[7]][k] <- games$winner[i]
    ratings[[8]][k] <- paste0(ratings[[8]][k], ". ", COLOUR_NOTE)
    recoloured[i] <- TRUE
  }

  report <- data.frame(sheet = games$sheet, title = games$title, round = games$round, date = games$date,
                       black = g_black_name, white = g_white_name, winner = games$winner,
                       status = status, reason = reason,
                       existing_row = ifelse(match_row == 0, NA, match_row + 1L), # +1: header row in sheet
                       colour = ifelse(drawn, "drawn", "known"), recoloured = recoloured,
                       stringsAsFactors = FALSE)

  games$note <- ifelse(drawn, paste0(". ", COLOUR_NOTE), "")
  games$black_rec <- g_black_name; games$white_rec <- g_white_name
  new <- games[status == "new", ]
  # el orden, y por tanto la hora, no depende de los colores
  new <- new[order(new$date, new$sheet_order, new$round, pmin(new$black_num, new$white_num)), ]
  if (nrow(new) == 0) return(list(new_rows = ratings[0, ], report = report, ratings = ratings))
  nb <- new$black_rec; nw <- new$white_rec
  ts <-as.POSIXct(paste(new$date, "12:00:00"), tz = "UTC")
  ts <- ts + 30 * (ave(seq_along(ts), new$date, FUN = seq_along) - 1)
  for (k in seq_along(ts)) {                                # keep timestamps unique
    while (time_key(ts[k]) %in% c(time_key(ratings[[1]]), time_key(ts[seq_len(k - 1)]))) ts[k] <- ts[k] + 1
  }
  new_rows <- ratings[0, ]
  if (nrow(new) > 0) {
    new_rows <- data.frame(ts, NA_character_, nb, nw, new$board, as.numeric(new$handicap), new$winner,
                           paste0(vapply(new$title, tournament_tag, character(1)), " R", new$round, new$note),
                           stringsAsFactors = FALSE)
    names(new_rows) <- names(ratings)
    new_rows[[1]] <- ts
  }
  list(new_rows = new_rows, report = report, ratings = ratings)
}

#' Reemplazar los nombres por los nombres recomendados
#'
#' @inheritParams ratings_excluded_rows
#' @return los datos con los nombres reemplazados.
#' @keywords internal
apply_recommended_names <- function(ratings, lookup) {
  for (j in 3:4) {
    r <- resolve_names(ratings[[j]], "ratings", lookup)
    ratings[[j]] <- as.character(r)
  }
  ratings
}

#' Escribir el libro de partidas
#'
#' @param df data frame con las 8 columnas de la planilla de partidas.
#' @param path ruta del archivo que se escribe.
#' @return se usa por su efecto: escribe el archivo.
#' @keywords internal
write_ratings_workbook <- function(df, path) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, RATINGS_SHEET)
  out <- df
  out[[1]] <- as.numeric(difftime(out[[1]], as.POSIXct("1899-12-30", tz = "UTC"), units = "days"))
  openxlsx::writeData(wb, RATINGS_SHEET, out)
  openxlsx::addStyle(wb, RATINGS_SHEET,
                     openxlsx::createStyle(numFmt = "dd/mm/yyyy hh:mm:ss"),
                     rows = seq_len(nrow(out)) + 1, cols = 1, gridExpand = TRUE)
  openxlsx::setColWidths(wb, RATINGS_SHEET, cols = 1:8, widths = c(20, 25, 25, 25, 12, 10, 12, 45))
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

#' Candidatas a partida duplicada
#'
#' @inheritParams merge_tournament_games
#' @param window_days diferencia máxima en días entre el torneo y la fila.
#' @return la tabla que escribe [find_duplicate_games()].
#' @keywords internal
possible_duplicates <- function(ratings, games, lookup, duplicates = NULL, window_days = 21) {
  report <- suppressWarnings(merge_tournament_games(ratings, games, lookup, duplicates))$report
  id_of <- function(x, source) {
    l <- lookup[lookup$source == source, ]
    l$player_id[match(trimws(x), l$name_variant)]
  }
  rb <- id_of(ratings[[3]], "ratings")
  rw <- id_of(ratings[[4]], "ratings")
  r_winner <- ifelse(ratings[[7]] == "Negro", rb, rw)
  r_day <- as.Date(ratings[[1]])
  r_tag <- normalize_name(ifelse(is.na(ratings[[8]]), "", ratings[[8]]))
  gb <- id_of(games$black_name, "tournament")
  gw <- id_of(games$white_name, "tournament")
  g_winner <- ifelse(games$winner == "Negro", gb, gw)
  taken <- report$existing_row[!is.na(report$existing_row)] - 1L
  editions <- unique(games[, c("title", "date")])

  res <- do.call(rbind, lapply(which(report$status == "new"), function(i) {
    k <- which(((rb == gb[i] & rw == gw[i]) | (rb == gw[i] & rw == gb[i])) &
                 abs(as.numeric(r_day - games$date[i])) <= window_days)
    k <- setdiff(k, taken)
    # las filas con la etiqueta de otro torneo jugado en esos días no son candidatas
    own <- grepl(normalize_name(games$title[i]), r_tag[k], fixed = TRUE)
    foreign <- vapply(k, function(x) {
      near <- editions$title[editions$title != games$title[i] &
                               abs(as.numeric(editions$date - r_day[x])) <= 3]
      any(vapply(normalize_name(near), grepl, logical(1), x = r_tag[x], fixed = TRUE))
    }, logical(1))
    k <- k[own | !foreign]
    for (d in which(duplicates$decision == "distinct" & duplicates$sheet == games$sheet[i] &
                      duplicates$round == games$round[i])) {
      if (all(c(games$black_name[i], games$white_name[i]) %in%
              c(duplicates$player1[d], duplicates$player2[d]))) {
        day <- duplicates$existing_date[d]
        k <- if (is.na(day)) integer() else k[r_day[k] != day]
      }
    }
    if (!length(k)) return(NULL)
    data.frame(game = i, sheet = games$sheet[i], round = games$round[i], date = games$date[i],
               player1 = games$black_name[i], player2 = games$white_name[i], board = games$board[i],
               row = k, existing_date = r_day[k], days = as.numeric(r_day[k] - games$date[i]),
               same_winner = r_winner[k] == g_winner[i], same_board = ratings[[5]][k] == games$board[i],
               comment = ifelse(is.na(ratings[[8]][k]), "", ratings[[8]][k]), stringsAsFactors = FALSE)
  }))
  columns <- c("suggestion", "sheet", "round", "date", "player1", "player2", "board",
               "existing_date", "days", "same_winner", "same_board", "comment")
  if (is.null(res)) {
    return(stats::setNames(data.frame(matrix(character(), 0, length(columns))), columns))
  }
  # cada fila de la planilla corresponde a lo más a una partida: primero las claras
  clear <- res$same_winner & res$same_board & abs(res$days) <= 1
  res$suggestion <- ifelse(clear, "duplicate", "review")
  res <- res[order(!clear, !res$same_winner, !res$same_board, abs(res$days), res$game), ]
  keep <- logical(nrow(res))
  rows <- games_done <- integer()
  for (n in seq_len(nrow(res))) {
    if (res$row[n] %in% rows || res$game[n] %in% games_done) next
    keep[n] <- TRUE
    rows <- c(rows, res$row[n])
    games_done <- c(games_done, res$game[n])
  }
  res <- res[keep, ]
  res <- res[order(res$suggestion, res$date, res$sheet, res$round), columns]
  rownames(res) <- NULL
  res
}
