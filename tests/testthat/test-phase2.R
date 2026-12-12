# a sheet with 'Nombre' and 'Apellido', without title or OpenGotha footer
make_plain <- function(path, sheet = "Plain") {
  d <- data.frame(Num = 1:2, Nombre = c("Ana", "Beto"), Apellido = c("de la Fuente", "Lopez"),
                  `R 1` = c("2+/b0", "1-/w0"), check.names = FALSE)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, d)
  openxlsx::addWorksheet(wb, "Empty")
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}
write_config <- function(path, ...) writeLines(c("file,sheet,title,date", ...), path)

test_that("plain sheets take title and date from the configuration", {
  f <- tempfile(fileext = ".xlsx"); make_plain(f)
  csv <- tempfile(fileext = ".csv")
  write_config(csv, paste0(basename(f), ",Plain,Torneo Plano 13x13,2026-03-01"))
  config <- read_tournament_config(csv)
  g <- read_all_tournaments(f, config = config)          # only the listed sheet
  expect_equal(c(g$title, g$board), c("Torneo Plano 13x13", "13 x 13"))
  expect_equal(g$date, as.Date("2026-03-01"))
  expect_equal(attr(tournament_names_in(f, config), "full")[["de la Fuente Ana"]], "Ana De La Fuente")
  expect_warning(expect_error(read_all_tournaments(f), "date not found"), NA)
  expect_warning(read_tournament_table(f, "Empty"), "empty")
})

test_that("compound surnames keep their particles", {
  expect_equal(tournament_to_firstname_surname(c("de la Fuente Ana", "Del Valle Ana", "San Ana", "Lopez Ana Maria")),
               c("Ana De La Fuente", "Ana Del Valle", "Ana San", "Ana Maria Lopez"))
})

test_that("workbooks can live in data/, under root or anywhere", {
  root <- make_root()
  dir.create(file.path(root, "outputs"))
  file.copy(file.path(root, "data", "torneos.xlsx"), file.path(root, "outputs", "otro.xlsx"))
  expect_equal(tengen_paths(root, tournaments_file = "outputs/otro.xlsx")$tournaments,
               file.path(root, "outputs/otro.xlsx"))
  write_config(file.path(root, "config", "tournaments.csv"), "torneos.xlsx,T_19x19,,")
  expect_equal(basename(tengen_paths(root)$tournaments), "torneos.xlsx")
})

test_that("the most complete name wins, but a published name is kept", {
  d <- data.frame(source = "tournament", name_variant = "Soto Ana", merge_into = "Ana Maria Soto")
  x <- bpi("Ana Maria Soto", "Soto Ana", decisions = d)
  expect_equal(x$index$recommended_name, "Ana Maria Soto")
  old <- x$lookup
  old$recommended_name <- "Ana Soto"                     # published with the short form
  y <- bpi("Ana Maria Soto", "Soto Ana", prior_lookup = old, decisions = d)
  expect_equal(y$index$recommended_name, "Ana Soto")
})

test_that("a decision that cannot be applied warns only once", {
  d <- data.frame(source = "tournament", name_variant = "Nadie Nunca", merge_into = "Pia")
  expect_warning(x <- bpi("Pia", character(), decisions = d), "Decision not applied")
  expect_match(x$decisions$note, "no aplicada")
  expect_warning(bpi("Pia", character(), prior_lookup = x$lookup, decisions = x$decisions), NA)
})

game_rows <- function(dates, comment = "") {
  d <- data.frame(as.POSIXct(paste(dates, "12:00:00"), tz = "UTC"), NA_character_, "Ana Perez",
                  "Beto Lopez", "19 x 19", 0, "Negro", comment)
  names(d) <- c("Timestamp", "Email", "N", "B", "S", "H", "W", "C")
  d
}
one_game <- data.frame(sheet = "T", title = "Torneo Prueba", date = as.Date("2026-06-01"), round = 1,
                       black_num = 1, white_num = 2, black_name = "Perez Ana", white_name = "Lopez Beto",
                       winner = "Negro", board = "19 x 19", handicap = 0, sheet_order = 1)
pair_lookup <- function() {
  bpi(c("Ana Perez", "Beto Lopez"), c("Perez Ana", "Lopez Beto"))$lookup
}

test_that("the tag of another year's edition does not count", {
  l <- pair_lookup()
  old <- merge_tournament_games(game_rows("2025-06-01", "Torneo Prueba R1"), one_game, l)
  expect_equal(old$report$status, "new")
  late <- merge_tournament_games(game_rows("2026-09-01", "Torneo Prueba R1"), one_game, l)
  expect_equal(late$report$status, "duplicate")
})

test_that("late entries are listed and the user decision is applied", {
  l <- pair_lookup()
  r <- game_rows("2026-06-10")
  p <- possible_duplicates(r, one_game, l, window_days = 21)
  expect_equal(c(p$suggestion, p$days), c("review", "9"))
  csv <- tempfile(fileext = ".csv")
  writeLines(c("sheet,round,player1,player2,existing_date,decision",
               "T,1,Lopez Beto,Perez Ana,2026-06-10,"), csv)
  res <- merge_tournament_games(r, one_game, l, read_duplicates(csv))
  expect_equal(c(res$report$status, res$report$reason), c("duplicate", "confirmed by user"))
  writeLines(c("sheet,round,player1,player2,existing_date,decision",
               "T,1,Perez Ana,Lopez Beto,2026-06-01,distinct"), csv)
  same_day <- game_rows("2026-06-01")
  dec <- read_duplicates(csv)
  expect_equal(merge_tournament_games(same_day, one_game, l, dec)$report$status, "new")
  expect_equal(nrow(possible_duplicates(same_day, one_game, l, dec)), 0)
  # once imported (with the tournament tag) it is not added again
  imported <- rbind(same_day, game_rows("2026-06-01", "Torneo Prueba R1"))
  expect_equal(merge_tournament_games(imported, one_game, l, dec)$report$status, "duplicate")
})

test_that("grades and unusual changes are flagged", {
  expect_equal(rank_to_grade(c(-2.5, -0.1, 0, 1.2)), c("3k", "1k", "1d", "2d"))
  res <- function(rating) data.frame(persona = c("Ana", "Beto"), rating = rating, rango = c(-5, 1),
                                     desv = c(50, 50), partidos = c(10, 10))
  before <- res(c(1500, 1900)); after <- res(c(1650, 1910))
  names(before)[4] <- names(after)[4] <- "desviaci\u00f3n"
  x <- compare_ratings(before, after, identity)
  expect_equal(x$lectura[x$nombre == "Ana"], "inusual")
  expect_equal(x$lectura[x$nombre == "Beto"], "normal")
})

test_that("the update summary is written with a time stamp and never overwritten", {
  root <- make_root()
  quiet <- function(e) { v <- NULL; utils::capture.output(v <- suppressWarnings(e)); v }
  quiet(update_player_index(root, tournaments_file = "torneos.xlsx"))
  expect_error(summarize_update(root), "import_tournaments")
  quiet(find_duplicate_games(root, tournaments_file = "torneos.xlsx"))
  expect_true(file.exists(tengen_paths(root)$duplicates_report))
  quiet(import_tournaments(root, tournaments_file = "torneos.xlsx", allow_unresolved = TRUE))
  s <- quiet(summarize_update(root))
  expect_match(basename(attr(s, "path")), "^[0-9]{12}_resumen_actualizacion\\.xlsx$")
  expect_equal(sum(s$partidas_por_torneo$en_la_fuente), 3)
})
