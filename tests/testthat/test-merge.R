test_that("duplicates are detected via tournament tag, new games get unique timestamps", {
  f <- tempfile(fileext = ".xlsx"); make_workbook(f)
  g <- read_opengotha_sheet(f, "T_19x19"); g$sheet_order <- 1
  ts <- as.POSIXct("2026-01-24 12:00:00", tz = "UTC")
  ratings <- data.frame(ts, NA_character_, "Ana", "Beto", "19 x 19", 0, "Negro", "Torneo Prueba R1",
                        stringsAsFactors = FALSE)
  names(ratings) <- c("Timestamp", "Email", "N", "B", "S", "H", "W", "C")
  dec <- data.frame(source = "tournament", name_variant = c("Perez Ana", "Lopez Beto"),
                    merge_into = c("Ana", "Beto"))
  x <- bpi(c("Ana", "Beto"), unique(c(g$black_name, g$white_name)), decisions = dec)
  res <- merge_tournament_games(ratings, g, x$lookup)
  expect_equal(sort(res$report$status), c("duplicate", "new", "new"))
  expect_equal(nrow(res$new_rows), 2)
  expect_false(anyDuplicated(c(res$new_rows[[1]], ratings[[1]])) > 0)
  expect_true(all(grepl(paste0("^Torneo Prueba R[23]\\. ", COLOUR_NOTE, "$"), res$new_rows$C)))
  # running again after the index is rebuilt from the merged data adds nothing
  merged <- rbind(ratings, res$new_rows)
  x2 <- bpi(c(merged$N, merged$B), unique(c(g$black_name, g$white_name)),
                           prior_lookup = x$lookup, decisions = dec)
  again <- merge_tournament_games(merged, g, x2$lookup)
  expect_equal(nrow(again$new_rows), 0)
})

test_that("a different winner under the same tag is a conflict, not added", {
  f <- tempfile(fileext = ".xlsx"); make_workbook(f)
  g <- read_opengotha_sheet(f, "T_19x19"); g$sheet_order <- 1
  ratings <- data.frame(as.POSIXct("2026-01-10 12:00:00", tz = "UTC"), NA_character_, "Ana", "Beto",
                        "19 x 19", 0, "Blanco", "Torneo Prueba R1", stringsAsFactors = FALSE)
  names(ratings) <- c("Timestamp", "Email", "N", "B", "S", "H", "W", "C")
  dec <- data.frame(source = "tournament", name_variant = c("Perez Ana", "Lopez Beto"),
                    merge_into = c("Ana", "Beto"))
  x <- bpi(c("Ana", "Beto"), unique(c(g$black_name, g$white_name)), decisions = dec)
  res <- merge_tournament_games(ratings, g, x$lookup)
  expect_equal(sum(res$report$status == "conflict"), 1)
})

test_that("games of excluded players are dropped from ratings and tournament games", {
  f <- tempfile(fileext = ".xlsx"); make_workbook(f)
  g <- read_opengotha_sheet(f, "T_19x19"); g$sheet_order <- 1
  ts <- as.POSIXct(c("2026-01-10 12:00:00", "2026-01-11 12:00:00"), tz = "UTC")
  ratings <- data.frame(ts, NA_character_, c("Ana Perez", "Ana Perez"), c("Beto Lopez", "Pedro"),
                        "19 x 19", 0, "Negro", "", stringsAsFactors = FALSE)
  names(ratings) <- c("Timestamp", "Email", "N", "B", "S", "H", "W", "C")
  # tournament players: "Soto Cris" is single-token? No: use a one-word tournament name
  g$white_name[g$white_name == "Soto Cris"] <- "Cris"
  g$black_name[g$black_name == "Soto Cris"] <- "Cris"
  tn <- unique(c(g$black_name, g$white_name))
  x0 <- build_player_index(c(ratings$N, ratings$B), tn, min_games = 0)
  newn <- new_tournament_names(ratings, g, x0$lookup)
  x <- build_player_index(c(ratings$N, ratings$B), tn, prior_lookup = x0$lookup,
                          tournament_games = newn, min_games = 5)
  expect_setequal(x$excluded$recommended_name, c("Pedro", "Cris"))
  expect_equal(sum(ratings_excluded_rows(ratings, x$lookup)), 1)
  res <- merge_tournament_games(ratings, g, x$lookup)
  expect_true(all(res$report$status[grepl("Cris", paste(res$report$black, res$report$white))] == "excluded"))
  expect_false(any(grepl("Cris", c(res$new_rows[[3]], res$new_rows[[4]]))))
})

test_that("archived rows are added back to the ratings unless the sheet has the same timestamp", {
  ts <- as.POSIXct(c("2026-01-10 12:00:00", "2026-01-11 12:00:00"), tz = "UTC")
  mk <- function(ts, b) { d <- data.frame(ts, NA_character_, "Ana Perez", b, "19 x 19", 0, "Negro", "", stringsAsFactors = FALSE)
                          names(d) <- c("Timestamp", "Email", "N", "B", "S", "H", "W", "C"); d }
  both <- combine_ratings_archive(mk(ts[1], "Beto Lopez"), mk(ts, "Pedro"))
  expect_equal(nrow(both), 2)
  expect_equal(both$B, c("Beto Lopez", "Pedro"))
})

test_that("timestamps that differ by a fraction of a second are the same", {
  ts <- as.POSIXct("2026-01-10 12:00:00", tz = "UTC")
  mk <- function(ts) { d <- data.frame(ts, NA_character_, "Ana Perez", "Beto Lopez", "19 x 19", 0, "Negro", "")
                       names(d) <- c("Timestamp", "Email", "N", "B", "S", "H", "W", "C"); d }
  expect_equal(nrow(combine_ratings_archive(mk(ts + 0.0000004), mk(ts - 0.0000004))), 1)
})

test_that("drawn colours do not depend on the order of the names", {
  n <- 200
  a <- sprintf("Persona %03d", seq_len(n)); b <- sprintf("Otra %03d", seq_len(n))
  s <- rep("Hoja", n); r <- rep(1L, n)
  swap <- draw_colours(s, r, a, b)
  white <- ifelse(swap, a, b)
  expect_equal(ifelse(draw_colours(s, r, b, a), b, a), white)
  expect_equal(draw_colours(s, r, a, b), swap)
  expect_true(sum(white == a) > 60 && sum(white == a) < 140)
  expect_equal(draw_colours(character(), integer(), character(), character()), logical())
})

test_that("unknown colours are drawn, noted and applied to rows of an earlier import", {
  f <- tempfile(fileext = ".xlsx"); make_workbook(f)
  g <- read_opengotha_sheet(f, "T_19x19"); g$sheet_order <- 1
  dec <- data.frame(source = "tournament", name_variant = c("Perez Ana", "Lopez Beto"),
                    merge_into = c("Ana", "Beto"))
  x <- bpi(c("Ana", "Beto"), unique(c(g$black_name, g$white_name)), decisions = dec)
  none <- data.frame(as.POSIXct("2025-01-01 10:00:00", tz = "UTC"), NA_character_, "Ana", "Beto",
                     "19 x 19", 0, "Negro", "", stringsAsFactors = FALSE)
  names(none) <- c("Timestamp", "Email", "N", "B", "S", "H", "W", "C")
  res <- merge_tournament_games(none, g, x$lookup)
  drawn <- res$report$colour == "drawn"
  expect_equal(sum(drawn), 2)
  expect_equal(sum(grepl(COLOUR_NOTE, res$new_rows$C, fixed = TRUE)), 2)

  # el ganador no depende de la orientación provisional
  winner <- function(n, b, w) ifelse(w == "Negro", n, b)
  flipped <- g
  flipped$black_name <- g$white_name; flipped$white_name <- g$black_name
  flipped$winner <- ifelse(g$winner == "Negro", "Blanco", "Negro")
  flipped$colour_known <- g$colour_known
  other <- merge_tournament_games(none, flipped[!g$colour_known, ], x$lookup)$report
  expect_equal(other[, c("black", "white", "winner")], res$report[drawn, c("black", "white", "winner")],
               ignore_attr = TRUE)

  # filas de una importación anterior: en las sin color ganó blancas, sin nota
  old <- res$new_rows
  d <- grepl(COLOUR_NOTE, old$C, fixed = TRUE)
  w <- winner(old$N, old$B, old$W)
  l <- ifelse(old$N == w, old$B, old$N)
  old$N[d] <- l[d]; old$B[d] <- w[d]; old$W[d] <- "Blanco"
  old$C <- sub(paste0(". ", COLOUR_NOTE), "", old$C, fixed = TRUE)
  x2 <- bpi(c(old$N, old$B), unique(c(g$black_name, g$white_name)), prior_lookup = x$lookup)
  fixed <- merge_tournament_games(old, g, x2$lookup)
  expect_equal(sum(fixed$report$recoloured), 2)
  expect_equal(as.data.frame(fixed$ratings), as.data.frame(res$new_rows), ignore_attr = TRUE)
  again <- merge_tournament_games(fixed$ratings, g, x2$lookup)
  expect_equal(sum(again$report$recoloured), 0)
  expect_equal(nrow(again$new_rows), 0)

  # una fila registrada por una persona no se toca
  person <- old; person$Email <- "persona@example.com"
  kept <- merge_tournament_games(person, g, x2$lookup)
  expect_equal(sum(kept$report$recoloured), 0)
  expect_equal(kept$ratings, person)
})

test_that("a time that lost its fraction of a second in the sheet is not missing", {
  t <- as.POSIXct("2026-01-10 12:00:04", tz = "UTC")
  expect_equal(time_missing(c(t + 0.555, t + 2), t), c(FALSE, TRUE))
})
