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
  expect_true(all(grepl("^Torneo Prueba R[23]$", res$new_rows$C)))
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
