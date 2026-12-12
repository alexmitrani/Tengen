# a temporary data folder with the layout of the private repository
make_root <- function() {
  root <- tempfile("datos")
  for (d in c("data", "config")) dir.create(file.path(root, d), recursive = TRUE)
  ratings <- data.frame(
    as.POSIXct(c("2026-01-10 12:00:00", "2026-01-11 12:00:00", "2026-01-12 12:00:00"), tz = "UTC"),
    NA_character_, c("Ana Perez", "Beto Lopez", "Ana Perez"), c("Beto Lopez", "Cris Soto", "Pedro"),
    "19 x 19", 0, "Negro", NA_character_)
  names(ratings) <- c("Timestamp", "Email address", "N", "B", "S", "H", "W", "C")
  write_ratings_workbook(ratings, file.path(root, "data", "Club Tengen de Go - Registro de Partidas (Responses).xlsx"))
  make_workbook(file.path(root, "data", "torneos.xlsx"))
  wb <- openxlsx::loadWorkbook(file.path(root, "data", "torneos.xlsx"))
  openxlsx::removeWorksheet(wb, "NoDate")
  openxlsx::removeWorksheet(wb, "T_9x9")
  openxlsx::saveWorkbook(wb, file.path(root, "data", "torneos.xlsx"), overwrite = TRUE)
  writeLines("variant,canonical", file.path(root, "config", "name_fixes.csv"))
  root
}
run_quietly <- function(expr) {
  value <- NULL
  utils::capture.output(value <- suppressWarnings(expr))
  value
}

test_that("both steps run in a data folder and write the expected files", {
  root <- make_root()
  expect_error(import_tournaments(root, tournaments_file = "torneos.xlsx"), "update_player_index")
  idx <- run_quietly(update_player_index(root, tournaments_file = "torneos.xlsx"))
  expect_true("Pedro" %in% idx$excluded$recommended_name)
  res <- run_quietly(import_tournaments(root, tournaments_file = "torneos.xlsx", allow_unresolved = TRUE))
  paths <- tengen_paths(root)
  expect_true(all(file.exists(c(paths$index, paths$output, paths$archive, paths$log, paths$report))))
  expect_equal(nrow(res$dropped), 1)                       # the game with "Pedro"
  expect_equal(nrow(read_ratings(paths$output)), nrow(res$output))
  expect_equal(nrow(read_ratings(paths$archive)), 1)
  # a second run keeps the ids and does not drop anything else
  idx2 <- run_quietly(update_player_index(root, tournaments_file = "torneos.xlsx"))
  expect_equal(idx2$lookup$player_id, idx$lookup$player_id)
  run_quietly(import_tournaments(root, tournaments_file = "torneos.xlsx", allow_unresolved = TRUE))
  expect_equal(nrow(utils::read.csv(paths$log)), 2)
})

test_that("an older input does not overwrite the output unless forced", {
  root <- make_root()
  run_quietly(update_player_index(root, tournaments_file = "torneos.xlsx"))
  run_quietly(import_tournaments(root, tournaments_file = "torneos.xlsx", allow_unresolved = TRUE))
  paths <- tengen_paths(root)
  older <- read_ratings(paths$ratings)[-1, ]
  write_ratings_workbook(older, paths$ratings)
  before <- tools::md5sum(c(paths$output, paths$archive, paths$log, paths$report))
  expect_error(run_quietly(import_tournaments(root, tournaments_file = "torneos.xlsx", allow_unresolved = TRUE)),
               "Nothing was written")
  expect_equal(tools::md5sum(c(paths$output, paths$archive, paths$log, paths$report)), before)
  expect_no_error(run_quietly(import_tournaments(root, tournaments_file = "torneos.xlsx",
                                                 allow_unresolved = TRUE, force = TRUE)))
})

test_that("missing inputs give clear errors", {
  root <- make_root()
  expect_error(update_player_index(root, tournaments_file = "no.xlsx"), "No se encontr")
  unlink(file.path(root, "config", "name_fixes.csv"))
  expect_error(update_player_index(root, tournaments_file = "torneos.xlsx"), "correcciones")
})

test_that("either name of the downloaded sheet is accepted, but not both", {
  root <- make_root()
  en <- file.path(root, "data", "Club Tengen de Go - Registro de Partidas (Responses).xlsx")
  es <- sub("Responses", "Respuestas", en)
  file.copy(en, es)
  expect_error(tengen_paths(root), "ratings_file")
  expect_equal(basename(tengen_paths(root, basename(es))$ratings), basename(es))
  unlink(en)
  paths <- tengen_paths(root)
  expect_equal(basename(paths$ratings), basename(es))
  expect_match(paths$output, "(Responses).xlsx", fixed = TRUE)   # the output name never changes
})

test_that("new and unfinished players are reported without writing anything", {
  root <- make_root()
  run_quietly(update_player_index(root, tournaments_file = "torneos.xlsx"))
  paths <- tengen_paths(root)
  r <- read_ratings(paths$ratings)
  extra <- r[1, ]
  extra[[1]] <- as.POSIXct("2026-02-01 12:00:00", tz = "UTC")
  extra[[3]] <- "Nueva Persona"
  extra[[4]] <- "ana pérez"
  write_ratings_workbook(rbind(r, extra), paths$ratings)
  files <- list.files(root, recursive = TRUE, full.names = TRUE)
  before <- tools::md5sum(files)
  x <- report_new_players(root)
  expect_equal(tools::md5sum(list.files(root, recursive = TRUE, full.names = TRUE)), before)
  expect_equal(x$status[x$name == "Nueva Persona"], "not_in_index")
  expect_true(is.na(x$same_as[x$name == "Nueva Persona"]))
  expect_false(is.na(x$same_as[x$name == "ana pérez"]))
  expect_equal(x$status[x$name == "Pedro"], "excluded")
  expect_false("Beto Lopez" %in% x$name)
})

test_that("fractions of a second do not look like an older download", {
  root <- make_root()
  run_quietly(update_player_index(root, tournaments_file = "torneos.xlsx"))
  run_quietly(import_tournaments(root, tournaments_file = "torneos.xlsx", allow_unresolved = TRUE))
  paths <- tengen_paths(root)
  r <- read_ratings(paths$ratings)
  r[[1]] <- r[[1]] + 0.4
  write_ratings_workbook(r, paths$ratings)
  expect_no_error(run_quietly(import_tournaments(root, tournaments_file = "torneos.xlsx",
                                                 allow_unresolved = TRUE)))
})
