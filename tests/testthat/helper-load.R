# Small OpenGotha-like workbook in a temp file
make_workbook <- function(path) {
  s1 <- rbind(
    c("Torneo Prueba", rep(NA, 8)),
    c("Num", "Name", "R 1", "R 2", "R 3", NA, NA, NA, NA),
    c("1", "Perez Ana", "2+/b0", "3-", "0+", NA, NA, NA, NA),
    c("2", "Lopez Beto", "1-/w0", "0-", "3+", NA, NA, NA, NA),
    c("3", "Soto Cris", "0+", "1+", "2-", NA, NA, NA, NA),
    c(NA, NA, NA, NA, NA, NA, NA, NA, NA),
    c("OpenGotha 3.50", rep(NA, 8)),
    c("46046.77", rep(NA, 8)))
  s2 <- s1; s2[1, 1] <- "Torneo Prueba 9x9"; s2[8, 1] <- "24/01/2026 18:32:00"
  s3 <- s1[1:6, ]
  wb <- openxlsx::createWorkbook()
  for (nm in c("T_19x19", "T_9x9", "NoDate")) openxlsx::addWorksheet(wb, nm)
  openxlsx::writeData(wb, "T_19x19", as.data.frame(s1), colNames = FALSE)
  openxlsx::writeData(wb, "T_9x9", as.data.frame(s2), colNames = FALSE)
  openxlsx::writeData(wb, "NoDate", as.data.frame(s3), colNames = FALSE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

# build_player_index() without the exclusion rule (min_games = 0), for tests of other behaviour
bpi <- function(..., min_games = 0) build_player_index(..., min_games = min_games)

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
