# Add tournament games to the ratings data (issue #18).
# Run from the project root:  Rscript scripts/merge_ratings.R [--allow-unresolved] [--force]
# See README.md, section "Importar resultados de torneos".

source("scripts/tengen_players.R")
source("scripts/import_opengotha.R")
source("scripts/tengen_merge.R")

args <- commandArgs(trailingOnly = TRUE)
allow_unresolved <- "--allow-unresolved" %in% args
force <- "--force" %in% args

ratings_file     <- "data/Club Tengen de Go - Registro de Partidas (Responses).xlsx"
tournaments_file <- "data/Torneos CMM 2026.xlsx"
index_file       <- "outputs/player_index.xlsx"
out_file         <- "outputs/Club Tengen de Go - Registro de Partidas (Responses).xlsx"
archive_file     <- "outputs/excluded_games.xlsx"   # rows dropped because of excluded players
log_file         <- "outputs/consolidation_log.csv"

if (!file.exists(index_file)) stop("Run scripts/build_player_index.R first.", call. = FALSE)
lookup <- as.data.frame(readxl::read_excel(index_file, sheet = "lookup", col_types = "text"))
index  <- as.data.frame(readxl::read_excel(index_file, sheet = "index"))

# name checks. Single-name players with too few games must already be excluded by
# build_player_index.R (otherwise the index is out of date); the rest only get a warning.
one_word_rows <- !grepl(" ", trimws(index$recommended_name))
if (any(one_word_rows & index$n_games_total < MIN_GAMES_ONE_NAME)) {
  stop("The index has single-name players with fewer than ", MIN_GAMES_ONE_NAME,
       " games: re-run scripts/build_player_index.R.", call. = FALSE)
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

ratings <- read_ratings(ratings_file)
n_input <- nrow(ratings)
if (file.exists(archive_file)) ratings <- combine_ratings_archive(ratings, read_ratings(archive_file))
n_archive <- nrow(ratings) - n_input
games   <- read_all_tournaments(tournaments_file)

# players still waiting for a decision
pending <- index[index$needs_review %in% c(TRUE, "TRUE"), ]
used <- unique(c(games$black_name, games$white_name))
pending <- pending[vapply(pending$tournament_names, function(x) any(strsplit(x, "; ")[[1]] %in% used), logical(1)), ]
if (nrow(pending) > 0 && !allow_unresolved) {
  stop(sprintf(paste0("%d players in the tournament data have possible matches still unresolved ",
                      "(sheet 'decisions' of %s): %s.\nResolve them and re-run build_player_index.R, ",
                      "or use --allow-unresolved to treat them as separate players."),
               nrow(pending), index_file, paste(pending$recommended_name, collapse = ", ")), call. = FALSE)
}

res <- merge_tournament_games(ratings, games, lookup)
drop <- ratings_excluded_rows(ratings, lookup)
dropped <- ratings[drop, ]                      # raw names, kept in the archive
old <- apply_recommended_names(ratings[!drop, ], lookup)
unknown <- attr(resolve_names(c(ratings[[3]], ratings[[4]]), "ratings", lookup), "unknown")
if (length(unknown)) {
  warning("Names in the ratings data missing from the index (re-run build_player_index.R): ",
          paste(unknown, collapse = ", "), call. = FALSE)
}
out <- rbind(old, res$new_rows)
out <- out[order(out[[1]]), ]

# Guard: never overwrite a previous output with data that lacks some of its (non-tournament)
# rows, e.g. if an older download of the Google Sheet is used as input by mistake.
if (file.exists(out_file) && !force) {
  prev <- read_ratings(out_file)
  prev <- prev[!grepl("^torneo", normalize_name(ifelse(is.na(prev[[8]]), "", prev[[8]]))), ]
  known <- c(as.numeric(out[[1]]), as.numeric(ratings[[1]]))
  lost <- prev[!as.numeric(prev[[1]]) %in% known, ]
  if (nrow(lost) > 0) {
    stop(sprintf(paste0("%d rows of the existing %s are not in the input data (is the input an older ",
                        "download?). Nothing was written. Use --force to overwrite anyway."),
                 nrow(lost), out_file), call. = FALSE)
  }
}

dir.create("outputs", showWarnings = FALSE)
write_ratings_workbook(out, out_file)
write_ratings_workbook(dropped, archive_file)
log <- data.frame(date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), input_rows = n_input,
                  archive_rows_used = n_archive, output_rows = nrow(out),
                  dropped_historical_rows = nrow(dropped),
                  dropped_tournament_games = sum(res$report$status == "excluded"),
                  added_tournament_rows = nrow(res$new_rows))
utils::write.table(log, log_file, sep = ",", row.names = FALSE, col.names = !file.exists(log_file),
                   append = file.exists(log_file), fileEncoding = "UTF-8")
utils::write.csv(res$report, "outputs/tournament_import_report.csv", row.names = FALSE, fileEncoding = "UTF-8")

tab <- table(res$report$status)
cat(sprintf("Wrote %s: %d historical rows + %d new tournament rows.\n", out_file, nrow(old), nrow(res$new_rows)))
print(tab)
cat(sprintf("Dropped %d historical rows and %d tournament games involving excluded players (single name, fewer than %d games).
Historical rows are saved in %s: keep that file. A player comes back when they get a surname ('renames') or %d games.
",
            nrow(dropped), sum(res$report$status == "excluded"), MIN_GAMES_ONE_NAME, archive_file, MIN_GAMES_ONE_NAME))
cat("Details per game: outputs/tournament_import_report.csv\n")
if ("conflict" %in% names(tab)) cat("WARNING: games flagged 'conflict' were NOT added; check them in the report.\n")
