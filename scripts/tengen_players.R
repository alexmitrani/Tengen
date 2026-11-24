# Player index functions.
# See README.md, section "Importar resultados de torneos" for how to use them.
#
# NOTE: these files live in ./scripts (not ./R) on purpose: Shiny automatically
# sources every file in ./R when the app starts.
#
# Merging rule (conservative): players are only merged automatically when there
# is strong evidence:
#   (a) the names are identical after removing accents/case/extra spaces,
#   (b) a coded fix applies (NAME_FIXES, taken from the fixes in app.R), or
#   (c) the user wrote the merge in the "decisions" sheet of player_index.xlsx.
# Similar-looking names (e.g. "Cris" / "Cristian Villacura") are NEVER merged
# automatically; at most they are offered as suggestions.

# Coded name fixes, as normalised keys. Same fixes as in app.R
# (Anibal -> Aníbal, Nicolás -> Nico, Panchito -> Francisco).
NAME_FIXES <- c(nicolas = "nico", panchito = "francisco")

# Everyone in the index and the ratings must have at least two names (name and
# surname). A player whose recommended name is a single word is removed from the
# index and the ratings output unless they have at least this many games
# (ratings games + new tournament games). Giving the player a surname (sheet
# 'renames') or reaching this many games brings them back on the next run.
MIN_GAMES_ONE_NAME <- 5

normalize_name <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- tolower(trimws(x))
  gsub("\\s+", " ", x)
}

name_key <- function(x) {
  k <- normalize_name(x)
  fixed <- NAME_FIXES[k]
  unname(ifelse(is.na(fixed), k, fixed))
}

# "SURNAME FIRSTNAME(S)" -> "Firstname Surname". The first word is the surname.
tournament_to_firstname_surname <- function(x) {
  vapply(strsplit(trimws(x), "\\s+"), function(tok) {
    tok <- stringi::stri_trans_totitle(tok)
    if (length(tok) == 1) tok else paste(c(tok[-1], tok[1]), collapse = " ")
  }, character(1))
}

n_accents <- function(x) {
  ascii <- stringi::stri_trans_general(x, "Latin-ASCII")
  mapply(function(a, b) sum(strsplit(a, "")[[1]] != strsplit(b, "")[[1]]), x, ascii, USE.NAMES = FALSE)
}

next_ids <- function(n, existing) {
  nums <- suppressWarnings(as.integer(sub("^P", "", existing)))
  start <- if (all(is.na(nums))) 0L else max(nums, na.rm = TRUE)
  sprintf("P%03d", start + seq_len(n))
}

.suggest_for <- function(i, groups, ids = FALSE) {
  g <- groups[i, ]
  if (g$has_ratings || !g$has_tournament) return("")
  toks <- strsplit(g$key, " ")[[1]]
  out <- character()
  for (j in seq_len(nrow(groups))[-i]) {
    o <- groups[j, ]
    otoks <- strsplit(o$key, " ")[[1]]
    close <- stringdist::stringdist(g$key, o$key, method = "jw") < 0.1
    subset <- all(otoks %in% toks) || all(toks %in% otoks)
    if (o$has_ratings && (subset || close)) {
      out <- c(out, if (ids) o$player_id else sprintf("%s (ratings)", o$recommended))
    } else if (!o$has_ratings && (close || (subset && length(otoks) != length(toks)))) {
      out <- c(out, if (ids) o$player_id else sprintf("%s (tournament only)", o$recommended))
    }
  }
  paste(unique(out), collapse = "; ")
}

# Build the player index.
#  ratings_names:    character vector with one element per use of a name in the
#                    ratings data (so frequencies can be counted)
#  tournament_names: distinct names as they appear in the tournament sheets
#  prior_lookup:     previous lookup (source, name_variant, player_id) to keep ids stable
#  decisions:        previous decisions sheet (source, name_variant, merge_into, ...)
#  renames:          previous rename sheet (player_id, new_name)
#  tournament_games: tournament names, one element per use in a tournament game that is
#                    not already in the ratings data (counted towards n_games_total)
#  min_games:        single-name players with fewer games than this are excluded
#                    (removed from `index`, listed in `excluded`; kept in `lookup`
#                    with excluded = TRUE so that player ids stay stable)
build_player_index <- function(ratings_names, tournament_names,
                               prior_lookup = NULL, decisions = NULL, renames = NULL,
                               tournament_games = NULL, min_games = MIN_GAMES_ONE_NAME) {
  ratings_names <- trimws(ratings_names[!is.na(ratings_names)])
  counts <- table(ratings_names)
  r_vars <- data.frame(source = "ratings", name_variant = names(counts),
                       n = as.integer(counts), nt = 0L, stringsAsFactors = FALSE)
  r_vars$full <- r_vars$name_variant
  t_names <- sort(unique(trimws(tournament_names[!is.na(tournament_names)])))
  tg <- trimws(tournament_games[!is.na(tournament_games)])
  t_vars <- data.frame(source = rep("tournament", length(t_names)), name_variant = t_names, n = rep(0L, length(t_names)),
                       nt = as.integer(table(factor(tg, levels = t_names))),
                       stringsAsFactors = FALSE)
  t_vars$full <- tournament_to_firstname_surname(t_names)
  vars <- rbind(r_vars, t_vars)
  vars$gkey <- name_key(vars$full)

  # (c) decisions written by the user
  if (!is.null(decisions) && nrow(decisions) > 0) {
    dec <- decisions[!is.na(decisions$merge_into) & trimws(decisions$merge_into) != "", , drop = FALSE]
    for (k in seq_len(nrow(dec))) {
      from <- vars$gkey[vars$source == dec$source[k] & vars$name_variant == dec$name_variant[k]]
      target <- trimws(dec$merge_into[k])
      to <- NA_character_
      if (grepl("^P[0-9]+$", target) && !is.null(prior_lookup)) {
        pv <- prior_lookup[prior_lookup$player_id == target, ]
        hit <- vars$gkey[match(paste(pv$source, pv$name_variant),
                               paste(vars$source, vars$name_variant))]
        if (length(hit) && !all(is.na(hit))) to <- hit[!is.na(hit)][1]
      }
      if (is.na(to)) {
        tk <- name_key(target)
        if (tk %in% vars$gkey) to <- tk
        else {
          tk2 <- name_key(tournament_to_firstname_surname(target))
          if (tk2 %in% vars$gkey) to <- tk2
        }
      }
      if (length(from) == 0 || is.na(to)) {
        warning(sprintf("Decision not applied (name or target not found): '%s' -> '%s'",
                        dec$name_variant[k], target), call. = FALSE)
        next
      }
      vars$gkey[vars$gkey == from[1]] <- to
    }
  }

  # ids
  gkeys <- unique(vars$gkey)
  prior_id <- rep(NA_character_, nrow(vars))
  if (!is.null(prior_lookup) && nrow(prior_lookup) > 0) {
    prior_id <- prior_lookup$player_id[match(paste(vars$source, vars$name_variant),
                                             paste(prior_lookup$source, prior_lookup$name_variant))]
    # After the consolidated data replaces the Google Sheet, ratings names are the
    # recommended names of the previous index: match those too, so ids stay stable.
    if ("recommended_name" %in% names(prior_lookup)) {
      by_rec <- prior_lookup$player_id[match(vars$name_variant, prior_lookup$recommended_name)]
      use <- is.na(prior_id) & vars$source == "ratings"
      prior_id[use] <- by_rec[use]
    }
  }
  ids <- setNames(rep(NA_character_, length(gkeys)), gkeys)
  for (g in gkeys) {
    p <- prior_id[vars$gkey == g]
    p <- p[!is.na(p)]
    if (length(p)) ids[g] <- sort(p)[1]
  }
  missing <- is.na(ids)
  ids[missing] <- next_ids(sum(missing), c(ids[!missing], prior_lookup$player_id))
  vars$player_id <- unname(ids[vars$gkey])

  # recommended names
  rec <- vapply(gkeys, function(g) {
    v <- vars[vars$gkey == g, ]
    tv <- v[v$source == "tournament", ]
    if (nrow(tv)) {
      tv <- tv[order(-n_accents(tv$full), tv$full), ]
      return(tv$full[1])
    }
    is_fix <- normalize_name(v$name_variant) %in% names(NAME_FIXES)
    v <- v[order(is_fix, -v$n, -n_accents(v$name_variant)), ]
    v$name_variant[1]
  }, character(1))
  vars$recommended <- unname(rec[vars$gkey])
  if (!is.null(renames) && nrow(renames) > 0) {
    ren <- renames[!is.na(renames$new_name) & trimws(renames$new_name) != "", ]
    for (k in seq_len(nrow(ren))) {
      vars$recommended[vars$player_id == ren$player_id[k]] <- trimws(ren$new_name[k])
    }
  }

  # one row per player
  groups <- do.call(rbind, lapply(gkeys, function(g) {
    v <- vars[vars$gkey == g, ]
    data.frame(
      key = g, player_id = v$player_id[1], recommended = v$recommended[1],
      has_ratings = any(v$source == "ratings"), has_tournament = any(v$source == "tournament"),
      ratings_names = paste(v$name_variant[v$source == "ratings"], collapse = "; "),
      tournament_names = paste(v$name_variant[v$source == "tournament"], collapse = "; "),
      n_games_ratings = sum(v$n), n_games_tournament = sum(v$nt), stringsAsFactors = FALSE)
  }))
  groups <- groups[order(groups$player_id), ]
  groups$n_games_total <- groups$n_games_ratings + groups$n_games_tournament
  groups$excluded <- !grepl(" ", trimws(groups$recommended)) & groups$n_games_total < min_games
  excl <- groups[groups$excluded, ]
  groups <- groups[!groups$excluded, ]
  vars$excluded <- vars$player_id %in% excl$player_id
  groups$suggested_matches <- vapply(seq_len(nrow(groups)), .suggest_for, character(1), groups = groups)
  groups$suggested_match_player_id <- vapply(seq_len(nrow(groups)), .suggest_for, character(1),
                                             groups = groups, ids = TRUE)
  groups$status <- ifelse(groups$has_ratings & groups$has_tournament, "linked",
                   ifelse(groups$has_ratings, "ratings_only", "tournament_only"))
  groups$needs_review <- groups$suggested_matches != ""
  groups$needs_surname <- !grepl(" ", trimws(groups$recommended))
  groups$index <- seq_len(nrow(groups))

  index <- groups[, c("index", "player_id", "recommended", "ratings_names",
                      "tournament_names", "status", "needs_review", "needs_surname",
                      "n_games_ratings", "n_games_tournament", "n_games_total")]
  names(index)[3] <- "recommended_name"

  excluded <- data.frame(player_id = excl$player_id, recommended_name = excl$recommended,
                         ratings_names = excl$ratings_names, tournament_names = excl$tournament_names,
                         n_games_ratings = excl$n_games_ratings,
                         n_games_tournament = excl$n_games_tournament,
                         n_games_total = excl$n_games_total, stringsAsFactors = FALSE)
  excluded <- excluded[order(-excluded$n_games_total, excluded$player_id), ]

  lookup <- vars[, c("source", "name_variant", "player_id", "recommended", "excluded")]
  names(lookup)[4] <- "recommended_name"

  # decisions sheet: pending rows + decisions already applied
  pending <- groups[groups$needs_review, ]
  new_dec <- data.frame(
    source = rep("tournament", nrow(pending)),
    name_variant = vapply(pending$tournament_names, function(x) strsplit(x, "; ")[[1]][1], character(1)),
    player_id = pending$player_id, recommended_name = pending$recommended,
    suggested_matches = pending$suggested_matches,
    suggested_match_player_id = pending$suggested_match_player_id, merge_into = rep("", nrow(pending)), stringsAsFactors = FALSE)
  if (!is.null(decisions) && nrow(decisions) > 0) {
    kept <- decisions[!is.na(decisions$merge_into) & trimws(decisions$merge_into) != "", , drop = FALSE]
    kept <- kept[, intersect(names(new_dec), names(kept)), drop = FALSE]
    for (cn in setdiff(names(new_dec), names(kept))) kept[[cn]] <- rep("", nrow(kept))
    kept <- kept[, names(new_dec)]
    new_dec <- rbind(new_dec[!new_dec$name_variant %in% kept$name_variant, ], kept)
  }
  # renames sheet: keep the user's entries and add a blank row for every player that still
  # needs a surname (single-word recommended name), so the user only has to fill in new_name.
  old <- if (is.null(renames) || nrow(renames) == 0) NULL else renames[, c("player_id", "new_name")]
  keep <- if (is.null(old)) character() else old$player_id
  todo <- index$player_id[index$needs_surname & !index$player_id %in% keep]
  ids <- c(keep, todo)
  renames <- data.frame(player_id = ids,
                        current_name = index$recommended_name[match(ids, index$player_id)],
                        n_games_total = index$n_games_total[match(ids, index$player_id)],
                        new_name = c(if (!is.null(old)) old$new_name, rep(NA_character_, length(todo))),
                        stringsAsFactors = FALSE)
  renames <- renames[!is.na(renames$current_name), ]
  renames <- renames[order(!is.na(renames$new_name), -renames$n_games_total), ]
  list(index = index, lookup = lookup, decisions = new_dec, renames = renames, excluded = excluded)
}

# Map names to recommended names. Unknown names are returned unchanged and
# reported in attr(, "unknown").
resolve_names <- function(x, source, lookup, what = "recommended_name") {
  l <- lookup[lookup$source == source, ]
  i <- match(trimws(x), l$name_variant)
  out <- l[[what]][i]
  unknown <- unique(x[is.na(i) & !is.na(x)])
  out[is.na(i)] <- if (what == "recommended_name") x[is.na(i)] else NA_character_
  attr(out, "unknown") <- unknown
  out
}
