# Indice de jugadores.

#' Cantidad minima de partidas para un jugador con un solo nombre
#'
#' Todas las personas del índice y de los datos de rating deben tener al menos dos
#' nombres (nombre y apellido). Un jugador cuyo nombre recomendado es una sola
#' palabra se excluye si tiene menos partidas que este número (partidas de la
#' planilla más partidas de torneo nuevas). Vuelve a incluirse cuando se le agrega
#' un apellido (hoja `renames`) o alcanza esta cantidad.
#' @keywords internal
MIN_GAMES_ONE_NAME <- 5

#' Normalizar un nombre
#'
#' Quita tildes, pasa a minúsculas y elimina espacios sobrantes.
#'
#' @param x vector de nombres.
#' @return vector de caracteres normalizado.
#' @keywords internal
normalize_name <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- tolower(trimws(x))
  gsub("\\s+", " ", x)
}

#' Clave para reconocer un mismo nombre
#'
#' @inheritParams normalize_name
#' @param name_fixes vector de caracteres con nombres: correcciones normalizadas,
#'   como las que entrega [normalize_name_fixes()].
#' @return la clave de cada nombre; dos nombres con la misma clave se consideran la
#'   misma persona.
#' @keywords internal
name_key <- function(x, name_fixes = character()) {
  k <- normalize_name(x)
  fixed <- name_fixes[k]
  unname(ifelse(is.na(fixed), k, fixed))
}

#' Partículas con que empiezan los apellidos compuestos
#' @keywords internal
SURNAME_PARTICLES <- c("de", "del", "la", "las", "los", "van", "von", "da", "di", "san", "santa")

#' Convertir un nombre de torneo a nombre y apellido
#'
#' OpenGotha escribe `APELLIDO NOMBRE`. Se considera que la primera palabra es el
#' apellido; si es una partícula (`de`, `del`, `la`, `van`, `san`, ...), el
#' apellido incluye las palabras siguientes hasta la primera que no lo sea, dejando
#' siempre al menos una palabra como nombre.
#'
#' @param x vector de nombres en formato de torneo.
#' @return vector en formato `Nombre Apellido`.
#' @keywords internal
tournament_to_firstname_surname <- function(x) {
  vapply(strsplit(trimws(x), "\\s+"), function(tok) {
    tok <- stringi::stri_trans_totitle(tok)
    if (length(tok) == 1) return(tok)
    n <- 1
    while (n < length(tok) - 1 && tolower(tok[n]) %in% SURNAME_PARTICLES) n <- n + 1
    paste(c(tok[-seq_len(n)], tok[seq_len(n)]), collapse = " ")
  }, character(1))
}

#' Contar las letras con tilde
#'
#' @inheritParams normalize_name
#' @return la cantidad de caracteres con tilde u otro signo en cada nombre.
#' @keywords internal
n_accents <- function(x) {
  ascii <- stringi::stri_trans_general(x, "Latin-ASCII")
  mapply(function(a, b) sum(strsplit(a, "")[[1]] != strsplit(b, "")[[1]]), x, ascii, USE.NAMES = FALSE)
}

#' Crear identificadores de jugador nuevos
#'
#' @param n cantidad de identificadores que se necesitan.
#' @param existing identificadores ya usados (`P001`, `P002`, ...).
#' @return vector con `n` identificadores consecutivos.
#' @keywords internal
next_ids <- function(n, existing) {
  nums <- suppressWarnings(as.integer(sub("^P", "", existing)))
  start <- if (all(is.na(nums))) 0L else max(nums, na.rm = TRUE)
  sprintf("P%03d", start + seq_len(n))
}

#' Sugerir posibles coincidencias para un jugador de torneo
#'
#' Las sugerencias nunca se aplican solas: la persona usuaria decide en la hoja
#' `decisions`.
#'
#' @param i fila del jugador en `groups`.
#' @param groups data frame con una fila por jugador.
#' @param ids si es `TRUE`, devuelve identificadores en vez de nombres.
#' @param not_same pares de identificadores (`"P001 P002"`) que no se sugieren.
#' @return una cadena con las sugerencias separadas por `;` (vacía si no hay).
#' @keywords internal
#' @name suggest_for
.suggest_for <- function(i, groups, ids = FALSE, not_same = character()) {
  g <- groups[i, ]
  if (g$has_ratings || !g$has_tournament) return("")
  toks <- strsplit(g$key, " ")[[1]]
  out <- character()
  for (j in seq_len(nrow(groups))[-i]) {
    o <- groups[j, ]
    if (paste(g$player_id, o$player_id) %in% not_same) next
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

#' Identificadores en una celda de `distinct_from`
#'
#' @param x texto de una celda, p. ej. `"P002; P010"`.
#' @return los identificadores. Se detiene si algo no es un identificador.
#' @keywords internal
parse_ids <- function(x) {
  if (is.na(x)) return(character())
  ids <- trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  ids <- ids[nzchar(ids)]
  if (any(!grepl("^P[0-9]+$", ids))) {
    stop("En la columna 'distinct_from' de la hoja 'decisions' van identificadores (P001; P002), no: ",
         x, call. = FALSE)
  }
  ids
}

#' Elegir el nombre recomendado
#'
#' Se prefiere la forma más completa: más palabras; a igualdad, más tildes; luego la
#' del torneo y luego la más usada. Las variantes que `name_fixes` corrige no
#' compiten.
#'
#' @param v filas de una persona, con `source`, `name_variant`, `full` y `n`.
#' @inheritParams name_key
#' @return un nombre en formato `Nombre Apellido`.
#' @keywords internal
best_name <- function(v, name_fixes = character()) {
  is_fix <- v$source == "ratings" & normalize_name(v$name_variant) %in% names(name_fixes)
  if (!all(is_fix)) v <- v[!is_fix, ]
  words <- lengths(strsplit(trimws(v$full), "\\s+"))
  v$full[order(-words, -n_accents(v$full), v$source != "tournament", -v$n, v$full)][1]
}

#' Construir el índice de jugadores
#'
#' Solo se unen automáticamente los nombres idénticos salvo tildes, mayúsculas y
#' espacios, las correcciones de `name_fixes` y las uniones que la persona usuaria
#' escribe en la hoja `decisions`. Los nombres parecidos nunca se unen solos.
#'
#' Los nombres que compartían identificador en `prior_lookup` siguen unidos, aunque
#' la decisión o corrección que los unió ya no se reproduzca. Para separarlos se
#' escribe en la columna `distinct_from` de `decisions` el identificador de la
#' persona que ese nombre **no** es. Cada persona tiene un identificador propio; si
#' no fuera así, la función se detiene.
#'
#' @param ratings_names nombres de las partidas, uno por cada uso (para poder
#'   contarlos).
#' @param tournament_names nombres distintos de las hojas de torneos.
#' @param prior_lookup tabla `lookup` anterior, para mantener los identificadores.
#' @param decisions hoja `decisions` anterior.
#' @param renames hoja `renames` anterior.
#' @param tournament_games nombres de las partidas de torneo que todavía no están en
#'   las partidas, uno por cada uso.
#' @param min_games los jugadores con un solo nombre y menos partidas que este
#'   número se excluyen. Quedan en `lookup` con `excluded = TRUE` para que su
#'   identificador no cambie.
#' @param full_names vector con `Nombre Apellido` para los nombres de torneo cuya
#'   división se conoce; sus nombres son los nombres de torneo.
#' @inheritParams name_key
#' @return una lista con los data frames `index`, `lookup`, `decisions`, `renames`
#'   y `excluded`.
#' @keywords internal
build_player_index <- function(ratings_names, tournament_names,
                               prior_lookup = NULL, decisions = NULL, renames = NULL,
                               tournament_games = NULL, min_games = MIN_GAMES_ONE_NAME,
                               name_fixes = character(), full_names = NULL) {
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
  known <- t_names %in% names(full_names)
  t_vars$full[known] <- unname(full_names[t_names[known]])
  vars <- rbind(r_vars, t_vars)
  vars$gkey <- name_key(vars$full, name_fixes)

  # decisions written by the user
  if (!is.null(decisions) && nrow(decisions) > 0) {
    if (is.null(decisions$note)) decisions$note <- rep(NA_character_, nrow(decisions))
    applies <- which(!is.na(decisions$merge_into) & trimws(decisions$merge_into) != "")
    dec <- decisions[!is.na(decisions$merge_into) & trimws(decisions$merge_into) != "", , drop = FALSE]
    for (k in seq_len(nrow(dec))) {
      row <- applies[k]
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
        tk <- name_key(target, name_fixes)
        if (tk %in% vars$gkey) to <- tk
        else {
          tk2 <- name_key(tournament_to_firstname_surname(target), name_fixes)
          if (tk2 %in% vars$gkey) to <- tk2
        }
      }
      if (length(from) == 0 || is.na(to)) {
        # un nombre que ya salió de los datos sigue unido si así quedó en lookup
        done <- length(from) == 0 && !is.null(prior_lookup) &&
          any(prior_lookup$source == dec$source[k] & prior_lookup$name_variant == dec$name_variant[k] &
                prior_lookup$player_id == target)
        if (!done && (is.na(decisions$note[row]) || !nzchar(decisions$note[row]))) {   # se avisa una vez
          warning(sprintf("Decision not applied (name or target not found): '%s' -> '%s'",
                          dec$name_variant[k], target), call. = FALSE)
          decisions$note[row] <- "no aplicada: no se encontr\u00f3 el nombre o el destino"
        }
        next
      }
      decisions$note[row] <- NA_character_
      vars$gkey[vars$gkey == from[1]] <- to
    }
  }

  # ids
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

  # nombres marcados como personas distintas: el nombre (con sus variantes iguales
  # salvo tildes y mayúsculas) no se une a la persona indicada
  apart <- list()
  detached <- list()   # nombres que dejan de pertenecer a un identificador
  if (!is.null(decisions) && "distinct_from" %in% names(decisions)) {
    for (k in which(!is.na(decisions$distinct_from) & nzchar(trimws(decisions$distinct_from)))) {
      v <- which(vars$source == decisions$source[k] & vars$name_variant == decisions$name_variant[k])
      if (length(v) == 0) next
      same <- which(normalize_name(vars$full) == normalize_name(vars$full[v[1]]))
      no <- parse_ids(decisions$distinct_from[k])
      target <- trimws(decisions$merge_into[k])
      for (id in no) {
        others <- setdiff(which(vars$gkey == vars$gkey[v[1]]), same)
        holder <- id %in% prior_id[others]
        if (!is.na(target) && nzchar(target) && (target == id || holder)) {
          stop(sprintf("La hoja 'decisions' se contradice en '%s': merge_into = '%s' y distinct_from = '%s'.",
                       decisions$name_variant[k], target, id), call. = FALSE)
        }
        if (holder) vars$gkey[same] <- paste0(vars$gkey[v[1]], " ~", v[1])
        split_off <- same[prior_id[same] %in% id]
        if (length(split_off)) detached[[id]] <- c(detached[[id]], vars$full[split_off])
        prior_id[split_off] <- NA_character_
      }
      apart[[length(apart) + 1]] <- list(vars = same, ids = no)
    }
  }

  # los nombres que ya compartían identificador siguen unidos
  for (id in unique(prior_id[!is.na(prior_id)])) {
    keys <- unique(vars$gkey[which(prior_id == id)])
    if (length(keys) > 1) vars$gkey[vars$gkey %in% keys] <- keys[1]
  }

  gkeys <- unique(vars$gkey)
  ids <- setNames(rep(NA_character_, length(gkeys)), gkeys)
  for (g in gkeys) {
    p <- prior_id[vars$gkey == g]
    p <- p[!is.na(p)]
    if (length(p)) ids[g] <- sort(p)[1]
  }
  missing <- is.na(ids)
  ids[missing] <- next_ids(sum(missing), c(ids[!missing], prior_lookup$player_id))
  vars$player_id <- unname(ids[vars$gkey])

  # recommended names: the one a player already has is kept, unless a new and more
  # complete name joins them
  has_prior <- !is.null(prior_lookup) && nrow(prior_lookup) > 0 &&
    "recommended_name" %in% names(prior_lookup)
  is_new <- logical(nrow(vars))
  if (has_prior) {
    is_new <- !paste(vars$source, vars$name_variant) %in%
      paste(prior_lookup$source, prior_lookup$name_variant) &
      !(vars$source == "ratings" & vars$name_variant %in% prior_lookup$recommended_name)
  }
  words <- function(x) lengths(strsplit(trimws(x), "\\s+"))
  rec <- vapply(gkeys, function(g) {
    mine <- which(vars$gkey == g)
    best <- best_name(vars[mine, ], name_fixes)
    if (!has_prior) return(best)
    ids_before <- unique(stats::na.omit(prior_id[mine]))
    before <- unique(prior_lookup$recommended_name[prior_lookup$player_id %in% ids_before])
    gone <- as.character(unlist(detached[ids_before]))
    before <- before[!is.na(before) & !name_key(before, name_fixes) %in% name_key(gone, name_fixes)]
    if (length(before) != 1) return(best)
    fresh <- mine[is_new[mine]]
    if (length(fresh) && words(best_name(vars[fresh, ], name_fixes)) > words(before)) return(best)
    before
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
  if (anyDuplicated(groups$player_id)) {
    stop("Error interno: hay jugadores distintos con el mismo player_id (",
         paste(unique(groups$player_id[duplicated(groups$player_id)]), collapse = ", "), ").", call. = FALSE)
  }
  # pares que la persona usuaria marcó como distintos: no se sugieren
  not_same <- unlist(lapply(apart, function(a) {
    own <- unique(vars$player_id[a$vars])
    c(outer(own, a$ids, paste), outer(a$ids, own, paste))
  }))
  groups$n_games_total <- groups$n_games_ratings + groups$n_games_tournament
  groups$excluded <- !grepl(" ", trimws(groups$recommended)) & groups$n_games_total < min_games
  excl <- groups[groups$excluded, ]
  groups <- groups[!groups$excluded, ]
  vars$excluded <- vars$player_id %in% excl$player_id
  groups$suggested_matches <- vapply(seq_len(nrow(groups)), .suggest_for, character(1), groups = groups,
                                     not_same = not_same)
  groups$suggested_match_player_id <- vapply(seq_len(nrow(groups)), .suggest_for, character(1),
                                             groups = groups, ids = TRUE, not_same = not_same)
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
  # los nombres anteriores que ya no aparecen se conservan, para reconocerlos si vuelven
  if (!is.null(prior_lookup) && nrow(prior_lookup) > 0) {
    gone <- prior_lookup[!paste(prior_lookup$source, prior_lookup$name_variant) %in%
                           paste(lookup$source, lookup$name_variant), , drop = FALSE]
    if (nrow(gone) > 0) {
      now <- match(gone$player_id, lookup$player_id)
      old_rec <- if ("recommended_name" %in% names(gone)) gone$recommended_name else gone$name_variant
      old_excl <- if ("excluded" %in% names(gone)) gone$excluded %in% c(TRUE, "TRUE") else logical(nrow(gone))
      lookup <- rbind(lookup, data.frame(
        source = gone$source, name_variant = gone$name_variant, player_id = gone$player_id,
        recommended_name = ifelse(is.na(now), old_rec, lookup$recommended_name[now]),
        excluded = ifelse(is.na(now), old_excl, lookup$excluded[now]), stringsAsFactors = FALSE))
    }
  }

  # decisions sheet: pending rows + decisions already applied
  pending <- groups[groups$needs_review, ]
  new_dec <- data.frame(
    source = rep("tournament", nrow(pending)),
    name_variant = vapply(pending$tournament_names, function(x) strsplit(x, "; ")[[1]][1], character(1)),
    player_id = pending$player_id, recommended_name = pending$recommended,
    suggested_matches = pending$suggested_matches,
    suggested_match_player_id = pending$suggested_match_player_id, merge_into = rep("", nrow(pending)),
    distinct_from = rep("", nrow(pending)), note = rep("", nrow(pending)), stringsAsFactors = FALSE)
  if (!is.null(decisions) && nrow(decisions) > 0) {
    filled <- function(col) {
      if (is.null(decisions[[col]])) return(logical(nrow(decisions)))
      !is.na(decisions[[col]]) & trimws(decisions[[col]]) != ""
    }
    kept <- decisions[filled("merge_into") | filled("distinct_from"), , drop = FALSE]
    kept <- kept[, intersect(names(new_dec), names(kept)), drop = FALSE]
    for (cn in setdiff(names(new_dec), names(kept))) kept[[cn]] <- rep("", nrow(kept))
    kept <- kept[, names(new_dec)]
    # una fila ya decidida muestra las sugerencias vigentes
    now <- match(paste(kept$source, kept$name_variant), paste(new_dec$source, new_dec$name_variant))
    for (cn in c("player_id", "recommended_name", "suggested_matches", "suggested_match_player_id")) {
      kept[[cn]][!is.na(now)] <- new_dec[[cn]][now[!is.na(now)]]
    }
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

#' Traducir nombres usando el índice de jugadores
#'
#' @param x vector de nombres.
#' @param source `"ratings"` o `"tournament"`.
#' @param lookup tabla `lookup` del índice.
#' @param what columna de `lookup` que se quiere obtener.
#' @return los valores traducidos. Los nombres desconocidos quedan en el atributo
#'   `unknown`.
#' @keywords internal
resolve_names <- function(x, source, lookup, what = "recommended_name") {
  l <- lookup[lookup$source == source, ]
  i <- match(trimws(x), l$name_variant)
  out <- l[[what]][i]
  unknown <- unique(x[is.na(i) & !is.na(x)])
  out[is.na(i)] <- if (what == "recommended_name") x[is.na(i)] else NA_character_
  attr(out, "unknown") <- unknown
  out
}
