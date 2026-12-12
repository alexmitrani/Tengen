test_that("normalisation folds accents and case", {
  expect_equal(normalize_name("  Inés  "), "ines")
  fixes <- c(tomas = "tomi", paquita = "francisca")
  expect_equal(name_key("Tomás", fixes), "tomi"); expect_equal(name_key("Paquita", fixes), "francisca")
  expect_equal(name_key("Tomás"), "tomas")
})

test_that("only strong evidence merges players; similar names stay separate", {
  r <- c("Ines", "Inés", "Inés", "Dani", "Daniel Quiroga", "Hugo", "Hugo Zamora", "Pia")
  t <- c("Quiroga Daniel", "Zamora Hugo", "Valdes Pia", "Ferrer Olga")
  x <- bpi(r, t)
  l <- x$lookup
  id <- function(n, s) l$player_id[l$source == s & l$name_variant == n]
  expect_equal(id("Ines", "ratings"), id("Inés", "ratings"))                 # accent fold
  expect_equal(id("Quiroga Daniel", "tournament"), id("Daniel Quiroga", "ratings"))
  expect_equal(id("Zamora Hugo", "tournament"), id("Hugo Zamora", "ratings"))
  expect_false(id("Dani", "ratings") == id("Daniel Quiroga", "ratings"))     # NOT merged
  expect_false(id("Hugo", "ratings") == id("Hugo Zamora", "ratings"))
  expect_false(id("Valdes Pia", "tournament") == id("Pia", "ratings"))        # needs a decision
  expect_true(x$index$needs_review[x$index$recommended_name == "Pia Valdes"])
  expect_equal(length(unique(l$player_id)), nrow(x$index))
})

test_that("decisions merge players and ids stay stable", {
  r <- c("Pia", "Dani"); t <- c("Valdes Pia")
  x1 <- bpi(r, t)
  dec <- data.frame(source = "tournament", name_variant = "Valdes Pia", merge_into = "Pia")
  x2 <- bpi(r, t, prior_lookup = x1$lookup, decisions = dec)
  l <- x2$lookup
  expect_equal(l$player_id[l$name_variant == "Valdes Pia"], l$player_id[l$name_variant == "Pia"])
  expect_equal(x2$lookup$recommended_name[l$name_variant == "Pia"], "Pia Valdes")
  expect_equal(l$player_id[l$name_variant == "Dani"], x1$lookup$player_id[x1$lookup$name_variant == "Dani"])
  # decision is carried over on rebuild
  x3 <- bpi(r, t, prior_lookup = x2$lookup, decisions = x2$decisions)
  expect_equal(x3$index$player_id, x2$index$player_id)
})

test_that("decisions sheet gives the player_id of each suggested match", {
  x <- bpi(c("Pia", "Dani"), c("Valdes Pia"))
  d <- x$decisions
  alex_id <- x$lookup$player_id[x$lookup$source == "ratings" & x$lookup$name_variant == "Pia"]
  expect_equal(d$suggested_match_player_id[d$name_variant == "Valdes Pia"], alex_id)
  # using the suggested id as the decision merges the players
  d$merge_into <- d$suggested_match_player_id
  x2 <- bpi(c("Pia", "Dani"), c("Valdes Pia"), prior_lookup = x$lookup, decisions = d)
  expect_equal(nrow(x2$index), 2)
})

test_that("accented spelling is preferred for the recommended name", {
  expect_equal(n_accents(c("Tomas", "Tomás")), c(0, 1))
  x <- bpi("Pia", c("Ibarra Tomas", "Ibarra Tomás"))
  expect_true("Tomás Ibarra" %in% x$index$recommended_name)
})

test_that("players without a surname are flagged and listed in the renames template", {
  x <- bpi(c("Pia", "Dani", "Dani"), c("Valdes Pia"),
                          decisions = data.frame(source = "tournament", name_variant = "Valdes Pia", merge_into = "Pia"))
  expect_equal(x$index$needs_surname[x$index$recommended_name == "Dani"], TRUE)
  expect_equal(x$index$needs_surname[x$index$recommended_name == "Pia Valdes"], FALSE)
  expect_equal(x$renames$current_name, "Dani"); expect_true(is.na(x$renames$new_name))
  # filling in new_name applies it and keeps the row on rebuild
  ren <- data.frame(player_id = x$renames$player_id, new_name = "Dani Rojas")
  x2 <- bpi(c("Pia", "Dani", "Dani"), c("Valdes Pia"), prior_lookup = x$lookup,
                           decisions = data.frame(source = "tournament", name_variant = "Valdes Pia", merge_into = "Pia"),
                           renames = ren)
  expect_true("Dani Rojas" %in% x2$index$recommended_name)
  expect_false(any(x2$index$needs_surname))
  expect_equal(x2$renames$new_name, "Dani Rojas")
})

test_that("single-name players with fewer than 5 games are excluded from the index", {
  r <- c(rep("Ana Soto", 6), rep("Pedro", 4), rep("Juan", 5), "Luis Rojas")
  x <- build_player_index(r, character(), min_games = 5)
  expect_setequal(x$index$recommended_name, c("Ana Soto", "Juan", "Luis Rojas"))   # Pedro (4) out, Juan (5) stays
  expect_equal(x$excluded$recommended_name, "Pedro")
  expect_equal(x$excluded$n_games_total, 4)
  expect_true(all(x$lookup$excluded[x$lookup$name_variant == "Pedro"]))
  expect_false(any(x$lookup$excluded[x$lookup$name_variant != "Pedro"]))
  expect_false("Pedro" %in% x$renames$current_name)
  expect_equal(x$index$index, seq_len(nrow(x$index)))
})

test_that("new tournament games count towards the 5 games", {
  r <- rep("Pedro", 3)
  expect_equal(nrow(build_player_index(r, character(), min_games = 5)$excluded), 1)
  x <- build_player_index(r, "Rojas Pedro", tournament_games = rep("Soto Ana", 2), min_games = 5)
  expect_equal(x$excluded$recommended_name, "Pedro")  # 3 games, single name; "Ana Soto" has two names
  # merged into one person, "Pedro" (3 games) + 2 tournament games reaches 5, and gets the surname
  d <- data.frame(source = "tournament", name_variant = "Soto Pedro", merge_into = "Pedro")
  x <- build_player_index(r, "Soto Pedro", decisions = d, tournament_games = rep("Soto Pedro", 2), min_games = 5)
  expect_equal(x$index$recommended_name, "Pedro Soto")
  expect_equal(x$index$n_games_total, 5)
})

test_that("a surname via renames brings an excluded player back, with a stable id", {
  r <- c("Ana Soto", "Ana Soto", "Pedro")
  x1 <- build_player_index(r, character(), min_games = 5)
  expect_equal(nrow(x1$excluded), 1)
  ren <- data.frame(player_id = x1$excluded$player_id, new_name = "Pedro Rojas")
  x2 <- build_player_index(r, character(), prior_lookup = x1$lookup, renames = ren, min_games = 5)
  expect_equal(nrow(x2$excluded), 0)
  expect_true("Pedro Rojas" %in% x2$index$recommended_name)
  expect_equal(x2$index$player_id[x2$index$recommended_name == "Pedro Rojas"], x1$excluded$player_id)
})

test_that("excluded players are not offered as suggested matches", {
  x <- build_player_index(c("Pia", "Dani Rojas", rep("Dani Rojas", 5)), "Valdes Pia", min_games = 5)
  expect_equal(nrow(x$excluded), 1)   # "Pia" has 1 game
  expect_false(any(x$index$needs_review))
})

test_that("ids stay stable when ratings use the recommended names (after consolidation)", {
  x1 <- build_player_index(c("Pia", "Dani"), "Valdes Pia",
                           decisions = data.frame(source = "tournament", name_variant = "Valdes Pia", merge_into = "Pia"),
                           min_games = 0)
  id_alex <- x1$index$player_id[x1$index$recommended_name == "Pia Valdes"]
  x2 <- build_player_index(c("Pia Valdes", "Dani"), "Valdes Pia", prior_lookup = x1$lookup, min_games = 0)
  expect_equal(x2$index$player_id[x2$index$recommended_name == "Pia Valdes"], id_alex)
  expect_equal(nrow(x2$index), 2)
})

test_that("an earlier union that is no longer reproduced keeps one id per person", {
  r <- c(rep("Ana Soto", 6), "Anita")
  x1 <- build_player_index(r, character(), name_fixes = c(anita = "ana soto"), min_games = 5)
  x2 <- build_player_index(r, character(), prior_lookup = x1$lookup, min_games = 5)   # fix removed
  expect_equal(anyDuplicated(c(x2$index$player_id, x2$excluded$player_id)), 0)
  expect_equal(length(unique(x2$lookup$player_id)), 1)
  expect_false(any(x2$lookup$excluded))          # Ana Soto's games are not dropped
})

test_that("names that left the data stay in the lookup", {
  x1 <- build_player_index(c("Ana Soto", "Anita"), character(), name_fixes = c(anita = "ana soto"),
                           min_games = 0)
  x2 <- build_player_index("Ana Soto", character(), prior_lookup = x1$lookup, min_games = 0)
  expect_true("Anita" %in% x2$lookup$name_variant)
  expect_equal(x2$lookup$player_id[x2$lookup$name_variant == "Anita"], x2$index$player_id)
  expect_equal(nrow(x2$index), 1)
})

test_that("distinct_from silences a suggestion and undoes a union", {
  r <- c("Pia", "Dani"); t <- "Valdes Pia"
  x1 <- bpi(r, t)
  d <- x1$decisions
  d$distinct_from <- d$suggested_match_player_id
  x2 <- bpi(r, t, prior_lookup = x1$lookup, decisions = d)
  expect_false(any(x2$index$needs_review))
  expect_equal(nrow(x2$decisions), 1)

  # union by decision, then undone
  m <- data.frame(source = "tournament", name_variant = t, merge_into = "Pia")
  u <- bpi(r, t, prior_lookup = x1$lookup, decisions = m)
  shared <- u$lookup$player_id[u$lookup$name_variant == "Pia"]
  s <- data.frame(source = "tournament", name_variant = t, merge_into = "", distinct_from = shared)
  v <- bpi(r, t, prior_lookup = u$lookup, decisions = s)
  l <- v$lookup
  expect_equal(l$player_id[l$name_variant == "Pia"], shared)
  expect_false(l$player_id[l$name_variant == t] == shared)
  # the split is stable
  w <- bpi(r, t, prior_lookup = v$lookup, decisions = v$decisions)
  expect_equal(w$lookup$player_id, v$lookup$player_id)
  expect_error(bpi(r, t, prior_lookup = u$lookup,
                   decisions = data.frame(source = "tournament", name_variant = t,
                                          merge_into = "Pia", distinct_from = shared)),
               "contradice")
})
