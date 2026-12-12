# made-up sheet with the 8 columns of the Google Sheet
fake_sheet <- function() {
  data.frame(
    Timestamp = c("01/01/2026 10:00:00", "01/01/2026 10:00:00", "02/01/2026 11:00:00",
                  "03/01/2026 12:00:00", "04/01/2026 13:00:00"),
    Email = "x@example.com",
    black = c("Ana Prueba", "Beto Prueba", "Ana Prueba", "Dani Prueba", "Anita"),
    white = c("Carla Prueba", "Carla Prueba", "Beto Prueba", "Dani Prueba", "Beto Prueba"),
    board = c("19 x 19", "9 x 9", "13 x 13", "19 x 19", "19 x 19"),
    handicap = c(0, 1, 2, 0, 0),
    winner = c("Negro", "Blanco", "Negro", "Negro", "Blanco"),
    comment = c("hola", NA, "<b>x</b>", NA, "https://example.com/1"))
}
fixes <- data.frame(variant = "Anita", canonical = "Ana Prueba")

test_that("games with the same date and time are not mixed up", {
  hora <- as.POSIXct("2026-01-01 10:00:00", tz = "UTC")
  partidas <- data.frame(partida = c(1, 1, 2, 2), fecha_hora = hora, color = c(1, 2, 1, 2),
                         persona = c("Ana Prueba", "Carla Prueba", "Beto Prueba", "Carla Prueba"))
  out <- add_opponents(partidas)
  expect_equal(nrow(out), 4)
  expect_equal(out$persona, partidas$persona)
  expect_equal(out$oponente, c("Carla Prueba", "Ana Prueba", "Carla Prueba", "Beto Prueba"))
})

test_that("a repeated game id stops with an error", {
  partidas <- data.frame(partida = 1, color = c(1, 2, 1, 2), persona = c("A", "B", "C", "D"))
  expect_error(add_opponents(partidas))
})

test_that("games of a player against themselves are removed", {
  partidas <- data.frame(persona = c("Ana Prueba", "Ana Prueba", NA, "Beto Prueba"),
                         oponente = c("Beto Prueba", "Ana Prueba", "Beto Prueba", NA))
  esperado <- partidas[-2, ]
  rownames(esperado) <- NULL
  expect_equal(remove_self_games(partidas), esperado)
})

test_that("comments are escaped and only a leading web address is linked", {
  enlace <- function(u) paste0("<a href='", u, "' target='_blank' rel='noopener noreferrer'>", u, "</a>")
  expect_equal(format_comment("<script>x</script>"), "&lt;script&gt;x&lt;/script&gt;")
  salida <- format_comment("http://a.cl/'></a><img src=x onerror=y>")
  expect_false(grepl("<img", salida, fixed = TRUE))
  expect_equal(lengths(regmatches(salida, gregexpr("'", salida))), 6)  # solo las comillas propias
  expect_equal(format_comment("javascript:alert(1)"), "javascript:alert(1)")
  expect_false(grepl("<a ", format_comment("httpx es raro")))
  expect_false(grepl("<a ", format_comment("http:// nada")))
  expect_equal(format_comment("https://a.cl/1?x=1&y=2"), enlace("https://a.cl/1?x=1&amp;y=2"))
  expect_equal(format_comment("https://a.cl/1 buena <b>"), paste0(enlace("https://a.cl/1"), " buena &lt;b&gt;"))
  expect_equal(format_comment("Torneo Año R1"), "Torneo Año R1")
  expect_identical(format_comment(c("a", NA)), c("a", NA_character_))
  expect_identical(format_comment(c(NA, NA)), c(NA_character_, NA_character_))
  expect_identical(format_comment(character()), character())
})

test_that("games are prepared: two rows per game, name fixes, handicap factors", {
  g <- prepare_games(fake_sheet(), fixes)
  expect_equal(nrow(g), 8)                           # the self game is removed
  expect_false("Anita" %in% g$persona)
  expect_false("Dani Prueba" %in% g$persona)
  expect_false(is.unsorted(rev(g$fecha_hora)))       # newest first
  h <- g[g$color == "negro", ]
  expect_equal(h$handicap_rating[h$tablero == "9 x 9"], 4 * 66.21465)
  expect_equal(h$handicap_rating[h$tablero == "13 x 13"], 2 * (16 / 9) * 66.21465)
  expect_equal(g$victoria[g$persona == "Ana Prueba" & g$color == "negro" & g$tablero == "13 x 13"], 1)
})

test_that("ratings and rating history are calculated", {
  d <- load_app_data("unused", fixes, raw = fake_sheet())
  expect_named(d, c("gamesdf", "mydf", "resultados", "history_long2"))
  expect_equal(nrow(d$mydf), 4)
  r <- d$resultados
  expect_equal(names(r), c("grupo", "persona", "rating", "rango", "desviación", "partidos",
                           "victorias", "derrotas", "tasa_victoria"))
  expect_setequal(r$persona, c("Ana Prueba", "Beto Prueba", "Carla Prueba"))
  expect_equal(sum(r$partidos), 8)
  expect_true(all(r$grupo == 2))
  expect_named(d$history_long2, c("fecha", "persona", "rating", "rango", "incluir"))
  expect_equal(length(unique(d$history_long2$fecha)), 3)   # one period per day with games
})

test_that("ranks follow the formula", {
  expect_equal(rating_to_rank(525), -30)
  expect_equal(rating_to_rank(1918), 0)
  expect_silent(rating_to_rank(-5))
})

test_that("the sheet link is required", {
  expect_error(read_games_sheet(""), "TENGEN_SHEET_URL")
})

test_that("the interface and the server work with loaded data", {
  d <- load_app_data("unused", fixes, raw = fake_sheet())
  ui <- as.character(app_ui(d, theme = bslib::bs_theme(version = 5)))
  expect_match(ui, "tengen/tengen.png", fixed = TRUE)
  expect_match(ui, app_version(), fixed = TRUE)
  expect_match(ui, app_date(), fixed = TRUE)
  expect_false(grepl("googletagmanager", ui, fixed = TRUE))
  shiny::testServer(app_server(d), {
    expect_equal(output$numero_partidos, "4")
    expect_equal(output$numero_personas, "3")
    session$setInputs(persona_Input_games = "Ana Prueba")
    expect_equal(unique(history_data()$persona), "Ana Prueba")
    expect_equal(unique(resumen_data()$persona), "Ana Prueba")
    expect_equal(unique(games_data()$persona), "Ana Prueba")
  })
})

test_that("static files and the version are found in the package", {
  expect_true(file.exists(system.file("app", "www", "tengen.png", package = "Tengen")))
  expect_match(app_version(), "^[0-9]+\\.[0-9]+\\.[0-9]+$")
  expect_match(app_date(), "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
})

# a sheet in which one player's rating ends below zero: three losses on one day
# despite large handicaps
negative_rating_sheet <- function() {
  data.frame(
    Timestamp = c("01/01/2026 10:00:00", "02/01/2026 10:01:00", "02/01/2026 10:02:00",
                  "02/01/2026 10:03:00"),
    Email = "x@example.com",
    black = c("Ana Prueba", "Beto Prueba", "Beto Prueba", "Beto Prueba"),
    white = c("Carla Prueba", "Carla Prueba", "Carla Prueba", "Carla Prueba"),
    board = c("19 x 19", "9 x 9", "9 x 9", "9 x 9"),
    handicap = c(0, 6, 6, 6),
    winner = c("Negro", "Blanco", "Blanco", "Blanco"),
    comment = NA_character_)
}

test_that("the rank history has the same minimum as the rating table", {
  d <- load_app_data("unused", raw = negative_rating_sheet())
  h <- d$history_long2
  expect_true(any(h$rating < 0))           # the case being tested
  expect_true(all(is.finite(h$rango)))
  expect_gte(min(h$rango), -30)
  expect_equal(d$resultados$rango[d$resultados$persona == "Beto Prueba"], -30)
})

test_that("the chart can be drawn for a player with a negative rating", {
  d <- load_app_data("unused", raw = negative_rating_sheet())
  shiny::testServer(app_server(d), {
    session$setInputs(persona_Input_games = "Beto Prueba")
    expect_no_error(output$history_plot)
  })
})
