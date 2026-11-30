# Pruebas de las funciones definidas en app.R. Se cargan solo las definiciones,
# sin ejecutar la aplicación (que descarga los datos).
app_function <- function(name) {
  expresiones <- parse(testthat::test_path("..", "..", "app.R"), encoding = "UTF-8")
  es_definicion <- vapply(expresiones, function(e) {
    is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(name))
  }, logical(1))
  stopifnot(sum(es_definicion) == 1)
  eval(expresiones[[which(es_definicion)]][[3]], new.env(parent = globalenv()))
}

test_that("games with the same date and time are not mixed up", {
  add_opponents <- app_function("add_opponents")
  hora <- as.POSIXct("2026-01-01 10:00:00", tz = "UTC")
  partidas <- data.frame(partida = c(1, 1, 2, 2), fecha_hora = hora, color = c(1, 2, 1, 2),
                         persona = c("Ana Prueba", "Carla Prueba", "Beto Prueba", "Carla Prueba"))
  out <- add_opponents(partidas)
  expect_equal(nrow(out), 4)
  expect_equal(out$persona, partidas$persona)
  expect_equal(out$oponente, c("Carla Prueba", "Ana Prueba", "Carla Prueba", "Beto Prueba"))
})

test_that("a repeated game id stops with an error", {
  add_opponents <- app_function("add_opponents")
  partidas <- data.frame(partida = 1, color = c(1, 2, 1, 2), persona = c("A", "B", "C", "D"))
  expect_error(add_opponents(partidas))
})

test_that("games of a player against themselves are removed", {
  remove_self_games <- app_function("remove_self_games")
  partidas <- data.frame(persona = c("Ana Prueba", "Ana Prueba", NA, "Beto Prueba"),
                         oponente = c("Beto Prueba", "Ana Prueba", "Beto Prueba", NA))
  esperado <- partidas[-2, ]
  rownames(esperado) <- NULL
  expect_equal(remove_self_games(partidas), esperado)
})

test_that("comments are escaped and only a leading web address is linked", {
  format_comment <- app_function("format_comment")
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
