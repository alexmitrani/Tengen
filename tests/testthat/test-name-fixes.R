test_that("name fixes are read from text", {
  f <- parse_name_fixes(" Anita=Ana Prueba ; Tomi = Tomás Prueba;")
  expect_equal(f$variant, c("Anita", "Tomi"))
  expect_equal(f$canonical, c("Ana Prueba", "Tomás Prueba"))
  expect_equal(nrow(parse_name_fixes("")), 0)
  expect_error(parse_name_fixes("sin signo"), "formato")
  expect_error(parse_name_fixes("a="), "formato")
})

test_that("name fixes are read from a CSV, which must exist", {
  f <- tempfile(fileext = ".csv")
  writeLines(enc2utf8(c("variant,canonical", "Anita,Ana Prueba", "Ines,Inés")), f, useBytes = TRUE)
  x <- read_name_fixes(f)
  expect_equal(x$canonical, c("Ana Prueba", "Inés"))
  writeLines("variant,canonical", f)
  expect_equal(nrow(read_name_fixes(f)), 0)
  writeLines(c("a,b", "1,2"), f)
  expect_error(read_name_fixes(f), "columnas")
  expect_error(read_name_fixes(tempfile()), "correcciones")
})

test_that("fixes that only add an accent are dropped from the matching keys", {
  x <- data.frame(variant = c("Ines", "Tomás"), canonical = c("Inés", "Tomi"))
  expect_equal(normalize_name_fixes(x), c(tomas = "tomi"))
  # so the most used, accented spelling is still chosen as recommended name
  r <- bpi(c("Ines", rep("Inés", 3)), character(), name_fixes = normalize_name_fixes(x))
  expect_equal(r$index$recommended_name, "Inés")
})

test_that("coded fixes merge players and are not chosen as recommended name", {
  fixes <- c(tomas = "tomi")
  r <- bpi(c(rep("Tomás", 3), "Tomi"), character(), name_fixes = fixes)
  expect_equal(nrow(r$index), 1)
  expect_equal(r$index$recommended_name, "Tomi")
})

test_that("only identical names are replaced in the games", {
  x <- data.frame(variant = "Anita", canonical = "Ana Prueba")
  expect_equal(apply_name_fixes(c("Anita", "anita", "Anita Soto", NA), x),
               c("Ana Prueba", "anita", "Anita Soto", NA))
})
