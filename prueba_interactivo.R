# Parte 5. Ejecutar desde la carpeta principal: Rscript pruebas/prueba_interactivo.R
# Simula a un usuario mandando su texto por la entrada estándar
library(testthat)
juega <- function(lineas) {
  tmp <- tempfile()
  writeLines(lineas, tmp)
  system2(file.path(R.home("bin"), "Rscript"), "fuentes/poeta_interactivo.R", stdin = tmp, stdout = TRUE)
}
soneto <- readLines("datos/sonetos/lope_violante.txt", encoding = "UTF-8")
soneto <- soneto[nzchar(soneto)]

test_that("acepta un soneto completo", {
  expect_true(any(grepl("Soneto terminado", juega(soneto))))
})
test_that("propone palabras para un verso a medias", {
  s <- juega(c(soneto[1:2], "catorce versos dicen que es..."))
  expect_true(any(grepl("Con rima -eto: [a-z]", s)))
})
test_that("rechaza un verso corto y una rima que no toca", {
  s <- juega(c(soneto[1:2], "hola", soneto[1]))
  expect_true(any(grepl("deben ser 11", s)))
  expect_true(any(grepl("no toca aquí", s)))
  expect_true(any(grepl("Has escrito 2 versos", s)))
})
cat("Pruebas de poeta_interactivo.R terminadas\n")
