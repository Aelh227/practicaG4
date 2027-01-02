# Parte 1. Ejecutar desde la carpeta principal: Rscript pruebas/prueba_silabas.R
library(testthat)
source("fuentes/silabas.R")
junta <- function(p) sapply(silabas(p), paste, collapse = "-")

test_that("separa vocales iniciales y consonantes simples", {
  expect_equal(junta(c("amor", "oro", "enamorado", "pájaro")), c("a-mor", "o-ro", "e-na-mo-ra-do", "pá-ja-ro"))
})
test_that("separa hiatos", {
  expect_equal(junta(c("día", "país", "poeta", "aéreo", "ahora")), c("dí-a", "pa-ís", "po-e-ta", "a-é-re-o", "a-ho-ra"))
})
test_that("no rompe diptongos ni grupos inseparables", {
  expect_equal(junta(c("aire", "huerto", "siguiente", "aquel", "otro", "instrumento")),
               c("ai-re", "huer-to", "si-guien-te", "a-quel", "o-tro", "ins-tru-men-to"))
})
test_that("arregla los cortes que faltan o sobran en sylly", {
  expect_equal(junta(c("tizno", "computas", "desesperanzar")), c("tiz-no", "com-pu-tas", "de-ses-pe-ran-zar"))
})
test_that("palabras() limpia signos y mayúsculas", {
  expect_equal(palabras("¡Hola, Mundo! 3 veces..."), c("hola", "mundo", "veces"))
})
test_that("la tilde combinada (e + acento) da lo mismo que la letra acentuada", {
  expect_equal(junta("caf\u0065\u0301"), junta("caf\u00e9"))
})

test_that("separa correctamente monosílabos", {
  expect_equal(junta(c("sol", "mar", "pan", "yo")),
               c("sol", "mar", "pan", "yo"))
})

test_that("admite entradas vacías", {
  expect_equal(silabas(character(0)), list())
  expect_equal(palabras(""), character(0))
})

cat("Pruebas de silabas.R terminadas\n")
