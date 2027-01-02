# silabas.R - Parte 1: division de palabras en silabas
# Necesita los paquetes sylly y utf8, y el idioma: sylly::install.sylly.lang("es")
library(sylly)
library(sylly.es)
library(utf8)

# Pasa a minusculas y a la forma Unicode NFC (e + tilde -> é)
normaliza <- function(x) tolower(utf8_normalize(x))

# Separa un verso en palabras, sin signos de puntuacion ni numeros
palabras <- function(verso) {
  p <- strsplit(gsub("[^[:alpha:]]+", " ", normaliza(verso)), " ")[[1]]
  p[p != ""]
}

# sylly esta pensado para guiones de fin de linea, no para metrica: no separa
# una vocal inicial (amor) ni los hiatos (dia, pais). Aqui se anaden esos cortes.
corrige <- function(h) {
  # Dos vocales abiertas: po-e-ta (dos pasadas para casos como a-é-re-o)
  h <- gsub("([aeoáéó])(h?[aeoáéó])", "\\1-\\2", h, perl = TRUE)
  h <- gsub("([aeoáéó])(h?[aeoáéó])", "\\1-\\2", h, perl = TRUE)
  # Vocal abierta junto a cerrada con tilde: pa-ís, dí-a
  h <- gsub("([aeoáéó])(h?[íú])", "\\1-\\2", h, perl = TRUE)
  h <- gsub("([íú])(h?[aeoáéó])", "\\1-\\2", h, perl = TRUE)
  # Vocal + consonante (o grupo inseparable) + vocal: a-mor, e-na-mo-ra-do
  cons <- "(?:[pbcfgt]r|dr|[pbcfg]l|ch|ll|rr|qu|[^aeiouáéíóúü-])"
  h <- gsub(paste0("([aeiouáéíóúü])(?=", cons, "[aeiouáéíóúü])"), "\\1-", h, perl = TRUE)
  # Dos consonantes separables que sylly dejo juntas: tiz-no, com-pu-tas
  h <- gsub(paste0("([aeiouáéíóúü][^aeiouáéíóúü-])(?=", cons, "[aeiouáéíóúü])"), "\\1-", h, perl = TRUE)
  # Una consonante no puede quedarse sola: de-s-es-pe-ro -> de-ses-pe-ro
  gsub("-([^aeiouáéíóúü-]+)-", "-\\1", h, perl = TRUE)
}

# Recibe un vector de palabras y devuelve una lista con las silabas de cada una
silabas <- function(palabra) {
  if (length(palabra) == 0) return(list())
  palabra <- normaliza(palabra)
  h <- suppressWarnings(hyphen(palabra, hyph.pattern = "es", min.length = 2,
                               quiet = TRUE, cache = FALSE))
  strsplit(corrige(tolower(h@hyphen$word)), "-", fixed = TRUE)
}
