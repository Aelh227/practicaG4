# poeta_interactivo.R - Parte 5 (pregunta 2): ayuda a escribir un soneto verso a verso
# Uso: Rscript fuentes/poeta_interactivo.R
#   Verso completo:   se comprueba su medida y su rima
#   Verso acabado en "...": propone palabras para terminarlo
source("fuentes/silabas.R")
source("fuentes/contar.R")
source("fuentes/rima.R")
source("fuentes/diccionario.R")

cat("Cargando diccionario...\n")
dic <- readRDS("datos/diccionario.rds")

# Con Rscript, readline() no espera al usuario: hay que leer de stdin
entrada <- file("stdin", "r")

# Letras que puede llevar el verso siguiente, segun los esquemas que siguen siendo posibles
letras_posibles <- function(rimas) {
  n <- length(rimas)
  validos <- ESQUEMAS[substr(ESQUEMAS, 1, n) == esquema(rimas)]
  unique(substr(validos, n + 1, n + 1))
}

# Muestra una lista de palabras
ensena <- function(titulo, w) {
  if (length(w) == 0) w <- "ninguna encaja"
  cat("  ", titulo, ": ", paste(w, collapse = ", "), "\n", sep = "")
}

# Propone palabras para terminar el verso.
# conocidas: rimas ya usadas que valen aqui. nueva: si puede ser una rima nueva
propone <- function(inicio, conocidas, nueva, usadas) {
  for (r in conocidas)
    ensena(paste0("Con rima -", r), completar(dic, inicio, rima = r))
  if (nueva)
    ensena("Con rima nueva", completar(dic, inicio, evitar = usadas))
}

versos <- character(0)
rimas <- character(0)
cat("\nVamos a escribir un soneto: 14 versos de 11 sílabas.\n")
cat("Termina un verso en ... y te propongo palabras.\n")

while (length(versos) < 14) {
  # Que rima toca en este verso
  letras <- letras_posibles(rimas)
  usadas <- unique(rimas)
  conocidas <- usadas[LETTERS[seq_along(usadas)] %in% letras]
  nueva <- length(conocidas) < length(letras)
  pista <- character(0)
  if (length(conocidas) > 0) pista <- paste0("-", conocidas)
  if (nueva) pista <- c(pista, "rima nueva")

  cat("\nVerso ", length(versos) + 1, " (", paste(pista, collapse = " o "), ")\n> ", sep = "")
  v <- readLines(entrada, n = 1, warn = FALSE)
  if (length(v) == 0) break                            # no hay mas entrada
  p <- palabras(v)
  if (length(p) == 0) next

  # Verso a medias: proponer palabras
  if (grepl("(\\.\\.\\.|…) *$", v)) {
    propone(v, conocidas, nueva, usadas)
    next
  }

  # Verso completo: comprobar medida y rima
  sin_final <- paste(p[-length(p)], collapse = " ")    # para proponer otra ultima palabra
  estado <- estado_verso(v)
  r <- rima(v)
  if (estado == "mal") {
    cat("  Tiene", contar(v), "sílabas y deben ser 11. Para el final podrías usar:\n")
    propone(sin_final, conocidas, nueva, usadas)
  } else if (!(r %in% conocidas) && !(nueva && !(r %in% usadas))) {
    cat("  Mide bien, pero la rima -", r, " no toca aquí. Prueba con:\n", sep = "")
    propone(sin_final, conocidas, nueva, usadas)
  } else {
    if (estado == "licencia")
      cat("  Tiene", contar(v), "sílabas; vale con licencia:", paste(licencias(v), collapse = " o "), "\n")
    versos <- c(versos, v)
    rimas <- c(rimas, r)
    cat("  Bien.\n")
  }
}

if (length(versos) == 14) {
  cat("\n¡Soneto terminado! Esquema:", esquema(rimas), "\n\n")
  cat(versos, sep = "\n")
} else {
  cat("\nHas escrito", length(versos), "versos.\n")
}
