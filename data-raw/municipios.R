# Prepara data/municipios.rda a partir da API de localidades do IBGE.
# Execute com: Rscript data-raw/municipios.R
#
# As coordenadas da sede municipal vem do conjunto publico
# https://github.com/kelvins/municipios-brasileiros (IBGE 2020) e sao usadas
# para consultar a API do Open-Meteo, que trabalha com pontos (lat/lon).

url <- "https://servicodados.ibge.gov.br/api/v1/localidades/municipios"
raw <- jsonlite::fromJSON(url, simplifyVector = TRUE)

municipios <- data.frame(
  geocodigo = as.integer(raw$id),
  municipio = raw$nome,
  uf = raw$microrregiao$mesorregiao$UF$sigla,
  uf_nome = raw$microrregiao$mesorregiao$UF$nome,
  regiao = raw$microrregiao$mesorregiao$UF$regiao$nome,
  mesorregiao = raw$microrregiao$mesorregiao$nome,
  microrregiao = raw$microrregiao$nome,
  stringsAsFactors = FALSE
)

normalize_str <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

municipios$municipio_norm <- normalize_str(municipios$municipio)

# Coordenadas da sede municipal --------------------------------------------
coords_url <- paste0(
  "https://raw.githubusercontent.com/kelvins/municipios-brasileiros/",
  "main/csv/municipios.csv"
)
coords <- utils::read.csv(coords_url, stringsAsFactors = FALSE)
coords <- coords[, c("codigo_ibge", "latitude", "longitude")]

idx <- match(municipios$geocodigo, coords$codigo_ibge)
municipios$latitude <- round(coords$latitude[idx], 4)
municipios$longitude <- round(coords$longitude[idx], 4)

sem_coords <- municipios[is.na(municipios$latitude) | is.na(municipios$longitude), ]
if (nrow(sem_coords)) {
  warning(sprintf(
    "%d municipio(s) sem coordenadas: %s",
    nrow(sem_coords),
    paste(sem_coords$geocodigo, collapse = ", ")
  ))
}

municipios <- municipios[order(municipios$uf, municipios$municipio), ]
rownames(municipios) <- NULL

stopifnot(
  nrow(municipios) > 5500,
  !anyNA(municipios$geocodigo),
  all(nchar(as.character(municipios$geocodigo)) == 7),
  mean(is.na(municipios$latitude)) < 0.01,
  all(municipios$latitude >= -34 & municipios$latitude <= 6),
  all(municipios$longitude >= -74 & municipios$longitude <= -28)
)

usethis_disponivel <- requireNamespace("usethis", quietly = TRUE)
if (usethis_disponivel) {
  usethis::use_data(municipios, overwrite = TRUE)
} else {
  save(municipios, file = "data/municipios.rda", compress = "xz", version = 2)
}

cat("municipios.rda gerado com", nrow(municipios), "municipios e coordenadas.\n")
