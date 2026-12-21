# Prepara data/openmeteo_variaveis.rda a partir do CSV do catalogo.
# Execute com: Rscript data-raw/openmeteo_variaveis.R
#
# O catalogo liga o nome amigavel em portugues (variavel) ao parametro da API
# do Open-Meteo (parametro), informando se a consulta e diaria ou horaria
# (tipo), como os valores horarios sao agregados por dia (agregacao) e qual
# fator converte a unidade devolvida pela API na unidade publicada (fator).

openmeteo_variaveis <- utils::read.csv(
  "data-raw/openmeteo_variaveis.csv",
  stringsAsFactors = FALSE,
  encoding = "UTF-8",
  check.names = FALSE
)

openmeteo_variaveis$fator <- as.numeric(openmeteo_variaveis$fator)
openmeteo_variaveis$descricao <- enc2utf8(openmeteo_variaveis$descricao)
openmeteo_variaveis$unidade <- enc2utf8(openmeteo_variaveis$unidade)
openmeteo_variaveis$arquivo <- as.logical(openmeteo_variaveis$arquivo)
openmeteo_variaveis$previsao <- as.logical(openmeteo_variaveis$previsao)

stopifnot(
  !anyDuplicated(openmeteo_variaveis$variavel),
  all(openmeteo_variaveis$tipo %in% c("diario", "horario")),
  all(openmeteo_variaveis$agregacao %in% c("sum", "mean", "max", "min", "first")),
  !anyNA(openmeteo_variaveis$fator),
  all(openmeteo_variaveis$fator > 0),
  !anyNA(openmeteo_variaveis$arquivo),
  !anyNA(openmeteo_variaveis$previsao),
  all(openmeteo_variaveis$arquivo | openmeteo_variaveis$previsao)
)

# As variaveis horarias so podem ser somadas ou mediadas; max/min/first ficam
# reservados aos parametros diarios, que ja vem agregados pela API.
horarias <- openmeteo_variaveis$tipo == "horario"
stopifnot(all(openmeteo_variaveis$agregacao[horarias] %in% c("sum", "mean")))

save(openmeteo_variaveis, file = "data/openmeteo_variaveis.rda",
     compress = "xz", version = 2)

cat("openmeteo_variaveis.rda gerado com", nrow(openmeteo_variaveis),
    "variaveis em", length(unique(openmeteo_variaveis$grupo)), "grupos.\n")
