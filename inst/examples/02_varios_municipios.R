# -----------------------------------------------------------------------------
# 02 - Vários municípios e comparação entre capitais
# -----------------------------------------------------------------------------
# Compara a temperatura média diária de três capitais em 2022.

library(climateR)

capitais <- c(3304557, 3550308, 3106200)  # Rio, São Paulo e Belo Horizonte

clima <- get_climate(
  start_date = "2022-01-01",
  end_date   = "2022-12-31",
  geocode    = capitais,
  variables  = "temperatura"
)

# Média anual por município
agregado <- aggregate(
  cbind(temp_med, temp_min, temp_max) ~ municipio,
  data = clima,
  FUN = mean
)
print(agregado)

print(plot(clima, variables = "temp_med"))

# Série contínua: dias sem registro entram como NA
clima_completo <- get_climate(
  start_date = "2022-01-01",
  end_date   = "2022-12-31",
  geocode    = capitais,
  complete   = TRUE,
  quiet      = TRUE
)
stopifnot(nrow(clima_completo) == 3 * 365)
