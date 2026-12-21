# -----------------------------------------------------------------------------
# 05 - Radiação, vento, solo e outras variáveis (Open-Meteo)
# -----------------------------------------------------------------------------
# Baixa do Open-Meteo, sem cadastro, as variáveis que o Mosqlimate não publica,
# para as coordenadas da sede municipal. O resultado tem a mesma classe das
# séries do Mosqlimate e pode ser combinado com elas pela data ou pela semana
# epidemiológica.

library(climateR)

# Catálogo completo: 35 variáveis em 10 grupos
climate_extra_variables()

muni <- 3509502  # Campinas

# 1. Um conjunto temático ------------------------------------------------
radiacao <- get_climate_extra(
  start_date = "2023-01-01",
  end_date   = "2023-12-31",
  geocode    = muni,
  variables  = "radiacao"
)

radiacao
summary(radiacao)
plot(radiacao)

# 2. Várias famílias de uma vez ------------------------------------------
extra <- get_climate_extra(
  start_date = "2023-01-01",
  end_date   = "2023-12-31",
  geocode    = muni,
  variables  = c("radiacao", "vento", "solo", "et0", "vpd")
)

names(extra)

# 3. Ajustes úteis -------------------------------------------------------
# Dia fechado no horário local, em vez de UTC
local <- get_climate_extra(
  "2023-01-01", "2023-01-31",
  geocode   = muni,
  variables = "radiacao",
  timezone  = "America/Sao_Paulo"
)

# Célula exatamente mais próxima, sem preferência por terra
proxima <- get_climate_extra(
  "2023-01-01", "2023-01-31",
  geocode        = 3304557,
  variables      = "vento",
  cell_selection = "nearest"
)

# 4. Combinando com o clima do Mosqlimate --------------------------------
clima <- get_climate(
  start_date = "2023-01-01",
  end_date   = "2023-12-31",
  geocode    = muni,
  variables  = c("temperatura", "precipitacao")
)

clima$semana <- date_to_epiweek(clima$date)
extra$semana <- date_to_epiweek(extra$date)

clima_semana <- aggregate(
  cbind(temp_med, precip_tot) ~ semana,
  data = clima,
  FUN = mean
)

extra_semana <- aggregate(
  cbind(radiacao_global, et0, solo_umid_0_100) ~ semana,
  data = extra,
  FUN = mean
)

painel <- merge(clima_semana, extra_semana, by = "semana")
head(painel, 10)

# Relações esperadas: mais radiação, mais ET0 e menos umidade no solo
cor(painel[, c("radiacao_global", "et0", "solo_umid_0_100", "precip_tot")],
    use = "complete.obs")

# 5. Exportando ----------------------------------------------------------
export_climate(extra, "campinas_extras.csv", sep = ";", dec = ",")
