# -----------------------------------------------------------------------------
# 06 - Previsão dos próximos 16 dias (Open-Meteo)
# -----------------------------------------------------------------------------
# Estende a série para frente com a API de previsão do Open-Meteo, no mesmo
# formato da série do Mosqlimate (classe climateR_climate). Continua restrita
# aos municípios brasileiros: o município é resolvido pela base do IBGE.

library(climateR)

# Catálogo: as 40 variáveis da previsão, incluindo prob_chuva
forecast_variables()

# 1. Um município, 16 dias ------------------------------------------------
prev <- get_forecast(
  geocode   = 3304557,  # Rio de Janeiro
  variables = c("temperatura", "chuva")
)

prev
summary(prev)
plot(prev)

# 2. Horizonte menor e alguns dias recentes -------------------------------
# past_days traz 3 dias para trás, útil para emendar com a série histórica
curto <- get_forecast(
  municipio = "Seropedica",
  days      = 7,
  past_days = 3
)

head(curto)

# 3. Outros modelos -------------------------------------------------------
# best_match (padrão) combina ECMWF IFS, GFS e outros; os modelos podem
# discordar, e a diferença entre eles é uma medida grosseira de incerteza
ecmwf <- get_forecast(geocode = 3304557, days = 10, model = "ecmwf_ifs025",
                      variables = "chuva")
gfs   <- get_forecast(geocode = 3304557, days = 10, model = "gfs_seamless",
                      variables = "chuva")

comparacao <- merge(
  ecmwf[, c("date", "precip_tot")],
  gfs[, c("date", "precip_tot")],
  by = "date", suffixes = c("_ecmwf", "_gfs")
)
comparacao

# 4. Vários municípios ----------------------------------------------------
# Como cada município custa uma requisição, o custo cresce com a UF inteira
capitais <- get_forecast(
  geocode   = c(3304557, 3550308, 3106200),
  days      = 16,
  variables = "temperatura"
)

aggregate(temp_med ~ municipio, capitais, mean)

# 5. Emendando com a série histórica -------------------------------------
# A série histórica termina ontem (fuso UTC) e a previsão começa hoje no
# horário local; o encontro das duas é pela coluna date
historico <- get_climate(
  start_date = "2026-11-01",
  end_date   = "2026-12-10",
  geocode    = 3304557,
  variables  = c("temperatura", "precipitacao")
)

serie <- rbind(
  historico[, c("date", "temp_med", "precip_tot")],
  prev[, c("date", "temp_med", "precip_tot")]
)
serie <- serie[order(serie$date), ]
tail(serie, 20)

# 6. Exportando ----------------------------------------------------------
export_climate(prev, "rio_previsao_16dias.csv", sep = ";", dec = ",")
