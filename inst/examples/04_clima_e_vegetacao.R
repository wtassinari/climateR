# -----------------------------------------------------------------------------
# 04 - Combinando clima e vegetação
# -----------------------------------------------------------------------------
# Integra as duas bases pela semana epidemiológica (ISO), formando um painel
# município x semana com clima (diário, agregado) e NDVI (composições de 16
# dias, agregadas por semana).

library(climateR)

muni <- 3304557  # Rio de Janeiro

clima <- get_climate(
  start_date = "2022-01-01",
  end_date   = "2022-12-31",
  geocode    = muni,
  variables  = c("temperatura", "precipitacao")
)

veg <- get_vegetation(
  start_date = "2022-01-01",
  end_date   = "2022-12-31",
  geocode    = muni,
  attributes = "NDVI"
)

clima$semana <- date_to_epiweek(clima$date)
veg$semana <- date_to_epiweek(veg$date)

clima_semana <- aggregate(
  cbind(temp_med, precip_tot) ~ semana,
  data = clima,
  FUN = mean
)

veg_semana <- aggregate(mean ~ semana, data = veg, FUN = mean)
names(veg_semana)[2] <- "ndvi"

painel <- merge(clima_semana, veg_semana, by = "semana", all = TRUE)
painel <- painel[order(painel$semana), ]
head(painel, 12)

# Correlação entre temperatura média semanal e NDVI
cor(painel$temp_med, painel$ndvi, use = "complete.obs")
