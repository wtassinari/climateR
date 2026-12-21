# -----------------------------------------------------------------------------
# 07 - Previsão sazonal mensal (SEAS5), lado a lado com a série histórica
# -----------------------------------------------------------------------------
# A previsão sazonal mensal do SEAS5 (ECMWF, 51 membros, até 7 meses) vem, por
# padrão, da API sazonal do Open-Meteo: sem cadastro, sem chave. A opção
# fonte = "cds" vai direto ao Climate Data Store do Copernicus pelo ecmwfr e
# devolve os membros individuais (exige conta, licença aceita e token).

library(climateR)

# 1. Sem cadastro: 6 meses para o Rio de Janeiro --------------------------
# A primeira linha é o mês da emissão corrente; as colunas
# temp_anom_modelo e precip_anom_modelo são as anomalias em relação à
# climatologia do próprio modelo
sazonal <- get_forecast_seasonal(
  municipio = "Rio de Janeiro",
  meses     = 6
)

sazonal

# Até 7 meses
get_forecast_seasonal(geocode = 3304557, meses = 7)

# Só uma variável
get_forecast_seasonal(geocode = 3304557, meses = 6, variaveis = "precip_tot")

# 2. Climatologia a partir da série histórica -----------------------------
clima <- get_climate(
  start_date = "2016-01-01",
  end_date   = "2025-12-31",
  geocode    = 3304557,
  variables  = c("temperatura", "precipitacao")
)

# 3. Lado a lado ----------------------------------------------------------
comparar <- compare_forecasts(clima, sazonal)
comparar

# Restringindo a base da climatologia (últimos 5 anos, por exemplo)
compare_forecasts(clima, sazonal, base = 2021:2025)

# 4. Gráfico: climatologia como linha aberta, previsão como bolinha -------
n <- nrow(comparar)
plot(NA, xlim = c(0.5, n + 0.5),
     ylim = range(c(comparar$temp_obs, comparar$temp_prev)),
     xaxt = "n", xlab = "", ylab = "Temperatura média (°C)")
axis(1, at = seq_len(n), labels = comparar$mes_nome)
lines(seq_len(n), comparar$temp_obs, type = "b", pch = 1)
lines(seq_len(n), comparar$temp_prev, type = "b", pch = 19)
legend("topright", c("Climatologia 2016-2025", "Previsão SEAS5"),
       pch = c(1, 19), bty = "n")

# 5. Opcional: direto do CDS, com os 51 membros ---------------------------
# Pré-requisitos, uma vez só:
#   install.packages(c("ecmwfr", "ncdf4"))
#   1. conta gratuita no CDS (https://cds.climate.copernicus.eu)
#   2. aceitar as licenças da previsão sazonal no perfil do CDS
#   3. ecmwfr::wf_set_key(key = "seu_token_do_cds")  # UUID, não a senha
if (requireNamespace("ecmwfr", quietly = TRUE) &&
    length(ecmwfr::wf_get_key()) > 0) {
  com_membros <- get_forecast_seasonal(
    geocode = 3304557,
    meses   = 6,
    membros = TRUE,
    fonte   = "cds"
  )

  com_membros[, c("date", "temp_med", "temp_p10", "temp_p90",
                  "precip_tot", "precip_p10", "precip_p90")]
}

# 6. Exportando ----------------------------------------------------------
export_climate(sazonal, "rio_sazonal.csv", sep = ";", dec = ",")
write.csv(comparar, "rio_sazonal_comparacao.csv", row.names = FALSE)
