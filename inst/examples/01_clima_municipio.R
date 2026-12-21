# -----------------------------------------------------------------------------
# 01 - Clima diário de um município
# -----------------------------------------------------------------------------
# Baixa a série climática diária de Seropédica (RJ) para 2023, inspeciona o
# objeto e gera um gráfico.

library(climateR)

# A chave pode vir da página de perfil (https://mosqlimate.org/profile/auth),
# de mosqlimate_set_key() ou da variável de ambiente MOSQLIMATE_API_KEY.
if (!mosqlimate_has_key()) {
  create_guest_key()  # apenas para testes: 100 requisições por dia
}

# 1. Confira o município ------------------------------------------------------
search_municipio("Seropedica")

# 2. Baixe a série ------------------------------------------------------------
clima <- get_climate(
  start_date = "2023-01-01",
  end_date   = "2023-12-31",
  municipio  = "Seropedica"
)

clima                     # resumo do objeto
head(clima)
summary(clima)            # estatísticas por variável

# 3. Visualize ----------------------------------------------------------------
print(plot(clima))                                    # todas as variáveis
print(plot(clima, variables = "precip_tot"))          # só a chuva
print(plot(clima, type = "calor",
           variables = c("temp_med", "precip_tot")))  # matriz de valores

# 4. Exporte ------------------------------------------------------------------
export_climate(clima, "seropedica_clima_2023.csv", sep = ";", dec = ",")
