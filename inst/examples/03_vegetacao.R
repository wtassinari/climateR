# -----------------------------------------------------------------------------
# 03 - Índices de vegetação (MOD13Q1) por município
# -----------------------------------------------------------------------------
# Os dados são composições de 16 dias, não séries diárias.

library(climateR)

ndvi <- get_vegetation(
  start_date = "2021-01-01",
  end_date   = "2023-12-31",
  municipio  = "Rio de Janeiro",
  attributes = c("NDVI", "EVI")
)

ndvi
summary(ndvi)
print(plot(ndvi))

# Formato largo: uma coluna por índice
ndvi_largo <- get_vegetation(
  start_date = "2021-01-01",
  end_date   = "2023-12-31",
  municipio  = "Rio de Janeiro",
  attributes = c("NDVI", "EVI", "NDWI", "SAVI"),
  wide       = TRUE
)
head(ndvi_largo)
