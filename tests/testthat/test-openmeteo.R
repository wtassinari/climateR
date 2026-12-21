test_that("catalogo de variaveis extras tem estrutura consistente", {
  dic <- climate_extra_variables()

  expect_true(all(c("variavel", "grupo", "unidade", "descricao") %in% names(dic)))
  expect_gt(nrow(dic), 30)
  expect_equal(anyDuplicated(dic$variavel), 0)
  expect_false(anyNA(dic$variavel))
  expect_true(all(nzchar(dic$descricao)))
  expect_true(all(c("radiacao", "vento", "solo_umidade", "solo_temperatura") %in%
                    dic$grupo))
})

test_that("selecao de variaveis extras aceita nomes, grupos e aliases", {
  todas <- climate_extra_variables()$variavel
  dic <- climate_extra_variables()

  expect_equal(resolve_extra_variables("todos"), todas)
  expect_equal(resolve_extra_variables(NULL), todas)
  expect_equal(resolve_extra_variables("TODOS"), todas)

  expect_equal(resolve_extra_variables("radiacao"),
               dic$variavel[dic$grupo == "radiacao"])
  expect_equal(resolve_extra_variables("vento"),
               dic$variavel[dic$grupo == "vento"])

  solo <- resolve_extra_variables("solo")
  expect_true(all(c("solo_umid_0_7", "solo_temp_0_7") %in% solo))
  expect_false(any(c("radiacao_global", "vento_med") %in% solo))

  expect_equal(resolve_extra_variables(c("radiacao", "radiacao")),
               dic$variavel[dic$grupo == "radiacao"])

  expect_error(resolve_extra_variables("granizo"), "desconhecida")
})

test_that("rotulos dos modelos do Open-Meteo sao legiveis", {
  expect_match(openmeteo_modelo("era5"), "ERA5")
  expect_match(openmeteo_modelo("era5_land"), "ERA5-Land")
  expect_error(openmeteo_modelo("ecmwf"), "arg")
})

test_that("agregacao horaria soma, medi e respeita dias ausentes", {
  dias <- rep(c("2023-01-01", "2023-01-02"), each = 3)

  soma <- openmeteo_agregar_horario(c(1, 2, 3, 4, 5, 6), dias, "sum")
  expect_equal(unname(soma[c("2023-01-01", "2023-01-02")]), c(6, 15))

  media <- openmeteo_agregar_horario(c(1, 2, 3, 4, 5, NA), dias, "mean")
  expect_equal(unname(media[c("2023-01-01", "2023-01-02")]), c(2, 4.5))

  vazio <- openmeteo_agregar_horario(c(NA, NA, NA, NA, NA, NA), dias, "sum")
  expect_true(all(is.na(vazio)))
})

test_that("openmeteo_parse monta o dia a partir do JSON", {
  dic <- openmeteo_variaveis[
    openmeteo_variaveis$variavel %in%
      c("radiacao_global", "insolacao", "radiacao_direta", "vpd_med",
        "solo_umid_100_255"),
    , drop = FALSE
  ]

  datas <- as.Date(c("2023-01-01", "2023-01-02"))

  json <- list(
    daily = list(
      time = c("2023-01-01", "2023-01-02"),
      shortwave_radiation_sum = c(20, NA),
      sunshine_duration = c(36000, 7200)
    ),
    hourly = list(
      time = c("2023-01-01T00:00", "2023-01-01T01:00", "2023-01-01T02:00",
               "2023-01-02T00:00", "2023-01-02T01:00", "2023-01-02T02:00"),
      direct_radiation = c(100, 200, NA, 50, NA, NA),
      vapour_pressure_deficit = c(1, 3, 2, 2, 4, 3),
      soil_moisture_100_to_255cm = c(0.3, 0.4, 0.5, 0.35, 0.35, 0.35)
    )
  )

  out <- openmeteo_parse(json, dic, datas)

  expect_equal(out$date, datas)
  expect_equal(out$radiacao_global, c(20, NA))
  expect_equal(out$insolacao, c(10, 2))
  expect_equal(out$radiacao_direta, c((100 + 200) * 0.0036, 50 * 0.0036))
  expect_equal(out$vpd_med, c(2, 3))
  expect_equal(out$solo_umid_100_255, c(0.4, 0.35))

  expect_true(all(vapply(out[-1], is.numeric, logical(1))))
})

test_that("openmeteo_parse devolve NA quando o JSON vem incompleto", {
  dic <- openmeteo_variaveis[openmeteo_variaveis$variavel == "radiacao_global", ,
                             drop = FALSE]
  datas <- as.Date(c("2023-01-01", "2023-01-02"))

  out <- openmeteo_parse(list(daily = list(time = c("2023-01-01", "2023-01-02"))),
                         dic, datas)

  expect_equal(out$radiacao_global, c(NA_real_, NA_real_))
})

test_that("objetos extras sao impressos com a fonte e a grade", {
  dic <- openmeteo_variaveis[openmeteo_variaveis$variavel %in%
                               c("radiacao_global", "vento_med"), , drop = FALSE]

  dados <- data.frame(
    date = as.Date("2023-01-01") + 0:2,
    geocodigo = 3509502L,
    municipio = "Campinas",
    uf = "SP",
    epiweek = date_to_epiweek(as.Date("2023-01-01") + 0:2),
    radiacao_global = c(20, 21, 22),
    vento_med = c(1, 2, 3),
    stringsAsFactors = FALSE
  )
  attr(dados, "start_date") <- as.Date("2023-01-01")
  attr(dados, "end_date") <- as.Date("2023-01-03")
  attr(dados, "municipios") <- data.frame(geocodigo = 3509502L,
                                          municipio = "Campinas", uf = "SP")
  attr(dados, "variaveis") <- dic$variavel
  attr(dados, "fonte") <- "Open-Meteo / ERA5 (Copernicus)"
  attr(dados, "modelo") <- "era5"
  attr(dados, "timezone") <- "UTC"
  attr(dados, "grade") <- data.frame(geocodigo = 3509502L, latitude = -23,
                                     longitude = -47, elevacao = 682)
  attr(dados, "retrieved_at") <- as.POSIXct("2023-02-01 10:00:00", tz = "UTC")
  attr(dados, "n_missing") <- 0L
  class(dados) <- c("climateR_climate", "data.frame")

  saida <- capture.output(print(dados))

  expect_true(any(grepl("Open-Meteo / ERA5", saida)))
  expect_true(any(grepl("Grade:", saida)))
  expect_false(any(grepl("precipita", saida)))

  resumo <- summary(dados)
  expect_equal(nrow(resumo), 2)
  expect_true(all(c("radiacao_global", "vento_med") %in% resumo$variavel))
})
