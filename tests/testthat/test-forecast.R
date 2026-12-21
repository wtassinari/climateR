test_that("catalogo de previsao e um subconjunto marcado do catalogo", {
  dic <- forecast_variables()
  completo <- openmeteo_variaveis

  expect_true(all(c("variavel", "grupo", "unidade", "descricao") %in% names(dic)))
  expect_equal(nrow(dic), sum(completo$previsao))
  expect_equal(anyDuplicated(dic$variavel), 0)
  expect_false(anyNA(dic$variavel))
  expect_true(all(c("temp_min", "temp_med", "temp_max", "precip_tot",
                    "prob_chuva") %in% dic$variavel))
  expect_true(all(dic$variavel %in% completo$variavel))
  expect_true(all(c("radiacao", "vento", "solo_umidade") %in% dic$grupo))
})

test_that("resolve_extra_variables filtra pela porta pedida", {
  todas <- forecast_variables()$variavel
  arquivo <- climate_extra_variables()$variavel
  dic <- openmeteo_variaveis

  expect_equal(resolve_extra_variables("todos", tipo = "previsao"), todas)
  expect_equal(resolve_extra_variables(NULL, tipo = "previsao"), todas)
  expect_equal(resolve_extra_variables("todos"), arquivo)

  # as cinco variaveis exclusivas da previsao nao entram na serie historica
  expect_false(any(c("prob_chuva", "precip_tot") %in%
                     resolve_extra_variables("todos")))

  chuva <- resolve_extra_variables("chuva", tipo = "previsao")
  expect_equal(chuva, dic$variavel[dic$previsao & dic$grupo == "chuva"])
  expect_true(all(c("precip_tot", "prob_chuva") %in% chuva))

  temp <- resolve_extra_variables("temperatura", tipo = "previsao")
  expect_true(all(c("temp_min", "temp_med", "temp_max") %in% temp))

  expect_equal(resolve_extra_variables("vento", tipo = "previsao"),
               dic$variavel[dic$previsao & dic$grupo == "vento"])

  expect_error(resolve_extra_variables("granizo", tipo = "previsao"),
               "desconhecida")
})

test_that("rotulos dos modelos de previsao sao legiveis", {
  expect_match(openmeteo_modelo_previsao("best_match"), "melhor modelo")
  expect_match(openmeteo_modelo_previsao("ecmwf_ifs025"), "ECMWF")
  expect_equal(openmeteo_modelo_previsao("modelo_novo"), "modelo_novo")
})

test_that("get_forecast valida horizonte, variaveis e fuso", {
  expect_error(get_forecast(geocode = 3304557, days = 0), "entre 1 e 16")
  expect_error(get_forecast(geocode = 3304557, days = 17), "entre 1 e 16")
  expect_error(get_forecast(geocode = 3304557, days = NA), "entre 1 e 16")
  expect_error(get_forecast(geocode = 3304557, days = c(3, 4)), "entre 1 e 16")

  expect_error(get_forecast(geocode = 3304557, past_days = -1), "entre 0 e 92")
  expect_error(get_forecast(geocode = 3304557, past_days = 93), "entre 0 e 92")

  expect_error(get_forecast(geocode = 3304557, timezone = ""), "fuso")
  expect_error(get_forecast(geocode = 3304557, model = ""), "modelo")

  expect_error(get_forecast(geocode = 3304557, variables = "granizo"),
               "desconhecida")
  expect_error(get_forecast(geocode = 3304557, cell_selection = "mar"), "arg")
})

test_that("get_forecast devolve 16 dias por municipio no formato do pacote", {
  testthat::skip_if_offline("api.open-meteo.com")

  prev <- get_forecast(geocode = c(3304557, 3550308), days = 16,
                       variables = c("temperatura", "chuva"),
                       quiet = TRUE)

  expect_s3_class(prev, "climateR_climate")
  expect_s3_class(prev, "data.frame")
  expect_equal(nrow(prev), 32L)
  expect_true(all(c("date", "geocodigo", "municipio", "uf", "epiweek",
                    "temp_min", "temp_med", "temp_max", "precip_tot",
                    "prob_chuva") %in% names(prev)))
  expect_s3_class(prev$date, "Date")
  expect_equal(sort(unique(prev$geocodigo)), c(3304557L, 3550308L))
  expect_equal(unique(prev$municipio[prev$geocodigo == 3550308L]),
               "S\u00e3o Paulo")

  hoje <- as.Date(format(Sys.time(), tz = "America/Sao_Paulo"))
  expect_equal(min(prev$date), hoje)
  expect_equal(max(prev$date), hoje + 15L)
  expect_true(all(table(prev$geocodigo) == 16L))
  expect_true(all(prev$temp_med > -10 & prev$temp_med < 45, na.rm = TRUE))
  expect_true(all(prev$precip_tot >= 0, na.rm = TRUE))
  expect_true(all(prev$prob_chuva >= 0 & prev$prob_chuva <= 100, na.rm = TRUE))

  expect_true(attr(prev, "previsao"))
  expect_equal(attr(prev, "horizonte"), 16L)
  expect_equal(attr(prev, "modelo"), "best_match")
  expect_equal(attr(prev, "timezone"), "America/Sao_Paulo")
  expect_match(attr(prev, "fonte"), "Open-Meteo")
  expect_equal(attr(prev, "start_date"), hoje)
  expect_equal(attr(prev, "end_date"), hoje + 15L)
  expect_true(all(c("latitude", "longitude", "elevacao") %in%
                    names(attr(prev, "grade"))))
})

test_that("get_forecast respeita past_days e o modelo pedido", {
  testthat::skip_if_offline("api.open-meteo.com")

  prev <- get_forecast(geocode = 3304557, days = 3, past_days = 2,
                       variables = "chuva", model = "ecmwf_ifs025",
                       quiet = TRUE)

  expect_equal(nrow(prev), 5L)
  expect_equal(names(prev)[6:8], c("precip_tot", "prob_chuva", "horas_chuva"))
  expect_equal(attr(prev, "modelo"), "ecmwf_ifs025")
  expect_match(attr(prev, "fonte"), "ECMWF")
})

test_that("download_forecast e atalho para get_forecast", {
  testthat::skip_if_offline("api.open-meteo.com")

  prev <- download_forecast(geocode = 3304557, days = 2, quiet = TRUE)
  expect_s3_class(prev, "climateR_climate")
  expect_equal(nrow(prev), 2L)
})
