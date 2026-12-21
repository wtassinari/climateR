test_that("parse_date_arg aceita os formatos usuais", {
  esperado <- as.Date("2023-01-05")

  expect_equal(parse_date_arg("2023-01-05"), esperado)
  expect_equal(parse_date_arg("05/01/2023"), esperado)
  expect_equal(parse_date_arg("2023/01/05"), esperado)
  expect_equal(parse_date_arg("05-01-2023"), esperado)
  expect_equal(parse_date_arg("20230105"), esperado)
  expect_equal(parse_date_arg(esperado), esperado)
  expect_equal(parse_date_arg(as.POSIXct("2023-01-05 10:00:00", tz = "UTC")),
               esperado)
})

test_that("parse_date_arg recusa entradas invalidas", {
  expect_error(parse_date_arg("31/02/2023"), "interpretar")
  expect_error(parse_date_arg(c("2023-01-01", "2023-02-01")), "data unica")
  expect_error(parse_date_arg(NA_character_), "data unica")
  expect_error(parse_date_arg(""), "data")
})

test_that("normalize_str remove acentos, caixa e pontuacao", {
  expect_equal(normalize_str("São Paulo"), "sao paulo")
  expect_equal(normalize_str("  Brasília  "), "brasilia")
  expect_equal(normalize_str("Alta Floresta D'Oeste"), "alta floresta d oeste")
})

test_that("semanas epidemiologicas sao convertidas e validadas", {
  expect_equal(date_to_epiweek(as.Date("2023-01-05")), 202301L)
  expect_equal(date_to_epiweek(as.Date("2023-12-31")), 202352L)

  expect_equal(parse_epiweek(202312), 202312L)
  expect_equal(parse_epiweek("202312"), 202312L)
  expect_error(parse_epiweek(202399), "invalido")
  expect_error(parse_epiweek(2023.5), "inteiro")
  expect_error(parse_epiweek("abc"), "inteiro")
})

test_that("build_url monta a consulta com os parametros", {
  url <- build_url("/datastore/climate/",
                   list(start = "2023-01-01", end = "2023-01-31",
                        geocode = "3304557", precip_fixed = "true"),
                   page = 2L, per_page = 300L)

  expect_true(grepl("start=2023-01-01", url, fixed = TRUE))
  expect_true(grepl("geocode=3304557", url, fixed = TRUE))
  expect_true(grepl("page=2", url, fixed = TRUE))
  expect_true(grepl("per_page=300", url, fixed = TRUE))
  expect_true(grepl("api.mosqlimate.org/api/datastore/climate/", url, fixed = TRUE))
})

test_that("resolve_variables aceita nomes e grupos", {
  dic <- climate_variables()

  expect_equal(length(resolve_variables(NULL)), nrow(dic))
  expect_equal(resolve_variables("temp_med"), "temp_med")
  expect_equal(resolve_variables("temperatura"), c("temp_min", "temp_med", "temp_max"))
  expect_equal(resolve_variables("chuva"), c("precip_min", "precip_med",
                                             "precip_max", "precip_tot"))
  expect_error(resolve_variables("vento"), "desconhecida")
})

test_that("parse_geocode valida o codigo IBGE", {
  expect_equal(parse_geocode(3304557), 3304557L)
  expect_equal(parse_geocode("3304557"), 3304557L)
  expect_error(parse_geocode(330455), "7 digitos")
  expect_error(parse_geocode("rio"), "numericos")
})

test_that("subconjuntos preservam classe e metadados", {
  d <- structure(
    data.frame(date = as.Date("2023-01-01") + 0:4,
               geocodigo = 3304557L,
               municipio = "Rio de Janeiro",
               uf = "RJ",
               epiweek = 202301L,
               temp_med = 25 + 0:4),
    start_date = as.Date("2023-01-01"),
    end_date = as.Date("2023-01-05"),
    variaveis = "temp_med",
    class = c("climateR_climate", "data.frame")
  )

  sub <- d[1:2, ]
  expect_s3_class(sub, "climateR_climate")
  expect_equal(attr(sub, "start_date"), as.Date("2023-01-01"))
  expect_equal(nrow(sub), 2L)

  sub2 <- d[, c("date", "temp_med")]
  expect_s3_class(sub2, "climateR_climate")
  expect_equal(names(sub2), c("date", "temp_med"))
})
