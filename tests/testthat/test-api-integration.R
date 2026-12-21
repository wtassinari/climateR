# Testes de integração: exigem rede e chave de API válida.
# Rode com MOSQLIMATE_API_KEY definida para executá-los.

pular_sem_api <- function() {
  testthat::skip_if_offline("api.mosqlimate.org")
  testthat::skip_if_not(mosqlimate_has_key(), "Chave de API do Mosqlimate ausente")
}

test_that("get_climate devolve a estrutura esperada", {
  pular_sem_api()

  dados <- get_climate(
    start_date = "2023-01-01",
    end_date   = "2023-01-15",
    geocode    = 3304557,
    quiet      = TRUE
  )

  expect_s3_class(dados, "climateR_climate")
  expect_s3_class(dados, "data.frame")
  expect_true(all(c("date", "geocodigo", "municipio", "uf", "epiweek",
                    "temp_med", "precip_tot", "umid_med") %in% names(dados)))
  expect_s3_class(dados$date, "Date")
  expect_equal(unique(dados$geocodigo), 3304557L)
  expect_equal(unique(dados$municipio), "Rio de Janeiro")
  expect_equal(attr(dados, "start_date"), as.Date("2023-01-01"))
  expect_equal(nrow(dados), 15L)
  expect_true(all(dados$temp_med > -10 & dados$temp_med < 45))
})

test_that("get_climate filtra variaveis e completa a serie", {
  pular_sem_api()

  dados <- get_climate(
    start_date = "2023-01-01",
    end_date   = "2023-02-28",
    municipio  = "Seropedica",
    variables  = "temperatura",
    complete   = TRUE,
    quiet      = TRUE
  )

  expect_equal(names(dados),
               c("date", "geocodigo", "municipio", "uf", "epiweek",
                 "temp_min", "temp_med", "temp_max"))
  expect_equal(nrow(dados), 59L)
  expect_equal(unique(dados$geocodigo), 3305554L)
})

test_that("get_climate aceita varios municipios", {
  pular_sem_api()

  dados <- get_climate(
    start_date = "2023-06-01",
    end_date   = "2023-06-10",
    geocode    = c(3304557, 3550308),
    variables  = "precipitacao",
    quiet      = TRUE
  )

  expect_equal(sort(unique(dados$municipio)), c("Rio de Janeiro", "São Paulo"))
  expect_equal(nrow(dados), 20L)
})

test_that("get_vegetation devolve indices no formato longo e largo", {
  pular_sem_api()

  longo <- get_vegetation(
    start_date = "2023-01-01",
    end_date   = "2023-03-01",
    geocode    = 3304557,
    attributes = c("NDVI", "EVI"),
    quiet      = TRUE
  )

  expect_s3_class(longo, "climateR_vegetation")
  expect_true(all(c("date", "geocodigo", "collection", "attribute", "mean")
                  %in% names(longo)))
  expect_equal(sort(unique(longo$attribute)), c("EVI", "NDVI"))
  expect_true(all(longo$mean >= -1 & longo$mean <= 1))

  largo <- get_vegetation(
    start_date = "2023-01-01",
    end_date   = "2023-03-01",
    geocode    = 3304557,
    attributes = c("NDVI", "EVI"),
    wide       = TRUE,
    quiet      = TRUE
  )

  expect_true(all(c("NDVI", "EVI") %in% names(largo)))
  expect_equal(nrow(largo), nrow(longo) / 2)
})

test_that("chave invalida gera mensagem clara", {
  testthat::skip_if_offline("api.mosqlimate.org")

  res <- suppressWarnings(tryCatch(
    get_climate("2019-05-03", "2019-05-09", geocode = 3304557,
                api_key = "chave_invalida", per_page = 7, quiet = TRUE),
    error = function(e) e
  ))

  # Alguns URLs podem vir de cache da API e nao chegar a validar a chave
  testthat::skip_if(!inherits(res, "error"), "resposta em cache da API")

  expect_match(conditionMessage(res), "401")
})

test_that("erros de argumento sao detectados antes da chamada", {
  expect_error(get_climate("2023-02-01", "2023-01-01", geocode = 3304557),
               "anterior ou igual")
  expect_error(get_climate("2023-01-01", "2023-01-31"), "Informe o municipio")
  expect_error(get_climate("2023-01-01", "2023-01-31", geocode = 3304557,
                           variables = "vento"), "desconhecida")
  expect_error(get_vegetation("2023-01-01", "2023-01-31", geocode = 3304557,
                              statistic = "moda"), "Estatistica")
})

test_that("print e summary funcionam", {
  pular_sem_api()

  dados <- get_climate("2023-01-01", "2023-01-10", geocode = 3304557,
                       quiet = TRUE)

  expect_output(print(dados), "climateR_climate")
  resumo <- summary(dados)
  expect_true(all(c("variavel", "media", "mediana") %in% names(resumo)))
  expect_equal(nrow(resumo), length(attr(dados, "variaveis")))
})

test_that("sem chave configurada, o pacote obtem uma chave de convidado", {
  testthat::skip_if_offline("api.mosqlimate.org")

  antigas <- list(
    key = getOption("mosqlimate.key"),
    guest = getOption("mosqlimate.guest_key"),
    env = Sys.getenv("MOSQLIMATE_API_KEY", unset = NA_character_)
  )

  options(mosqlimate.key = NULL, mosqlimate.guest_key = NULL)
  Sys.unsetenv("MOSQLIMATE_API_KEY")

  on.exit({
    options(mosqlimate.key = antigas$key, mosqlimate.guest_key = antigas$guest)
    if (!is.na(antigas$env)) Sys.setenv(MOSQLIMATE_API_KEY = antigas$env)
  }, add = TRUE)

  expect_message(
    dados <- get_climate("2023-01-01", "2023-01-05", geocode = 3304557),
    "convidado"
  )

  expect_equal(nrow(dados), 5L)
  expect_match(getOption("mosqlimate.guest_key"), "^guest_")
})

test_that("o modo convidado pode ser desativado", {
  antiga <- getOption("mosqlimate.key")
  env <- Sys.getenv("MOSQLIMATE_API_KEY", unset = NA_character_)
  options(mosqlimate.key = NULL)
  Sys.unsetenv("MOSQLIMATE_API_KEY")

  on.exit({
    options(mosqlimate.key = antiga)
    if (!is.na(env)) Sys.setenv(MOSQLIMATE_API_KEY = env)
  }, add = TRUE)

  expect_error(mosqlimate_key(guest = FALSE), "nao encontrada")
})

test_that("get_climate_extra baixa radiacao, vento e solo por municipio", {
  testthat::skip_if_offline("archive-api.open-meteo.com")

  dados <- get_climate_extra(
    start_date = "2023-06-01",
    end_date   = "2023-06-05",
    geocode    = c(3304557, 3509502),
    variables  = c("radiacao", "vento", "solo", "et0"),
    quiet      = TRUE
  )

  expect_s3_class(dados, "climateR_climate")
  expect_true(all(c("date", "geocodigo", "municipio", "uf", "epiweek",
                    "radiacao_global", "vento_med", "solo_umid_0_7") %in% names(dados)))
  expect_s3_class(dados$date, "Date")
  expect_equal(nrow(dados), 10L)
  expect_equal(sort(unique(dados$geocodigo)), c(3304557L, 3509502L))

  expect_false(anyNA(dados$radiacao_global))
  expect_true(all(dados$radiacao_global >= 0 & dados$radiacao_global < 45))
  expect_true(all(dados$vento_med >= 0 & dados$vento_med < 40))
  expect_true(all(dados$solo_umid_0_7 > 0 & dados$solo_umid_0_7 < 1))

  expect_match(attr(dados, "fonte"), "Open-Meteo")
  expect_equal(attr(dados, "modelo"), "era5")
  expect_true(all(c("geocodigo", "latitude", "longitude", "elevacao") %in%
                    names(attr(dados, "grade"))))
})

test_that("get_climate_extra baixa o catalogo inteiro sem colunas vazias", {
  testthat::skip_if_offline("archive-api.open-meteo.com")

  dados <- get_climate_extra(
    start_date = "2023-06-01",
    end_date   = "2023-06-03",
    geocode    = 3509502,
    quiet      = TRUE
  )

  expect_equal(nrow(dados), 3L)
  expect_equal(ncol(dados), 5 + length(climate_extra_variables()$variavel))

  numericas <- vapply(dados, is.numeric, logical(1))
  vazias <- names(dados)[numericas &
                           vapply(dados, function(v) all(is.na(v)), logical(1))]
  expect_length(vazias, 0)
})

test_that("get_climate_extra avisa quando o ERA5-Land nao tem radiacao", {
  testthat::skip_if_offline("archive-api.open-meteo.com")

  avisos <- character(0)
  dados <- withCallingHandlers(
    get_climate_extra("2023-06-01", "2023-06-02", geocode = 3509502,
                      variables = "radiacao", model = "era5_land",
                      quiet = TRUE),
    warning = function(w) {
      avisos <<- c(avisos, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_true(any(grepl("ERA5-Land", avisos)))
  expect_true(all(is.na(dados$radiacao_global)))
})

test_that("get_climate_extra valida argumentos antes da chamada", {
  expect_error(get_climate_extra("2023-02-01", "2023-01-01", geocode = 3304557),
               "anterior ou igual")
  expect_error(get_climate_extra("2023-01-01", "2023-01-31"), "Informe o municipio")
  expect_error(get_climate_extra("2023-01-01", "2023-01-31", geocode = 3304557,
                                 variables = "granizo"), "desconhecida")
  expect_error(get_climate_extra("2023-01-01", "2023-01-31", geocode = 3304557,
                                 model = "ecmwf"), "arg")
  expect_error(get_climate_extra("2023-01-01", "2023-01-31", geocode = 3304557,
                                 timezone = ""), "fuso")
})
