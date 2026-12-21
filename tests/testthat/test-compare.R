historico_falso <- function(anos = 2015:2017, geocodigo = 3304557L) {
  datas <- seq(as.Date(sprintf("%d-01-01", min(anos))),
               as.Date(sprintf("%d-12-31", max(anos))), by = "day")
  mes <- as.integer(format(datas, "%m"))
  ano <- as.integer(format(datas, "%Y"))

  out <- data.frame(
    date = datas,
    geocodigo = geocodigo,
    municipio = "Rio de Janeiro",
    uf = "RJ",
    epiweek = date_to_epiweek(datas),
    temp_med = 20 + 5 * sin((mes - 1) / 12 * 2 * pi) + 0.1 * (ano - 2015),
    precip_tot = 5 + mes,
    stringsAsFactors = FALSE
  )
  class(out) <- c("climateR_climate", "data.frame")
  out
}

previsto_falso <- function(ano = 2018, meses = 1:3) {
  out <- data.frame(
    date = as.Date(sprintf("%d-%02d-01", ano, meses)),
    geocodigo = 3304557L,
    municipio = "Rio de Janeiro",
    uf = "RJ",
    epiweek = date_to_epiweek(as.Date(sprintf("%d-%02d-01", ano, meses))),
    temp_med = c(27, 26, 25),
    precip_tot = c(100, 90, 80),
    stringsAsFactors = FALSE
  )
  attr(out, "emissao") <- as.Date(sprintf("%d-01-01", ano))
  class(out) <- c("climateR_climate", "data.frame")
  out
}

test_that("compare_forecasts monta a tabela mensal lado a lado", {
  hist <- historico_falso()
  prev <- previsto_falso()

  cmp <- compare_forecasts(hist, prev)

  expect_s3_class(cmp, "climate_comparison")
  expect_s3_class(cmp, "data.frame")
  expect_equal(names(cmp), c("mes", "mes_nome", "temp_obs", "temp_prev",
                             "temp_anom", "chuva_obs", "chuva_prev",
                             "chuva_anom", "n_anos"))
  expect_equal(cmp$mes, 1:3)
  expect_equal(cmp$mes_nome, c("Janeiro", "Fevereiro", "Mar\u00e7o"))
  expect_equal(cmp$n_anos, rep(3L, 3))
  expect_equal(attr(cmp, "base"), 2015:2017)
  expect_equal(attr(cmp, "emissao"), as.Date("2018-01-01"))

  # climatologia: media das medias mensais e media dos totais mensais
  hist$ano <- as.integer(format(hist$date, "%Y"))
  hist$mes <- as.integer(format(hist$date, "%m"))
  jan <- hist[hist$mes == 1, ]
  temp_mensal <- tapply(jan$temp_med, jan$ano, mean)
  chuva_mensal <- tapply(jan$precip_tot, jan$ano, sum)

  expect_equal(cmp$temp_obs[1], mean(temp_mensal))
  expect_equal(cmp$chuva_obs[1], mean(chuva_mensal))
  expect_equal(cmp$temp_anom[1], 27 - mean(temp_mensal))
  expect_equal(cmp$chuva_anom[1], 100 - mean(chuva_mensal))
})

test_that("compare_forecasts aceita uma base de anos explicita", {
  hist <- historico_falso()
  prev <- previsto_falso()

  cmp <- compare_forecasts(hist, prev, base = 2017)

  expect_equal(cmp$n_anos, rep(1L, 3))
  expect_equal(attr(cmp, "base"), 2017L)

  hist_2017 <- hist[format(hist$date, "%Y") == "2017" & format(hist$date, "%m") == "01", ]
  expect_equal(cmp$temp_obs[1], mean(hist_2017$temp_med))
})

test_that("compare_forecasts funciona sem precipitacao", {
  hist <- historico_falso()
  hist$precip_tot <- NULL
  prev <- previsto_falso()
  prev$precip_tot <- NULL

  cmp <- compare_forecasts(hist, prev)

  expect_equal(names(cmp), c("mes", "mes_nome", "temp_obs", "temp_prev",
                             "temp_anom", "n_anos"))
  expect_false(any(grepl("chuva", names(cmp))))
})

test_that("compare_forecasts valida as entradas", {
  hist <- historico_falso()
  prev <- previsto_falso()

  expect_error(compare_forecasts("nao e data frame", prev), "historico")
  expect_error(compare_forecasts(hist[, c("date", "municipio")], prev),
               "historico")
  expect_error(compare_forecasts(hist, data.frame(x = 1)), "date")

  # previsao no primeiro ano do historico: nao ha climatologia anterior
  expect_error(compare_forecasts(historico_falso(2018:2019),
                                 previsto_falso(2018)),
               "informe `base`")
})

test_that("print.climate_comparison resume emissao e climatologia", {
  cmp <- compare_forecasts(historico_falso(), previsto_falso())

  saida <- capture.output(res <- print(cmp))
  expect_match(saida[1], "previs\u00e3o x climatologia")
  expect_true(any(grepl("Emiss\u00e3o: 2018-01", saida)))
  expect_true(any(grepl("Climatologia: 2015 a 2017 \\(3 anos\\)", saida)))
  expect_true(any(grepl("Janeiro", saida)))
  expect_identical(res, cmp)
})
