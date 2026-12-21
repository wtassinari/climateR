# NetCDF sintético com a estrutura dos arquivos do CDS:
# longitude x latitude x forecastMonth (x time) (x member)
criar_nc_sazonal <- function(arquivo, meses = 3L, membros = NULL,
                             lat = c(-23, -22), lon = c(-44, -43),
                             fm = NULL, datas = NULL, usar_fm = TRUE,
                             unidades_tempo = "days since 1993-01-01",
                             vars = c("t2m", "tp"),
                             unidades_tp = "m s**-1") {
  if (is.null(fm)) {
    fm <- seq_len(meses)
  }

  dims <- list(
    ncdf4::ncdim_def("longitude", "degrees_east", lon),
    ncdf4::ncdim_def("latitude", "degrees_north", lat)
  )
  if (usar_fm) {
    dims <- c(dims, list(ncdf4::ncdim_def("forecastMonth", "1", fm)))
  }
  if (!is.null(datas)) {
    origem <- as.Date("1993-01-01")
    dims <- c(dims, list(ncdf4::ncdim_def("time", unidades_tempo,
                                          as.numeric(datas - origem))))
  }
  if (!is.null(membros)) {
    dims <- c(dims, list(ncdf4::ncdim_def("member", "1", seq_len(membros))))
  }

  n_mem <- if (is.null(membros)) 1L else membros
  tamanhos <- vapply(dims, function(d) d$len, numeric(1))

  # indices de cada dimensao, na ordem do arquivo
  grelha <- expand.grid(lapply(tamanhos, seq_len))

  montar <- function(f) {
    v <- vapply(seq_len(nrow(grelha)), function(r) {
      i <- grelha[r, 1]
      j <- grelha[r, 2]
      t <- if (usar_fm) grelha[r, 3] else 1L
      m <- if (is.null(membros)) 1L else grelha[r, ncol(grelha)]
      f(i, j, m, t)
    }, numeric(1))
    array(v, dim = tamanhos)
  }

  nc <- ncdf4::nc_create(arquivo, lapply(vars, function(v) {
    if (v == "t2m") {
      ncdf4::ncvar_def("t2m", "K", dims, -999, prec = "double")
    } else {
      ncdf4::ncvar_def("tp", unidades_tp, dims, -999, prec = "double")
    }
  }))

  if ("t2m" %in% vars) {
    ncdf4::ncvar_put(nc, "t2m", montar(function(i, j, m, t) {
      290 + 5 * (j - 1) + (i - 1) + 10 * (m - 1) + (t - 1)
    }))
  }
  if ("tp" %in% vars) {
    ncdf4::ncvar_put(nc, "tp", montar(function(i, j, m, t) t * 1e-9))
  }

  ncdf4::nc_close(nc)
  arquivo
}

test_that("dicionario da previsao sazonal tem as duas variaveis", {
  dic <- seasonal_variables()

  expect_equal(nrow(dic), 2L)
  expect_equal(dic$variavel, c("temp_med", "precip_tot"))
  expect_equal(dic$unidade, c("\u00b0C", "mm"))
  expect_true(all(nzchar(dic$descricao)))
})

test_that("seasonal_request monta o pedido do CDS", {
  req <- seasonal_request(-22.9, -43.2, 2026, 1, 3,
                          c("temp_med", "precip_tot"), area = 1)

  expect_type(req, "list")
  expect_equal(req$dataset_short_name, "seasonal-monthly-single-levels")
  expect_equal(req$product_type, "ensemble_mean")
  expect_equal(req$originating_centre, "ecmwf")
  expect_equal(req$system, "51")
  expect_equal(req$variable, c("2m_temperature", "total_precipitation"))
  expect_equal(req$year, "2026")
  expect_equal(req$month, "01")
  expect_equal(req$leadtime_month, c("1", "2", "3"))
  expect_equal(req$data_format, "netcdf")
  expect_equal(req$target, "seasonal.nc")

  # area em ordem norte, oeste, sul, leste
  expect_equal(req$area, c(-22.4, -43.7, -23.4, -42.7))

  # com membros, o produto passa a ser mensal por membro
  req_mem <- seasonal_request(-22.9, -43.2, 2026, 1, 2, "temp_med",
                              membros = TRUE, sistema = "5")
  expect_equal(req_mem$product_type, "monthly_mean")
  expect_equal(req_mem$system, "5")
  expect_equal(req_mem$variable, "2m_temperature")

  # a caixa é cortada nos polos e na antimeridiana
  polo <- seasonal_request(89.8, 179.8, 2026, 1, 1, "temp_med", area = 20)
  expect_equal(polo$area, c(90, 169.8, 79.8, 180))
  expect_equal(polo$leadtime_month, "1")
})

test_that("seasonal_request e reconhecida pelo ecmwfr como pedido do CDS", {
  testthat::skip_if_not_installed("ecmwfr")

  req <- seasonal_request(-22.9, -43.2, 2026, 12, 6, "temp_med")
  servico <- ecmwfr::wf_check_request(req)
  expect_equal(servico$service, "cds")
  expect_match(servico$url, "cds\\.climate\\.copernicus\\.eu")
})

test_that("nomes de variavel do NetCDF sao reconhecidos", {
  expect_equal(seasonal_variavel_nc(c("t2m", "tp"), "temperatura"), "t2m")
  expect_equal(seasonal_variavel_nc(c("t2m", "tp"), "precipitacao"), "tp")
  expect_equal(seasonal_variavel_nc(c("2t", "tprate"), "temperatura"), "2t")
  expect_equal(seasonal_variavel_nc(c("temp", "precip"), "precipitacao"),
               "precip")
  expect_true(is.na(seasonal_variavel_nc(c("u10", "v10"), "temperatura")))
})

test_that("precipitacao e convertida para milimetros no mes", {
  expect_equal(seasonal_tp_mm(1e-6, "m s**-1", 30), 1e-6 * 86400 * 30 * 1000)
  expect_equal(seasonal_tp_mm(0.005, "m day**-1", 31), 155)
  expect_equal(seasonal_tp_mm(0.05, "m", 30), 50)
  expect_equal(seasonal_tp_mm(120, "kg m**-2", 30), 120)
  expect_equal(seasonal_tp_mm(120, "mm", 30), 120)

  expect_warning(seasonal_tp_mm(1, "bananas", 30), "desconhecida")
  expect_equal(suppressWarnings(seasonal_tp_mm(1, "bananas", 30)), 1)
})

test_that("temperatura e convertida de kelvin para celsius", {
  expect_equal(seasonal_t2m_c(300, "K"), 300 - 273.15)
  expect_equal(seasonal_t2m_c(273.15, "kelvin"), 0)
  expect_equal(seasonal_t2m_c(25, "degC"), 25)
})

test_that("numero de dias do mes considera anos bissextos", {
  datas <- seq(as.Date("2024-01-01"), by = "month", length.out = 12)
  expect_equal(lubridate_dias(datas),
               c(31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31))

  expect_equal(lubridate_dias(as.Date("2023-02-01")), 28L)
})

test_that("ler_seasonal_nc pega a celula mais proxima e converte unidades", {
  skip_if_not_installed("ncdf4")

  arquivo <- criar_nc_sazonal(tempfile(fileext = ".nc"), meses = 3)
  on.exit(unlink(arquivo), add = TRUE)

  dados <- ler_seasonal_nc(arquivo, latitude = -22.1, longitude = -44.1,
                           ano = 2026, mes = 11, meses = 3)

  expect_equal(names(dados), c("date", "temp_med", "precip_tot"))
  expect_equal(dados$date, seq(as.Date("2026-11-01"), by = "month",
                               length.out = 3))

  # celula lat -22 (j = 2), lon -44 (i = 1), sem membros: 295, 296, 297 K
  expect_equal(dados$temp_med, c(295, 296, 297) - 273.15)

  # tp = 1e-9 * m, em m/s, com 30, 31 e 31 dias
  dias <- c(30, 31, 31)
  expect_equal(dados$precip_tot, seq_len(3) * 1e-9 * 86400 * dias * 1000)
})

test_that("ler_seasonal_nc resume os membros em media e percentis", {
  skip_if_not_installed("ncdf4")

  arquivo <- criar_nc_sazonal(tempfile(fileext = ".nc"), meses = 2,
                              membros = 3)
  on.exit(unlink(arquivo), add = TRUE)

  dados <- ler_seasonal_nc(arquivo, -22, -44, 2026, 6, 2, membros = TRUE)

  membros_m1 <- c(295, 305, 315)
  expect_equal(dados$temp_med[1], mean(membros_m1) - 273.15)
  expect_equal(dados$temp_p10[1],
               unname(stats::quantile(membros_m1, 0.1)) - 273.15)
  expect_equal(dados$temp_p90[1],
               unname(stats::quantile(membros_m1, 0.9)) - 273.15)

  sem_percentis <- ler_seasonal_nc(arquivo, -22, -44, 2026, 6, 2)
  expect_false("temp_p10" %in% names(sem_percentis))
  expect_equal(sem_percentis$temp_med, dados$temp_med)
})

test_that("ler_seasonal_nc respeita forecastMonth e o eixo de tempo", {
  skip_if_not_installed("ncdf4")

  # horizonte fora de ordem: 2, 4 e 6 meses depois da emissao
  fora <- criar_nc_sazonal(tempfile(fileext = ".nc"), fm = c(2, 4, 6))
  on.exit(unlink(fora), add = TRUE)
  dados <- ler_seasonal_nc(fora, -22, -44, 2026, 3, 3, variaveis = "temp_med")
  expect_equal(dados$date, as.Date(c("2026-04-01", "2026-06-01",
                                     "2026-08-01")))

  # sem forecastMonth, o eixo de tempo em dias define as datas
  datas <- seq(as.Date("2027-03-01"), by = "month", length.out = 3)
  eixo <- criar_nc_sazonal(tempfile(fileext = ".nc"), datas = datas,
                           usar_fm = FALSE, vars = "t2m")
  on.exit(unlink(eixo), add = TRUE)
  dados_eixo <- ler_seasonal_nc(eixo, -22, -44, 2026, 12, 3,
                                variaveis = "temp_med")
  expect_equal(dados_eixo$date, datas)

  # sem nada que identifique as datas, comeca no mes de emissao
  opaco <- criar_nc_sazonal(tempfile(fileext = ".nc"), datas = datas,
                            usar_fm = FALSE, vars = "t2m",
                            unidades_tempo = "months since 1993-01-01")
  on.exit(unlink(opaco), add = TRUE)
  expect_equal(ler_seasonal_nc(opaco, -22, -44, 2026, 12, 3,
                               variaveis = "temp_med")$date,
               as.Date(c("2026-12-01", "2027-01-01", "2027-02-01")))
})

test_that("ler_seasonal_nc falha com arquivo fora do padrao", {
  skip_if_not_installed("ncdf4")

  # sem dimensao de latitude
  arquivo <- tempfile(fileext = ".nc")
  on.exit(unlink(arquivo), add = TRUE)
  nc <- ncdf4::nc_create(arquivo, ncdf4::ncvar_def(
    "t2m", "K",
    list(ncdf4::ncdim_def("longitude", "degrees_east", c(-44, -43)),
         ncdf4::ncdim_def("forecastMonth", "1", 1:2)),
    -999
  ))
  ncdf4::nc_close(nc)

  expect_error(ler_seasonal_nc(arquivo, -22, -44, 2026, 1, 2),
               "latitude e longitude")

  # pede temperatura num arquivo so com chuva
  so_chuva <- criar_nc_sazonal(tempfile(fileext = ".nc"), vars = "tp")
  on.exit(unlink(so_chuva), add = TRUE)
  expect_error(ler_seasonal_nc(so_chuva, -22, -44, 2026, 1, 2,
                               variaveis = "temp_med"),
               "temperatura")
})

test_that("get_forecast_seasonal valida os argumentos antes de baixar", {
  testthat::skip_if_not_installed("ecmwfr")

  expect_error(get_forecast_seasonal(geocode = 3304557, meses = 0),
               "entre 1 e 7")
  expect_error(get_forecast_seasonal(geocode = 3304557, meses = 8),
               "entre 1 e 7")

  expect_error(get_forecast_seasonal(geocode = 3304557, variaveis = "granizo"),
               "desconhecida")

  expect_error(get_forecast_seasonal(municipio = c("Rio de Janeiro",
                                                   "Niter\u00f3i")),
               "um municipio por vez")

  # argumentos que só valem na fonte CDS
  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds",
                                     meses = 7),
               "no maximo ate 6")
  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds",
                                     area = 0), "area")
  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds",
                                     area = 25), "area")
  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds",
                                     ano = 1900), "1993")
  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds",
                                     mes = 13), "entre 1 e 12")
  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds",
                                     sistema = "7"), "sistema")

  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "c3s"),
               "arg")
})

test_that("fonte = 'cds' sem token avisa na hora", {
  testthat::skip_if_not_installed("ecmwfr")
  tem_chave <- tryCatch(length(ecmwfr::wf_get_key()) > 0,
                        error = function(e) FALSE,
                        warning = function(w) FALSE)
  testthat::skip_if(tem_chave, "token do CDS configurado")

  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds"),
               "Nenhum token do CDS")
  expect_error(get_forecast_seasonal(geocode = 3304557, fonte = "cds"),
               "open-meteo")
})

test_that("rotulos dos modelos sazonais sao legiveis", {
  expect_match(openmeteo_modelo_sazonal("ecmwf_seas5"), "SEAS5")
  expect_match(openmeteo_modelo_sazonal("ncep_cfsv2"), "CFSv2")
  expect_equal(openmeteo_modelo_sazonal("modelo_novo"), "modelo_novo")
})

json_falso <- function(datas = c("2026-12-01", "2027-01-01", "2027-02-01"),
                       com_anomalia = TRUE) {
  mensal <- list(
    time = datas,
    temperature_2m_mean = c(25.9, 27.0, 27.0),
    precipitation_mean = c(233.2, 209.2, 188.3)
  )
  if (com_anomalia) {
    mensal$temperature_2m_anomaly <- c(0.9, 1.2, 1.1)
    mensal$precipitation_anomaly <- c(27.7, -2.0, 15.5)
  }
  list(monthly = mensal, latitude = -22.9, longitude = -43.3,
       elevation = 11)
}

test_that("openmeteo_seasonal_parse monta a tabela mensal", {
  dados <- openmeteo_seasonal_parse(json_falso(), meses = 3)

  expect_equal(names(dados), c("date", "temp_med", "temp_anom_modelo",
                               "precip_tot", "precip_anom_modelo"))
  expect_equal(dados$date, as.Date(c("2026-12-01", "2027-01-01",
                                     "2027-02-01")))
  expect_equal(dados$temp_med, c(25.9, 27.0, 27.0))
  expect_equal(dados$precip_tot, c(233.2, 209.2, 188.3))
  expect_equal(dados$temp_anom_modelo, c(0.9, 1.2, 1.1))

  # corta no horizonte pedido e aceita só uma variável
  curto <- openmeteo_seasonal_parse(json_falso(), meses = 2,
                                    variaveis = "precip_tot")
  expect_equal(nrow(curto), 2L)
  expect_equal(names(curto), c("date", "precip_tot",
                               "precip_anom_modelo"))

  # rótulos deslocados pelo fuso voltam para o primeiro dia do mês
  deslocado <- openmeteo_seasonal_parse(
    json_falso(datas = c("2026-11-30", "2026-12-31", "2027-01-31")),
    meses = 3
  )
  expect_equal(deslocado$date, as.Date(c("2026-11-01", "2026-12-01",
                                         "2027-01-01")))

  # sem anomalias, as colunas ficam com NA
  sem <- openmeteo_seasonal_parse(json_falso(com_anomalia = FALSE), meses = 3)
  expect_true(all(is.na(sem$temp_anom_modelo)))

  expect_error(openmeteo_seasonal_parse(list(monthly = NULL), 3),
               "mensal")
  expect_error(openmeteo_seasonal_parse(json_falso(), meses = 5),
               "reduza")
})

test_that("get_forecast_seasonal funciona sem chave pela API do Open-Meteo", {
  testthat::skip_if_offline("seasonal-api.open-meteo.com")

  saz <- get_forecast_seasonal(municipio = "Rio de Janeiro", meses = 6,
                               verbose = FALSE)

  expect_s3_class(saz, "climateR_climate")
  expect_equal(nrow(saz), 6L)
  expect_equal(names(saz), c("date", "geocodigo", "municipio", "uf",
                             "epiweek", "temp_med", "precip_tot",
                             "temp_anom_modelo", "precip_anom_modelo"))
  expect_equal(unique(saz$geocodigo), 3304557L)
  expect_equal(unique(saz$municipio), "Rio de Janeiro")

  hoje <- Sys.Date()
  expect_equal(min(saz$date), as.Date(format(hoje, "%Y-%m-01")))
  expect_equal(saz$date, seq(min(saz$date), by = "month", length.out = 6))
  expect_true(all(saz$temp_med > 5 & saz$temp_med < 40))
  expect_true(all(saz$precip_tot >= 0))
  expect_true(all(abs(saz$temp_anom_modelo) < 10))
  expect_equal(saz$epiweek, date_to_epiweek(saz$date))

  expect_match(attr(saz, "fonte"), "Open-Meteo / SEAS5")
  expect_equal(attr(saz, "modelo"), "ecmwf_seas5")
  expect_true(attr(saz, "sazonal"))
  expect_equal(attr(saz, "horizonte"), 6L)
  expect_equal(attr(saz, "emissao"), min(saz$date))
  expect_false(attr(saz, "membros"))
  expect_equal(attr(saz, "end_date"), max(saz$date))
  expect_false(is.na(attr(saz, "grade")$elevacao))
})

test_that("get_forecast_seasonal avisa o que so vale no CDS", {
  testthat::skip_if_offline("seasonal-api.open-meteo.com")

  expect_warning(
    saz <- get_forecast_seasonal(geocode = 3304557, meses = 2,
                                 membros = TRUE, verbose = FALSE),
    "membros"
  )
  expect_false(attr(saz, "membros"))

  expect_warning(
    get_forecast_seasonal(geocode = 3304557, meses = 2, ano = 2026,
                          verbose = FALSE),
    "ignorados"
  )
  expect_warning(
    get_forecast_seasonal(geocode = 3304557, meses = 2, area = 2,
                          verbose = FALSE),
    "area"
  )
})

test_that("compare_forecasts aceita a previsao sazonal sem chave", {
  testthat::skip_if_offline("seasonal-api.open-meteo.com")

  saz <- get_forecast_seasonal(geocode = 3304557, meses = 3, verbose = FALSE)
  hist <- data.frame(
    date = seq(as.Date("2016-01-01"), as.Date("2025-12-31"), by = "day"),
    temp_med = 24, precip_tot = 3
  )

  cmp <- compare_forecasts(hist, saz)
  expect_s3_class(cmp, "climate_comparison")
  expect_equal(nrow(cmp), 3L)
  expect_equal(cmp$temp_obs, rep(24, 3))
  expect_equal(cmp$temp_anom, cmp$temp_prev - 24)
})
