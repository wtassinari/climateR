#' climateR: dados climáticos diários por município (Mosqlimate / ERA5-Land)
#'
#' O pacote `climateR` acessa, por meio da API do Mosqlimate, as séries
#' climáticas diárias disponibilizadas para todos os municípios brasileiros a
#' partir da reanálise ERA5-Land do Copernicus.
#'
#' @section Fluxo básico de uso:
#' 1. Obtenha uma chave de API em <https://mosqlimate.org/profile/auth> e
#'    informe-a com [mosqlimate_set_key()] ou pela variável de ambiente
#'    `MOSQLIMATE_API_KEY`.
#' 2. Confira o município desejado com [search_municipio()].
#' 3. Baixe os dados com [get_climate()], informando o período e o município.
#' 4. Inspecione com `print()`, `summary()` e `plot()`.
#'
#' @section Variáveis disponíveis:
#' `temp_min`, `temp_med`, `temp_max` (°C); `precip_min`, `precip_med`,
#' `precip_max`, `precip_tot` (mm); `pressao_min`, `pressao_med`, `pressao_max`
#' (atm); `umid_min`, `umid_med`, `umid_max` (%). Veja [climate_variables()].
#'
#' @section Fonte dos dados:
#' Mosqlimate (Ganem et al., 2024, \doi{10.48550/arXiv.2410.18945}) e
#' Copernicus ERA5-Land. A agregação por município é descrita em
#' <https://github.com/AlertaDengue/satellite-weather-downloader>.
#'
#' @section Previsão:
#' Há duas portas para o futuro, ambas sem cadastro. [get_forecast()] traz os
#' 16 dias da API de previsão do Open-Meteo, no mesmo formato da série
#' observada. Para meses à frente, [get_forecast_seasonal()] baixa a previsão
#' sazonal mensal do SEAS5 (até 7 meses) pela API sazonal do Open-Meteo, com a
#' opção de ir direto ao C3S pelo CDS (`fonte = "cds"`, com `ecmwfr`), e
#' [compare_forecasts()] coloca a previsão ao lado da climatologia calculada
#' com [get_climate()].
#'
#' @section Variáveis extras (radiação, vento, solo):
#' As variáveis que o Mosqlimate não publica — radiação solar, vento,
#' evapotranspiração, umidade e temperatura do solo, sensação térmica, nuvens,
#' VPD e insolação — vêm do Open-Meteo, sem cadastro, por meio de
#' [get_climate_extra()]. Veja o catálogo em [climate_extra_variables()].
#'
#' @keywords internal
"_PACKAGE"
