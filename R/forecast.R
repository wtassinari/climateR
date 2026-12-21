# Previsão de curto prazo (Open-Meteo) -------------------------------------

#' Dicionário das variáveis previstas
#'
#' Lista as variáveis que podem ser baixadas com [get_forecast()], no mesmo
#' formato de [climate_extra_variables()]: temperatura, precipitação e
#' probabilidade de chuva, além de radiação, vento, umidade, solo e as demais
#' variáveis do catálogo.
#'
#' @return Data frame com as colunas `variavel`, `grupo`, `unidade` e
#'   `descricao`.
#'
#' @seealso [get_forecast()], [climate_extra_variables()]
#'
#' @examples
#' forecast_variables()
#'
#' @export
forecast_variables <- function() {
  dic <- openmeteo_variaveis[openmeteo_variaveis$previsao, , drop = FALSE]
  out <- dic[, c("variavel", "grupo", "unidade", "descricao"), drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Nome legível do modelo de previsão
#'
#' @param model Identificador aceito pela API de previsão.
#'
#' @return Texto com o nome do modelo; modelos desconhecidos são devolvidos
#'   como vieram.
#' @noRd
openmeteo_modelo_previsao <- function(model = "best_match") {
  model <- as.character(model)[1]

  rotulos <- c(
    best_match = "melhor modelo dispon\u00edvel (ECMWF IFS, GFS e outros)",
    ecmwf_ifs025 = "ECMWF IFS 0,25\u00b0",
    ecmwf_ifs04 = "ECMWF IFS 0,4\u00b0",
    gfs_seamless = "GFS/NOAA",
    icon_seamless = "ICON (DWD)",
    meteofrance_seamless = "ARPEGE/AROME (M\u00e9t\u00e9o-France)",
    ukmo_seamless = "UKMO (Reino Unido)",
    jma_seamless = "JMA (Jap\u00e3o)",
    gem_seamless = "GEM (ECCC)",
    bom_access_global = "ACCESS-G (BoM)"
  )

  if (model %in% names(rotulos)) unname(rotulos[model]) else model
}

#' Baixar a previsão dos próximos 16 dias por município
#'
#' Consulta a API de previsão do Open-Meteo e devolve, para um ou mais
#' municípios brasileiros, as variáveis diárias previstas — temperatura,
#' precipitação e probabilidade de chuva, além de radiação, vento, umidade,
#' evapotranspiração e solo — no mesmo formato das séries do Mosqlimate.
#'
#' @param geocode Opcional. Código IBGE do município (7 dígitos), escalar ou
#'   vetor.
#' @param municipio Opcional. Nome do município (escalar ou vetor), com ou sem
#'   acento.
#' @param uf Opcional. Sigla da UF. Combinada com `municipio`, desfaz
#'   ambiguidade; sozinha, baixa todos os municípios do estado.
#' @param days Horizonte da previsão em dias (1 a 16; padrão 16).
#' @param variables Variáveis desejadas (nomes de [forecast_variables()],
#'   grupos como `"temperatura"`, `"chuva"`, `"vento"`, `"solo"`, ou
#'   `"todos"`).
#' @param model Modelo de previsão do Open-Meteo (`"best_match"` por padrão;
#'   também `"ecmwf_ifs025"`, `"gfs_seamless"`, `"icon_seamless"`,
#'   `"meteofrance_seamless"` e outros).
#' @param timezone Fuso que define o fechamento do dia (`"America/Sao_Paulo"`
#'   por padrão).
#' @param past_days Dias recentes incluídos antes do horizonte (0 a 92;
#'   padrão 0).
#' @param cell_selection Como escolher a célula da grade (`"land"` por padrão,
#'   `"sea"` ou `"nearest"`).
#' @param quiet Se `TRUE`, suprime as mensagens de progresso.
#'
#' @return Data frame de classe `climateR_climate` com `date`, `geocodigo`,
#'   `municipio`, `uf`, `epiweek` e as variáveis previstas. Os atributos
#'   guardam a fonte, o modelo, o horizonte, o fuso e a célula usada.
#'
#' @details
#' O horizonte é limitado a 16 dias pela própria API. O dia é fechado no fuso
#' de `timezone`, o que difere da série histórica (que usa UTC por padrão).
#' As previsões são determinísticas: cada execução traz um valor por variável
#' e dia, e o resultado muda conforme o modelo é atualizado.
#'
#' As coordenadas são as da sede municipal e o valor corresponde à célula mais
#' próxima, não à média sobre o território. Como na série histórica, os dados
#' seguem a licença CC BY 4.0 do Open-Meteo.
#'
#' @seealso [forecast_variables()], [get_climate()], [get_climate_extra()]
#'
#' @examples
#' \dontrun{
#' # Previsão de 16 dias para o Rio de Janeiro
#' prev <- get_forecast(municipio = "Rio de Janeiro")
#' prev
#'
#' # Só temperatura e chuva, para dois municípios
#' get_forecast(geocode = c(3304557, 3550308),
#'              variables = c("temperatura", "chuva"))
#'
#' # Horizonte de 7 dias, incluindo os 3 dias anteriores
#' get_forecast(geocode = 3304557, days = 7, past_days = 3)
#' }
#'
#' @export
get_forecast <- function(geocode = NULL, municipio = NULL, uf = NULL,
                         days = 16L, variables = "todos",
                         model = "best_match",
                         timezone = "America/Sao_Paulo",
                         past_days = 0L,
                         cell_selection = c("land", "sea", "nearest"),
                         quiet = FALSE) {

  days <- as.integer(days)
  if (length(days) != 1L || is.na(days) || days < 1L || days > 16L) {
    stop("`days` deve ser um inteiro entre 1 e 16, o limite da API de previs\u00e3o do Open-Meteo.",
         call. = FALSE)
  }

  past_days <- as.integer(past_days)
  if (length(past_days) != 1L || is.na(past_days) || past_days < 0L ||
      past_days > 92L) {
    stop("`past_days` deve ser um inteiro entre 0 e 92.", call. = FALSE)
  }

  cell_selection <- match.arg(cell_selection)

  timezone <- as.character(timezone)[1]
  if (is.na(timezone) || !nzchar(timezone)) {
    stop("`timezone` deve ser um fuso valido, como \"America/Sao_Paulo\".",
         call. = FALSE)
  }

  model <- as.character(model)[1]
  if (is.na(model) || !nzchar(model)) {
    stop("`model` deve ser o nome de um modelo do Open-Meteo, como \"best_match\".",
         call. = FALSE)
  }

  variaveis <- resolve_extra_variables(variables, tipo = "previsao")
  dic <- openmeteo_variaveis[openmeteo_variaveis$variavel %in% variaveis, ,
                             drop = FALSE]

  munis <- resolver_pontos(geocode, municipio, uf, quiet = quiet)
  n_munis <- nrow(munis)

  msg_if(quiet, sprintf(
    "Baixando previsao de %d dia(s) do Open-Meteo - %s: %d municipio(s), %d variavel(is).",
    days, openmeteo_modelo_previsao(model), n_munis, length(variaveis)
  ))

  diarios <- dic$parametro[dic$tipo == "diario"]
  horarios <- dic$parametro[dic$tipo == "horario"]

  blocos <- vector("list", n_munis)
  grades <- vector("list", n_munis)

  for (i in seq_len(n_munis)) {
    geo <- munis$geocodigo[i]
    msg_if(quiet, sprintf(
      "[%d/%d] %s (%s) - geocodigo %d (%.4f, %.4f)",
      i, n_munis, munis$municipio[i], munis$uf[i], geo,
      munis$latitude[i], munis$longitude[i]
    ))

    json <- openmeteo_request(
      latitude = munis$latitude[i],
      longitude = munis$longitude[i],
      daily = diarios,
      hourly = horarios,
      model = model,
      timezone = timezone,
      cell_selection = cell_selection,
      forecast_days = days,
      past_days = if (past_days > 0L) past_days else NULL,
      base = openmeteo_previsao_base()
    )

    datas <- as.Date(json$daily$time)
    bloco <- openmeteo_parse(json, dic, datas)
    bloco$geocodigo <- as.integer(geo)

    blocos[[i]] <- bloco
    grades[[i]] <- data.frame(
      geocodigo = as.integer(geo),
      latitude = as.numeric(json$latitude),
      longitude = as.numeric(json$longitude),
      elevacao = as.numeric(json$elevation),
      stringsAsFactors = FALSE
    )
  }

  dados <- rbind_dfs(blocos)
  dados <- as.data.frame(dados, stringsAsFactors = FALSE)

  dados$municipio <- munis$municipio[match(dados$geocodigo, munis$geocodigo)]
  dados$uf <- munis$uf[match(dados$geocodigo, munis$geocodigo)]
  dados$epiweek <- date_to_epiweek(dados$date)

  colunas <- c("date", "geocodigo", "municipio", "uf", "epiweek", variaveis)
  dados <- dados[, colunas, drop = FALSE]
  dados <- dados[order(dados$geocodigo, dados$date), , drop = FALSE]
  rownames(dados) <- NULL

  vazias <- variaveis[vapply(dados[, variaveis, drop = FALSE],
                             function(v) all(is.na(v)), logical(1))]
  if (length(vazias)) {
    warning(sprintf(
      "Sem valores previstos para: %s. Confira `model` e o horizonte.",
      paste(vazias, collapse = ", ")
    ), call. = FALSE)
  }

  grade <- rbind_dfs(grades)
  rownames(grade) <- NULL

  attr(dados, "start_date") <- min(dados$date)
  attr(dados, "end_date") <- max(dados$date)
  attr(dados, "municipios") <- munis[munis$geocodigo %in% unique(dados$geocodigo), ,
                                     drop = FALSE]
  attr(dados, "variaveis") <- variaveis
  attr(dados, "fonte") <- sprintf("Open-Meteo / previs\u00e3o - %s",
                                  openmeteo_modelo_previsao(model))
  attr(dados, "previsao") <- TRUE
  attr(dados, "horizonte") <- days
  attr(dados, "past_days") <- past_days
  attr(dados, "modelo") <- model
  attr(dados, "timezone") <- timezone
  attr(dados, "cell_selection") <- cell_selection
  attr(dados, "grade") <- grade
  attr(dados, "retrieved_at") <- Sys.time()
  attr(dados, "n_missing") <- as.integer(
    sum(!stats::complete.cases(dados[, variaveis, drop = FALSE]))
  )

  class(dados) <- c("climateR_climate", "data.frame")
  dados
}

#' Baixar a previsão de 16 dias (alias em inglês)
#'
#' Atalho para [get_forecast()].
#'
#' @param ... Argumentos repassados a [get_forecast()].
#'
#' @return Data frame de classe `climateR_climate`.
#'
#' @seealso [get_forecast()]
#'
#' @examples
#' \dontrun{
#' download_forecast(uf = "RJ", variables = c("temperatura", "chuva"))
#' }
#'
#' @export
download_forecast <- function(...) {
  get_forecast(...)
}
