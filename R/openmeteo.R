# Variáveis extras via Open-Meteo ------------------------------------------

#' Catálogo de variáveis extras do Open-Meteo
#'
#' Tabela interna que liga o nome amigável de cada variável ao parâmetro da
#' API do Open-Meteo, ao tipo de consulta (diária ou horária), à forma de
#' agregação, ao fator de conversão de unidade e ao grupo temático.
#'
#' @format Data frame com 36 linhas e 10 colunas:
#' \describe{
#'   \item{variavel}{Nome da coluna devolvida por [get_climate_extra()].}
#'   \item{parametro}{Nome do parâmetro na API do Open-Meteo.}
#'   \item{tipo}{`"diario"` (agregado pela API) ou `"horario"` (agregado no pacote).}
#'   \item{agregacao}{`"sum"`, `"mean"`, `"max"`, `"min"` ou `"first"`.}
#'   \item{fator}{Multiplicador que converte a unidade da API na publicada.}
#'   \item{unidade}{Unidade da variável.}
#'   \item{grupo}{Grupo temático usado no argumento `variables`.}
#'   \item{descricao}{Descrição da variável.}
#'   \item{arquivo}{`TRUE` se a variável existe no arquivo histórico (ERA5).}
#'   \item{previsao}{`TRUE` se a variável existe na API de previsão.}
#' }
#'
#' @source <https://open-meteo.com/en/docs/historical-weather-api>
"openmeteo_variaveis"

#' Dicionário das variáveis extras de clima
#'
#' Lista as variáveis que não fazem parte do recorte do Mosqlimate — radiação
#' solar, vento, evapotranspiração, umidade e temperatura do solo, sensação
#' térmica e outras — e que podem ser baixadas com [get_climate_extra()] a
#' partir do Open-Meteo.
#'
#' @return Data frame com as colunas `variavel`, `grupo`, `unidade` e
#'   `descricao`.
#'
#' @details
#' Os grupos disponíveis são `radiacao`, `vento`, `umidade`, `temperatura`,
#' `evapotranspiracao`, `solo_umidade`, `solo_temperatura`, `nuvens`,
#' `pressao` e `chuva`. Todos podem ser usados como atalho no argumento
#' `variables` de [get_climate_extra()].
#'
#' @seealso [get_climate_extra()]
#'
#' @examples
#' climate_extra_variables()
#'
#' @export
climate_extra_variables <- function() {
  dic <- openmeteo_variaveis[openmeteo_variaveis$arquivo, , drop = FALSE]
  out <- dic[, c("variavel", "grupo", "unidade", "descricao"), drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Selecionar variáveis extras a partir de nomes ou grupos
#'
#' @param variables Vetor com nomes de variáveis (`"radiacao"`) ou grupos
#'   (`"vento"`, `"solo"`). `"todos"` ou `NULL` mantém o catálogo inteiro.
#' @param tipo `"arquivo"` (série histórica) ou `"previsao"` (horizonte curto),
#'   que define quais linhas do catálogo são aceitas.
#'
#' @return Vetor com os nomes das variáveis selecionadas, na ordem do catálogo.
#' @noRd
resolve_extra_variables <- function(variables = "todos", tipo = "arquivo") {
  dic <- openmeteo_variaveis[openmeteo_variaveis[[tipo]], , drop = FALSE]

  if (is.null(variables)) {
    variables <- "todos"
  }

  variables <- tolower(trimws(as.character(variables)))
  variables <- variables[!is.na(variables) & nzchar(variables)]
  if (!length(variables)) {
    variables <- "todos"
  }

  grupos <- unique(dic$grupo)
  aliases <- c(
    todos = "todos", todas = "todos", tudo = "todos", completo = "todos",
    radiacao = "radiacao", radiacao_solar = "radiacao", rad = "radiacao",
    vento = "vento", ventos = "vento",
    umidade = "umidade", umidade_relativa = "umidade", umid = "umidade",
    vpd = "umidade",
    temperatura = "temperatura", sensacao = "temperatura",
    temperatura_aparente = "temperatura",
    solo = "solo", solo_umidade = "solo_umidade", umidade_solo = "solo_umidade",
    solo_temperatura = "solo_temperatura", temperatura_solo = "solo_temperatura",
    chuva = "chuva", nuvens = "nuvens", pressao = "pressao",
    evapotranspiracao = "evapotranspiracao", et0 = "evapotranspiracao"
  )

  selecionadas <- character(0)

  for (v in variables) {
    if (v %in% dic$variavel) {
      selecionadas <- c(selecionadas, v)
    } else if (v %in% names(aliases)) {
      alvo <- aliases[[v]]
      if (identical(alvo, "todos")) {
        selecionadas <- c(selecionadas, dic$variavel)
      } else if (identical(alvo, "solo")) {
        selecionadas <- c(
          selecionadas,
          dic$variavel[dic$grupo %in% c("solo_umidade", "solo_temperatura")]
        )
      } else {
        selecionadas <- c(selecionadas, dic$variavel[dic$grupo == alvo])
      }
    } else {
      stop(sprintf(
        "Vari\u00e1vel \"%s\" desconhecida. Use os nomes de climate_extra_variables()$variavel ou os grupos: %s.",
        v, paste(c(grupos, "solo", "todos"), collapse = ", ")
      ), call. = FALSE)
    }
  }

  dic$variavel[dic$variavel %in% unique(selecionadas)]
}

#' Nome legível do modelo do Open-Meteo
#'
#' @param model Identificador do modelo aceito pela API.
#' @return Texto com o nome do modelo.
#' @noRd
openmeteo_modelo <- function(model = c("era5", "era5_land", "era5_seamless",
                                       "best_match")) {
  model <- match.arg(model)
  rotulos <- c(
    era5 = "ERA5 (Copernicus)",
    era5_land = "ERA5-Land (Copernicus)",
    era5_seamless = "ERA5 + ERA5-Land",
    best_match = "melhor modelo dispon\u00edvel (ECMWF IFS + ERA5)"
  )
  unname(rotulos[model])
}

#' Endereço da API de arquivo do Open-Meteo
#'
#' @return Texto com a URL base.
#' @noRd
openmeteo_base <- function() {
  "https://archive-api.open-meteo.com/v1/archive"
}

#' Endereço da API de previsão do Open-Meteo
#'
#' @return Texto com a URL base.
#' @noRd
openmeteo_previsao_base <- function() {
  "https://api.open-meteo.com/v1/forecast"
}

#' Endereço da API de previsão sazonal do Open-Meteo
#'
#' Serve o SEAS5 (mensal, até 7 meses) e o EC46 (46 dias), sem chave.
#'
#' @return Texto com a URL base.
#' @noRd
openmeteo_sazonal_base <- function() {
  "https://seasonal-api.open-meteo.com/v1/seasonal"
}

#' Executar uma consulta ao Open-Meteo
#'
#' Monta a requisição com os parâmetros já preparados, trata falhas temporárias
#' e devolve o JSON simplificado.
#'
#' @param base URL base da API.
#' @param params Lista nomeada com os parâmetros da consulta.
#' @param latitude,longitude Coordenadas usadas nas mensagens de erro.
#' @param max_tries Tentativas em caso de falha temporária.
#'
#' @return Lista com o JSON já simplificado.
#' @noRd
openmeteo_perform <- function(base, params, latitude, longitude, max_tries = 3) {
  req <- httr2::request(base)
  req <- do.call(httr2::req_url_query, c(list(req), params))
  req <- req |>
    httr2::req_user_agent(user_agent()) |>
    httr2::req_retry(max_tries = max_tries, backoff = ~ 2) |>
    httr2::req_timeout(180)
  req <- req_limite(req, taxa = 5)

  resp <- tryCatch(
    httr2::req_perform(req),
    httr2_http = function(e) e$resp,
    error = function(e) NULL
  )

  if (is.null(resp)) {
    stop(sprintf(
      "N\u00e3o foi poss\u00edvel consultar o Open-Meteo para %.4f, %.4f. Verifique a conex\u00e3o.",
      latitude, longitude
    ), call. = FALSE)
  }

  status <- httr2::resp_status(resp)
  if (status != 200L) {
    corpo <- tryCatch(
      httr2::resp_body_json(resp, simplifyVector = FALSE),
      error = function(e) NULL
    )
    motivo <- corpo$reason
    if (is.null(motivo)) {
      motivo <- httr2::resp_status_desc(resp)
    }
    stop(sprintf(
      "O Open-Meteo recusou a requisi\u00e7\u00e3o (HTTP %d): %s",
      status, motivo
    ), call. = FALSE)
  }

  httr2::resp_body_json(resp, simplifyVector = TRUE)
}

#' Requisitar séries diárias e horárias ao Open-Meteo
#'
#' Serve tanto o arquivo histórico (datas) quanto a previsão (dias à frente).
#'
#' @param latitude,longitude Coordenadas do ponto (sede do município).
#' @param start_date,end_date Datas (`Date`), no modo arquivo.
#' @param daily,hourly Vetores com os parâmetros diários e horários.
#' @param model Modelo (`"era5"` no arquivo; `"best_match"` na previsão).
#' @param timezone Fuso usado para fechar o dia (`"UTC"` ou nome IANA).
#' @param cell_selection Como escolher a célula da grade (`"land"`, `"sea"` ou
#'   `"nearest"`).
#' @param forecast_days Se informado, consulta a previsão com esse horizonte.
#' @param past_days Dias recentes incluídos antes do horizonte de previsão.
#' @param base URL base da API (`openmeteo_base()` ou
#'   `openmeteo_previsao_base()`).
#' @param max_tries Tentativas em caso de falha temporária.
#'
#' @return Lista com o JSON já simplificado.
#' @noRd
openmeteo_request <- function(latitude, longitude, start_date = NULL,
                              end_date = NULL,
                              daily = NULL, hourly = NULL,
                              model = "era5", timezone = "UTC",
                              cell_selection = "land",
                              forecast_days = NULL, past_days = NULL,
                              base = openmeteo_base(), max_tries = 3) {
  params <- list(
    latitude = sprintf("%.4f", latitude),
    longitude = sprintf("%.4f", longitude),
    timezone = timezone,
    models = model,
    cell_selection = cell_selection,
    wind_speed_unit = "ms",
    temperature_unit = "celsius",
    precipitation_unit = "mm"
  )

  if (is.null(forecast_days)) {
    params$start_date <- format(start_date, "%Y-%m-%d")
    params$end_date <- format(end_date, "%Y-%m-%d")
  } else {
    params$forecast_days <- as.character(as.integer(forecast_days))
    if (!is.null(past_days)) {
      params$past_days <- as.character(as.integer(past_days))
    }
  }

  if (length(daily)) {
    params$daily <- paste(unique(daily), collapse = ",")
  }
  if (length(hourly)) {
    params$hourly <- paste(unique(hourly), collapse = ",")
  }

  openmeteo_perform(base, params, latitude, longitude, max_tries)
}


#' Converter um campo do JSON em vetor numérico
#'
#' @param x Campo do JSON (vetor ou lista, possivelmente ausente).
#' @param n Número de elementos esperado.
#'
#' @return Vetor numérico de comprimento `n`, com `NA` onde faltar dado.
#' @noRd
openmeteo_vetor <- function(x, n) {
  if (is.null(x)) {
    return(rep(NA_real_, n))
  }
  x <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE)))
  if (length(x) != n) {
    return(rep(NA_real_, n))
  }
  x
}

#' Agregar valores horários por dia
#'
#' @param valores Vetor numérico com um valor por hora.
#' @param dias Vetor de datas (`"AAAA-MM-DD"`) com um elemento por hora.
#' @param agregacao `"sum"` ou `"mean"`.
#'
#' @return Vetor nomeado pelas datas.
#' @noRd
openmeteo_agregar_horario <- function(valores, dias, agregacao) {
  datas <- unique(dias)

  if (all(is.na(valores))) {
    return(stats::setNames(rep(NA_real_, length(datas)), datas))
  }

  resumo <- tapply(valores, dias, function(v) {
    if (all(is.na(v))) {
      return(NA_real_)
    }
    do.call(agregacao, list(v, na.rm = TRUE))
  })

  # tapply devolve um arranjo de uma dimensao; devolvemos vetor com nomes
  stats::setNames(as.numeric(resumo), names(resumo))
}

#' Montar o data frame diário a partir do JSON
#'
#' @param json Lista devolvida por [openmeteo_request()].
#' @param dic Subconjunto de `openmeteo_variaveis` com as variáveis pedidas.
#' @param datas Vetor de datas do período.
#'
#' @return Data frame com `date` e uma coluna por variável.
#' @noRd
openmeteo_parse <- function(json, dic, datas) {
  n <- length(datas)
  out <- data.frame(date = as.Date(datas), stringsAsFactors = FALSE)

  diarios <- dic[dic$tipo == "diario", , drop = FALSE]
  for (i in seq_len(nrow(diarios))) {
    valores <- openmeteo_vetor(json$daily[[diarios$parametro[i]]], n)
    out[[diarios$variavel[i]]] <- valores * diarios$fator[i]
  }

  horarios <- dic[dic$tipo == "horario", , drop = FALSE]
  if (nrow(horarios)) {
    tempo <- json$hourly$time
    if (is.null(tempo)) {
      stop("O Open-Meteo n\u00e3o devolveu a s\u00e9rie hor\u00e1ria necess\u00e1ria.",
           call. = FALSE)
    }

    dias <- substr(tempo, 1, 10)
    for (i in seq_len(nrow(horarios))) {
      valores <- openmeteo_vetor(json$hourly[[horarios$parametro[i]]],
                                 length(tempo))
      agregado <- openmeteo_agregar_horario(valores, dias,
                                            horarios$agregacao[i])
      out[[horarios$variavel[i]]] <- as.numeric(agregado[as.character(datas)]) *
        horarios$fator[i]
    }
  }

  out
}

#' Resolver municípios e acrescentar as coordenadas da sede
#'
#' @param geocode,municipio,uf Municípios informados pelo usuário.
#' @param quiet Se `TRUE`, suprime mensagens.
#'
#' @return Data frame com `geocodigo`, `municipio`, `uf`, `latitude` e
#'   `longitude`.
#' @noRd
resolver_pontos <- function(geocode = NULL, municipio = NULL, uf = NULL,
                            quiet = FALSE) {
  munis <- resolve_municipios(geocode, municipio, uf, quiet = quiet)

  pos <- match(munis$geocodigo, municipios$geocodigo)
  munis$latitude <- municipios$latitude[pos]
  munis$longitude <- municipios$longitude[pos]

  sem_coord <- is.na(munis$latitude) | is.na(munis$longitude)
  if (all(sem_coord)) {
    stop("Nenhum municipio informado tem coordenadas na base do pacote.",
         call. = FALSE)
  }
  if (any(sem_coord)) {
    warning(sprintf(
      "Sem coordenadas para %s; esses municipios serao ignorados.",
      paste(munis$municipio[sem_coord], collapse = ", ")
    ), call. = FALSE)
    munis <- munis[!sem_coord, , drop = FALSE]
  }

  munis
}

#' Baixar radiação, vento, solo e outras variáveis por município
#'
#' Baixa séries diárias das variáveis que o Mosqlimate não publica — radiação
#' solar, vento, evapotranspiração, umidade e temperatura do solo, sensação
#' térmica, nuvens, VPD e insolação — para um ou mais municípios brasileiros,
#' usando o Open-Meteo como intermediário da reanálise ERA5/ERA5-Land do
#' Copernicus.
#'
#' @param start_date Data inicial (`"AAAA-MM-DD"`, `"DD/MM/AAAA"` ou `Date`).
#' @param end_date Data final (mesmos formatos de `start_date`).
#' @param geocode Opcional. Código IBGE do município (7 dígitos), escalar ou
#'   vetor.
#' @param municipio Opcional. Nome do município (escalar ou vetor), com ou sem
#'   acento.
#' @param uf Opcional. Sigla da UF. Combinada com `municipio`, desfaz
#'   ambiguidade; sozinha, baixa todos os municípios do estado.
#' @param variables Variáveis desejadas (nomes de
#'   [climate_extra_variables()], grupos como `"radiacao"`, `"vento"`,
#'   `"solo"` ou `"todos"`). O padrão `"todos"` baixa o catálogo inteiro.
#' @param model Modelo de reanálise: `"era5"` (padrão, 0,25°, cobre todas as
#'   variáveis), `"era5_land"` (0,1°), `"era5_seamless"` ou `"best_match"`.
#' @param timezone Fuso horário que define o fechamento do dia (`"UTC"` por
#'   padrão, ou um nome IANA como `"America/Sao_Paulo"`).
#' @param cell_selection Como escolher a célula da grade em relação ao ponto:
#'   `"land"` (padrão, prefere células em terra), `"sea"` ou `"nearest"`.
#' @param complete Se `TRUE`, preenche com `NA` os dias sem registro.
#' @param quiet Se `TRUE`, suprime as mensagens de progresso.
#'
#' @return Data frame de classe `climateR_climate` com `date`, `geocodigo`,
#'   `municipio`, `uf`, `epiweek` e as variáveis selecionadas. Os atributos
#'   guardam a fonte, o modelo, o fuso, a célula usada e o instante do
#'   download.
#'
#' @details
#' O Open-Meteo entrega o ERA5 e o ERA5-Land como séries por ponto, sem
#' exigir cadastro, já agregadas por dia para a maior parte das variáveis. As
#' variáveis que só existem de hora em hora — radiação direta, difusa e normal
#' direta, VPD médio, vento a 100 m e as camadas de solo de 100 a 255 cm — são
#' somadas ou mediadas dentro do pacote, respeitando o fuso de `timezone`.
#'
#' As coordenadas usadas são as da sede municipal, obtidas da base do IBGE
#' que acompanha o pacote. Como a grade tem cerca de 25 km (ERA5) ou 9 km
#' (ERA5-Land), o valor representa a célula mais próxima e não a média sobre o
#' território do município, como faz o Mosqlimate.
#'
#' A versão do ERA5-Land servida pelo Open-Meteo não traz radiação solar nem
#' ET₀; para essas variáveis use `model = "era5"` (padrão) ou
#' `"era5_seamless"`. Os dados seguem a licença CC BY 4.0 do Open-Meteo e
#' devem ser citados como Open-Meteo.com e Copernicus/ERA5.
#'
#' @seealso [climate_extra_variables()], [get_climate()], [search_municipio()]
#'
#' @examples
#' \dontrun{
#' # Radiação, vento e umidade do solo em Campinas
#' extra <- get_climate_extra(
#'   start_date = "2023-01-01",
#'   end_date   = "2023-12-31",
#'   municipio  = "Campinas",
#'   variables  = c("radiacao", "vento", "solo_umidade")
#' )
#' extra
#'
#' # Só radiação, para dois municípios
#' get_climate_extra("2023-01-01", "2023-01-31",
#'                   geocode = c(3304557, 3550308),
#'                   variables = "radiacao")
#' }
#'
#' @export
get_climate_extra <- function(start_date, end_date,
                              geocode = NULL, municipio = NULL, uf = NULL,
                              variables = "todos",
                              model = c("era5", "era5_land", "era5_seamless",
                                        "best_match"),
                              timezone = "UTC",
                              cell_selection = c("land", "sea", "nearest"),
                              complete = FALSE, quiet = FALSE) {

  start_date <- parse_date_arg(start_date, "start_date")
  end_date <- parse_date_arg(end_date, "end_date")

  if (start_date > end_date) {
    stop(sprintf(
      "`start_date` (%s) deve ser anterior ou igual a `end_date` (%s).",
      format(start_date), format(end_date)
    ), call. = FALSE)
  }

  if (end_date > Sys.Date()) {
    warning(sprintf(
      "`end_date` (%s) esta no futuro; os dias ainda sem dados nao serao retornados.",
      format(end_date)
    ), call. = FALSE)
  }

  model <- match.arg(model)
  cell_selection <- match.arg(cell_selection)

  timezone <- as.character(timezone)[1]
  if (is.na(timezone) || !nzchar(timezone)) {
    stop("`timezone` deve ser um fuso valido, como \"UTC\" ou \"America/Sao_Paulo\".",
         call. = FALSE)
  }

  variaveis <- resolve_extra_variables(variables)
  dic <- openmeteo_variaveis[openmeteo_variaveis$variavel %in% variaveis, ,
                             drop = FALSE]

  if (model == "era5_land" && any(dic$grupo %in% c("radiacao", "evapotranspiracao"))) {
    warning(
      "O ERA5-Land do Open-Meteo nao fornece radiacao solar nem ET0; essas colunas virarao NA. Use model = \"era5\" ou \"era5_seamless\".",
      call. = FALSE
    )
  }

  munis <- resolver_pontos(geocode, municipio, uf, quiet = quiet)

  datas <- seq(start_date, end_date, by = "day")
  n_munis <- nrow(munis)

  msg_if(quiet, sprintf(
    "Baixando variaveis extras do Open-Meteo - %s: %s a %s, %d municipio(s), %d variavel(is).",
    openmeteo_modelo(model), format(start_date), format(end_date),
    n_munis, length(variaveis)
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
      start_date = start_date,
      end_date = end_date,
      daily = diarios,
      hourly = horarios,
      model = model,
      timezone = timezone,
      cell_selection = cell_selection
    )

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
      "Sem valores para: %s. Confira `model` (o ERA5-Land nao traz radiacao nem ET0) e o periodo.",
      paste(vazias, collapse = ", ")
    ), call. = FALSE)
  }

  if (isTRUE(complete)) {
    completos <- lapply(unique(dados$geocodigo), function(geo) {
      sub <- dados[dados$geocodigo == geo, , drop = FALSE]
      grade <- data.frame(date = datas)
      out <- merge(grade, sub, by = "date", all.x = TRUE, sort = TRUE)
      out$geocodigo <- geo
      out$municipio <- munis$municipio[match(geo, munis$geocodigo)]
      out$uf <- munis$uf[match(geo, munis$geocodigo)]
      out$epiweek <- date_to_epiweek(out$date)
      out
    })
    dados <- rbind_dfs(completos)
    dados <- dados[, colunas, drop = FALSE]
    dados <- dados[order(dados$geocodigo, dados$date), , drop = FALSE]
    rownames(dados) <- NULL
  }

  n_ausentes <- sum(!stats::complete.cases(dados[, variaveis, drop = FALSE]))

  grade <- rbind_dfs(grades)
  rownames(grade) <- NULL

  attr(dados, "start_date") <- start_date
  attr(dados, "end_date") <- end_date
  attr(dados, "municipios") <- munis[munis$geocodigo %in% unique(dados$geocodigo), ,
                                     drop = FALSE]
  attr(dados, "variaveis") <- variaveis
  attr(dados, "fonte") <- sprintf("Open-Meteo / %s", openmeteo_modelo(model))
  attr(dados, "modelo") <- model
  attr(dados, "timezone") <- timezone
  attr(dados, "cell_selection") <- cell_selection
  attr(dados, "grade") <- grade
  attr(dados, "retrieved_at") <- Sys.time()
  attr(dados, "n_missing") <- as.integer(n_ausentes)

  class(dados) <- c("climateR_climate", "data.frame")
  dados
}

#' Baixar variáveis extras (alias em inglês)
#'
#' Atalho para [get_climate_extra()].
#'
#' @param ... Argumentos repassados a [get_climate_extra()].
#'
#' @return Data frame de classe `climateR_climate`.
#'
#' @seealso [get_climate_extra()]
#'
#' @examples
#' \dontrun{
#' download_climate_extra("2023-01-01", "2023-01-31", uf = "RJ",
#'                        variables = "radiacao")
#' }
#'
#' @export
download_climate_extra <- function(...) {
  get_climate_extra(...)
}
