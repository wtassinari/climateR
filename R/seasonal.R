# Previsão sazonal mensal do C3S (CDS via ecmwfr) --------------------------

#' Dicionário das variáveis da previsão sazonal
#'
#' Lista as variáveis mensais que podem ser baixadas com
#' [get_forecast_seasonal()], com grupo, unidade e descrição.
#'
#' @return Data frame com as colunas `variavel`, `grupo`, `unidade` e
#'   `descricao`.
#'
#' @seealso [get_forecast_seasonal()]
#'
#' @examples
#' seasonal_variables()
#'
#' @export
seasonal_variables <- function() {
  data.frame(
    variavel = c("temp_med", "precip_tot"),
    grupo = c("temperatura", "chuva"),
    unidade = c("\u00b0C", "mm"),
    descricao = c(
      "Temperatura m\u00e9dia mensal prevista a 2 m",
      "Precipita\u00e7\u00e3o total mensal prevista"
    ),
    stringsAsFactors = FALSE
  )
}

#' Nome legível dos modelos da API sazonal do Open-Meteo
#'
#' @param model Identificador do modelo na API sazonal.
#'
#' @return Texto com o nome do modelo.
#' @noRd
openmeteo_modelo_sazonal <- function(model = "ecmwf_seas5") {
  model <- as.character(model)[1]

  rotulos <- c(
    ecmwf_seas5 = "SEAS5 (ECMWF)",
    ecmwf_ec46 = "EC46 (ECMWF, 46 dias)",
    ncep_cfsv2 = "CFSv2 (NOAA)",
    eccc_gem = "GEM-NEMO (ECCC)"
  )

  if (model %in% names(rotulos)) unname(rotulos[model]) else model
}

#' Consultar a previsão sazonal mensal no Open-Meteo
#'
#' Pede as variáveis mensais do SEAS5 (temperatura média, chuva total e as
#' anomalias em relação à climatologia do modelo) em UTC, para que os rótulos
#' de tempo sejam o primeiro dia de cada mês.
#'
#' @param latitude,longitude Coordenadas da sede do município.
#' @param meses Horizonte em meses (1 a 7).
#' @param model Modelo da API sazonal.
#' @param max_tries Tentativas em caso de falha temporária.
#'
#' @return Lista com o JSON já simplificado.
#' @noRd
openmeteo_seasonal_json <- function(latitude, longitude, meses,
                                    model = "ecmwf_seas5", max_tries = 3) {
  params <- list(
    latitude = sprintf("%.4f", latitude),
    longitude = sprintf("%.4f", longitude),
    monthly = paste(c("temperature_2m_mean", "precipitation_mean",
                      "temperature_2m_anomaly", "precipitation_anomaly"),
                    collapse = ","),
    forecast_days = as.character(min(210L, as.integer(meses) * 31L + 1L)),
    models = model,
    temperature_unit = "celsius",
    precipitation_unit = "mm",
    timezone = "UTC"
  )

  openmeteo_perform(openmeteo_sazonal_base(), params, latitude, longitude,
                    max_tries)
}

#' Converter o JSON sazonal do Open-Meteo em tabela mensal
#'
#' @param json Lista devolvida por [openmeteo_seasonal_json()].
#' @param meses Horizonte em meses.
#' @param variaveis Variáveis pedidas (`"temp_med"`, `"precip_tot"`).
#'
#' @return Data frame com `date` e as variáveis (mais as anomalias do modelo).
#' @noRd
openmeteo_seasonal_parse <- function(json, meses,
                                     variaveis = c("temp_med",
                                                   "precip_tot")) {
  mensal <- json$monthly

  if (is.null(mensal) || !length(mensal$time)) {
    stop("O Open-Meteo nao devolveu previsao mensal; confira `model` e o horizonte.",
         call. = FALSE)
  }

  datas <- as.Date(format(as.Date(mensal$time), "%Y-%m-01"))
  manter <- !duplicated(datas)
  datas <- datas[manter]

  if (length(datas) < meses) {
    stop(sprintf(
      "O Open-Meteo devolveu %d mes(es) e foram pedidos %d; reduza `meses`.",
      length(datas), meses
    ), call. = FALSE)
  }

  pega <- function(nome) {
    v <- mensal[[nome]]
    if (is.null(v)) {
      v <- rep(NA_real_, length(mensal$time))
    }
    as.numeric(v)[manter][seq_len(meses)]
  }

  out <- data.frame(date = datas[seq_len(meses)], stringsAsFactors = FALSE)

  if ("temp_med" %in% variaveis) {
    out$temp_med <- pega("temperature_2m_mean")
    out$temp_anom_modelo <- pega("temperature_2m_anomaly")
  }
  if ("precip_tot" %in% variaveis) {
    out$precip_tot <- pega("precipitation_mean")
    out$precip_anom_modelo <- pega("precipitation_anomaly")
  }

  out
}

#' Montar a requisição do C3S para a previsão sazonal mensal
#'
#' @param latitude,longitude Coordenadas da sede do município.
#' @param ano,mes Mês de emissão (referência) da previsão.
#' @param meses Horizonte em meses (1 a 7).
#' @param variaveis Vetor com `"temp_med"` e/ou `"precip_tot"`.
#' @param membros Se `TRUE`, pede os 51 membros do conjunto em vez da média.
#' @param area Lado da caixa, em graus, centrada no município.
#' @param arquivo Nome do arquivo NetCDF de saída.
#' @param sistema Sistema do ECMWF no CDS (`"51"`, operacional, por padrão;
#'   `"5"` é o reanálise/hindcast até 2022).
#'
#' @return Lista pronta para [ecmwfr::wf_request()].
#' @noRd
seasonal_request <- function(latitude, longitude, ano, mes, meses,
                             variaveis, membros = FALSE, area = 1,
                             arquivo = "seasonal.nc", sistema = "51") {
  var_api <- c(
    temp_med = "2m_temperature",
    precip_tot = "total_precipitation"
  )[variaveis]

  metade <- area / 2
  norte <- min(90, latitude + metade)
  sul <- max(-90, latitude - metade)
  oeste <- max(-180, longitude - metade)
  leste <- min(180, longitude + metade)

  list(
    dataset_short_name = "seasonal-monthly-single-levels",
    product_type = if (isTRUE(membros)) "monthly_mean" else "ensemble_mean",
    originating_centre = "ecmwf",
    system = as.character(sistema),
    variable = unname(var_api),
    year = sprintf("%04d", ano),
    month = sprintf("%02d", mes),
    leadtime_month = sprintf("%d", seq_len(meses)),
    area = c(norte, oeste, sul, leste),
    data_format = "netcdf",
    download_format = "unarchived",
    target = arquivo
  )
}

#' Descobrir a variável de um produto no arquivo NetCDF
#'
#' @param nomes Nomes das variáveis no arquivo.
#' @param tipo `"temperatura"` ou `"precipitacao"`.
#'
#' @return Nome da variável encontrada ou `NA`.
#' @noRd
seasonal_variavel_nc <- function(nomes, tipo) {
  padroes <- switch(
    tipo,
    temperatura = c("^t2m$", "^2t$", "temp", "^tas$"),
    precipitacao = c("^tp$", "precip", "^pr$")
  )

  for (p in padroes) {
    achado <- grep(p, nomes, ignore.case = TRUE, value = TRUE)
    if (length(achado)) {
      return(achado[1])
    }
  }

  NA_character_
}

#' Converter precipitação para milímetros no mês
#'
#' @param valor Valor numérico na unidade do arquivo.
#' @param unidade Texto da unidade (`"m s**-1"`, `"m day**-1"`, `"m"`, ...).
#' @param dias Número de dias do mês.
#'
#' @return Valor em milímetros.
#' @noRd
seasonal_tp_mm <- function(valor, unidade, dias) {
  unidade <- tolower(gsub("\\s+", "", unidade %||% ""))

  if (grepl("kg.?m|mm", unidade)) {
    return(valor)
  }
  if (grepl("s-1|s\\*\\*-1|s\\^-1|/s$", unidade)) {
    return(valor * 86400 * dias * 1000)
  }
  if (grepl("day\\*\\*-1|day-1|d-1|/day", unidade)) {
    return(valor * dias * 1000)
  }
  if (grepl("^m$|metre|meter", unidade)) {
    return(valor * 1000)
  }

  warning(sprintf(
    "Unidade de precipitacao desconhecida (\"%s\"); os valores foram mantidos como vieram.",
    unidade
  ), call. = FALSE)
  valor
}

#' Converter temperatura para graus Celsius
#'
#' @param valor Valor numérico na unidade do arquivo.
#' @param unidade Texto da unidade (`"K"`, `"degC"`, ...).
#'
#' @return Valor em graus Celsius.
#' @noRd
seasonal_t2m_c <- function(valor, unidade) {
  unidade <- tolower(unidade %||% "")
  if (grepl("k$|kelvin", unidade)) {
    return(valor - 273.15)
  }
  valor
}

#' Datas dos meses previstos a partir do eixo de tempo do NetCDF
#'
#' O CDS grava os meses previstos no eixo `time` (dias desde 1993-01-01). Se o
#' eixo existir e for coerente com o horizonte pedido, as datas vêm dele; caso
#' contrário, a sequência é montada a partir do mês de emissão.
#'
#' @param nc Objeto aberto por [ncdf4::nc_open()].
#' @param ano,mes Mês de emissão da previsão.
#' @param meses Horizonte em meses.
#'
#' @return Vetor de `Date` com o primeiro dia de cada mês.
#' @noRd
seasonal_datas_nc <- function(nc, ano, mes, meses) {
  inicio <- as.Date(sprintf("%04d-%02d-01", ano, mes))
  padrao <- seq(inicio, by = "month", length.out = meses)

  # o CDS grava o horizonte em `forecastMonth` (meses desde a emissão,
  # começando em 1 = mês de emissão)
  fm <- seasonal_leadtime(nc)
  if (!is.null(fm) && length(fm) == meses && all(fm >= 1)) {
    pool <- seq(inicio, by = "month", length.out = max(fm))
    if (all(fm <= length(pool))) {
      return(pool[as.integer(fm)])
    }
  }

  # alguns produtos trazem o eixo `time` com as datas dos meses
  if (!"time" %in% names(nc$dim)) {
    return(padrao)
  }

  eixo <- nc$dim[["time"]]
  if (!eixo$len %in% c(meses, meses * 51L)) {
    return(padrao)
  }

  origem <- sub("^\\s*days?\\s+since\\s+", "", eixo$units %||% "")
  origem <- sub("\\s+.*$", "", origem)
  if (!nzchar(origem) || is.na(origem)) {
    return(padrao)
  }

  datas <- tryCatch(
    as.Date(ncdf4::ncvar_get(nc, "time"), origin = as.Date(origem)),
    error = function(e) NULL
  )
  if (is.null(datas) || anyNA(datas)) {
    return(padrao)
  }

  datas <- sort(unique(as.Date(format(datas, "%Y-%m-01"))))
  if (length(datas) != meses) {
    return(padrao)
  }

  datas
}

#' Horizonte de meses declarado no arquivo do CDS
#'
#' @param nc Objeto aberto por [ncdf4::nc_open()].
#'
#' @return Vetor com os valores de `forecastMonth`, ou `NULL` se a dimensão não
#'   existir.
#' @noRd
seasonal_leadtime <- function(nc) {
  if (!"forecastMonth" %in% names(nc$dim)) {
    return(NULL)
  }
  as.numeric(ncdf4::ncvar_get(nc, "forecastMonth"))
}

#' Ler o NetCDF da previsão sazonal no ponto do município
#'
#' @param arquivo Caminho do arquivo NetCDF baixado do CDS.
#' @param latitude,longitude Coordenadas da sede do município.
#' @param ano,mes Mês de emissão da previsão.
#' @param meses Horizonte em meses.
#' @param membros Se `TRUE`, o arquivo traz os membros do conjunto.
#' @param variaveis Variáveis pedidas (`"temp_med"`, `"precip_tot"`).
#'
#' @return Data frame mensal com `date` e as variáveis.
#' @noRd
ler_seasonal_nc <- function(arquivo, latitude, longitude, ano, mes, meses,
                            membros = FALSE, variaveis = c("temp_med",
                                                           "precip_tot")) {
  if (!requireNamespace("ncdf4", quietly = TRUE)) {
    stop(
      "O pacote 'ncdf4' e necessario para ler o arquivo do CDS. Instale com install.packages(\"ncdf4\").",
      call. = FALSE
    )
  }

  nc <- ncdf4::nc_open(arquivo)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  dims <- names(nc$dim)
  lat_nome <- intersect(c("latitude", "lat"), dims)[1]
  lon_nome <- intersect(c("longitude", "lon"), dims)[1]

  if (is.na(lat_nome) || is.na(lon_nome)) {
    stop("Arquivo sem dimensoes de latitude e longitude reconheciveis.",
         call. = FALSE)
  }

  lat_v <- ncdf4::ncvar_get(nc, lat_nome)
  lon_v <- ncdf4::ncvar_get(nc, lon_nome)

  lat_idx <- which.min(abs(lat_v - latitude))
  lon_idx <- which.min(abs(lon_v - longitude))

  datas <- seasonal_datas_nc(nc, ano, mes, meses)

  out <- data.frame(date = datas, stringsAsFactors = FALSE)

  extrair <- function(nome_var) {
    if (!nome_var %in% names(nc$var)) {
      stop(sprintf("Variavel \"%s\" nao encontrada no arquivo do CDS.", nome_var),
           call. = FALSE)
    }
    var <- nc$var[[nome_var]]
    nomes <- vapply(var$dim, function(d) d$name, "")
    lens <- vapply(var$dim, function(d) d$len, numeric(1))

    starts <- rep(1, length(nomes))
    counts <- lens
    starts[nomes == lat_nome] <- lat_idx
    counts[nomes == lat_nome] <- 1
    starts[nomes == lon_nome] <- lon_idx
    counts[nomes == lon_nome] <- 1

    valores <- ncdf4::ncvar_get(nc, nome_var, start = starts, count = counts,
                                collapse_degen = FALSE)
    valores <- drop(valores)

    # dimensões que sobram depois de lat/lon, sem as degeneradas (len 1)
    resto <- !(nomes %in% c(lat_nome, lon_nome)) & lens > 1
    dims_resto <- lens[resto]
    nomes_resto <- nomes[resto]

    if (length(dims_resto) < 2L) {
      return(list(media = as.numeric(valores), p10 = NULL, p90 = NULL))
    }

    if (length(dims_resto) > 2L) {
      stop("Arquivo do CDS com dimensoes inesperadas para o ponto do municipio.",
           call. = FALSE)
    }

    matriz <- array(valores, dim = dims_resto)
    tempo <- which(nomes_resto %in% c("forecastMonth", "forecast_month",
                                      "leadtime", "lead_time", "month"))[1]
    if (is.na(tempo)) {
      tempo <- which(dims_resto == meses)[1]
    }
    if (is.na(tempo)) {
      tempo <- which(dims_resto %% meses == 0)[1]
    }
    if (is.na(tempo)) {
      stop("Nao foi possivel identificar a dimensao de tempo no arquivo do CDS.",
           call. = FALSE)
    }

    media <- apply(matriz, tempo, mean, na.rm = TRUE)
    p10 <- apply(matriz, tempo, stats::quantile, probs = 0.1, na.rm = TRUE)
    p90 <- apply(matriz, tempo, stats::quantile, probs = 0.9, na.rm = TRUE)

    list(media = as.numeric(media), p10 = as.numeric(p10),
         p90 = as.numeric(p90))
  }

  dias <- lubridate_dias(datas)

  if ("temp_med" %in% variaveis) {
    nome <- seasonal_variavel_nc(names(nc$var), "temperatura")
    if (is.na(nome)) {
      stop("Arquivo sem variavel de temperatura reconhecivel.", call. = FALSE)
    }
    unidade <- ncdf4::ncatt_get(nc, nome, "units")$value
    val <- extrair(nome)
    out$temp_med <- seasonal_t2m_c(val$media, unidade)
    if (membros && !is.null(val$p10)) {
      out$temp_p10 <- seasonal_t2m_c(val$p10, unidade)
      out$temp_p90 <- seasonal_t2m_c(val$p90, unidade)
    }
  }

  if ("precip_tot" %in% variaveis) {
    nome <- seasonal_variavel_nc(names(nc$var), "precipitacao")
    if (is.na(nome)) {
      stop("Arquivo sem variavel de precipitacao reconhecivel.", call. = FALSE)
    }
    unidade <- ncdf4::ncatt_get(nc, nome, "units")$value
    val <- extrair(nome)
    out$precip_tot <- seasonal_tp_mm(val$media, unidade, dias)
    if (membros && !is.null(val$p10)) {
      out$precip_p10 <- seasonal_tp_mm(val$p10, unidade, dias)
      out$precip_p90 <- seasonal_tp_mm(val$p90, unidade, dias)
    }
  }

  out
}

#' Número de dias de cada mês
#'
#' @param datas Vetor de datas (primeiro dia de cada mês).
#'
#' @return Vetor de inteiros com o número de dias do mês.
#' @noRd
lubridate_dias <- function(datas) {
  inicio <- as.Date(format(datas, "%Y-%m-01"))
  proximo <- seq(inicio[1], by = "month", length.out = length(datas) + 1L)
  as.integer(diff(proximo))
}

#' Baixar a previsão sazonal mensal (SEAS5)
#'
#' Baixa a previsão sazonal mensal do sistema SEAS5 do ECMWF para um município
#' brasileiro, devolvendo temperatura média e precipitação total por mês. Por
#' padrão a fonte é a API sazonal do Open-Meteo, que não exige cadastro nem
#' chave; com `fonte = "cds"` os dados vêm do Climate Data Store (CDS) do
#' Copernicus, pelo pacote `ecmwfr`.
#'
#' @param geocode Opcional. Código IBGE do município.
#' @param municipio Opcional. Nome do município.
#' @param uf Opcional. Sigla da UF, para desfazer ambiguidade.
#' @param meses Horizonte em meses (1 a 7 na API do Open-Meteo; 1 a 6 no CDS).
#' @param ano,mes Mês de emissão da previsão, só para `fonte = "cds"`. Se
#'   `NULL`, usa o mês corrente. A API do Open-Meteo serve sempre a emissão
#'   corrente.
#' @param variaveis Variáveis desejadas: `"temp_med"`, `"precip_tot"` ou ambas.
#' @param membros Só para `fonte = "cds"`: se `TRUE`, baixa os 51 membros e
#'   devolve também os percentis 10 e 90. A API do Open-Meteo entrega a média
#'   do conjunto.
#' @param area Lado da caixa, em graus, centrada no município, só para
#'   `fonte = "cds"` (padrão 1).
#' @param sistema Sistema do ECMWF no CDS: `"51"` (operacional, padrão) ou
#'   `"5"` (hindcast até 2022).
#' @param fonte De onde baixar: `"open-meteo"` (padrão, sem chave) ou `"cds"`.
#' @param model Modelo da API sazonal do Open-Meteo (`"ecmwf_seas5"` por
#'   padrão).
#' @param pasta Pasta onde o NetCDF será gravado, só para `fonte = "cds"`
#'   (padrão: diretório temporário).
#' @param arquivo Nome do arquivo NetCDF, só para `fonte = "cds"`.
#' @param verbose Se `TRUE`, mostra o progresso.
#'
#' @return Data frame de classe `climateR_climate` com uma linha por mês
#'   (`date`, `geocodigo`, `municipio`, `uf`, `epiweek`, `temp_med`,
#'   `precip_tot`). Na fonte Open-Meteo vêm também `temp_anom_modelo` e
#'   `precip_anom_modelo`, as anomalias calculadas pelo ECMWF em relação à
#'   climatologia do próprio modelo; na fonte CDS, com `membros = TRUE`,
#'   vêm `temp_p10`, `temp_p90`, `precip_p10` e `precip_p90`.
#'
#' @details
#' As duas fontes servem o mesmo sistema, o SEAS5 do ECMWF, com 51 membros e
#' horizonte de 7 meses, mas por caminhos diferentes. O Open-Meteo
#' redistribui as estatísticas mensais oficiais do SEAS5 (média do conjunto e
#' anomalia em relação à climatologia do modelo) e não pede nada além da
#' conexão; é a via padrão. O CDS exige conta, aceite da licença da previsão
#' sazonal e token guardado com `ecmwfr::wf_set_key(key = "seu_token")`, mas
#' devolve os membros individuais.
#'
#' A primeira linha é sempre o mês de emissão (o mês corrente, no caso do
#' Open-Meteo). Como o SEAS5 é um conjunto e a célula cobre uma área grande
#' (1 grau no CDS; cerca de 36 km no Open-Meteo, sem correção de viés), o
#' valor deve ser lido como tendência regional, não como previsão pontual do
#' município. O `ecmwfr` reconhece o serviço pelo nome do conjunto de dados
#' (`seasonal-monthly-single-levels`).
#'
#' @seealso [compare_forecasts()], [get_forecast()], [seasonal_variables()]
#'
#' @examples
#' \dontrun{
#' # Sem cadastro: média do conjunto SEAS5 nos próximos 6 meses
#' sazonal <- get_forecast_seasonal(municipio = "Rio de Janeiro", meses = 6)
#' sazonal
#'
#' # Direto do CDS, com os 51 membros (exige ecmwfr e token)
#' ecmwfr::wf_set_key(key = "seu_token_do_cds")
#' get_forecast_seasonal(geocode = 3304557, meses = 6, membros = TRUE,
#'                       fonte = "cds")
#' }
#'
#' @export
get_forecast_seasonal <- function(geocode = NULL, municipio = NULL, uf = NULL,
                                  meses = 6L,
                                  ano = NULL, mes = NULL,
                                  variaveis = c("temp_med", "precip_tot"),
                                  membros = FALSE,
                                  area = 1,
                                  sistema = "51",
                                  fonte = c("open-meteo", "cds"),
                                  model = "ecmwf_seas5",
                                  pasta = tempdir(),
                                  arquivo = "seasonal.nc",
                                  verbose = TRUE) {

  fonte <- match.arg(fonte)

  meses <- as.integer(meses)
  if (length(meses) != 1L || is.na(meses) || meses < 1L || meses > 7L) {
    stop("`meses` deve ser um inteiro entre 1 e 7.", call. = FALSE)
  }

  variaveis <- unique(as.character(variaveis))
  invalidas <- setdiff(variaveis, seasonal_variables()$variavel)
  if (length(invalidas)) {
    stop(sprintf(
      "Variavel \"%s\" desconhecida. Use %s.",
      invalidas[1], paste(seasonal_variables()$variavel, collapse = " ou ")
    ), call. = FALSE)
  }

  munis <- resolver_pontos(geocode, municipio, uf, quiet = !verbose)
  if (nrow(munis) > 1L) {
    stop("`get_forecast_seasonal()` baixa um municipio por vez; informe um `geocode` ou um `municipio`.",
         call. = FALSE)
  }

  lat <- munis$latitude[1]
  lon <- munis$longitude[1]

  if (identical(fonte, "open-meteo")) {
    if (isTRUE(membros)) {
      warning("`membros = TRUE` so vale para fonte = \"cds\"; a API do Open-Meteo devolve a media do conjunto.",
              call. = FALSE)
    }
    if (!is.null(ano) || !is.null(mes)) {
      warning("A API sazonal do Open-Meteo serve sempre a emissao corrente; `ano` e `mes` foram ignorados.",
              call. = FALSE)
    }
    if (!isTRUE(all.equal(as.numeric(area)[1], 1))) {
      warning("`area` so vale para fonte = \"cds\"; o Open-Meteo usa a celula mais proxima.",
              call. = FALSE)
    }
    return(seasonal_openmeteo(munis, lat, lon, meses, variaveis, model,
                              verbose))
  }

  seasonal_cds(munis, lat, lon, meses, ano, mes, variaveis, membros, area,
               sistema, pasta, arquivo, verbose)
}

#' Previsão sazonal pela API do Open-Meteo (sem chave)
#'
#' @param munis Data frame de uma linha com o município resolvido.
#' @param lat,lon Coordenadas da sede.
#' @param meses Horizonte em meses.
#' @param variaveis Variáveis pedidas.
#' @param model Modelo da API sazonal.
#' @param verbose Se `TRUE`, mostra o progresso.
#'
#' @return Data frame de classe `climateR_climate`.
#' @noRd
seasonal_openmeteo <- function(munis, lat, lon, meses, variaveis, model,
                               verbose = TRUE) {

  model <- as.character(model)[1]
  if (is.na(model) || !nzchar(model)) {
    stop("`model` deve ser o nome de um modelo da API sazonal, como \"ecmwf_seas5\".",
         call. = FALSE)
  }

  msg_if(verbose, sprintf(
    "Baixando previsao sazonal do Open-Meteo - %s para %s (%s), %d mes(es).",
    openmeteo_modelo_sazonal(model), munis$municipio[1], munis$uf[1], meses
  ))

  json <- openmeteo_seasonal_json(lat, lon, meses, model)
  dados <- openmeteo_seasonal_parse(json, meses, variaveis)

  dados$geocodigo <- as.integer(munis$geocodigo[1])
  dados$municipio <- munis$municipio[1]
  dados$uf <- munis$uf[1]
  dados$epiweek <- date_to_epiweek(dados$date)

  colunas <- c("date", "geocodigo", "municipio", "uf", "epiweek",
               intersect(c(variaveis, "temp_anom_modelo",
                           "precip_anom_modelo"), names(dados)))
  dados <- dados[, colunas, drop = FALSE]

  attr(dados, "start_date") <- min(dados$date)
  attr(dados, "end_date") <- max(dados$date)
  attr(dados, "municipios") <- munis[, c("geocodigo", "municipio", "uf",
                                         "latitude", "longitude"), drop = FALSE]
  attr(dados, "variaveis") <- variaveis
  attr(dados, "fonte") <- sprintf("Open-Meteo / %s",
                                  openmeteo_modelo_sazonal(model))
  attr(dados, "modelo") <- model
  attr(dados, "timezone") <- "UTC"
  attr(dados, "sazonal") <- TRUE
  attr(dados, "horizonte") <- meses
  attr(dados, "emissao") <- min(dados$date)
  attr(dados, "membros") <- FALSE
  attr(dados, "grade") <- data.frame(
    geocodigo = as.integer(munis$geocodigo[1]),
    latitude = as.numeric(json$latitude),
    longitude = as.numeric(json$longitude),
    elevacao = as.numeric(json$elevation),
    stringsAsFactors = FALSE
  )
  attr(dados, "retrieved_at") <- Sys.time()
  attr(dados, "n_missing") <- as.integer(
    sum(!stats::complete.cases(dados[, variaveis, drop = FALSE]))
  )

  class(dados) <- c("climateR_climate", "data.frame")
  dados
}

#' Previsão sazonal pelo CDS, via ecmwfr
#'
#' @inheritParams get_forecast_seasonal
#' @param munis Data frame de uma linha com o município resolvido.
#' @param lat,lon Coordenadas da sede.
#'
#' @return Data frame de classe `climateR_climate`.
#' @noRd
seasonal_cds <- function(munis, lat, lon, meses, ano, mes, variaveis, membros,
                         area, sistema, pasta, arquivo, verbose = TRUE) {

  if (!requireNamespace("ecmwfr", quietly = TRUE)) {
    stop(
      "O pacote 'ecmwfr' e necessario para baixar a previsao sazonal do CDS. Instale com install.packages(\"ecmwfr\"), ou use fonte = \"open-meteo\", que nao precisa de chave.",
      call. = FALSE
    )
  }

  if (meses > 6L) {
    stop("Com fonte = \"cds\", `meses` vai no maximo ate 6; use fonte = \"open-meteo\" para 7 meses.",
         call. = FALSE)
  }

  area <- as.numeric(area)[1]
  if (is.na(area) || area <= 0 || area > 20) {
    stop("`area` deve ser um numero positivo de graus, no maximo 20.",
         call. = FALSE)
  }

  sistema <- as.character(sistema)[1]
  if (is.na(sistema) || !sistema %in% c("51", "5")) {
    stop("`sistema` deve ser \"51\" (operacional) ou \"5\" (hindcast).",
         call. = FALSE)
  }

  hoje <- Sys.Date()
  if (is.null(ano)) ano <- as.integer(format(hoje, "%Y"))
  if (is.null(mes)) mes <- as.integer(format(hoje, "%m"))

  ano <- as.integer(ano)[1]
  mes <- as.integer(mes)[1]
  if (is.na(ano) || ano < 1993 || ano > 2100) {
    stop("`ano` deve ser um ano entre 1993 e 2100.", call. = FALSE)
  }
  if (is.na(mes) || mes < 1L || mes > 12L) {
    stop("`mes` deve ser um inteiro entre 1 e 12.", call. = FALSE)
  }

  tem_chave <- tryCatch(length(ecmwfr::wf_get_key()) > 0,
                        error = function(e) FALSE,
                        warning = function(w) FALSE)
  if (!tem_chave) {
    stop(
      paste0(
        "Nenhum token do CDS configurado. Rode ecmwfr::wf_set_key(key = ",
        "\"seu_token_do_cds\") (UUID do perfil do CDS, depois de aceitar a ",
        "licenca da previsao sazonal), ou use fonte = \"open-meteo\", o ",
        "padrao, que nao precisa de cadastro."
      ),
      call. = FALSE
    )
  }

  msg_if(verbose, sprintf(
    "Baixando previsao sazonal do C3S (SEAS5) para %s (%s), emissao %04d-%02d, %d mes(es).",
    munis$municipio[1], munis$uf[1], ano, mes, meses
  ))

  req <- seasonal_request(lat, lon, ano, mes, meses, variaveis,
                          membros = membros, area = area, arquivo = arquivo,
                          sistema = sistema)

  caminho <- tryCatch(
    ecmwfr::wf_request(request = req, path = pasta, verbose = verbose),
    error = function(e) {
      stop(sprintf(
        "Falha na requisicao ao CDS: %s. Confira a conta, o token (ecmwfr::wf_set_key) e o aceite da licenca. Sem token, use fonte = \"open-meteo\", que nao precisa de cadastro.",
        conditionMessage(e)
      ), call. = FALSE)
    }
  )

  if (!is.character(caminho) || !file.exists(caminho)) {
    stop("O CDS nao devolveu um arquivo NetCDF; a requisicao pode ter ficado na fila.",
         call. = FALSE)
  }

  dados <- ler_seasonal_nc(caminho, lat, lon, ano, mes, meses,
                           membros = membros, variaveis = variaveis)

  dados$geocodigo <- as.integer(munis$geocodigo[1])
  dados$municipio <- munis$municipio[1]
  dados$uf <- munis$uf[1]
  dados$epiweek <- date_to_epiweek(dados$date)

  colunas <- c("date", "geocodigo", "municipio", "uf", "epiweek",
               intersect(c(variaveis, "temp_p10", "temp_p90", "precip_p10",
                           "precip_p90"), names(dados)))
  dados <- dados[, colunas, drop = FALSE]

  attr(dados, "start_date") <- min(dados$date)
  attr(dados, "end_date") <- max(dados$date)
  attr(dados, "municipios") <- munis[, c("geocodigo", "municipio", "uf",
                                         "latitude", "longitude"), drop = FALSE]
  attr(dados, "variaveis") <- variaveis
  attr(dados, "fonte") <- "Copernicus C3S / SEAS5 (CDS)"
  attr(dados, "modelo") <- sprintf("SEAS5 (sistema %s)", sistema)
  attr(dados, "timezone") <- "UTC"
  attr(dados, "sazonal") <- TRUE
  attr(dados, "horizonte") <- meses
  attr(dados, "emissao") <- as.Date(sprintf("%04d-%02d-01", ano, mes))
  attr(dados, "membros") <- isTRUE(membros)
  attr(dados, "sistema") <- sistema
  attr(dados, "grade") <- data.frame(geocodigo = as.integer(munis$geocodigo[1]),
                                     latitude = lat, longitude = lon,
                                     elevacao = NA_real_)
  attr(dados, "retrieved_at") <- Sys.time()
  attr(dados, "n_missing") <- as.integer(
    sum(!stats::complete.cases(dados[, variaveis, drop = FALSE]))
  )

  class(dados) <- c("climateR_climate", "data.frame")
  dados
}

#' Baixar a previsão sazonal mensal (alias em inglês)
#'
#' Atalho para [get_forecast_seasonal()].
#'
#' @param ... Argumentos repassados a [get_forecast_seasonal()].
#'
#' @return Data frame de classe `climateR_climate`.
#'
#' @seealso [get_forecast_seasonal()]
#'
#' @examples
#' \dontrun{
#' download_forecast_seasonal(municipio = "Campinas", meses = 3)
#' }
#'
#' @export
download_forecast_seasonal <- function(...) {
  get_forecast_seasonal(...)
}
