# Série climática diária ---------------------------------------------------

#' Dicionário das variáveis climáticas
#'
#' Descreve as variáveis devolvidas pela API do Mosqlimate para séries diárias,
#' com grupo temático, unidade e descrição.
#'
#' @return Data frame com as colunas `variavel`, `grupo`, `unidade` e
#'   `descricao`.
#'
#' @seealso [get_climate()]
#'
#' @examples
#' climate_variables()
#'
#' @export
climate_variables <- function() {
  data.frame(
    variavel = c(
      "temp_min", "temp_med", "temp_max",
      "precip_min", "precip_med", "precip_max", "precip_tot",
      "pressao_min", "pressao_med", "pressao_max",
      "umid_min", "umid_med", "umid_max"
    ),
    grupo = c(
      rep("temperatura", 3),
      rep("precipitacao", 4),
      rep("pressao", 3),
      rep("umidade", 3)
    ),
    unidade = c(
      rep("\u00b0C", 3),
      rep("mm", 4),
      rep("atm", 3),
      rep("%", 3)
    ),
    descricao = c(
      "Temperatura m\u00ednima di\u00e1ria",
      "Temperatura m\u00e9dia di\u00e1ria",
      "Temperatura m\u00e1xima di\u00e1ria",
      "Precipita\u00e7\u00e3o m\u00ednima di\u00e1ria",
      "Precipita\u00e7\u00e3o m\u00e9dia di\u00e1ria",
      "Precipita\u00e7\u00e3o m\u00e1xima di\u00e1ria",
      "Precipita\u00e7\u00e3o total di\u00e1ria",
      "Press\u00e3o ao n\u00edvel do mar m\u00ednima di\u00e1ria",
      "Press\u00e3o ao n\u00edvel do mar m\u00e9dia di\u00e1ria",
      "Press\u00e3o ao n\u00edvel do mar m\u00e1xima di\u00e1ria",
      "Umidade relativa m\u00ednima di\u00e1ria",
      "Umidade relativa m\u00e9dia di\u00e1ria",
      "Umidade relativa m\u00e1xima di\u00e1ria"
    ),
    stringsAsFactors = FALSE
  )
}

#' Selecionar variáveis a partir de nomes ou grupos
#'
#' @param variables Vetor com nomes de variáveis (`"temp_med"`) ou grupos
#'   (`"temperatura"`). Se `NULL`, todas são mantidas.
#'
#' @return Vetor com os nomes das variáveis selecionadas.
#' @noRd
resolve_variables <- function(variables = NULL) {
  dic <- climate_variables()
  todas <- dic$variavel

  if (is.null(variables)) {
    return(todas)
  }

  variables <- tolower(trimws(as.character(variables)))
  variables <- variables[!is.na(variables) & nzchar(variables)]

  grupos <- unique(dic$grupo)
  aliases <- c(
    temperatura = "temperatura", temperaturas = "temperatura", temp = "temperatura",
    precipitacao = "precipitacao", precipitacoes = "precipitacao",
    chuva = "precipitacao", chuva_mm = "precipitacao", precip = "precipitacao",
    pressao = "pressao", pressao_atm = "pressao", pressao_atmosferica = "pressao",
    umidade = "umidade", umid = "umidade", umidade_relativa = "umidade"
  )

  selecionadas <- character(0)

  for (v in variables) {
    if (v %in% todas) {
      selecionadas <- c(selecionadas, v)
    } else if (v %in% grupos) {
      selecionadas <- c(selecionadas, dic$variavel[dic$grupo == v])
    } else if (v %in% names(aliases)) {
      selecionadas <- c(selecionadas, dic$variavel[dic$grupo == aliases[[v]]])
    } else {
      stop(sprintf(
        "Variavel \"%s\" desconhecida. Use os nomes de climate_variables()$variavel ou os grupos: %s.",
        v, paste(unique(c(grupos, names(aliases))), collapse = ", ")
      ), call. = FALSE)
    }
  }

  unique(selecionadas)
}

#' Baixar série climática diária por município
#'
#' Baixa, da API do Mosqlimate, as séries climáticas diárias derivadas da
#' reanálise ERA5-Land do Copernicus para um ou mais municípios brasileiros,
#' em um período definido.
#'
#' @param start_date Data inicial (`"AAAA-MM-DD"`, `"DD/MM/AAAA"` ou `Date`).
#' @param end_date Data final (mesmos formatos de `start_date`).
#' @param geocode Opcional. Código IBGE do município (7 dígitos), escalar ou
#'   vetor. Ex.: `3304557` (Rio de Janeiro).
#' @param municipio Opcional. Nome do município (escalar ou vetor), com ou sem
#'   acento. É convertido em código IBGE com [search_municipio()].
#' @param uf Opcional. Sigla da UF. Combinada com `municipio`, desfaz
#'   ambiguidade; sozinha, baixa todos os municípios do estado.
#' @param variables Variáveis desejadas (nomes de [climate_variables()] ou
#'   grupos como `"temperatura"`, `"precipitacao"`, `"pressao"`, `"umidade"`).
#'   Se `NULL`, retorna todas.
#' @param complete Se `TRUE`, preenche com `NA` os dias sem registro, gerando
#'   uma série contínua para cada município (padrão `FALSE`).
#' @param precip_fixed Se `TRUE` (padrão), usa os valores de precipitação
#'   corrigidos pela API. Use `FALSE` para recuperar os valores antigos
#'   (miscalculados) antes da correção do ETL.
#' @param per_page Itens por página na API (1 a 300; padrão 300).
#' @param parallel Se `TRUE` (padrão), baixa as páginas em paralelo.
#' @param quiet Se `TRUE`, suprime as mensagens de progresso.
#' @param api_key Chave de API. Se `NULL`, usa [mosqlimate_key()].
#'
#' @return Data frame de classe `climateR_climate` com as colunas `date`
#'   (`Date`), `geocodigo`, `municipio`, `uf`, `epiweek` e as variáveis
#'   climáticas selecionadas. Os atributos guardam o período, os municípios, as
#'   variáveis e o instante do download.
#'
#' @details
#' A API devolve, no máximo, 300 itens por página. A função consulta a primeira
#' página para descobrir o total de páginas e baixa as restantes em paralelo
#' com `httr2`, respeitando o limite de 10 requisições por segundo. O período é
#' consultado município a município, o que mantém o número de páginas pequeno e
#' permite informar o progresso.
#'
#' Os dados são agregados por município a partir do ERA5-Land: as variáveis
#' `*_min`, `*_med` e `*_max` resumem os pixels do município, enquanto
#' `precip_tot` é o total diário acumulado. A coluna `epiweek` é a semana
#' epidemiológica (ISO) correspondente à data.
#'
#' Para períodos longos ou muitos municípios, prefira a chave da sua conta
#' (cerca de 10 requisições por segundo); chaves de convidado permitem apenas
#' 100 requisições por dia.
#'
#' @seealso [get_climate_weekly()], [search_municipio()],
#'   [mosqlimate_set_key()], [plot.climateR_climate()]
#'
#' @examples
#' \dontrun{
#' mosqlimate_set_key("sua_chave")
#'
#' # Um município, um trimestre
#' rio <- get_climate(
#'   start_date = "2023-01-01",
#'   end_date   = "2023-03-31",
#'   municipio  = "Rio de Janeiro"
#' )
#' rio
#'
#' # Vários municípios, apenas temperatura
#' sul <- get_climate(
#'   start_date = "2022-01-01",
#'   end_date   = "2022-12-31",
#'   geocode    = c(3304557, 3550308),
#'   variables  = "temperatura"
#' )
#'
#' # Estado inteiro, série contínua (dias ausentes como NA)
#' rj <- get_climate(
#'   start_date = "2023-01-01",
#'   end_date   = "2023-01-31",
#'   uf         = "RJ",
#'   complete   = TRUE
#' )
#' }
#'
#' @export
get_climate <- function(start_date, end_date,
                        geocode = NULL, municipio = NULL, uf = NULL,
                        variables = NULL, complete = FALSE,
                        precip_fixed = TRUE, per_page = 300L,
                        parallel = TRUE, quiet = FALSE, api_key = NULL) {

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

  per_page <- as.integer(per_page)
  if (is.na(per_page) || per_page < 1L) {
    stop("`per_page` deve ser um inteiro entre 1 e 300.", call. = FALSE)
  }
  if (per_page > 300L) {
    warning("A API aceita no maximo 300 itens por pagina; usando `per_page = 300`.",
            call. = FALSE)
    per_page <- 300L
  }

  variaveis <- resolve_variables(variables)
  key <- mosqlimate_key(api_key)
  munis <- resolve_municipios(geocode, municipio, uf, quiet = quiet)

  n_munis <- nrow(munis)
  msg_if(quiet, sprintf(
    "Baixando clima diario (ERA5-Land, media por municipio): %s a %s, %d municipio(s).",
    format(start_date), format(end_date), n_munis
  ))

  blocos <- vector("list", n_munis)
  sem_dados <- integer(0)

  for (i in seq_len(n_munis)) {
    geo <- munis$geocodigo[i]
    msg_if(quiet, sprintf(
      "[%d/%d] %s (%s) - geocodigo %d",
      i, n_munis, munis$municipio[i], munis$uf[i], geo
    ))

    params <- list(
      start = format(start_date, "%Y-%m-%d"),
      end = format(end_date, "%Y-%m-%d"),
      geocode = as.character(geo),
      precip_fixed = if (isTRUE(precip_fixed)) "true" else "false"
    )

    dados <- fetch_pages(
      endpoint = api_endpoint("climate"),
      params = params,
      key = key,
      per_page = per_page,
      parallel = parallel,
      quiet = quiet
    )

    if (is.null(dados) || !nrow(dados)) {
      sem_dados <- c(sem_dados, geo)
      next
    }

    blocos[[i]] <- dados
  }

  if (length(sem_dados) == n_munis) {
    stop(sprintf(
      "Nenhum dado retornado para %s entre %s e %s. Confira o municipio e o periodo.",
      if (n_munis == 1L) munis$municipio[1] else "os municipios informados",
      format(start_date), format(end_date)
    ), call. = FALSE)
  }

  if (length(sem_dados)) {
    warning(sprintf(
      "Sem dados para %d municipio(s): %s.",
      length(sem_dados),
      paste(munis$municipio[munis$geocodigo %in% sem_dados], collapse = ", ")
    ), call. = FALSE)
  }

  dados <- rbind_dfs(blocos)

  dados <- as.data.frame(dados, stringsAsFactors = FALSE)
  dados$date <- as.Date(dados$date)
  dados$geocodigo <- as.integer(dados$geocodigo)

  dados$municipio <- munis$municipio[match(dados$geocodigo, munis$geocodigo)]
  dados$uf <- munis$uf[match(dados$geocodigo, munis$geocodigo)]

  colunas <- c("date", "geocodigo", "municipio", "uf", "epiweek", variaveis)
  colunas <- intersect(colunas, names(dados))
  dados <- dados[, colunas, drop = FALSE]

  dados <- dados[order(dados$geocodigo, dados$date), , drop = FALSE]
  rownames(dados) <- NULL

  chave_unica <- paste(dados$geocodigo, dados$date)
  dados <- dados[!duplicated(chave_unica), , drop = FALSE]
  rownames(dados) <- NULL

  n_ausentes <- 0L
  if (isTRUE(complete)) {
    completos <- lapply(unique(dados$geocodigo), function(geo) {
      sub <- dados[dados$geocodigo == geo, , drop = FALSE]
      grade <- data.frame(date = seq(start_date, end_date, by = "day"))
      out <- merge(grade, sub, by = "date", all.x = TRUE, sort = TRUE)
      out$geocodigo <- geo
      out$municipio <- munis$municipio[match(geo, munis$geocodigo)]
      out$uf <- munis$uf[match(geo, munis$geocodigo)]
      out
    })
    dados <- rbind_dfs(completos)
    dados <- dados[, colunas, drop = FALSE]
    dados <- dados[order(dados$geocodigo, dados$date), , drop = FALSE]
    rownames(dados) <- NULL
  }

  n_ausentes <- sum(!stats::complete.cases(dados[, variaveis, drop = FALSE]))

  attr(dados, "start_date") <- start_date
  attr(dados, "end_date") <- end_date
  attr(dados, "municipios") <- munis[munis$geocodigo %in% unique(dados$geocodigo), ,
                                     drop = FALSE]
  attr(dados, "variaveis") <- variaveis
  attr(dados, "fonte") <- "ERA5-Land (Copernicus), media municipal"
  attr(dados, "precip_fixed") <- isTRUE(precip_fixed)
  attr(dados, "retrieved_at") <- Sys.time()
  attr(dados, "n_missing") <- as.integer(n_ausentes)

  class(dados) <- c("climateR_climate", "data.frame")
  dados
}

#' Baixar série climática diária (alias em inglês)
#'
#' Atalho para [get_climate()], mantendo a nomenclatura usada em pacotes
#' semelhantes, como o `queimadasR`.
#'
#' @param ... Argumentos repassados a [get_climate()].
#'
#' @return Data frame de classe `climateR_climate`.
#'
#' @seealso [get_climate()]
#'
#' @examples
#' \dontrun{
#' download_climate("2023-01-01", "2023-01-31", municipio = "Seropedica")
#' }
#'
#' @export
download_climate <- function(...) {
  get_climate(...)
}
