# Série climática semanal --------------------------------------------------

#' Dicionário das variáveis climáticas semanais
#'
#' @return Data frame com as colunas `variavel`, `grupo`, `unidade` e
#'   `descricao`.
#'
#' @examples
#' climate_variables_weekly()
#'
#' @export
climate_variables_weekly <- function() {
  data.frame(
    variavel = c(
      "temp_min_avg", "temp_med_avg", "temp_max_avg", "temp_amplit_avg",
      "precip_tot_sum", "umid_min_avg", "umid_med_avg", "umid_max_avg"
    ),
    grupo = c(
      rep("temperatura", 4), "precipitacao", rep("umidade", 3)
    ),
    unidade = c(rep("\u00b0C", 4), "mm", rep("%", 3)),
    descricao = c(
      "M\u00e9dia semanal da temperatura m\u00ednima di\u00e1ria",
      "M\u00e9dia semanal da temperatura m\u00e9dia di\u00e1ria",
      "M\u00e9dia semanal da temperatura m\u00e1xima di\u00e1ria",
      "M\u00e9dia semanal da amplitude t\u00e9rmica di\u00e1ria",
      "Precipita\u00e7\u00e3o total acumulada na semana",
      "M\u00e9dia semanal da umidade relativa m\u00ednima di\u00e1ria",
      "M\u00e9dia semanal da umidade relativa m\u00e9dia di\u00e1ria",
      "M\u00e9dia semanal da umidade relativa m\u00e1xima di\u00e1ria"
    ),
    stringsAsFactors = FALSE
  )
}

#' Baixar série climática semanal por município
#'
#' Consulta o endpoint semanal do Mosqlimate, que resume as séries diárias por
#' semana epidemiológica (ISO).
#'
#' @param start_epiweek Semana epidemiológica inicial no formato `AAAASS`
#'   (por exemplo, `202301`). Também aceita `Date`, convertida com
#'   [date_to_epiweek()].
#' @param end_epiweek Semana epidemiológica final (`AAAASS` ou `Date`).
#' @param geocode,municipio,uf,variables,per_page,parallel,quiet,api_key
#'   Como em [get_climate()].
#' @param precip_fixed Se `TRUE` (padrão), usa os valores de precipitação
#'   corrigidos.
#'
#' @return Data frame de classe `climateR_climate` com `epiweek`,
#'   `geocodigo`, `municipio`, `uf` e as variáveis semanais.
#'
#' @seealso [get_climate()], [date_to_epiweek()]
#'
#' @examples
#' \dontrun{
#' serie <- get_climate_weekly(
#'   start_epiweek = 202301,
#'   end_epiweek   = 202312,
#'   municipio     = "Rio de Janeiro"
#' )
#' }
#'
#' @export
get_climate_weekly <- function(start_epiweek, end_epiweek,
                               geocode = NULL, municipio = NULL, uf = NULL,
                               variables = NULL, precip_fixed = TRUE,
                               per_page = 300L, parallel = TRUE,
                               quiet = FALSE, api_key = NULL) {

  if (inherits(start_epiweek, "Date") || is.character(start_epiweek) &&
      grepl("[-/]", start_epiweek)) {
    start_epiweek <- date_to_epiweek(parse_date_arg(start_epiweek, "start_epiweek"))
  } else {
    start_epiweek <- parse_epiweek(start_epiweek, "start_epiweek")
  }

  if (inherits(end_epiweek, "Date") || is.character(end_epiweek) &&
      grepl("[-/]", end_epiweek)) {
    end_epiweek <- date_to_epiweek(parse_date_arg(end_epiweek, "end_epiweek"))
  } else {
    end_epiweek <- parse_epiweek(end_epiweek, "end_epiweek")
  }

  if (start_epiweek > end_epiweek) {
    stop("`start_epiweek` deve ser anterior ou igual a `end_epiweek`.",
         call. = FALSE)
  }

  dic <- climate_variables_weekly()
  if (is.null(variables)) {
    variaveis <- dic$variavel
  } else {
    variaveis <- unique(as.character(variables))
    desconhecidas <- setdiff(variaveis, dic$variavel)
    if (length(desconhecidas)) {
      stop(sprintf(
        "Variavel(es) semanal(is) desconhecida(s): %s. Veja climate_variables_weekly().",
        paste(desconhecidas, collapse = ", ")
      ), call. = FALSE)
    }
  }

  key <- mosqlimate_key(api_key)
  munis <- resolve_municipios(geocode, municipio, uf, quiet = quiet)

  blocos <- vector("list", nrow(munis))

  for (i in seq_len(nrow(munis))) {
    geo <- munis$geocodigo[i]
    msg_if(quiet, sprintf(
      "[%d/%d] %s (%s) - geocodigo %d",
      i, nrow(munis), munis$municipio[i], munis$uf[i], geo
    ))

    dados <- fetch_pages(
      endpoint = api_endpoint("weekly"),
      params = list(
        start = as.character(start_epiweek),
        end = as.character(end_epiweek),
        geocode = as.character(geo),
        precip_fixed = if (isTRUE(precip_fixed)) "true" else "false"
      ),
      key = key,
      per_page = per_page,
      parallel = parallel,
      quiet = quiet
    )

    blocos[[i]] <- dados
  }

  dados <- rbind_dfs(blocos)

  if (is.null(dados) || !nrow(dados)) {
    stop(sprintf(
      "Nenhum dado semanal retornado entre as semanas %d e %d.",
      start_epiweek, end_epiweek
    ), call. = FALSE)
  }

  dados <- as.data.frame(dados, stringsAsFactors = FALSE)
  dados$epiweek <- as.integer(dados$epiweek)
  dados$geocodigo <- as.integer(dados$geocodigo)
  dados$municipio <- munis$municipio[match(dados$geocodigo, munis$geocodigo)]
  dados$uf <- munis$uf[match(dados$geocodigo, munis$geocodigo)]

  colunas <- intersect(c("epiweek", "geocodigo", "municipio", "uf", variaveis),
                       names(dados))
  dados <- dados[, colunas, drop = FALSE]
  dados <- dados[order(dados$geocodigo, dados$epiweek), , drop = FALSE]
  rownames(dados) <- NULL

  attr(dados, "start_epiweek") <- start_epiweek
  attr(dados, "end_epiweek") <- end_epiweek
  attr(dados, "municipios") <- munis[munis$geocodigo %in% unique(dados$geocodigo), ,
                                     drop = FALSE]
  attr(dados, "variaveis") <- variaveis
  attr(dados, "fonte") <- "ERA5-Land (Copernicus), media municipal"
  attr(dados, "precip_fixed") <- isTRUE(precip_fixed)
  attr(dados, "retrieved_at") <- Sys.time()
  attr(dados, "n_missing") <- sum(!stats::complete.cases(dados[, variaveis, drop = FALSE]))

  class(dados) <- c("climateR_climate", "data.frame")
  dados
}
