# Índices de vegetação -----------------------------------------------------

#' Dicionário dos índices de vegetação
#'
#' Descreve os índices derivados do produto MOD13Q1 v6.1 (MODIS/Terra, INPE
#' WTSS) disponíveis na API do Mosqlimate.
#'
#' @return Data frame com `indice`, `descricao` e `formula`.
#'
#' @seealso [get_vegetation()]
#'
#' @examples
#' vegetation_indices()
#'
#' @export
vegetation_indices <- function() {
  data.frame(
    indice = c("NDVI", "EVI", "SAVI", "NDWI"),
    descricao = c(
      "\u00cdndice de vegeta\u00e7\u00e3o por diferen\u00e7a normalizada (vigor e densidade da vegeta\u00e7\u00e3o)",
      "\u00cdndice de vegeta\u00e7\u00e3o melhorado (atenua efeitos atmosf\u00e9ricos e a satura\u00e7\u00e3o em \u00e1reas densas)",
      "\u00cdndice de vegeta\u00e7\u00e3o ajustado ao solo (reduz a influ\u00eancia de solo exposto)",
      "\u00cdndice de \u00e1gua por diferen\u00e7a normalizada (umidade da vegeta\u00e7\u00e3o e \u00e1gua superficial)"
    ),
    formula = c(
      "(NIR - RED) / (NIR + RED)",
      "2.5 * (NIR - RED) / (NIR + 6 * RED - 7.5 * BLUE + 1)",
      "1.5 * (NIR - RED) / (NIR + RED + 0.5)",
      "(NIR - MIR) / (NIR + MIR)"
    ),
    stringsAsFactors = FALSE
  )
}

#' Estatísticas espaciais disponíveis para os índices de vegetação
#'
#' @return Vetor de caracteres com os nomes das estatísticas.
#'
#' @examples
#' vegetation_statistics()
#'
#' @export
vegetation_statistics <- function() {
  c("mean", "std", "median", "q25", "q75", "min", "max")
}

#' Baixar índices de vegetação por município
#'
#' Baixa, da API do Mosqlimate, os índices de vegetação (NDVI, EVI, SAVI e
#' NDWI) e as estatísticas espaciais por município brasileiro, derivados do
#' produto MOD13Q1 v6.1 (MODIS/Terra), com composições de 16 dias.
#'
#' @param start_date Data inicial (`"AAAA-MM-DD"`, `"DD/MM/AAAA"` ou `Date`).
#' @param end_date Data final.
#' @param geocode Opcional. Código IBGE do município (escalar ou vetor).
#' @param municipio Opcional. Nome do município (escalar ou vetor).
#' @param uf Opcional. Sigla da UF. Sozinha, baixa todos os municípios do
#'   estado.
#' @param attributes Índices desejados (ex.: `c("NDVI", "EVI")`). Se `NULL`,
#'   baixa todos os disponíveis. Veja [vegetation_indices()].
#' @param collection Coleção de origem (por exemplo, `"myd13q1-6.1"`). Se
#'   `NULL`, usa todas as coleções disponíveis.
#' @param statistic Estatística(s) espacial(is) desejada(s): `"mean"` (padrão),
#'   `"std"`, `"median"`, `"q25"`, `"q75"`, `"min"` ou `"max"`.
#' @param wide Se `TRUE`, devolve uma coluna por índice (formato largo). O
#'   padrão (`FALSE`) mantém o formato longo, com uma linha por índice e data.
#' @param per_page Itens por página na API (1 a 300; padrão 300).
#' @param parallel Se `TRUE` (padrão), baixa as páginas em paralelo.
#' @param quiet Se `TRUE`, suprime as mensagens de progresso.
#' @param api_key Chave de API. Se `NULL`, usa [mosqlimate_key()].
#'
#' @return Data frame de classe `climateR_vegetation` com `date`,
#'   `geocodigo`, `municipio`, `uf`, `collection`, `attribute` e as
#'   estatísticas selecionadas.
#'
#' @details
#' O MOD13Q1 entrega composições de 16 dias, de modo que cada município tem
#' cerca de 23 observações por ano, sempre nos mesmos dias (por exemplo, 9 e 25
#' de janeiro). Não espere, portanto, uma linha por dia: use [get_climate()]
#' para as séries diárias.
#'
#' @seealso [get_climate()], [plot.climateR_vegetation()]
#'
#' @examples
#' \dontrun{
#' ndvi <- get_vegetation(
#'   start_date = "2022-01-01",
#'   end_date   = "2023-12-31",
#'   municipio  = "Rio de Janeiro",
#'   attributes = c("NDVI", "EVI")
#' )
#'
#' # Formato largo, uma coluna por índice
#' ndvi_largo <- get_vegetation(
#'   "2022-01-01", "2023-12-31",
#'   geocode = 3550308, wide = TRUE
#' )
#' }
#'
#' @export
get_vegetation <- function(start_date, end_date,
                           geocode = NULL, municipio = NULL, uf = NULL,
                           attributes = NULL, collection = NULL,
                           statistic = "mean", wide = FALSE,
                           per_page = 300L, parallel = TRUE,
                           quiet = FALSE, api_key = NULL) {

  start_date <- parse_date_arg(start_date, "start_date")
  end_date <- parse_date_arg(end_date, "end_date")

  if (start_date > end_date) {
    stop(sprintf(
      "`start_date` (%s) deve ser anterior ou igual a `end_date` (%s).",
      format(start_date), format(end_date)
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

  if (!is.null(attributes)) {
    attributes <- toupper(trimws(as.character(attributes)))
    validos <- vegetation_indices()$indice
    desconhecidos <- setdiff(attributes, validos)
    if (length(desconhecidos)) {
      stop(sprintf(
        "Indice(s) desconhecido(s): %s. Veja vegetation_indices().",
        paste(desconhecidos, collapse = ", ")
      ), call. = FALSE)
    }
  }

  estatisticas <- tolower(trimws(as.character(statistic)))
  desconhecidas <- setdiff(estatisticas, vegetation_statistics())
  if (length(desconhecidas)) {
    stop(sprintf(
      "Estatistica(s) desconhecida(s): %s. Use: %s.",
      paste(desconhecidas, collapse = ", "),
      paste(vegetation_statistics(), collapse = ", ")
    ), call. = FALSE)
  }

  key <- mosqlimate_key(api_key)
  munis <- resolve_municipios(geocode, municipio, uf, quiet = quiet)

  blocos <- vector("list", nrow(munis))
  sem_dados <- integer(0)

  for (i in seq_len(nrow(munis))) {
    geo <- munis$geocodigo[i]
    msg_if(quiet, sprintf(
      "[%d/%d] %s (%s) - geocodigo %d",
      i, nrow(munis), munis$municipio[i], munis$uf[i], geo
    ))

    params <- list(
      start = format(start_date, "%Y-%m-%d"),
      end = format(end_date, "%Y-%m-%d"),
      geocode = as.character(geo)
    )

    if (!is.null(attributes)) {
      params$attributes <- attributes
    }
    if (!is.null(collection)) {
      params$collections <- as.character(collection)
    }

    dados <- fetch_pages(
      endpoint = api_endpoint("vegetation"),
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

  if (length(sem_dados) == nrow(munis)) {
    stop(sprintf(
      "Nenhum indice de vegetacao retornado para %s entre %s e %s.",
      if (nrow(munis) == 1L) munis$municipio[1] else "os municipios informados",
      format(start_date), format(end_date)
    ), call. = FALSE)
  }

  if (length(sem_dados)) {
    warning(sprintf(
      "Sem dados de vegetacao para %d municipio(s): %s.",
      length(sem_dados),
      paste(munis$municipio[munis$geocodigo %in% sem_dados], collapse = ", ")
    ), call. = FALSE)
  }

  dados <- rbind_dfs(blocos)
  dados <- as.data.frame(dados, stringsAsFactors = FALSE)

  dados$date <- as.Date(dados$date)
  dados$geocodigo <- as.integer(dados$geocode %||% dados$geocodigo)
  dados$municipio <- munis$municipio[match(dados$geocodigo, munis$geocodigo)]
  dados$uf <- munis$uf[match(dados$geocodigo, munis$geocodigo)]

  estatisticas <- intersect(estatisticas, names(dados))
  dados <- dados[, c("date", "geocodigo", "municipio", "uf", "collection",
                     "attribute", estatisticas), drop = FALSE]

  dados <- dados[order(dados$geocodigo, dados$attribute, dados$date), ,
                 drop = FALSE]
  dados <- dados[!duplicated(paste(dados$geocodigo, dados$attribute,
                                   dados$date, dados$collection)), ,
                 drop = FALSE]
  rownames(dados) <- NULL

  n_ausentes <- sum(is.na(dados[, estatisticas, drop = FALSE]))

  if (isTRUE(wide)) {
    dados <- vegetation_wide(dados, estatisticas)
  }

  attr(dados, "start_date") <- start_date
  attr(dados, "end_date") <- end_date
  attr(dados, "municipios") <- munis[munis$geocodigo %in% unique(dados$geocodigo), ,
                                     drop = FALSE]
  attr(dados, "variaveis") <- estatisticas
  attr(dados, "fonte") <- "MODIS MOD13Q1 v6.1 (Terra, INPE WTSS), media municipal"
  attr(dados, "retrieved_at") <- Sys.time()
  attr(dados, "n_missing") <- as.integer(n_ausentes)

  class(dados) <- c("climateR_vegetation", "data.frame")
  dados
}

#' Converter os índices de vegetação para o formato largo
#'
#' @param dados Data frame no formato longo devolvido pela API.
#' @param estatisticas Estatísticas mantidas.
#'
#' @return Data frame com uma coluna por índice.
#' @noRd
vegetation_wide <- function(dados, estatisticas) {
  id <- c("date", "geocodigo", "municipio", "uf", "collection")
  chave <- paste(dados$geocodigo, dados$date, dados$collection)
  chaves <- unique(chave)

  base <- dados[!duplicated(chave), c(id, "attribute")]
  base$attribute <- NULL
  rownames(base) <- NULL

  for (est in estatisticas) {
    valores <- dados[[est]]
    indices <- unique(dados$attribute)

    for (ind in indices) {
      sel <- dados$attribute == ind
      coluna <- if (length(estatisticas) == 1L) ind else paste(ind, est, sep = "_")
      base[[coluna]] <- valores[sel][match(chaves, chave[sel])]
    }
  }

  base <- base[order(base$geocodigo, base$date), , drop = FALSE]
  rownames(base) <- NULL
  base
}
