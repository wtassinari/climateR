# Acesso à API -------------------------------------------------------------

#' Endereço base da API do Mosqlimate
#'
#' @return Texto com a URL base.
#' @noRd
api_base_url <- function() {
  getOption("mosqlimate.base_url", "https://api.mosqlimate.org/api")
}

#' Endpoints do datastore usados pelo pacote
#'
#' @param tipo Um de `"climate"` (série diária), `"weekly"` (série semanal) ou
#'   `"vegetation"` (índices de vegetação).
#' @return Caminho do endpoint.
#' @noRd
api_endpoint <- function(tipo = c("climate", "weekly", "vegetation")) {
  tipo <- match.arg(tipo)
  switch(tipo,
    climate    = "/datastore/climate/",
    weekly     = "/datastore/climate/weekly/",
    vegetation = "/datastore/vegetation/"
  )
}

#' User agent do pacote
#'
#' @return Texto usado no cabeçalho `User-Agent`.
#' @noRd
user_agent <- function() {
  versao <- tryCatch(
    as.character(utils::packageVersion("climateR")),
    error = function(e) "dev"
  )
  paste0("climateR/", versao, " (https://github.com/wtassinari/climateR)")
}

#' Montar a URL de uma requisição paginada
#'
#' @param endpoint Caminho do endpoint.
#' @param params Lista de parâmetros de filtro.
#' @param page Número da página.
#' @param per_page Itens por página (máximo 300 na API).
#'
#' @return Texto com a URL completa.
#' @noRd
build_url <- function(endpoint, params, page = 1L, per_page = 300L) {
  consulta <- c(params, list(page = page, per_page = per_page))

  # A montagem manual da query permite parâmetros repetidos (por exemplo,
  # attributes=NDVI&attributes=EVI), que o url_build() do httr2 nao aceita.
  partes <- unlist(lapply(names(consulta), function(nm) {
    valor <- consulta[[nm]]
    if (is.null(valor) || !length(valor)) {
      return(NULL)
    }
    paste0(
      utils::URLencode(nm, reserved = TRUE),
      "=",
      utils::URLencode(as.character(valor), reserved = TRUE)
    )
  }))

  paste0(api_base_url(), endpoint, "?", paste(partes, collapse = "&"))
}

#' Limitar a taxa de requisições (compatível com versões do httr2)
#'
#' @param req Requisição `httr2_request`.
#' @param taxa Requisições por segundo.
#'
#' @return Requisição com o limite de taxa aplicado.
#' @noRd
req_limite <- function(req, taxa = 10) {
  if ("capacity" %in% names(formals(httr2::req_throttle))) {
    httr2::req_throttle(req, capacity = taxa, fill_time_s = 1)
  } else {
    httr2::req_throttle(req, rate = taxa)
  }
}

#' Criar uma requisição autenticada
#'
#' @param url URL completa.
#' @param key Chave de API.
#' @param max_tries Número máximo de tentativas em caso de falha temporária.
#'
#' @return Objeto `httr2_request`.
#' @noRd
api_request <- function(url, key, max_tries = 3) {
  req <- httr2::request(url) |>
    httr2::req_headers(`X-UID-Key` = key, Accept = "application/json") |>
    httr2::req_user_agent(user_agent()) |>
    httr2::req_retry(max_tries = max_tries, backoff = ~ 2) |>
    httr2::req_timeout(180) |>
    # As respostas com erro sao tratadas em api_parse(), com mensagens proprias
    httr2::req_error(is_error = function(resp) FALSE)

  req_limite(req, taxa = 10)
}

#' Descrever um erro HTTP devolvido pela API
#'
#' @param resp Resposta `httr2_response`.
#' @return Texto com a mensagem de erro.
#' @noRd
api_error_detail <- function(resp) {
  status <- httr2::resp_status(resp)
  body <- tryCatch(
    httr2::resp_body_json(resp, simplifyVector = TRUE),
    error = function(e) NULL
  )

  detail <- body$detail %||% body$message

  if (is.data.frame(detail) && nrow(detail) > 0) {
    detail <- paste(
      apply(detail, 1, function(r) paste(r[!is.na(r)], collapse = ": ")),
      collapse = "; "
    )
  } else if (is.list(detail)) {
    detail <- paste(unlist(detail), collapse = "; ")
  }

  sprintf("HTTP %s%s", status,
          if (length(detail) && !is.null(detail) && nzchar(as.character(detail))) {
            paste0(" - ", as.character(detail))
          } else {
            ""
          })
}

#' Validar a resposta e extrair o conteúdo em JSON
#'
#' @param resp Resposta `httr2_response`.
#' @param contexto Texto usado na mensagem de erro.
#' @param key Chave usada na requisição, para reconhecer chaves de convidado.
#'
#' @return Lista com `items`, `pagination` e demais campos.
#' @noRd
api_parse <- function(resp, contexto = "", key = NULL) {
  status <- httr2::resp_status(resp)

  if (status == 401) {
    if (!is.null(key) && grepl("^guest_", key)) {
      cond <- structure(
        list(message = "Chave temporaria de convidado expirada ou invalida.",
             call = NULL),
        class = c("mosqlimate_guest_expired", "error", "condition")
      )
      stop(cond)
    }
    stop(
      "A API do Mosqlimate recusou a requisicao (HTTP 401): chave de API ",
      "ausente ou invalida.\n  Confira a chave em ",
      "<https://mosqlimate.org/profile/auth> e informe-a com ",
      "mosqlimate_set_key().",
      call. = FALSE
    )
  }

  if (status == 403) {
    stop(
      "A API do Mosqlimate negou acesso (HTTP 403). Verifique se sua conta ",
      "tem permissao para este conjunto de dados.",
      call. = FALSE
    )
  }

  if (status == 429) {
    stop(
      "Limite de requisicoes da API do Mosqlimate atingido (HTTP 429).\n",
      "  Contas autenticadas permitem cerca de 10 requisicoes por segundo; ",
      "chaves de convidado, 100 por dia. Tente novamente mais tarde ou ",
      "reduza o periodo/municipios por chamada.",
      call. = FALSE
    )
  }

  if (status >= 400) {
    stop(sprintf("Erro na API do Mosqlimate%s: %s",
                 if (nzchar(contexto)) paste0(" (", contexto, ")") else "",
                 api_error_detail(resp)),
         call. = FALSE)
  }

  httr2::resp_body_json(resp, simplifyVector = TRUE)
}

#' Converter o campo `items` em data frame
#'
#' @param items Conteúdo do campo `items` (data frame, lista ou `NULL`).
#' @return Data frame ou `NULL`.
#' @noRd
items_to_df <- function(items) {
  if (is.null(items) || !length(items)) {
    return(NULL)
  }
  if (is.data.frame(items)) {
    return(items)
  }
  out <- tryCatch(as.data.frame(items, stringsAsFactors = FALSE),
                  error = function(e) NULL)
  out
}

#' Empilhar data frames com colunas possivelmente diferentes
#'
#' @param dfs Lista de data frames.
#' @return Data frame único ou `NULL` se todos estiverem vazios.
#' @noRd
rbind_dfs <- function(dfs) {
  dfs <- Filter(function(d) !is.null(d) && nrow(d) > 0, dfs)
  if (!length(dfs)) {
    return(NULL)
  }

  cols <- unique(unlist(lapply(dfs, names)))
  dfs <- lapply(dfs, function(d) {
    faltando <- setdiff(cols, names(d))
    for (nm in faltando) {
      d[[nm]] <- NA
    }
    d[, cols, drop = FALSE]
  })

  out <- do.call(rbind, dfs)
  rownames(out) <- NULL
  out
}

#' Baixar todas as páginas de um endpoint
#'
#' Faz a primeira requisição para conhecer a paginação e, quando há mais de uma
#' página, busca as demais em paralelo (padrão) ou sequencialmente.
#'
#' @param endpoint Caminho do endpoint.
#' @param params Lista de parâmetros de filtro.
#' @param key Chave de API.
#' @param per_page Itens por página (1 a 300).
#' @param parallel Se `TRUE`, busca as páginas restantes em paralelo.
#' @param quiet Se `TRUE`, suprime mensagens.
#'
#' @return Data frame com os itens de todas as páginas.
#' @noRd
fetch_pages <- function(endpoint, params, key, per_page = 300L,
                        parallel = TRUE, quiet = FALSE) {
  tryCatch(
    fetch_pages_once(endpoint, params, key, per_page, parallel, quiet),
    mosqlimate_guest_expired = function(e) {
      nova <- create_guest_key(set = FALSE)
      options(mosqlimate.guest_key = nova)
      msg_if(quiet, "Chave temporaria de convidado renovada.")
      fetch_pages_once(endpoint, params, nova, per_page, parallel, quiet)
    }
  )
}

#' Baixar todas as páginas com uma chave já validada
#'
#' @inheritParams fetch_pages
#' @return Data frame com os itens de todas as páginas.
#' @noRd
fetch_pages_once <- function(endpoint, params, key, per_page = 300L,
                             parallel = TRUE, quiet = FALSE) {
  per_page <- as.integer(per_page)

  primeira <- api_parse(
    httr2::req_perform(api_request(build_url(endpoint, params, 1L, per_page), key)),
    key = key
  )

  itens <- list(items_to_df(primeira$items))
  total_pages <- primeira$pagination$total_pages %||% 1L
  total_pages <- as.integer(total_pages)

  if (is.na(total_pages) || total_pages <= 1L) {
    return(rbind_dfs(itens))
  }

  paginas <- seq.int(2L, total_pages)
  msg_if(quiet, sprintf("  %d paginas para baixar...", total_pages))

  if (!isTRUE(parallel)) {
    for (p in paginas) {
      resp <- httr2::req_perform(api_request(build_url(endpoint, params, p, per_page), key))
      itens[[length(itens) + 1L]] <- items_to_df(api_parse(resp, key = key)$items)
    }
    return(rbind_dfs(itens))
  }

  lotes <- split(paginas, ceiling(seq_along(paginas) / 40L))
  falhas <- 0L

  for (lote in lotes) {
    reqs <- lapply(lote, function(p) {
      api_request(build_url(endpoint, params, p, per_page), key)
    })

    resps <- httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE)

    for (resp in resps) {
      if (inherits(resp, "error")) {
        falhas <- falhas + 1L
        next
      }

      conteudo <- tryCatch(api_parse(resp, key = key), error = function(e) e)

      if (inherits(conteudo, "mosqlimate_guest_expired")) {
        stop(conteudo)
      }

      if (inherits(conteudo, "error")) {
        falhas <- falhas + 1L
        next
      }

      itens[[length(itens) + 1L]] <- items_to_df(conteudo$items)
    }
  }

  if (falhas > 0) {
    warning(sprintf(
      "%d pagina(s) nao puderam ser baixadas; os dados retornados estao incompletos. Tente novamente ou reduza o periodo.",
      falhas
    ), call. = FALSE)
  }

  rbind_dfs(itens)
}
