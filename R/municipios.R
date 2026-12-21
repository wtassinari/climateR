# Municípios ---------------------------------------------------------------

#' Base de municípios brasileiros (IBGE)
#'
#' Data frame com os 5.570 municípios brasileiros e os códigos usados pela API
#' do Mosqlimate, obtidos da API de localidades do IBGE.
#'
#' @format Data frame com 5.571 linhas e 10 colunas:
#' \describe{
#'   \item{geocodigo}{Código IBGE do município (7 dígitos), inteiro.}
#'   \item{municipio}{Nome do município.}
#'   \item{municipio_norm}{Nome normalizado (sem acentos, minúsculo), usado na busca.}
#'   \item{uf}{Sigla da unidade da federação.}
#'   \item{uf_nome}{Nome da unidade da federação.}
#'   \item{regiao}{Nome da grande região.}
#'   \item{mesorregiao}{Nome da mesorregião.}
#'   \item{microrregiao}{Nome da microrregião.}
#'   \item{latitude}{Latitude da sede municipal, em graus decimais.}
#'   \item{longitude}{Longitude da sede municipal, em graus decimais.}
#' }
#'
#' @details
#' As coordenadas da sede municipal vêm do conjunto público
#' <https://github.com/kelvins/municipios-brasileiros> (malha do IBGE de 2020)
#' e são usadas por [get_climate_extra()] para consultar o Open-Meteo, que
#' trabalha com pontos em vez de polígonos.
#'
#' @source <https://servicodados.ibge.gov.br/api/v1/localidades/municipios> e
#'   <https://github.com/kelvins/municipios-brasileiros>
"municipios"

#' Buscar municípios por nome
#'
#' Procura municípios na base do IBGE usando comparação exata, por prefixo e
#' por distância de edição, de modo que nomes sem acento ou com pequenos erros
#' de digitação também são encontrados.
#'
#' @param municipio Texto com o nome do município (um único nome).
#' @param uf Opcional. Sigla da UF para restringir a busca.
#' @param n Número máximo de candidatos retornados (padrão 10).
#' @param max_dist Distância relativa máxima (0 a 1) para considerar um nome
#'   parecido. O padrão, 0.2, tolera erros pequenos de digitação.
#'
#' @return Data frame com os candidatos, ordenado por semelhança, contendo
#'   `geocodigo`, `municipio`, `uf`, `uf_nome`, `regiao`, `distancia` e
#'   `correspondencia` (`"exata"`, `"prefixo"` ou `"aproximada"`).
#'
#' @seealso [list_municipios()], [get_climate()]
#'
#' @examples
#' search_municipio("Rio de Janeiro")
#' search_municipio("Sao Paulo")
#' search_municipio("Bonito", uf = "MS")
#' search_municipio("Seropedica")
#'
#' @export
search_municipio <- function(municipio, uf = NULL, n = 10, max_dist = 0.2) {
  if (!is.character(municipio) || length(municipio) != 1L ||
      is.na(municipio) || !nzchar(trimws(municipio))) {
    stop("`municipio` deve ser um texto nao vazio com o nome de um municipio.",
         call. = FALSE)
  }

  if (!is.numeric(max_dist) || length(max_dist) != 1L ||
      is.na(max_dist) || max_dist < 0 || max_dist > 1) {
    stop("`max_dist` deve ser um numero entre 0 e 1.", call. = FALSE)
  }

  base <- municipios
  uf <- parse_uf(uf, sort(unique(base$uf)))

  if (!is.null(uf)) {
    base <- base[base$uf %in% uf, , drop = FALSE]
  }

  alvo <- normalize_str(municipio)

  exata <- base$municipio_norm == alvo
  prefixo <- !exata & nchar(alvo) >= 3 &
    startsWith(base$municipio_norm, alvo)

  dist <- as.numeric(utils::adist(alvo, base$municipio_norm)) /
    pmax(nchar(alvo), nchar(base$municipio_norm), 1L)

  aproximada <- !exata & !prefixo & dist <= max_dist

  manter <- exata | prefixo | aproximada

  if (!any(manter)) {
    out <- base[0, c("geocodigo", "municipio", "uf", "uf_nome", "regiao"),
                drop = FALSE]
    out$distancia <- numeric(0)
    out$correspondencia <- character(0)
    return(out)
  }

  out <- base[manter, c("geocodigo", "municipio", "uf", "uf_nome", "regiao"),
              drop = FALSE]
  out$distancia <- ifelse(exata[manter], 0, dist[manter])
  out$correspondencia <- ifelse(exata[manter], "exata",
                                ifelse(prefixo[manter], "prefixo", "aproximada"))

  ordem <- order(
    match(out$correspondencia, c("exata", "prefixo", "aproximada")),
    out$distancia,
    out$municipio
  )

  out <- out[ordem, , drop = FALSE]
  rownames(out) <- NULL
  utils::head(out, n)
}

#' Listar municípios disponíveis
#'
#' @param uf Opcional. Sigla da UF para filtrar.
#' @param nome Opcional. Texto para filtrar pelo nome (busca parcial).
#'
#' @return Data frame com `geocodigo`, `municipio`, `uf`, `uf_nome`, `regiao`,
#'   `mesorregiao` e `microrregiao`.
#'
#' @examples
#' head(list_municipios(uf = "RJ"))
#' nrow(list_municipios(uf = "SP"))
#'
#' @export
list_municipios <- function(uf = NULL, nome = NULL) {
  base <- municipios
  uf <- parse_uf(uf, sort(unique(base$uf)))

  if (!is.null(uf)) {
    base <- base[base$uf %in% uf, , drop = FALSE]
  }

  if (!is.null(nome)) {
    if (!is.character(nome) || length(nome) != 1L || is.na(nome)) {
      stop("`nome` deve ser um texto.", call. = FALSE)
    }
    base <- base[grepl(normalize_str(nome), base$municipio_norm, fixed = TRUE),
                 , drop = FALSE]
  }

  base <- base[, c("geocodigo", "municipio", "uf", "uf_nome", "regiao",
                   "mesorregiao", "microrregiao"), drop = FALSE]
  rownames(base) <- NULL
  base
}

#' Resolver os municípios informados em códigos IBGE
#'
#' @param geocode Vetor de códigos IBGE.
#' @param municipio Vetor com nomes de municípios.
#' @param uf Opcional. Sigla da UF.
#' @param quiet Se `TRUE`, suprime mensagens.
#'
#' @return Data frame com `geocodigo`, `municipio` e `uf` (uma linha por
#'   município, sem repetição).
#' @noRd
resolve_municipios <- function(geocode = NULL, municipio = NULL, uf = NULL,
                               quiet = FALSE) {
  codigos <- parse_geocode(geocode)
  uf <- parse_uf(uf, sort(unique(municipios$uf)))

  if (!is.null(codigos)) {
    desconhecidos <- setdiff(codigos, municipios$geocodigo)
    if (length(desconhecidos)) {
      warning(sprintf(
        "Codigo(s) IBGE nao encontrado(s) na base de municipios: %s. Os dados serao retornados apenas se existirem na API.",
        paste(desconhecidos, collapse = ", ")
      ), call. = FALSE)
    }
  }

  if (!is.null(municipio)) {
    if (is.factor(municipio)) {
      municipio <- as.character(municipio)
    }
    if (!is.character(municipio) || !length(municipio)) {
      stop("`municipio` deve ser um texto (nome do municipio) ou um codigo IBGE.",
           call. = FALSE)
    }

    encontrados <- lapply(unique(municipio), function(nome) {
      candidatos <- search_municipio(nome, uf = uf, n = 10)

      if (!nrow(candidatos)) {
        stop(sprintf(
          "Municipio \"%s\" nao encontrado%s. Use search_municipio() para conferir o nome.",
          nome, if (is.null(uf)) "" else paste0(" na UF ", uf)
        ), call. = FALSE)
      }

      melhores <- candidatos[candidatos$distancia == min(candidatos$distancia), ,
                             drop = FALSE]

      if (nrow(melhores) > 1L) {
        lista <- paste(sprintf("%s (%s) - %d", melhores$municipio, melhores$uf,
                               melhores$geocodigo), collapse = "; ")
        stop(sprintf(
          "Municipio \"%s\" e ambiguo. Informe `uf` ou o `geocode`. Candidatos: %s",
          nome, lista
        ), call. = FALSE)
      }

      escolhido <- melhores[1L, , drop = FALSE]

      if (escolhido$correspondencia != "exata") {
        msg_if(quiet, sprintf(
          "  Municipio \"%s\" interpretado como %s (%s), geocodigo %d.",
          nome, escolhido$municipio, escolhido$uf, escolhido$geocodigo
        ))
      }

      escolhido[, c("geocodigo", "municipio", "uf"), drop = FALSE]
    })

    codigos <- c(codigos, vapply(encontrados, function(d) d$geocodigo, integer(1)))
  }

  if (is.null(codigos)) {
    if (is.null(uf)) {
      stop(
        "Informe o municipio: use `municipio` (nome), `geocode` (codigo IBGE) ou `uf` para baixar todos os municipios de um estado.",
        call. = FALSE
      )
    }
    msg_if(quiet, sprintf(
      "Baixando todos os %d municipios da UF %s.",
      sum(municipios$uf %in% uf), paste(uf, collapse = ", ")
    ))
    codigos <- municipios$geocodigo[municipios$uf %in% uf]
  }

  codigos <- unique(codigos)
  out <- municipios[match(codigos, municipios$geocodigo),
                    c("geocodigo", "municipio", "uf"), drop = FALSE]
  out$geocodigo <- as.integer(out$geocodigo)
  rownames(out) <- NULL
  out
}
