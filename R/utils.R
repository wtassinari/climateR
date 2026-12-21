# Utilitários internos -----------------------------------------------------

`%||%` <- function(x, y) if (is.null(x)) y else x

msg_if <- function(quiet, ...) {
  if (!isTRUE(quiet)) message(...)
  invisible(NULL)
}

#' Normalizar texto para comparação de nomes
#'
#' Remove acentos, pontuação e diferenças de caixa, além de espaços repetidos.
#'
#' @param x Vetor de caracteres.
#' @return Vetor de caracteres normalizado.
#' @noRd
normalize_str <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

#' Interpretar datas em formatos usuais
#'
#' Aceita objetos `Date`, `POSIXct`/`POSIXlt` e textos nos formatos
#' `AAAA-MM-DD`, `DD/MM/AAAA`, `AAAA/MM/DD`, `DD-MM-AAAA` ou `AAAAMMDD`.
#'
#' @param x Valor a ser convertido.
#' @param arg Nome do argumento, usado nas mensagens de erro.
#' @return Um objeto `Date` de comprimento 1.
#' @noRd
parse_date_arg <- function(x, arg = "data") {
  if (inherits(x, "Date")) {
    if (length(x) != 1L || is.na(x)) {
      stop(sprintf("`%s` deve ser uma data unica e nao ausente.", arg),
           call. = FALSE)
    }
    return(x)
  }

  if (inherits(x, c("POSIXct", "POSIXlt"))) {
    if (length(x) != 1L || is.na(x)) {
      stop(sprintf("`%s` deve ser uma data unica e nao ausente.", arg),
           call. = FALSE)
    }
    return(as.Date(x))
  }

  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    stop(sprintf(
      "`%s` deve ser uma data unica, nao ausente (classe Date ou texto no formato \"AAAA-MM-DD\").",
      arg
    ), call. = FALSE)
  }

  x <- trimws(x)
  formats <- c("%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d", "%d-%m-%Y", "%Y%m%d")

  for (fmt in formats) {
    d <- suppressWarnings(as.Date(x, format = fmt))
    # as.Date() aceita textos truncados (ex.: "31/02/2023" -> 31-02-20),
    # por isso a data so e aceita se a formatacao reproduzir a entrada.
    if (!is.na(d) && identical(format(d, fmt), x)) {
      return(d)
    }
  }

  stop(sprintf(
    paste0("Nao foi possivel interpretar `%s` = \"%s\". ",
           "Use o formato \"AAAA-MM-DD\" (por exemplo, \"2023-01-31\") ",
           "ou \"DD/MM/AAAA\"."),
    arg, x
  ), call. = FALSE)
}

#' Validar e normalizar o código IBGE do município
#'
#' @param x Código informado pelo usuário.
#' @return Vetor de inteiros com os códigos válidos.
#' @noRd
parse_geocode <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }

  if (is.factor(x)) {
    x <- as.character(x)
  }

  num <- suppressWarnings(as.numeric(x))
  num <- num[!is.na(num)]

  if (!length(num)) {
    stop("`geocode` deve conter codigos IBGE numericos de 7 digitos.",
         call. = FALSE)
  }

  nao_inteiro <- num != trunc(num)
  if (any(nao_inteiro)) {
    stop("`geocode` deve conter codigos IBGE numericos de 7 digitos.",
         call. = FALSE)
  }

  if (any(nchar(as.character(as.integer(num))) != 7L)) {
    stop("`geocode` deve conter codigos IBGE com 7 digitos ",
         "(por exemplo, 3304557 para o Rio de Janeiro).",
         call. = FALSE)
  }

  as.integer(num)
}

#' Validar a unidade da federação
#'
#' @param uf Sigla ou nome do estado.
#' @return Sigla(s) da UF em maiúsculas.
#' @noRd
parse_uf <- function(uf, ufs_validas) {
  if (is.null(uf)) {
    return(NULL)
  }

  if (is.factor(uf)) {
    uf <- as.character(uf)
  }

  uf <- toupper(trimws(as.character(uf)))
  uf <- unique(uf[!is.na(uf) & nzchar(uf)])

  if (!length(uf)) {
    return(NULL)
  }

  invalidas <- setdiff(uf, ufs_validas)
  if (length(invalidas)) {
    stop(sprintf(
      "UF(s) nao reconhecida(s): %s. Use siglas de duas letras, como \"RJ\" ou \"SP\".",
      paste(sprintf("\"%s\"", invalidas), collapse = ", ")
    ), call. = FALSE)
  }

  uf
}

#' Converter datas em semanas epidemiológicas (ISO)
#'
#' Converte uma ou mais datas para o formato `AAAASS`, usado pela API do
#' Mosqlimate e pela vigilância epidemiológica.
#'
#' @param x Vetor de datas (`Date` ou texto nos formatos aceitos pelo pacote).
#'
#' @return Vetor de inteiros no formato `AAAASS` (por exemplo, `202301`).
#'
#' @examples
#' date_to_epiweek(as.Date("2023-01-05"))
#' date_to_epiweek("2023-12-31")
#'
#' @export
date_to_epiweek <- function(x) {
  if (is.character(x)) {
    x <- vapply(x, function(d) format(parse_date_arg(d, "x")), character(1))
  }
  x <- as.Date(x)
  as.integer(format(x, "%G%V"))
}

#' Validar uma semana epidemiológica
#'
#' @param x Valor no formato `AAAASS` (por exemplo, `202312`).
#' @return Inteiro validado.
#' @noRd
parse_epiweek <- function(x, arg = "epiweek") {
  num <- suppressWarnings(as.numeric(x))
  if (length(num) != 1L || is.na(num) || num != trunc(num)) {
    stop(sprintf("`%s` deve ser um inteiro no formato AAAASS (ex.: 202312).",
                 arg), call. = FALSE)
  }

  ano <- num %/% 100
  semana <- num %% 100

  if (ano < 2000 || ano > 2100 || semana < 1 || semana > 53) {
    stop(sprintf("`%s` = %s invalido: use ano entre 2000 e 2100 e semana entre 1 e 53.",
                 arg, format(num, scientific = FALSE)), call. = FALSE)
  }

  as.integer(num)
}
