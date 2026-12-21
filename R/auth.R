# Autenticação -------------------------------------------------------------

#' Informar a chave de API do Mosqlimate
#'
#' Define a chave de API (`X-UID-Key`) usada nas requisições, para a sessão
#' atual do R. A chave é obtida gratuitamente na página de perfil do usuário em
#' <https://mosqlimate.org/profile/auth>.
#'
#' @param key Texto com a chave de API.
#'
#' @return A chave, de forma invisível.
#'
#' @details
#' A chave é armazenada na opção `mosqlimate.key`. Para não precisar informá-la
#' a cada sessão, grave-a no arquivo `.Renviron` (por exemplo, com
#' `usethis::edit_r_environ()`) na forma:
#'
#' ```
#' MOSQLIMATE_API_KEY=sua_chave_aqui
#' ```
#'
#' A precedência usada pelo pacote é: argumento `api_key` das funções,
#' opção `mosqlimate.key`, variável de ambiente `MOSQLIMATE_API_KEY`.
#'
#' @seealso [mosqlimate_key()], [create_guest_key()]
#'
#' @examples
#' \dontrun{
#' mosqlimate_set_key("sua_chave_aqui")
#' mosqlimate_has_key()
#' }
#'
#' @export
mosqlimate_set_key <- function(key) {
  if (!is.character(key) || length(key) != 1L || is.na(key) || !nzchar(trimws(key))) {
    stop("`key` deve ser um texto nao vazio com a chave de API do Mosqlimate.",
         call. = FALSE)
  }

  options(mosqlimate.key = trimws(key))
  invisible(getOption("mosqlimate.key"))
}

#' Recuperar a chave de API em uso
#'
#' @param api_key Chave informada explicitamente. Se `NULL`, a função procura a
#'   opção `mosqlimate.key` e, em seguida, a variável de ambiente
#'   `MOSQLIMATE_API_KEY`.
#' @param guest Se `TRUE`, obtém automaticamente uma chave temporária de
#'   convidado quando nenhuma chave estiver configurada. O padrão vem da opção
#'   `mosqlimate.guest` (verdadeiro, se não definida).
#'
#' @return Texto com a chave de API.
#'
#' @seealso [mosqlimate_set_key()], [create_guest_key()]
#'
#' @examples
#' \dontrun{
#' mosqlimate_key()
#' }
#'
#' @export
mosqlimate_key <- function(api_key = NULL, guest = NULL) {
  if (!is.null(api_key)) {
    if (!is.character(api_key) || length(api_key) != 1L ||
        is.na(api_key) || !nzchar(trimws(api_key))) {
      stop("`api_key` deve ser um texto nao vazio.", call. = FALSE)
    }
    api_key <- trimws(api_key)
    if (!grepl("^guest_", api_key) && !grepl("^[^:]+:[^:]+$", api_key)) {
      warning("A chave informada nao parece ter o formato usuario:uuid; confira em <https://mosqlimate.org/profile/auth>.",
              call. = FALSE)
    }
    return(api_key)
  }

  key <- getOption("mosqlimate.key")

  if (is.null(key) || !nzchar(key)) {
    key <- Sys.getenv("MOSQLIMATE_API_KEY", unset = "")
  }

  if (nzchar(key)) {
    return(key)
  }

  guest <- guest %||% getOption("mosqlimate.guest", TRUE)

  if (!isTRUE(guest)) {
    stop(
      "Chave de API do Mosqlimate nao encontrada.\n",
      "  1. Obtenha sua chave gratuita em <https://mosqlimate.org/profile/auth>.\n",
      "  2. Informe-a com mosqlimate_set_key(\"sua_chave\") ou defina a variavel ",
      "de ambiente MOSQLIMATE_API_KEY.\n",
      "  Sem cadastro, use create_guest_key() (limite de 100 requisicoes por dia).",
      call. = FALSE
    )
  }

  chave_convidado()
}

#' Obter (e reutilizar) uma chave temporária de convidado
#'
#' Cria uma chave de convidado na primeira chamada e a mantém em cache na
#' opção `mosqlimate.guest_key`, para não pedir uma nova a cada consulta.
#'
#' @return Texto com a chave de convidado.
#' @noRd
chave_convidado <- function() {
  key <- getOption("mosqlimate.guest_key")

  if (!is.null(key) && nzchar(key)) {
    return(key)
  }

  key <- create_guest_key(set = FALSE)
  options(mosqlimate.guest_key = key)

  message(
    "Nenhuma chave configurada: usando uma chave temporaria de convidado ",
    "(limite de 100 requisicoes por dia).\n",
    "  Para ampliar o limite, crie sua conta em ",
    "<https://mosqlimate.org/profile/auth> e use mosqlimate_set_key()."
  )

  key
}

#' Verificar se há chave de API configurada
#'
#' @return `TRUE` se uma chave estiver disponível (opção ou variável de
#'   ambiente), `FALSE` caso contrário.
#'
#' @examples
#' mosqlimate_has_key()
#'
#' @export
mosqlimate_has_key <- function() {
  key <- getOption("mosqlimate.key")
  if (is.null(key) || !nzchar(key)) {
    key <- Sys.getenv("MOSQLIMATE_API_KEY", unset = "")
  }
  nzchar(key)
}

#' Criar uma chave temporária (convidado)
#'
#' Solicita à API do Mosqlimate um usuário temporário e devolve a chave
#' correspondente, sem exigir cadastro. As chaves de convidado são limitadas a
#' 100 requisições por dia e não permitem baixar bases muito grandes; para uso
#' regular, prefira a chave da sua conta.
#'
#' Quando nenhuma chave está configurada, as funções de download já pedem uma
#' chave de convidado automaticamente; use esta função apenas para renová-la ou
#' para saber qual é.
#'
#' @param set Se `TRUE` (padrão), a chave obtida passa a ser usada na sessão
#'   atual por meio de [mosqlimate_set_key()].
#'
#' @return Texto com a chave temporária, de forma invisível quando `set = TRUE`.
#'
#' @seealso [mosqlimate_set_key()]
#'
#' @examples
#' \dontrun{
#' create_guest_key()
#' }
#'
#' @export
create_guest_key <- function(set = TRUE) {
  resp <- httr2::request("https://api.mosqlimate.org/api/user/create-temp-user/") |>
    httr2::req_method("POST") |>
    httr2::req_headers(Accept = "application/json") |>
    httr2::req_user_agent(user_agent()) |>
    httr2::req_retry(max_tries = 3, backoff = ~ 2) |>
    httr2::req_timeout(60) |>
    httr2::req_perform()

  payload <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  key <- payload$api_key %||% payload$key

  if (is.null(key) || !nzchar(key)) {
    stop("A API do Mosqlimate nao devolveu uma chave temporaria.", call. = FALSE)
  }

  if (isTRUE(set)) {
    options(mosqlimate.guest_key = NULL)
    mosqlimate_set_key(key)
    message("Chave temporaria criada e ativada nesta sessao.")
    return(invisible(key))
  }

  key
}
