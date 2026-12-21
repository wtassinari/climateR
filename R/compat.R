# Compatibilidade com objetos criados nas versoes 0.1 a 0.3.x, que ainda
# carregam as classes antigas `mosqlimate_climate` e `mosqlimate_vegetation`.
# Novos objetos usam `climateR_climate` e `climateR_vegetation`.

#' Métodos das classes antigas
#'
#' Até a versão 0.3.x os objetos eram das classes `mosqlimate_climate` e
#' `mosqlimate_vegetation`. A partir da 0.4.0 passaram a se chamar
#' `climateR_climate` e `climateR_vegetation`, e estes métodos apenas
#' repassam a chamada para os métodos novos, para que objetos salvos com
#' `saveRDS()` continuem imprimindo, resumindo e plotando.
#'
#' @param x,object,n,... Argumentos repassados ao método equivalente da classe
#'   nova.
#'
#' @return O mesmo resultado do método correspondente de `climateR_climate` ou
#'   `climateR_vegetation`.
#'
#' @name classes-antigas
#' @keywords internal
NULL

#' @rdname classes-antigas
#' @export
print.mosqlimate_climate <- function(x, n = 5, ...) {
  print.climateR_climate(x, n = n, ...)
}

#' @rdname classes-antigas
#' @export
summary.mosqlimate_climate <- function(object, ...) {
  summary.climateR_climate(object, ...)
}

#' @rdname classes-antigas
#' @export
plot.mosqlimate_climate <- function(x, ...) {
  plot.climateR_climate(x, ...)
}

#' @rdname classes-antigas
#' @export
`[.mosqlimate_climate` <- function(x, ...) {
  `[.climateR_climate`(x, ...)
}

#' @rdname classes-antigas
#' @export
print.mosqlimate_vegetation <- function(x, n = 5, ...) {
  print.climateR_vegetation(x, n = n, ...)
}

#' @rdname classes-antigas
#' @export
summary.mosqlimate_vegetation <- function(object, ...) {
  summary.climateR_vegetation(object, ...)
}

#' @rdname classes-antigas
#' @export
plot.mosqlimate_vegetation <- function(x, ...) {
  plot.climateR_vegetation(x, ...)
}
