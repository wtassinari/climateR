# Subconjuntos -------------------------------------------------------------

#' Subconjunto de uma série do Mosqlimate
#'
#' Mantém os atributos (período, municípios, variáveis, fonte) e a classe
#' `climateR_climate` ao selecionar linhas ou colunas, de modo que
#' `print()`, `summary()` e `plot()` continuem funcionando.
#'
#' @param x Objeto de classe `climateR_climate`.
#' @param i,j Índices de linhas e colunas, como em um `data.frame`.
#' @param ... Argumentos adicionais.
#' @param drop Se `TRUE`, simplifica o resultado quando possível.
#'
#' @return Subconjunto com a mesma classe e os mesmos metadados.
#'
#' @export
`[.climateR_climate` <- function(x, i, j, ..., drop = FALSE) {
  meta <- attributes(x)
  y <- NextMethod("[", drop = drop)

  if (is.data.frame(y)) {
    for (nm in c("start_date", "end_date", "start_epiweek", "end_epiweek",
                 "municipios", "variaveis", "fonte", "precip_fixed",
                 "retrieved_at", "n_missing")) {
      if (!is.null(meta[[nm]])) {
        attr(y, nm) <- meta[[nm]]
      }
    }
    class(y) <- class(x)
  }

  y
}
