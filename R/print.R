# Métodos de impressão e resumo --------------------------------------------

#' Imprimir um objeto `climateR_climate`
#'
#' Mostra um cabeçalho com período, municípios e variáveis, seguido das
#' primeiras e últimas linhas da série.
#'
#' @param x Objeto de classe `climateR_climate`.
#' @param n Número de linhas mostradas no início e no fim (padrão 5).
#' @param ... Argumentos ignorados.
#'
#' @return `x`, de forma invisível.
#'
#' @export
print.climateR_climate <- function(x, n = 5, ...) {
  info <- attr(x, "municipios")
  vars <- intersect(attr(x, "variaveis") %||% character(0), names(x))
  semanal <- !is.null(attr(x, "start_epiweek"))

  fonte <- attr(x, "fonte") %||% "ERA5-Land (Copernicus), media municipal"
  cat(sprintf("<climateR_climate> dados: %s\n", fonte))

  if (semanal) {
    cat(sprintf("  Semanas: %d a %d\n", attr(x, "start_epiweek"),
                attr(x, "end_epiweek")))
  } else {
    cat(sprintf("  Per\u00edodo: %s a %s\n",
                format(attr(x, "start_date")), format(attr(x, "end_date"))))
  }

  n_munis <- if (is.null(info)) 0L else nrow(info)
  cat(sprintf("  Munic\u00edpios: %d", n_munis))
  if (n_munis >= 1L && n_munis <= 3L) {
    cat(sprintf(" (%s)", paste(sprintf("%s - %s", info$municipio, info$uf),
                               collapse = "; ")))
  }
  cat("\n")

  cat(sprintf("  Vari\u00e1veis: %d (%s)\n", length(vars),
              paste(vars, collapse = ", ")))
  cat(sprintf("  Linhas: %d | valores ausentes: %d\n", nrow(x),
              attr(x, "n_missing") %||% NA_integer_))

  precip <- ""
  if (!is.null(attr(x, "precip_fixed"))) {
    precip <- sprintf(" | precipita\u00e7\u00e3o %s",
                      if (isTRUE(attr(x, "precip_fixed"))) "corrigida" else "legada")
  }
  cat(sprintf("  Download: %s%s\n",
              format(attr(x, "retrieved_at"), "%Y-%m-%d %H:%M"), precip))

  if (isTRUE(attr(x, "previsao"))) {
    cat(sprintf("  Previs\u00e3o: horizonte de %d dia(s)\n",
                attr(x, "horizonte") %||% NA_integer_))
  }
  if (isTRUE(attr(x, "sazonal"))) {
    cat(sprintf("  Sazonal: emiss\u00e3o %s | horizonte de %d m\u00eas(es)%s\n",
                format(attr(x, "emissao"), "%Y-%m"),
                attr(x, "horizonte") %||% NA_integer_,
                if (isTRUE(attr(x, "membros"))) " | 51 membros" else ""))
  }

  grade <- attr(x, "grade")
  if (!is.null(grade) && nrow(grade) == 1L) {
    elev <- if (is.na(grade$elevacao)) "" else sprintf(" (%s m)", format(round(grade$elevacao)))
    cat(sprintf("  Grade: %.2f, %.2f%s | modelo %s | fuso %s\n",
                grade$latitude, grade$longitude, elev,
                attr(x, "modelo") %||% "era5",
                attr(x, "timezone") %||% "UTC"))
  }

  cat("\n")

  y <- as.data.frame(x)
  n_linhas <- nrow(y)
  n_mostra <- min(n, n_linhas)

  print(utils::head(y, n_mostra), row.names = FALSE)

  if (n_linhas > 2 * n_mostra) {
    cat(sprintf("\n  ... %d linhas omitidas ...\n\n", n_linhas - 2 * n_mostra))
    print(utils::tail(y, n_mostra), row.names = FALSE)
  } else if (n_linhas > n_mostra) {
    cat("\n")
    print(utils::tail(y, n_linhas - n_mostra), row.names = FALSE)
  }

  invisible(x)
}

#' Resumir um objeto `climateR_climate`
#'
#' Calcula estatísticas descritivas de cada variável climática, por município.
#'
#' @param object Objeto de classe `climateR_climate`.
#' @param ... Argumentos ignorados.
#'
#' @return Data frame com `municipio`, `uf`, `variavel`, `n`, `n_na`, `min`,
#'   `q1`, `mediana`, `media`, `q3`, `max` e `desvio_padrao`.
#'
#' @export
summary.climateR_climate <- function(object, ...) {
  vars <- attr(object, "variaveis")
  vars <- intersect(vars, names(object))

  resumir <- function(sub) {
    lapply(vars, function(v) {
      x <- sub[[v]]
      qs <- stats::quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
      data.frame(
        municipio = sub$municipio[1],
        uf = sub$uf[1],
        variavel = v,
        n = sum(!is.na(x)),
        n_na = sum(is.na(x)),
        min = min(x, na.rm = TRUE),
        q1 = unname(qs[1]),
        mediana = unname(qs[2]),
        media = mean(x, na.rm = TRUE),
        q3 = unname(qs[3]),
        max = max(x, na.rm = TRUE),
        desvio_padrao = stats::sd(x, na.rm = TRUE),
        stringsAsFactors = FALSE
      )
    })
  }

  out <- do.call(rbind, lapply(split(object, object$geocodigo), function(sub) {
    do.call(rbind, resumir(sub))
  }))
  rownames(out) <- NULL
  out
}
