# Métodos para séries de vegetação -----------------------------------------

#' Imprimir um objeto `climateR_vegetation`
#'
#' @param x Objeto de classe `climateR_vegetation`.
#' @param n Número de linhas mostradas no início e no fim (padrão 5).
#' @param ... Argumentos ignorados.
#'
#' @return `x`, de forma invisível.
#'
#' @export
print.climateR_vegetation <- function(x, n = 5, ...) {
  info <- attr(x, "municipios")

  cat("<climateR_vegetation> \u00edndices de vegeta\u00e7\u00e3o - MOD13Q1 v6.1 (MODIS/Terra)\n")
  cat(sprintf("  Per\u00edodo: %s a %s\n",
              format(attr(x, "start_date")), format(attr(x, "end_date"))))

  n_munis <- if (is.null(info)) 0L else nrow(info)
  cat(sprintf("  Munic\u00edpios: %d", n_munis))
  if (n_munis >= 1L && n_munis <= 3L) {
    cat(sprintf(" (%s)", paste(sprintf("%s - %s", info$municipio, info$uf),
                               collapse = "; ")))
  }
  cat("\n")

  indices <- if ("attribute" %in% names(x)) unique(x$attribute) else
    setdiff(names(x), c("date", "geocodigo", "municipio", "uf", "collection"))
  cat(sprintf("  \u00cdndices: %s\n", paste(indices, collapse = ", ")))
  cat(sprintf("  Linhas: %d | valores ausentes: %d\n", nrow(x),
              attr(x, "n_missing") %||% NA_integer_))
  cat(sprintf("  Download: %s\n",
              format(attr(x, "retrieved_at"), "%Y-%m-%d %H:%M")))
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

#' Resumir um objeto `climateR_vegetation`
#'
#' @param object Objeto de classe `climateR_vegetation`.
#' @param ... Argumentos ignorados.
#'
#' @return Data frame com `municipio`, `uf`, `indice`, `n`, `min`, `mediana`,
#'   `media`, `max` e `desvio_padrao` (das estatísticas espaciais baixadas).
#'
#' @export
summary.climateR_vegetation <- function(object, ...) {
  est <- intersect(attr(object, "variaveis") %||% "mean", names(object))
  est <- est[1]

  if ("attribute" %in% names(object)) {
    longo <- data.frame(
      municipio = object$municipio,
      uf = object$uf,
      indice = object$attribute,
      valor = object[[est]],
      stringsAsFactors = FALSE
    )
  } else {
    indices <- setdiff(names(object),
                       c("date", "geocodigo", "municipio", "uf", "collection"))
    longo <- do.call(rbind, lapply(indices, function(ind) {
      data.frame(
        municipio = object$municipio,
        uf = object$uf,
        indice = ind,
        valor = object[[ind]],
        stringsAsFactors = FALSE
      )
    }))
  }

  grupos <- split(longo, paste(longo$municipio, longo$indice))

  out <- do.call(rbind, lapply(grupos, function(sub) {
    data.frame(
      municipio = sub$municipio[1],
      uf = sub$uf[1],
      indice = sub$indice[1],
      n = sum(!is.na(sub$valor)),
      min = min(sub$valor, na.rm = TRUE),
      mediana = stats::median(sub$valor, na.rm = TRUE),
      media = mean(sub$valor, na.rm = TRUE),
      max = max(sub$valor, na.rm = TRUE),
      desvio_padrao = stats::sd(sub$valor, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))

  rownames(out) <- NULL
  out
}

#' Gráficos de índices de vegetação
#'
#' @param x Objeto de classe `climateR_vegetation`.
#' @param type Tipo de gráfico: `"serie"` (padrão) ou `"calor"`.
#' @param variables Índices a plotar. Se `NULL`, todos.
#' @param ... Argumentos ignorados.
#'
#' @return Um objeto `ggplot`.
#'
#' @examples
#' \dontrun{
#' ndvi <- get_vegetation("2022-01-01", "2023-12-31", municipio = "Rio de Janeiro")
#' plot(ndvi)
#' }
#'
#' @export
plot.climateR_vegetation <- function(x, type = c("serie", "calor"),
                                       variables = NULL, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("O pacote 'ggplot2' e necessario para gerar graficos. Instale com install.packages(\"ggplot2\").",
         call. = FALSE)
  }

  type <- match.arg(type)
  est <- intersect(attr(x, "variaveis") %||% "mean", names(x))[1]

  largo <- "attribute" %in% names(x)
  indices <- if (largo) unique(x$attribute) else
    setdiff(names(x), c("date", "geocodigo", "municipio", "uf", "collection"))

  indices <- variables %||% indices
  indices <- intersect(indices, if (largo) unique(x$attribute) else names(x))

  if (!length(indices)) {
    stop("Nenhum indice valido para plotar.", call. = FALSE)
  }

  if (largo) {
    longo <- do.call(rbind, lapply(indices, function(ind) {
      sub <- x[x$attribute == ind, , drop = FALSE]
      data.frame(data = sub$date, valor = sub[[est]], indice = ind,
                 municipio = sub$municipio, stringsAsFactors = FALSE)
    }))
  } else {
    longo <- do.call(rbind, lapply(indices, function(ind) {
      data.frame(data = x$date, valor = x[[ind]], indice = ind,
                 municipio = x$municipio, stringsAsFactors = FALSE)
    }))
  }

  longo$indice <- factor(longo$indice, levels = indices)
  longo <- longo[!is.na(longo$valor), , drop = FALSE]

  if (type == "serie") {
    p <- ggplot2::ggplot(
      longo,
      ggplot2::aes(x = data, y = valor, colour = municipio)
    ) +
      ggplot2::geom_point(size = 1.6, na.rm = TRUE) +
      ggplot2::geom_line(linewidth = 0.3, na.rm = TRUE) +
      ggplot2::facet_wrap(~indice, scales = "free_y", ncol = 2) +
      ggplot2::labs(x = NULL, y = est, colour = "Munic\u00edpio",
                    title = "\u00cdndices de vegeta\u00e7\u00e3o - MOD13Q1 (MODIS/Terra)",
                    caption = "Fonte: MODIS MOD13Q1 v6.1 (INPE WTSS), m\u00e9dia por munic\u00edpio.") +
      ggplot2::theme_bw(base_size = 10) +
      ggplot2::theme(legend.position = "bottom")
  } else {
    p <- ggplot2::ggplot(
      longo,
      ggplot2::aes(x = data, y = municipio, fill = valor)
    ) +
      ggplot2::geom_tile() +
      ggplot2::facet_wrap(~indice, scales = "free_y", ncol = 1) +
      ggplot2::scale_fill_viridis_c(na.value = "grey90") +
      ggplot2::labs(x = NULL, y = NULL, fill = est,
                    title = "\u00cdndices de vegeta\u00e7\u00e3o - MOD13Q1 (MODIS/Terra)",
                    caption = "Fonte: MODIS MOD13Q1 v6.1 (INPE WTSS), m\u00e9dia por munic\u00edpio.") +
      ggplot2::theme_bw(base_size = 10)
  }

  p
}
