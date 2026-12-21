# Visualização -------------------------------------------------------------

#' Converter o objeto em formato longo
#'
#' @param x Objeto `climateR_climate`.
#' @param vars Variáveis a incluir.
#'
#' @return Data frame com `data`, `valor`, `variavel`, `municipio` e `uf`.
#' @noRd
to_long <- function(x, vars) {
  eixo <- if ("date" %in% names(x)) "date" else "epiweek"
  valores <- lapply(vars, function(v) {
    data.frame(
      data = x[[eixo]],
      valor = x[[v]],
      variavel = v,
      municipio = x$municipio,
      uf = x$uf,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, valores)
  out$variavel <- factor(out$variavel, levels = vars)
  out
}

#' Gráficos de séries climáticas
#'
#' Desenha as séries temporais ou um mapa de calor (matriz dia por município)
#' das variáveis de um objeto `climateR_climate`.
#'
#' @param x Objeto de classe `climateR_climate`.
#' @param type Tipo de gráfico: `"serie"` (padrão) ou `"calor"`.
#' @param variables Variáveis a plotar. Se `NULL`, usa as variáveis do objeto.
#' @param ... Argumentos ignorados.
#'
#' @return Um objeto `ggplot`.
#'
#' @details
#' Requer o pacote `ggplot2`, sugerido (não obrigatório) na instalação.
#'
#' @examples
#' \dontrun{
#' rio <- get_climate("2023-01-01", "2023-12-31", municipio = "Rio de Janeiro")
#' plot(rio)
#' plot(rio, type = "calor", variables = "precip_tot")
#' }
#'
#' @export
plot.climateR_climate <- function(x, type = c("serie", "calor"),
                                    variables = NULL, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("O pacote 'ggplot2' e necessario para gerar graficos. Instale com install.packages(\"ggplot2\").",
         call. = FALSE)
  }

  type <- match.arg(type)
  vars <- variables %||% attr(x, "variaveis")
  vars <- intersect(vars, names(x))

  if (!length(vars)) {
    stop("Nenhuma variavel valida para plotar.", call. = FALSE)
  }

  dic <- if ("temp_min_avg" %in% names(x)) climate_variables_weekly() else climate_variables()
  unidades <- stats::setNames(dic$unidade, dic$variavel)
  rotulos <- stats::setNames(
    sprintf("%s (%s)", dic$variavel, dic$unidade),
    dic$variavel
  )

  longo <- to_long(x, vars)
  longo <- longo[!is.na(longo$valor), , drop = FALSE]

  eixo_x <- if ("date" %in% names(x)) "date" else "epiweek"

  if (type == "serie") {
    p <- ggplot2::ggplot(
      longo,
      ggplot2::aes(x = data, y = valor, colour = municipio)
    ) +
      ggplot2::geom_line(linewidth = 0.35, na.rm = TRUE) +
      ggplot2::facet_wrap(~variavel, scales = "free_y", ncol = 2,
                          labeller = ggplot2::labeller(variavel = rotulos)) +
      ggplot2::labs(x = NULL, y = NULL, colour = "Munic\u00edpio",
                    title = "S\u00e9ries clim\u00e1ticas di\u00e1rias - ERA5-Land (m\u00e9dia municipal)",
                    caption = "Fonte: rean\u00e1lise ERA5-Land (Copernicus), m\u00e9dia por munic\u00edpio.") +
      ggplot2::theme_bw(base_size = 10) +
      ggplot2::theme(legend.position = "bottom")
  } else {
    p <- ggplot2::ggplot(
      longo,
      ggplot2::aes(x = data, y = municipio, fill = valor)
    ) +
      ggplot2::geom_tile() +
      ggplot2::facet_wrap(~variavel, scales = "free_y", ncol = 1,
                          labeller = ggplot2::labeller(variavel = rotulos)) +
      ggplot2::scale_fill_viridis_c(na.value = "grey90") +
      ggplot2::labs(x = NULL, y = NULL, fill = NULL,
                    title = "Matriz de valores di\u00e1rios - ERA5-Land (m\u00e9dia municipal)",
                    caption = "Fonte: rean\u00e1lise ERA5-Land (Copernicus), m\u00e9dia por munic\u00edpio.") +
      ggplot2::theme_bw(base_size = 10)
  }

  if (eixo_x == "epiweek") {
    p <- p + ggplot2::labs(x = "Semana epidemiol\u00f3gica (AAAASS)")
  }

  p
}

#' Exportar uma série climática
#'
#' Grava o objeto `climateR_climate` em CSV ou RDS, com a opção de um arquivo
#' de metadados ao lado.
#'
#' @param x Objeto `climateR_climate`.
#' @param file Caminho do arquivo de saída.
#' @param format Formato: `"csv"` (padrão) ou `"rds"`.
#' @param sep Separador do CSV (padrão `","`). Use `";"` para abrir no Excel
#'   em português.
#' @param dec Separador decimal do CSV (padrão `"."`). Use `","` junto com
#'   `sep = ";"`.
#' @param metadata Se `TRUE` (padrão), grava também um `.json` com os atributos
#'   da consulta.
#'
#' @return O caminho do arquivo, de forma invisível.
#'
#' @examples
#' \dontrun{
#' rio <- get_climate("2023-01-01", "2023-03-31", municipio = "Rio de Janeiro")
#' export_climate(rio, "rio_clima_2023.csv", sep = ";", dec = ",")
#' }
#'
#' @export
export_climate <- function(x, file, format = c("csv", "rds"),
                           sep = ",", dec = ".", metadata = TRUE) {
  format <- match.arg(format)
  dados <- as.data.frame(x)
  class(dados) <- "data.frame"

  if (format == "csv") {
    utils::write.table(dados, file, row.names = FALSE, sep = sep, dec = dec,
                       na = "", quote = FALSE)
  } else {
    saveRDS(x, file)
  }

  if (isTRUE(metadata)) {
    meta <- list(
      fonte = attr(x, "fonte"),
      start_date = as.character(attr(x, "start_date")),
      end_date = as.character(attr(x, "end_date")),
      start_epiweek = attr(x, "start_epiweek"),
      end_epiweek = attr(x, "end_epiweek"),
      municipios = attr(x, "municipios"),
      variaveis = attr(x, "variaveis"),
      precip_fixed = attr(x, "precip_fixed"),
      retrieved_at = as.character(attr(x, "retrieved_at")),
      n_linhas = nrow(x),
      n_ausentes = attr(x, "n_missing")
    )
    meta <- Filter(Negate(is.null), meta)
    jsonlite::write_json(meta, paste0(tools::file_path_sans_ext(file), ".json"),
                         auto_unbox = TRUE, pretty = TRUE)
  }

  invisible(file)
}
