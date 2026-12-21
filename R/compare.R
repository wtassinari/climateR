# Comparação entre previsão e série observada -------------------------------

#' Comparar a previsão sazonal com a série histórica
#'
#' Coloca lado a lado a previsão mensal (de [get_forecast_seasonal()] ou
#' [get_forecast()]) e a climatologia mensal calculada a partir da série
#' diária de [get_climate()], devolvendo também as anomalias previstas.
#'
#' @param historico Data frame de classe `climateR_climate` com série diária
#'   (`date`, `temp_med`, `precip_tot`), como o devolvido por [get_climate()].
#' @param previsto Data frame mensal de [get_forecast_seasonal()], com
#'   `date`, `temp_med` e/ou `precip_tot`.
#' @param base Opcional. Anos usados na climatologia. Se `NULL`, usa todos os
#'   anos do histórico anteriores ao ano da previsão.
#'
#' @return Data frame de classe `climate_comparison` com uma linha por mês
#'   previsto:
#'   `mes`, `mes_nome`, `temp_obs`, `temp_prev`, `temp_anom`, `chuva_obs`,
#'   `chuva_prev`, `chuva_anom` e `n_anos`.
#'
#' @details
#' A climatologia é a média, sobre os anos de `base`, da temperatura média
#' mensal e do total de chuva de cada mês. A anomalia é a diferença entre o
#' valor previsto e essa climatologia. Como a previsão sazonal é mensal e a
#' série histórica é diária, a comparação é feita no mês calendário.
#'
#' @seealso [get_forecast_seasonal()], [get_climate()]
#'
#' @examples
#' \dontrun{
#' historico <- get_climate("2015-01-01", "2025-12-31",
#'                          geocode = 3304557,
#'                          variables = c("temperatura", "precipitacao"))
#' sazonal <- get_forecast_seasonal(geocode = 3304557, meses = 6)
#' comparar <- compare_forecasts(historico, sazonal)
#' comparar
#' }
#'
#' @export
compare_forecasts <- function(historico, previsto, base = NULL) {

  if (!is.data.frame(historico) || !all(c("date", "temp_med") %in% names(historico))) {
    stop("`historico` deve ser uma serie diaria com `date` e `temp_med`, como a de get_climate().",
         call. = FALSE)
  }
  if (!is.data.frame(previsto) || !"date" %in% names(previsto)) {
    stop("`previsto` deve ter uma coluna `date`, como o objeto de get_forecast_seasonal().",
         call. = FALSE)
  }

  historico$ano <- as.integer(format(historico$date, "%Y"))
  historico$mes <- as.integer(format(historico$date, "%m"))

  if (is.null(base)) {
    base <- sort(unique(historico$ano))
    base <- base[base < min(as.integer(format(previsto$date, "%Y")))]
    if (!length(base)) {
      stop("Nao ha anos anteriores ao da previsao para calcular a climatologia; informe `base`.",
           call. = FALSE)
    }
  }

  base <- as.integer(base)
  hist_base <- historico[historico$ano %in% base, , drop = FALSE]

  temp_mensal <- stats::aggregate(temp_med ~ ano + mes, hist_base, mean,
                                  na.rm = TRUE)
  clim_temp <- stats::aggregate(temp_med ~ mes, temp_mensal, mean, na.rm = TRUE)
  names(clim_temp)[2] <- "temp_obs"

  clim <- clim_temp

  if ("precip_tot" %in% names(hist_base)) {
    chuva_mensal <- stats::aggregate(precip_tot ~ ano + mes, hist_base, sum,
                                     na.rm = TRUE)
    clim_chuva <- stats::aggregate(precip_tot ~ mes, chuva_mensal, mean,
                                   na.rm = TRUE)
    names(clim_chuva)[2] <- "chuva_obs"
    clim <- merge(clim, clim_chuva, by = "mes", all = TRUE)
  }

  clim$n_anos <- as.integer(
    table(temp_mensal$mes)[as.character(clim$mes)]
  )

  prev <- data.frame(mes = as.integer(format(previsto$date, "%m")),
                     stringsAsFactors = FALSE)
  if ("temp_med" %in% names(previsto)) prev$temp_prev <- previsto$temp_med
  if ("precip_tot" %in% names(previsto)) prev$chuva_prev <- previsto$precip_tot

  out <- merge(clim, prev, by = "mes", all.x = TRUE, sort = TRUE)
  # só os meses previstos, na ordem do horizonte (que pode cruzar o ano)
  out <- out[out$mes %in% prev$mes, , drop = FALSE]
  out <- out[order(match(out$mes, prev$mes)), , drop = FALSE]

  if ("temp_prev" %in% names(out)) {
    out$temp_anom <- out$temp_prev - out$temp_obs
  }
  if ("chuva_prev" %in% names(out)) {
    out$chuva_anom <- out$chuva_prev - out$chuva_obs
  }

  nomes <- c("Janeiro", "Fevereiro", "Mar\u00e7o", "Abril", "Maio", "Junho",
             "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro")
  out$mes_nome <- nomes[out$mes]

  ordem <- c("mes", "mes_nome", "temp_obs", "temp_prev", "temp_anom",
             "chuva_obs", "chuva_prev", "chuva_anom", "n_anos")
  out <- out[, intersect(ordem, names(out)), drop = FALSE]
  rownames(out) <- NULL

  attr(out, "base") <- base
  attr(out, "emissao") <- attr(previsto, "emissao")
  class(out) <- c("climate_comparison", "data.frame")
  out
}

#' Imprimir a comparação entre previsão e climatologia
#'
#' @param x Objeto de classe `climate_comparison`.
#' @param ... Argumentos ignorados.
#'
#' @return `x`, de forma invisível.
#'
#' @export
print.climate_comparison <- function(x, ...) {
  emissao <- attr(x, "emissao")
  base <- attr(x, "base")

  cat("<climate_comparison> previs\u00e3o x climatologia\n")
  if (!is.null(emissao)) {
    cat(sprintf("  Emiss\u00e3o: %s\n", format(emissao, "%Y-%m")))
  }
  if (!is.null(base)) {
    cat(sprintf("  Climatologia: %d a %d (%d anos)\n", min(base), max(base),
                length(base)))
  }
  cat("\n")

  y <- as.data.frame(x)
  for (col in c("temp_obs", "temp_prev", "temp_anom", "chuva_obs",
                "chuva_prev", "chuva_anom")) {
    if (col %in% names(y)) y[[col]] <- round(y[[col]], 1)
  }

  print(y, row.names = FALSE)
  invisible(x)
}
