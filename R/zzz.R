#' Mensagem de inicialização
#'
#' Mostra a versão carregada e a fonte padrão da previsão sazonal, para
#' distinguir rapidamente instalações antigas (que iam direto ao CDS).
#'
#' @param libname Diretório da biblioteca.
#' @param pkgname Nome do pacote.
#'
#' @return Chamado por efeito colateral; invisível.
#' @noRd
.onAttach <- function(libname, pkgname) {
  versao <- tryCatch(as.character(utils::packageVersion(pkgname)),
                     error = function(e) "?")
  packageStartupMessage(sprintf(
    paste0("climateR %s: previsao sazonal sem chave por padrao ",
           "(Open-Meteo/SEAS5); CDS so com fonte = \"cds\" e token."),
    versao
  ))
}

utils::globalVariables(c("openmeteo_variaveis", "municipios", "data",
                         "valor", "municipio"))
