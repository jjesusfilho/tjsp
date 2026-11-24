#' Estende o login do e-SAJ a uma consulta específica (cjpg, cjsg, cpopg, cposg)
#'
#' O [tjsp_autenticar()] faz o login no servidor central de autenticação do
#' TJSP (CAS, em `sajcas`) pedindo o tíquete apenas do portal (`/esaj`). Cada
#' consulta do e-SAJ é uma aplicação à parte e precisa do seu próprio tíquete:
#' sem ele, a sessão daquela consulta continua anônima, ainda que o login no
#' portal seja válido. Esta função pede ao CAS o tíquete da consulta indicada,
#' no mesmo handle `https://esaj.tjsp.jus.br` usado pelo login.
#'
#' @param servico Consulta a autenticar: "cjpg", "cjsg", "cpopg" ou "cposg".
#'
#' @return `TRUE` se a sessão do portal está autenticada e o CAS redirecionou
#'    para a consulta; `FALSE` caso contrário (por exemplo, sem login prévio).
#' @export
#'
#' @details A diferença é relevante no CJPG: em 23/11/2026, a busca pelos
#'    assuntos de crimes contra a ordem tributária com decisões de 2023 devolveu
#'    2.051 decisões numa sessão autenticada e 1.619 numa sessão anônima. O
#'    CJPG só exibe parte das decisões a usuários autenticados.
#'    [tjsp_baixar_cjpg()] chama esta função automaticamente quando há login.
#'
#' @examples
#' \dontrun{
#' tjsp_autenticar(metodo = "certificado")
#' tjsp_autenticar_servico("cjpg")
#' }
tjsp_autenticar_servico <- function(servico = c("cjpg", "cjsg", "cpopg", "cposg")) {

  servico <- match.arg(servico)

  if (!check_login()) {
    return(FALSE)
  }

  base <- "https://esaj.tjsp.jus.br/"

  resposta <- httr::GET(
    stringr::str_c(base, "sajcas/login"),
    query = list(service = stringr::str_c(base, servico, "/j_spring_cas_security_check")),
    httr::config(ssl_verifypeer = FALSE)
  )

  httr::status_code(resposta) == 200 &&
    startsWith(resposta$url, stringr::str_c(base, servico))
}
