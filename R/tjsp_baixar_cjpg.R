#' Baixa julgados de primeiro grau de São Paulo
#'
#' @param livre Busca livre. Usar os mesmos critérios da página.
#' @param aspas Lógico. Coloque TRUE se quiser colocar aspas nas busca livre.
#' @param processo Número do processo unificado. Pode colocar com pontos ou sem pontos.
#' @param foro Número do fórum
#' @param vara Número da vara
#' @param classe Número da classe processual
#' @param assunto Número do assunto
#' @param magistrado Código do magistrado
#' @param inicio Data inicial no formato "dd/mm/aaa"
#' @param fim  Data final no formato "dd/mm/aaaa" O lapso entre essas duas datas não deve passar de um ano.
#' @param diretorio Diretório onde serão armazenados os htmls.
#' @param paginas Páginas a serem baixadas
#' @param tentativas Número de vezes que a busca, ou o download de uma página,
#'    é repetido quando o CJPG responde vazio. Respostas vazias ("nenhum
#'    resultado" ou página sem decisões) são comuns, sobretudo em sessões
#'    autenticadas; entre as tentativas há pausas crescentes.
#' @param pausa Pausa, em segundos, antes da segunda tentativa; as seguintes
#'    aumentam proporcionalmente (pausa, 2 x pausa, 3 x pausa...).
#' @return Baixa os htmls com metadados das decisãoes de primeiro grau.
#'    Devolve, de forma invisível, o vetor das páginas que continuaram vazias
#'    depois de todas as tentativas (os arquivos delas são apagados). Baixe-as
#'    de novo informando-as em `paginas`.
#' @export
#'
#' @details
#' **Autentique-se antes de baixar.** O CJPG só exibe parte das decisões a
#' usuários autenticados. Em 23/11/2026, a busca pelos assuntos de crimes contra
#' a ordem tributária (3614 e filhos) com decisões de 2023 devolveu 2.051
#' decisões numa sessão autenticada e 1.619 numa sessão anônima, cerca de 20% a
#' menos. Em 2024 e 2025 a diferença foi parecida.
#'
#' O login feito por [tjsp_autenticar()] vale para o portal do e-SAJ, mas não
#' chega sozinho ao CJPG, que precisa do seu próprio tíquete do servidor de
#' autenticação (CAS). Quando há login, esta função pede esse tíquete
#' automaticamente, com [tjsp_autenticar_servico()]. Sem login, ela baixa
#' normalmente, mas avisa que o resultado pode estar incompleto.
#'
#' Não use o texto "Identificar-se" da página para saber se a sessão está
#' autenticada: a identificação é montada por um script à parte e o HTML traz
#' esse texto mesmo com login. Compare o total de resultados com o da busca
#' no navegador logado.
#'
#' Respostas vazias são comuns no CJPG, com ou sem login: a busca devolve
#' "nenhum resultado" depois de cerca de 30 segundos, ou a página vem sem
#' decisões. A função repete a busca e cada página (argumentos `tentativas` e
#' `pausa`), nunca grava página vazia (exceto se a busca inteira não tiver
#' resultado) e informa as páginas que faltaram.
#'
#' Com login, cada busca leva de 5 a 10 segundos (sem login, menos de 1). Os
#' cookies da sessão ficam no handle do httr para `https://esaj.tjsp.jus.br`;
#' por isso todas as requisições usam https.
#'
#' @examples
#' \dontrun{
#' tjsp_autenticar(metodo = "certificado")
#' tjsp_baixar_cjpg(assunto = 3614, inicio = "01/01/2023", fim = "31/12/2023")
#' }
#'
tjsp_baixar_cjpg <-
  function (livre = "",
            aspas = FALSE,
            processo = "",
            foro = "",
            vara = "",
            classe = "",
            assunto = "",
            magistrado = "",
            inicio = "",
            fim = "",
            diretorio = ".",
            paginas = NULL,
            tentativas = 5,
            pausa = 30)
  {
    if (aspas == TRUE) {
      livre <- deparse(livre)
    }
    httr::set_config(httr::config(ssl_verifypeer = FALSE))

    # O login do portal não vale para o CJPG sem o tíquete próprio (ver @details).
    if (tjsp_autenticar_servico("cjpg")) {
      message("Sess\u00e3o autenticada no CJPG.")
    } else {
      warning(
        "Sess\u00e3o n\u00e3o autenticada: o CJPG exibe menos decis\u00f5es a usu\u00e1rios an\u00f4nimos. ",
        "Chame tjsp_autenticar() antes de tjsp_baixar_cjpg().",
        call. = FALSE
      )
    }

    if (any(processo != "")) {
      processo <- processo %>%
        stringr::str_remove_all("\\D+") %>%
        stringr::str_pad(width = 20, "left", "0") %>%
        abjutils::build_id()
      unificado <- stringr::str_extract(processo, ".+?(?=\\.8\\.26)")
    }
    else {
      unificado <- ""
    }
    if (any(foro == "") && any(processo != "")) {
      foro <- stringr::str_extract(processo, "\\d{4}$")
    }
    classe <- paste0(classe, collapse = ",")
    assunto <- paste0(assunto, collapse = ",")
    magistrado <- paste0(magistrado, collapse = ",")
    if (any(magistrado != "")) {
      maiorAgente <- "2"
    }
    else {
      maiorAgente <- "0"
    }
    url_parseada <-
      list(
        scheme = "https",
        hostname = "esaj.tjsp.jus.br",
        port = NULL,
        path = "cjpg/pesquisar.do",
        query = list(
          conversationId = "",
          dadosConsulta.pesquisaLivre = livre,
          tipoNumero = "UNIFICADO",
          numeroDigitoAnoUnificado = unificado,
          foroNumeroUnificado = foro,
          dadosConsulta.nuProcesso = processo,
          dadosConsulta.nuProcessoAntigo = "",
          classeTreeSelection.values = classe,
          classeTreeSelection.text = "",
          assuntoTreeSelection.values = assunto,
          assuntoTreeSelection.text = "",
          agenteSelectedEntitiesList = "",
          contadoragente = "0",
          contadorMaioragente = maiorAgente,
          cdAgente = "",
          nmAgente = "",
          `dadosConsulta.agentes[0].cdAgente` = magistrado,
          `dadosConsulta.agentes[0].nmAgente` = "",
          dadosConsulta.dtInicio = inicio,
          dadosConsulta.dtFim = fim,
          varasTreeSelection.values = vara,
          varasTreeSelection.text = "",
          dadosConsulta.ordenacao = "DESC"
        )
      )
    if (any(magistrado == "")) {
      url_parseada$query$`dadosConsulta.agentes[0].cdAgente` <- NULL
      url_parseada$query$`dadosConsulta.agentes[0].nmAgente` <- NULL
    }
    class(url_parseada) <- "url"
    url <- httr::build_url(url_parseada)
    # O CJPG às vezes responde "nenhum resultado" por estouro de tempo; repete a busca.
    for (k in seq_len(tentativas)) {
      resposta <-
        httr::RETRY(
          "GET",
          url = url,
          httr::timeout(600),
          times = 5,
          quiet = TRUE
        )

      total <- resposta %>%
        httr::content(as = "text", encoding = "UTF-8") %>%
        xml2::read_html() %>%
        xml2::xml_find_first(xpath = "//*[@bgcolor='#EEEEEE']") %>%
        xml2::xml_text(trim = T) %>%
        stringr::str_extract("\\d+$") %>%
        as.numeric()

      if (!is.na(total) || !is.null(paginas)) break

      if (k < tentativas) {
        message("Busca sem resultado; repetindo em ", pausa * k, " s (tentativa ", k + 1, " de ", tentativas, ").")
        Sys.sleep(pausa * k)
      }
    }

    if (is.null(paginas)) {
      if (is.na(total)) {
        message("Nenhum resultado encontrado.")
        return(invisible(NULL))
      }
      paginas <- seq_len(ceiling(total / 10))
    }

    url_pagina <- function(p) {
      paste0("https://esaj.tjsp.jus.br/cjpg/trocarDePagina.do?pagina=", p, "&conversationId=")
    }

    # Número de decisões numa página baixada (0 se vazia ou ilegível).
    decisoes_na_pagina <- function(arquivo) {
      tryCatch(
        length(xml2::xml_find_all(xml2::read_html(arquivo), "//tr[@class='fundocinza1']")),
        error = function(e) 0L
      )
    }

    arquivo_da_pagina <- function(p) {
      hora <- stringr::str_replace_all(Sys.time(), "\\D", "_")
      if (inicio != "" & fim != "") {
        i <- lubridate::dmy(inicio) %>% stringr::str_replace_all("\\D", "_")
        f <- lubridate::dmy(fim) %>% stringr::str_replace_all("\\D", "_")
        file.path(diretorio, paste0(hora, "_inicio_", i, "_fim_", f, "_pagina_", p, ".html"))
      } else {
        file.path(diretorio, paste0(hora, "_pagina_", p, ".html"))
      }
    }

    # Baixa uma página e confere se veio com decisões; se não, repete com pausas
    # crescentes. Na última tentativa, refaz a busca, porque a paginação depende
    # da busca ativa na sessão. Devolve TRUE se a página foi gravada com decisões.
    baixar_pagina <- function(p) {
      arquivo <- arquivo_da_pagina(p)
      for (k in seq_len(tentativas)) {
        if (k == tentativas && tentativas > 1) {
          httr::RETRY("GET", url = url, httr::timeout(600), times = 5, quiet = TRUE)
        }
        ok <- tryCatch({
          httr::RETRY(
            "GET",
            url = url_pagina(p),
            quiet = TRUE,
            httr::write_disk(arquivo, overwrite = TRUE),
            httr::timeout(600),
            times = 5
          )
          decisoes_na_pagina(arquivo) > 0
        }, error = function(e) FALSE)
        if (ok) return(TRUE)
        if (k < tentativas) Sys.sleep(pausa * k)
      }
      unlink(arquivo)
      FALSE
    }

    pb <- progress::progress_bar$new(total = length(paginas))

    faltaram <- purrr::keep(paginas, function(p) {
      pb$tick()
      !baixar_pagina(p)
    })

    if (length(faltaram) > 0) {
      warning(
        length(faltaram), " p\u00e1gina(s) vieram vazias depois de ", tentativas,
        " tentativas: ", paste(faltaram, collapse = ", "),
        ". Baixe-as de novo com o argumento `paginas`.",
        call. = FALSE
      )
    }

    invisible(faltaram)
  }



#' @rdname tjsp_baixar_cjpg
#' @export
baixar_cjpg <- tjsp_baixar_cjpg
