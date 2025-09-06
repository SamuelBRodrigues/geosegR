#' Preprocessamento dos Dados
#'
#' Essa função é responsável por fazer o tratamento de valores faltantes e seleção
#' das variáveis a partir dos dados brutos do Agregados do Setor Censitário.
#'
#' @param dados_brutos Dados bruto da base de Agregados do Setor Censitário.
#' @param dados_rm Dados contendo as Regiões Metropolitanas do Brasil.
#'
#' @returns Uma tabela com valores faltantes tratados e variáveis selecionadas.
#' @export
#'
#' @examples
#' \dontrun{
#'   AgregadosSetorCensitario <- readr::read_csv("caminho/dos/dados/do/AgregadosSetorCensitário")
#'   Composicao_RM_2024 <- readxl::read_xlsx("caminho/dos/dados/do/Composicao_RM_2024")
#'
#'   dados_tratados <- preprocessamento_dados(dados_brutos = AgregadosSetorCensitario,
#'                                            dados_rm = Composicao_RM_2024)
#' }
preprocessamento_dados <- function(dados_brutos, dados_rm){

  dados_tratados <- dados_brutos %>%
    # Tratamento de variáveis faltantes
    dplyr::filter(!is.na(pop_total)) %>%
    # Tratamento para os tipos variáveis
    dplyr::mutate(
      across(
        starts_with("CD"),
        ~ as.character(.)
      )
    ) %>%
    dplyr::mutate(
      across(
        c("masculino", "feminino", "preta", "amarelo", "pardo", "indigena"),
        ~ as.integer(.)
      )
    ) %>%
    dplyr::mutate(
      across(
        starts_with("pop"),
        ~ as.numeric(.)
      )
    ) %>%
    dplyr::mutate(
      across(
        starts_with("V01"),
        ~ as.numeric(.)
      )
    ) %>%
    dplyr::rename(
      "branca" = pop_branca,
      "homem_branca" = pop_homem_branca,
      "feminina_branca" = pop_feminina_branca,
      "homem_preta" = pop_homem_preta,
      "feminina_preta" = pop_feminina_preta,
      "homem_parda" = pop_homem_parda,
      "feminina_parda" = pop_feminina_parda,
      "homem_amarela" = V01324,
      "homem_indigena" = V01326,
      "feminina_amarela" = V01329,
      "feminina_indigena" = V01331
    ) %>%
    dplyr::mutate(
      amarelo = dplyr::case_when(
        is.na(amarelo) ~ pop_total - preta - indigena - branca - pardo,
        .default = amarelo
      ),
      preta = dplyr::case_when(
        is.na(preta) ~ pop_total - amarelo - indigena - branca - pardo,
        .default = preta
      ),
      indigena = dplyr::case_when(
        is.na(indigena) ~ pop_total - preta - amarelo - branca - pardo,
        .default = indigena
      ),
      branca = dplyr::case_when(
        is.na(branca) ~ pop_total - preta - indigena - amarelo - pardo,
        .default = branca
      ),
      pardo = dplyr::case_when(
        is.na(pardo) ~ pop_total - preta - indigena - branca - pardo,
        .default = pardo
      ),
      masculino = dplyr::case_when(
        is.na(masculino) ~ pop_total - feminino,
        .default = masculino
      ),
      feminino = dplyr::case_when(
        is.na(feminino) ~ pop_total - masculino,
        .default = feminino
      ),
      homem_branca = dplyr::case_when(
        is.na(homem_branca) ~ branca - feminina_branca,
        .default = homem_branca
      ),
      feminina_branca = dplyr::case_when(
        is.na(feminina_branca) ~ branca - homem_branca,
        .default = feminina_branca
      ),
      homem_parda = dplyr::case_when(
        is.na(homem_parda) ~ pardo - feminina_parda,
        .default = homem_parda
      ),
      feminina_parda = dplyr::case_when(
        is.na(feminina_parda) ~ pardo - homem_parda,
        .default = feminina_parda
      ),
      homem_preta = dplyr::case_when(
        is.na(homem_preta) ~ preta - feminina_preta,
        .default = homem_preta
      ),
      feminina_preta = dplyr::case_when(
        is.na(feminina_preta) ~ preta - homem_preta,
        .default = feminina_preta
      ),
      homem_amarela = dplyr::case_when(
        is.na(homem_amarela) ~ amarelo - feminina_amarela,
        .default = homem_amarela
      ),
      feminina_amarela = dplyr::case_when(
        is.na(feminina_amarela) ~ amarelo - homem_amarela,
        .default = feminina_amarela
      ),
      homem_indigena = dplyr::case_when(
        is.na(homem_indigena) ~ indigena - feminina_indigena,
        .default = homem_indigena
      ),
      feminina_indigena = dplyr::case_when(
        is.na(feminina_indigena) ~ indigena - homem_indigena,
        .default = feminina_indigena
      )
    ) %>%
    dplyr::select(
      CD_REGIAO, NM_REGIAO, CD_UF, CD_RGI, NM_RGI,NM_UF, CD_MUN, NM_MUN_1, CD_setor,
      AREA_KM2, CD_TIPO, CD_SIT, SITUACAO, pop_total, masculino, feminino, preta, homem_preta,
      feminina_preta, amarelo, homem_amarela, feminina_amarela, pardo,
      homem_parda, feminina_parda, indigena, homem_indigena, feminina_indigena,
      branca, homem_branca, feminina_branca, V06001, V06002, V06003,
      media_renda, variancia_renda
    )
  
  dados_rm_selecionados <- dados_rm |> 
    dplyr::filter(
      stringr::str_detect(LABEL_CATMETROPOL, "^RM") 
    ) |> 
    dplyr::select(
      "CD_MUN" = COD_MUN, "NM_RM" = LABEL_CATMETROPOL, "CD_RM" = COD_CATMETROPOL
    ) |> 
    dplyr::distinct(CD_MUN, NM_RM, CD_RM)

  dados_preprocessados <- dplyr::left_join(
    dados_tratados,
    dados_rm_selecionados,
    by = dplyr::join_by(CD_MUN)
  )

  return(dados_preprocessados)

}
