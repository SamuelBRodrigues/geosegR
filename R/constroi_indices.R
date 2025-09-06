#' Constrói Índices
#'
#' Essa função é responsável por construir os Índices de Dissimilaridade (Índice
#' de Duncan) para Raça/Cor e Raça/Cor por sexo.
#'
#' @param tabela_tratada Tabela com os dados tratados e limpos pela função `preprocessamento_dados`.
#' @param nivel_geografico Nível geográfico em que os dados serão calculados.
#' `NM` para `Município`, `RM` para `Região Metropolitana`, `UF` para `Unidades Federativas`.
#' `RG` para `Região` e `NULL` para `País`.
#'
#' @returns Uma tabela com os Índices de Duncan calculados para o nível geográfico
#' passado na função. A tabela conta com as colunas:
#' \describe{
#'  \item{NV_GEO}{Nível Geográfico}
#'  \item{CD_REGIAO}{Codigo da Região}
#'  \item{NM_REGIAO}{Nome da Região}
#'  \item{CD_UF}{Codigo da UF}
#'  \item{NM_UF}{Nome da UF}
#'  \item{CD_RM}{Codigo da Região Metropolitana}
#'  \item{NM_RM}{Nome da Região Metropolitana}
#'  \item{CD_MUN}{Codigo do Município}
#'  \item{NM_MUN_1}{Nome do Município}
#'  \item{pop_total}{População Total para o respectivo do Nível Geográfico}
#'  \item{pop_branca}{População Total que declarou Raça/Cor Branca para o respectivo Nível Geográfico}
#'  \item{pop_nao_branca}{População Total que declarou Raça/Cor Preta ou Pardo para o respectivo Nível Geográfico}
#'  \item{D_indice_nao_branca}{Índice de Duncan calculado para população que declarou Raça/Cor Preta ou Pardo para o respectivo Nível Geográfico}
#'  \item{pop_preta}{População Total que declarou Raça/Cor Preta para o respectivo no Nível Geográfico}
#'  \item{D_indice_nao_branca}{Índice de Duncan calculado para população que declarou Raça/Cor Preta para o respectivo Nível Geográfico}
#'  \item{pop_pardo}{População Total que declarou Raça/Cor Pardo para o respectivo no Nível Geográfico}
#'  \item{D_indice_nao_branca}{Índice de Duncan calculado para população que declarou Raça/Cor Pardo para o respectivo Nível Geográfico}
#'  \item{pop_indigena}{População Total que declarou Raça/Cor Indígena para o respectivo no Nível Geográfico}
#'  \item{D_indice_indigena}{Índice de Duncan calculado para população que declarou Raça/Cor Indígena para o respectivo Nível Geográfico}
#'  \item{pop_amarelo}{População Total que declarou Raça/Cor Amarelo para o respectivo no Nível Geográfico}
#'  \item{D_indice_amarelo}{Índice de Duncan calculado para população que declarou Raça/Cor Amarelo para o respectivo Nível Geográfico}
#'  \item{pop_homem_branca}{População Total que declarou Raça/Cor Branca e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{pop_feminina_branca}{População Total que declarou Raça/Cor Branca e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{pop_homem_nao_branca}{População Total que declarou Raça/Cor Preta ou Pardo e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{pop_feminina_nao_branca}{População Total que declarou Raça/Cor Preta ou Pardo e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{D_indice_homem_nao_branca}{Índice de Duncan calculado para população que declarou Raça/Cor Preta ou Pardo e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{D_indice_feminina_nao_branca}{Índice de Duncan calculado para população que declarou Raça/Cor Preta ou Pardo e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{pop_homem_preta}{População Total que declarou Raça/Cor Preta e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{pop_feminina_preta}{População Total que declarou Raça/Cor Preta e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{D_indice_homem_preta}{Índice de Duncan calculado para população que declarou Raça/Cor Preta e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{D_indice_feminina_preta}{Índice de Duncan calculado para população que declarou Raça/Cor Preta e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{pop_homem_parda}{População Total que declarou Raça/Cor Parda e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{pop_feminina_parda}{População Total que declarou Raça/Cor Parda e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{D_indice_homem_parda}{Índice de Duncan calculado para população que declarou Raça/Cor Parda e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{D_indice_feminina_parda}{Índice de Duncan calculado para população que declarou Raça/Cor Parda e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{pop_homem_indigena}{População Total que declarou Raça/Cor Indígena e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{pop_feminina_indigena}{População Total que declarou Raça/Cor Indígena e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{D_indice_homem_indigena}{Índice de Duncan calculado para população que declarou Raça/Cor Indígena e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{D_indice_feminina_indigena}{Índice de Duncan calculado para população que declarou Raça/Cor Indígena e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{pop_homem_amarela}{População Total que declarou Raça/Cor Amarelo e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{pop_feminina_amarela}{População Total que declarou Raça/Cor Amarelo e Sexo Feminino para o respectivo Nível Geográfico}
#'  \item{D_indice_homem_amarela}{Índice de Duncan calculado para população que declarou Raça/Cor Amarelo e Sexo Masculino para o respectivo Nível Geográfico}
#'  \item{D_indice_feminina_amarela}{Índice de Duncan calculado para população que declarou Raça/Cor Amarelo e Sexo Feminino para o respectivo Nível Geográfico}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'   tabela_preprocessada <- preprocessamento_dados(dados_brutos)
#'
#'   # Calculando os Índices de Duncan para Município
#'   tabela_indices_MN <- constroi_indices(
#'     tabela_tratada = tabela_preprocessada,
#'     nivel_geografico = "NM"
#'   )
#'
#'   # Calculando os Índices de Duncan para o País
#'   tabela_indices_BR <- constroi_indices(
#'     tabela_tratada = tabela_preprocessada,
#'     nivel_geografico = NULL
#'   )
#'
#'   # Calculando os Índices de Duncan para todos os níveis
#'   tabela_indices <- purrr::map(
#'     list("MN", "RM", "UF", "RG", NULL),
#'     ~ constroi_indices(
#'       tabela_tratada = tabela_preprocessada,
#'       nivel_geografico = .x
#'     )
#'   ) %>% purrr::list_rbind()
#' }
constroi_indices <- function(tabela_tratada, nivel_geografico){


  if(is.null(nivel_geografico)){
    tabela_selecionada <- tabela_tratada %>%
      dplyr::mutate(
        NV_GEO = "Brasil",
        CD_REGIAO = NA,
        NM_REGIAO = NA, 
        CD_UF = NA, 
        NM_UF = NA, 
        CD_RM = NA,
        NM_RM = NA,
        CD_MUN = NA, 
        NM_MUN_1 = NA
      ) |> 
      dplyr::distinct(
        NV_GEO, CD_REGIAO, NM_REGIAO, CD_UF, NM_UF, CD_RM, NM_RM, CD_MUN, NM_MUN_1, CD_setor,
        .keep_all = TRUE
      )
    geo = c("NV_GEO", "CD_REGIAO", "NM_REGIAO", "CD_UF", "NM_UF", "CD_MUN", "NM_MUN_1")
  } else{
    if(nivel_geografico == "MN"){
      geo = c("CD_REGIAO", "NM_REGIAO", "CD_UF", "NM_UF", "CD_RM", "NM_RM", "CD_MUN", "NM_MUN_1")
    } else if(nivel_geografico == "RM"){
      geo = c("CD_REGIAO", "NM_REGIAO", "CD_UF", "NM_UF", "CD_RM", "NM_RM")
    } else if(nivel_geografico == "UF"){
      geo = c("CD_REGIAO", "NM_REGIAO", "CD_UF", "NM_UF")
    } else if(nivel_geografico == "RG"){
      geo = c("CD_REGIAO", "NM_REGIAO")
    }
    chaves_geo <- c("CD_REGIAO", "NM_REGIAO", "CD_UF", "NM_UF", "CD_RM", "NM_RM", "CD_MUN", "NM_MUN_1")
    def_geo <- setdiff(chaves_geo, geo)

    tabela_estruturada <- tabela_tratada %>%
      dplyr::mutate(
        NV_GEO = nivel_geografico
      ) |> 
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(def_geo),
          ~ NA
        )
      ) 
    
    if(nivel_geografico == "RM"){
      tabela_selecionada <- tabela_estruturada |> 
        dplyr::distinct(
          NV_GEO, CD_REGIAO, NM_REGIAO, CD_UF, NM_UF, CD_RM, NM_RM, CD_MUN, NM_MUN_1, CD_setor,
          .keep_all = TRUE
        ) |> 
        dplyr::filter(!is.na(CD_RM))
    } else{
      tabela_selecionada <- tabela_estruturada |> 
        dplyr::distinct(
          NV_GEO, CD_REGIAO, NM_REGIAO, CD_UF, NM_UF, CD_MUN, NM_MUN_1, CD_setor,
          .keep_all = TRUE
        )
    }
  }


  tabela_metricas <- tabela_selecionada %>%
    dplyr::mutate(
      # Formação do grupo População Não branca
      nao_branca = preta + pardo,
      homem_nao_branca = homem_preta + homem_parda,
      feminina_nao_branca = feminina_preta + feminina_parda
    ) %>%
    # Somatório das Populações
    dplyr::mutate(
      .by = dplyr::all_of(geo),
      pop_total = sum(pop_total, na.rm = T),
      ## População Brancos
      pop_branca = sum(branca, na.rm = T),
      pop_homem_branca = sum(homem_branca, na.rm = T),
      pop_feminina_branca = sum(feminina_branca, na.rm = T),
      ## População Não brancos
      pop_nao_branca = sum(nao_branca, na.rm = T),
      pop_homem_nao_branca = sum(homem_nao_branca, na.rm = T),
      pop_feminina_nao_branca = sum(feminina_nao_branca, na.rm = T),
      ## População Pretos
      pop_preta = sum(preta, na.rm = T),
      pop_homem_preta = sum(homem_preta, na.rm = T),
      pop_feminina_preta = sum(feminina_preta, na.rm = T),
      ## População Pardos
      pop_pardo = sum(pardo, na.rm = T),
      pop_homem_parda = sum(homem_parda, na.rm = T),
      pop_feminina_parda = sum(feminina_parda, na.rm = T),
      ## População Indigenas
      pop_indigena = sum(indigena, na.rm = T),
      pop_homem_indigena = sum(homem_indigena, na.rm = T),
      pop_feminina_indigena = sum(feminina_indigena, na.rm = T),
      ## População Amarelos
      pop_amarelo = sum(amarelo, na.rm = T),
      pop_homem_amarela = sum(homem_amarela, na.rm = T),
      pop_feminina_amarela = sum(feminina_amarela, na.rm = T)
    ) %>%
    # Calculando as proporções para as Populações
    dplyr::mutate(
      ## Proporção Brancos
      prop_pop_branca = branca/pop_branca,
      prop_pop_homem_branca = homem_branca/pop_homem_branca,
      prop_pop_feminina_branca = feminina_branca/pop_feminina_branca,
      ## Proporção Não brancos
      prop_pop_nao_branca = nao_branca/pop_nao_branca,
      prop_pop_homem_nao_branca = homem_nao_branca/pop_homem_nao_branca,
      prop_pop_feminina_nao_branca = feminina_nao_branca/pop_feminina_nao_branca,
      ## Proporção Pretos
      prop_pop_preta = preta/pop_preta,
      prop_pop_homem_preta = homem_preta/pop_homem_preta,
      prop_pop_feminina_preta = feminina_preta/pop_feminina_preta,
      ## Proporção Pardos
      prop_pop_pardo = pardo/pop_pardo,
      prop_pop_homem_parda = homem_parda/pop_homem_parda,
      prop_pop_feminina_parda = feminina_parda/pop_feminina_parda,
      ## Proporção Indigenas
      prop_pop_indigena = indigena/pop_indigena,
      prop_pop_homem_indigena = homem_indigena/pop_homem_indigena,
      prop_pop_feminina_indigena = feminina_indigena/pop_feminina_indigena,
      ## Proporção Amarelos
      prop_pop_amarelo = amarelo/pop_amarelo,
      prop_pop_homem_amarela = homem_amarela/pop_homem_amarela,
      prop_pop_feminina_amarela = feminina_amarela/pop_feminina_amarela
    ) %>%
    # Média da diferença absoluta das proporções
    dplyr::mutate(
      ## Não brancos
      media_diff_abs_nao_branca = (abs(prop_pop_branca - prop_pop_nao_branca))/2,
      media_diff_abs_homem_nao_branca = (abs(prop_pop_homem_branca - prop_pop_homem_nao_branca))/2,
      media_diff_abs_feminina_nao_branca = (abs(prop_pop_feminina_branca - prop_pop_feminina_nao_branca))/2,
      ## Pretos
      media_diff_abs_preta = (abs(prop_pop_branca - prop_pop_preta))/2,
      media_diff_abs_homem_preta = (abs(prop_pop_homem_branca - prop_pop_homem_preta))/2,
      media_diff_abs_feminina_preta = (abs(prop_pop_feminina_branca - prop_pop_feminina_preta))/2,
      ## Pardos
      media_diff_abs_pardo = (abs(prop_pop_branca - prop_pop_pardo))/2,
      media_diff_abs_homem_parda = (abs(prop_pop_homem_branca - prop_pop_homem_parda))/2,
      media_diff_abs_feminina_parda = (abs(prop_pop_feminina_branca - prop_pop_feminina_parda))/2,
      ## Indigenas
      media_diff_abs_indigena = (abs(prop_pop_branca - prop_pop_indigena))/2,
      media_diff_abs_homem_indigena = (abs(prop_pop_homem_branca - prop_pop_homem_indigena))/2,
      media_diff_abs_feminina_indigena = (abs(prop_pop_feminina_branca - prop_pop_feminina_indigena))/2,
      ## Amarelos
      media_diff_abs_amarelo = (abs(prop_pop_branca - prop_pop_amarelo))/2,
      media_diff_abs_homem_amarela = (abs(prop_pop_homem_branca - prop_pop_homem_amarela))/2,
      media_diff_abs_feminina_amarela = (abs(prop_pop_feminina_branca - prop_pop_feminina_amarela))/2
    ) %>%
    # Somatórios da média das diferenças
    dplyr::mutate(
      .by = dplyr::all_of(geo),
      ## Não brancos
      D_indice_nao_branca = sum(media_diff_abs_nao_branca, na.rm = T),
      D_indice_homem_nao_branca = sum(media_diff_abs_homem_nao_branca, na.rm = T),
      D_indice_feminina_nao_branca = sum(media_diff_abs_feminina_nao_branca, na.rm = T),
      ## Pretos
      D_indice_preta = sum(media_diff_abs_preta, na.rm = T),
      D_indice_homem_preta = sum(media_diff_abs_homem_preta, na.rm = T),
      D_indice_feminina_preta = sum(media_diff_abs_feminina_preta, na.rm = T),
      ## Pardos
      D_indice_pardo = sum(media_diff_abs_pardo, na.rm = T),
      D_indice_homem_parda = sum(media_diff_abs_homem_parda, na.rm = T),
      D_indice_feminina_parda = sum(media_diff_abs_feminina_parda, na.rm = T),
      ## Indigenas
      D_indice_indigena = sum(media_diff_abs_indigena, na.rm = T),
      D_indice_homem_indigena = sum(media_diff_abs_homem_indigena, na.rm = T),
      D_indice_feminina_indigena = sum(media_diff_abs_feminina_indigena, na.rm = T),
      ## Amarelos
      D_indice_amarelo = sum(media_diff_abs_amarelo, na.rm = T),
      D_indice_homem_amarela = sum(media_diff_abs_homem_amarela, na.rm = T),
      D_indice_feminina_amarela = sum(media_diff_abs_feminina_amarela, na.rm = T)
    ) %>%
    dplyr::slice_sample(n = 1, by = dplyr::all_of(geo)) %>%
    dplyr::select(
      NV_GEO, CD_REGIAO, NM_REGIAO, CD_UF, NM_UF, CD_RM, NM_RM, CD_MUN, NM_MUN_1,
      pop_total, pop_branca,
      # Raça/Cor
      pop_nao_branca, D_indice_nao_branca,
      pop_preta, D_indice_preta,
      pop_pardo, D_indice_pardo,
      pop_indigena, D_indice_indigena,
      pop_amarelo, D_indice_amarelo,
      # Sexo
      pop_homem_branca, pop_feminina_branca,
      pop_homem_nao_branca, pop_feminina_nao_branca, D_indice_homem_nao_branca, D_indice_feminina_nao_branca,
      pop_homem_preta, pop_feminina_preta, D_indice_homem_preta, D_indice_feminina_preta,
      pop_homem_parda, pop_feminina_parda, D_indice_homem_parda, D_indice_feminina_parda,
      pop_homem_indigena, pop_feminina_indigena, D_indice_homem_indigena, D_indice_feminina_indigena,
      pop_homem_amarela, pop_feminina_amarela, D_indice_homem_amarela, D_indice_feminina_amarela
    ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::starts_with("pop"),
        ~ as.integer(.x)
      )
    )

  return(tabela_metricas)
}
