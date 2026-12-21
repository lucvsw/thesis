# Pipeline {targets} of Essay 2 (2024 floods in Rio Grande do Sul and formal employment).
# Run from this folder (essay2/):  targets::tar_make()
# Raw data go in data/ (see the README at the root of the repository); tables and figures
# are written to output/. Comments in the code are in Portuguese.
library(targets)

# pasta dos dados brutos
dados <- function(...) file.path("data", ...)
# tabelas e figuras geradas: output/tabelas e output/figuras
manuscrito <- function(...) file.path("output", ...)
# W^hydro, W de contiguidade e insumos (artigo companheiro sobre a matriz de pesos dos rios)
matriz_w <- function(...) file.path("data", "W_hydro", ...)

tar_option_set(packages = c("readxl", "dplyr", "tidyr", "janitor", "stringr", "geobr", "sf", "ggplot2", "scales", "terra", "exactextractr", "rnaturalearth", "fixest"))

tar_source(
  files = list.files("R", pattern = "\\.R$", full.names = TRUE),
  envir = targets::tar_option_get("envir"),
  change_directory = FALSE
)

list(
  # --- Dados ---
  # rastreia o arquivo: pipeline re-executa se o Excel for atualizado
  tar_target(arquivo_caged, dados("Novo CAGED/caged_evolucao.xlsx"), format = "file"),


  # mesmo painel para os 5.570 municípios do Brasil (doadores de fora do RS)
  tar_target(caged_br, read_caged(arquivo_caged, ufs = NULL)),

  # shapefile dos municípios do RS
  tar_target(geo_rs, read_geo_rs()),

  # rastreia o arquivo: pipeline re-executa se o Excel for atualizado
  tar_target(arquivo_enchentes, dados("enchentes_gov.xlsx"), format = "file"),

  # dados administrativos das enchentes com geometria
  tar_target(enchentes_rs, read_enchentes_rs(arquivo_enchentes, geo_rs)),

  # rastreia o arquivo: pipeline re-executa se o TIF for atualizado
  tar_target(arquivo_mapbiomas, dados("MapBiomas - area atingida.tif"), format = "file"),

  # share da área municipal inundada (MapBiomas)
  tar_target(mapbiomas_rs, read_mapbiomas_rs(arquivo_mapbiomas, geo_rs)),

  # % da área urbana atingida: infraestrutura urbana 2023 (MapBiomas Col. 9, classe 24) dentro
  # da mancha de inundação (cobertura baixada por download/cobertura_mapbiomas_rs.R, só o RS)
  tar_target(arquivo_cobertura_2023, dados("MapBiomas - Cobertura 2023 RS.tif"), format = "file"),
  tar_target(urbano_rs, read_urbano_atingido_rs(arquivo_mapbiomas, arquivo_cobertura_2023, geo_rs)),

  # massa d'água do RS
  tar_target(arquivo_massa_dagua, dados("massa dagua.geojson"), format = "file"),
  tar_target(massa_dagua, sf::st_read(arquivo_massa_dagua, quiet = TRUE)),





  # painel de emprego dos municípios do RS e de fora dele, base do painel do PSM
  tar_target(painel_em, painel_efeito_medio(caged_br, enchentes_rs, mapbiomas_rs, urbano_rs)),

  # --- Rede hidrológica e características físicas ---
  # W^hydro e W de contiguidade (artigo companheiro); só alimentam a coluna de exposição a montante
  tar_target(arquivo_W_hydro, matriz_w("W_hydro.rds"), format = "file"),
  tar_target(arquivo_W_geo, matriz_w("W_geo.rds"), format = "file"),
  tar_target(arquivo_insumos_hidro, matriz_w("insumos_hidro.rds"), format = "file"),
  tar_target(rede_hidro, rede_hidrologica(arquivo_W_hydro, arquivo_W_geo, arquivo_insumos_hidro)),

  # exposição física medida sem o decreto: ADA do Mapa Único, área inundada própria e a montante
  # (W^hydro). Mostra que mesmo os não homologados foram atingidos (sem controle limpo no RS)
  tar_target(exposicao_rs, exposicao_fisica(enchentes_rs, mapbiomas_rs, rede_hidro, arquivo_enchentes)),
  # exposição física (área atingida e área inundada própria) ao lado da classificação oficial
  tar_target(fig_exposicao_classificacao_en, figura_exposicao_classificacao(exposicao_rs, geo_sul, massa_dagua,
                                                                         manuscrito("figuras", "en"), idioma = "en"),
             format = "file"),

  # --- Painel do PSM ---
  # Covariáveis do Brasil baixadas por download/covariaveis_psm.R (IBGE: Localidades 2010, Censo 2022,
  # PIB dos Municípios; Atlas Digital de Desastres)
  tar_target(arquivo_localidades, dados("IBGE Localidades 2010/BR_Localidades_2010_v1.dbf"), format = "file"),
  tar_target(arquivo_pop2022, dados("IBGE SIDRA/sidra_4714_censo2022_pop_area.csv"), format = "file"),
  tar_target(arquivos_pib, dados(sprintf("IBGE SIDRA/sidra_5938_pib_%d.csv", 2019:2021)), format = "file"),
  tar_target(arquivo_atlas, dados("Atlas Digital de Desastres/BD_Atlas_1991_2025_v1.1_2026.08.06_Consolidado.csv"),
             format = "file"),
  # rede urbana (REGIC 2018): ligações entre cidades e composição dos arranjos populacionais
  tar_target(arquivo_ligacoes, dados("REGIC 2018/Tabela_de_ligacoes.xlsx"), format = "file"),
  tar_target(arquivo_arranjos, dados("REGIC 2018/comercio/Arranjos_Populacionais_considerados_no_REGIC_2018.xlsx"),
             format = "file"),
  tar_target(covariaveis_br, covariaveis_municipios(arquivo_localidades, arquivo_pop2022, arquivos_pib, arquivo_atlas,
                                                    arquivo_ligacoes, arquivo_arranjos)),
  tar_target(painel_psm, montar_painel_psm(caged_br, painel_em)),

  # --- PSM de risco de enchente: covariáveis geográficas e climáticas de RS, SC e PR ---
  tar_target(geo_sul, read_geo_sul()),
  # chuva diária do BR-DWGD v3.2.4, 1991–2020, recortada por download/chuva_brdwgd_sul.R
  tar_target(arquivos_brdwgd, list.files(dados("BR-DWGD v3.2.4 - chuva diaria 1991-2020 RS SC PR"),
                                         pattern = "\\.tif$", full.names = TRUE), format = "file"),
  # chuva prolongada: média 1991–2020 do CWD do ETCCDI, calculado por célula e agregado ao município
  tar_target(chuva_prolongada_sul, chuva_prolongada(arquivos_brdwgd, geo_sul)),
  # chuva do CHIRPS v3 por pêntada, 1991–2020, recortada por download/chuva_chirps_pentadas_sul.R
  tar_target(arquivos_chirps_pentadas, list.files(dados("CHIRPS v3 - pentadas 1991-2020 RS SC PR"),
                                                  pattern = "\\.tif$", full.names = TRUE), format = "file"),
  # chuva forte: média 1991–2020 da maior chuva em uma pêntada no ano (mm), agregada ao município antes do índice
  tar_target(chuva_forte_sul, chuva_forte(arquivos_chirps_pentadas, geo_sul)),
  # trechos de drenagem da BHO 2017 (ANA, 50k: rios com 50 km2 ou mais de area drenada), a mesma base de W^hydro
  tar_target(arquivo_bho_trechos,
             dados("Base Hidrografica - Trechos/Base_Hidrográfica_Ottocodificada_2017_50K_-_trecho_de_drenagem.shp"),
             format = "file"),
  # distância ao rio: média, no território, da distância ao trecho com área drenada >= 1 mil, 5 mil e 20 mil km²
  tar_target(distancia_rio_sul, distancia_rio(arquivo_bho_trechos, geo_sul)),
  # umidade do solo mensal do TerraClimate, 1991–2020, baixada por download/umidade_terraclimate_sul.R
  tar_target(arquivos_terraclimate, list.files(dados("TerraClimate - umidade do solo 1991-2020 RS SC PR"),
                                               pattern = "\\.nc$", full.names = TRUE), format = "file"),
  # umidade do solo: média 1991–2020 da água no solo ao fim do mês (mm), por célula e depois no município
  tar_target(umidade_solo_sul, umidade_solo(arquivos_terraclimate, geo_sul)),
  # grupos hidrológicos de solo do HYSOGs250m, recortados por download/solo_hysogs_sul.R
  tar_target(arquivo_hysogs, dados("HYSOGs250m - RS SC PR/HYSOGs250m_RS_SC_PR.tif"), format = "file"),
  # solo: parcela do território com alto potencial de escoamento (D e duplos) e com lençol raso (duplos)
  tar_target(solo_hysogs_sul, solo_hysogs(arquivo_hysogs, geo_sul)),
  # relevo ANADEM v1 (30 m), recortado por download/relevo_anadem_sul.R
  tar_target(arquivos_anadem, list.files(dados("ANADEM v1 - relevo 30m RS SC PR"), pattern = "^anadem_v1_[0-9]{2}[A-Z]\\.tif$",
                                         full.names = TRUE), format = "file"),
  # HAND: parcela do território com altura acima do rio principal <= 5, 10 e 20 m (~1 h)
  tar_target(hand_sul, hand_municipios(arquivos_anadem, arquivo_bho_trechos, arquivo_massa_dagua, geo_sul)),
  # índice topográfico de umidade (TWI): média, no território, de ln(a / tan b) (~1 h)
  # cobertura do MapBiomas 2023 (Coleção 9) em RS, SC e PR, baixada por download/cobertura_mapbiomas_sul.R
  tar_target(arquivo_cobertura_sul, dados("MapBiomas - Cobertura 2023 RS SC PR.tif"), format = "file"),
  tar_target(twi_sul, twi_municipios(arquivos_anadem, arquivo_cobertura_sul, geo_sul)),
  # parcela plana: fração da área com declividade < 3% (relevo plano, IBGE 2015), ANADEM a 30 m
  tar_target(plano_sul, plano_municipios(arquivos_anadem, geo_sul)),
  # base do PSM de risco: tratados por corte de área inundada (5, 10, 15, 20%) e candidatos a doadores
  tar_target(base_psm_risco, base_risco(painel_psm, covariaveis_br, mapbiomas_rs, chuva_prolongada_sul, distancia_rio_sul,
                                        umidade_solo_sul, hand_sul, solo_hysogs_sul, chuva_forte_sul, twi_sul, plano_sul)),
  # todas as combinações das variáveis de risco com os três limiares de área drenada (distância e HAND
  # independentes), 2.559 escores por corte, em paralelo; dela sai a escolha do escore
  tar_target(sub_todos_psm_risco, subconjuntos_todos_psm_risco(painel_psm, base_psm_risco)),
  # tabelas de balanceamento em inglês (especificação principal e cinco melhores escores), usadas no apêndice
  tar_target(tab_slides_controles, tabelas_slides_controles(sub_todos_psm_risco, manuscrito("tabelas", "psm_risco", "en")),
             format = "file"),
  # ATT agregado da especificação principal (agregação dinâmica de Callaway e Sant'Anna), nos quatro cortes do
  # tratamento; o do corte de 5% entra na figura de resultados do artigo
  tar_target(att_principal, att_agregado_principal(painel_psm, base_psm_risco)),
  # event study da especificação principal (figura de resultados do artigo)
  tar_target(fig_slides_controles, figuras_slides_controles(painel_psm, base_psm_risco, manuscrito("figuras", "psm_risco", "en"),
                                                            att = att_principal),
             format = "file"),

  # --- Robustez (corte de 5%; R/12_robustez.R) ---
  # outras variáveis no escore: chuva anual (CHIRPS), temperatura média (TerraClimate, baixada por
  # download/temperatura_terraclimate_sul.R) e superfície de água (MapBiomas 2023)
  tar_target(chuva_anual_sul, chuva_anual(arquivos_chirps_pentadas, geo_sul)),
  tar_target(arquivos_tmax, list.files(dados("TerraClimate - temperatura 1991-2020 RS SC PR"), pattern = "tmax.*\\.nc$",
                                       full.names = TRUE), format = "file"),
  tar_target(arquivos_tmin, list.files(dados("TerraClimate - temperatura 1991-2020 RS SC PR"), pattern = "tmin.*\\.nc$",
                                       full.names = TRUE), format = "file"),
  tar_target(temperatura_sul, temperatura_media(arquivos_tmax, arquivos_tmin, geo_sul)),
  tar_target(agua_sul, agua_municipios(arquivo_cobertura_sul, geo_sul)),
  # Censo 2022 por município (renda, informalidade, ocupação, urbanização, escolaridade, setores), baixado por
  # download/censo2022_trabalho_renda.R
  tar_target(arquivos_censo2022, c(renda = dados("IBGE SIDRA/sidra_10295_censo2022_renda_pc.csv"),
                                   previdencia = dados("IBGE SIDRA/sidra_10264_censo2022_previdencia.csv"),
                                   ocupacao = dados("IBGE SIDRA/sidra_10268_censo2022_nivel_ocupacao.csv"),
                                   urbana = dados("IBGE SIDRA/sidra_10211_censo2022_urbana.csv"),
                                   instrucao = dados("IBGE SIDRA/sidra_10061_censo2022_instrucao.csv"),
                                   secao = dados("IBGE SIDRA/sidra_10262_censo2022_ocupados_secao.csv")), format = "file"),
  tar_target(censo2022, censo2022_municipios(arquivos_censo2022)),
  tar_target(base_rob, base_robustez(painel_psm, base_psm_risco, covariaveis_br, censo2022, chuva_anual_sul, temperatura_sul,
                                     agua_sul)),
  # 18 testes (outras medidas de risco, socioeconômicas, emprego formal no passado)
  tar_target(rob_cov, robustez_covariaveis(painel_psm, base_rob)),
  # figura do artigo: um painel por lógica dos testes, principal com as cores da figura de resultados
  tar_target(fig_rob_cov_logicas, figura_robustez_logicas(rob_cov, manuscrito("figuras", "psm_risco", "en")), format = "file"),
  # nível de agrupamento dos erros: município (principal), microrregião, mesorregião e Conley
  tar_target(regioes_sul, regioes_ibge(arquivo_localidades, geo_sul)),
  tar_target(rob_cluster, robustez_cluster(painel_psm, base_psm_risco, regioes_sul)),
  tar_target(fig_rob_cluster, figura_robustez_cluster(rob_cluster, manuscrito("figuras", "psm_risco", "en")), format = "file"),
  # série sem retirar a sazonalidade de cada município
  tar_target(rob_saz, robustez_sazonalidade(painel_psm, base_psm_risco)),
  tar_target(fig_rob_saz, figura_robustez_sazonalidade(rob_saz, manuscrito("figuras", "psm_risco", "en")), format = "file"),
  # outros cortes de tratamento (10%, 15%, 20%), com as covariáveis da principal
  tar_target(fig_rob_cortes, figura_robustez_cortes(painel_psm, base_psm_risco, att_principal,
                                                    manuscrito("figuras", "psm_risco", "en")), format = "file"),
  # escolha do escore só com jan/2021–dez/2022 e teste de pré-tendência fora da amostra (jan/2023–mar/2024),
  # sugestão do Sandy (17/dez); R/15_validacao_periodo.R
  tar_target(validacao_periodo_grade, validacao_periodo(painel_psm, base_psm_risco, sub_todos_psm_risco)),
  tar_target(validacao_periodo_res, validacao_resumo(painel_psm, base_psm_risco, validacao_periodo_grade)),
  tar_target(fig_validacao_periodo, figura_validacao_periodo(validacao_periodo_res, manuscrito("figuras", "psm_risco", "en")),
             format = "file"),

  # --- Heterogeneidade: mesmos pares da especificação principal, tratados divididos pela mediana de uma
  # característica anterior à enchente; R/16_heterogeneidade.R ---
  tar_target(het_urbanizacao, heterogeneidade_psm(painel_psm, base_psm_risco, censo2022, "urbano")),
  tar_target(fig_het_urbanizacao, figura_heterogeneidade(het_urbanizacao, painel_psm, base_psm_risco, att_principal,
             manuscrito("figuras", "psm_risco", "en"), "het_urbanizacao_es_en.pdf",
             c(acima = "More urbanized", abaixo = "Less urbanized"), "Urbanization group"), format = "file"),
  tar_target(het_setores, heterogeneidade_setores(painel_psm, base_psm_risco, censo2022)),
  tar_target(fig_het_setores, figura_heterogeneidade_setores(het_setores, painel_psm, base_psm_risco, att_principal,
             manuscrito("figuras", "psm_risco", "en"), "het_setores_es_en.pdf"), format = "file"),

  # --- Spillover: municípios do RS com menos de 5% do território inundado contra doadores de SC e PR,
  # com o mesmo método da especificação principal (só mudam os tratados e, por consequência, os pares) ---
  tar_target(spillover, spillover_indireto(painel_psm, base_psm_risco, att_principal)),
  tar_target(fig_spillover, figura_spillover(spillover, manuscrito("figuras", "psm_risco", "en")), format = "file")

)

