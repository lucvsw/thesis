# Exposição física à enchente de 2024, município a município, medida sem usar o decreto
# (situação SUIMA) nem o emprego. Serve para mostrar que não há controle limpo dentro do RS:
# mesmo os "não homologados" foram atingidos. Três canais:
#   F_i = 1[ADA_i > 0  ou  A_i >= tau  ou  sum_j w^hydro_ij A_j >= tau]
#   ADA_i > 0: pessoas, domicílios, CNPJs, equipamentos ou km de rodovia dentro da Área Diretamente
#              Atingida do Mapa Único (NT DEE 103: imagens PlanetScope de 3 m; água, lama,
#              deslizamentos e enxurradas), cruzada com o Censo 2022, a Receita e a IEDE
#   A_i:       fração da área do município inundada (MapBiomas)
#   montante:  (W^hydro A)_i, média da área inundada logo acima de i, ponderada pelo fluxo
#              (linha = receptor, coluna = município a montante)
# O limiar tau vale para os dois canais de área. Principal: 1%; a tabela por tau mostra a sensibilidade.

# base municipal: os três ingredientes contínuos dos canais
exposicao_fisica <- function(enchentes_rs, mapbiomas_rs, rede_hidro, arquivo_enchentes) {
  e <- sf::st_drop_geometry(enchentes_rs)
  pos <- function(v) !is.na(v) & v > 0
  A <- function(codigos) mapbiomas_rs$share_area_inundada[match(codigos, mapbiomas_rs$code_muni)]
  a_mont <- as.numeric(rede_hidro$Wup %*% A(rede_hidro$code_muni))
  nomes <- readxl::read_excel(arquivo_enchentes) |> select(code_muni = 1, nome = 2)
  tibble(
    code_muni = e$code_muni,
    nome      = nomes$nome[match(e$code_muni, nomes$code_muni)],
    situacao  = e$situacao_do_municipio,
    ada       = pos(e$censo_2022_pop_atingida) | pos(e$censo_2022_domic_atingidos) |
                pos(e$receita_cnpj_atingidos) | pos(e$iede_equip_atingidos) | pos(e$iede_malha_atingida),
    cnpj_ada  = ifelse(pos(e$receita_cnpj_atingidos), e$receita_cnpj_atingidos / e$receita_cnpj_total, 0),
    area      = A(e$code_muni),
    montante  = a_mont[match(e$code_muni, rede_hidro$code_muni)]
  )
}

# Classificação oficial e exposição física lado a lado (seção de controles do artigo): à esquerda, a situação no
# decreto; à direita, se o município tem dano na Área Diretamente Atingida do Mapa Único e/ou área inundada própria
# (MapBiomas) de pelo menos tau. Os não homologados ganham contorno preto nos dois mapas.
# A hidrografia vem da camada de massas d'água usada nos outros mapas do RS (rios largos, lagoas, reservatórios),
# com as mesmas cores: todos os rios, lagunas e canais; das represas e açudes, só os de pelo menos area_min_km2,
# porque os açudes pequenos (mais de mil) carregariam o mapa.
figura_exposicao_classificacao <- function(ex, geo_sul, massa_dagua, pasta, idioma = "pt", tau = 0.01, area_min_km2 = 1) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  tr <- function(pt, en) if (idioma == "pt") pt else en
  agua <- massa_dagua |> st_transform(5880) |> st_make_valid()
  agua <- agua[agua$tipotrechomassa != "Represa/açude" | as.numeric(st_area(agua)) / 1e6 >= area_min_km2, ] |>
    st_transform(st_crs(geo_sul))
  rot_ex <- c(ambos = tr("Área atingida e área inundada", "Affected area and flooded area"),
              ada = tr("Só área atingida (Mapa Único)", "Affected area only (Mapa Único)"),
              area = paste0(tr("Só área inundada (", "Flooded area only ("), round(100 * tau), tr("% ou mais)", "% or more)")),
              nenhum = tr("Nenhuma das duas", "Neither"))
  rot_sit <- c(calamidade = tr("Calamidade", "Public calamity"), emergencia = tr("Emergência", "Emergency"),
               nao_homologado = tr("Não homologado", "Not recognized"))
  d <- ex |> transmute(code_muni, situacao,
                       expo = case_when(ada & area >= tau ~ "ambos", ada ~ "ada", area >= tau ~ "area", TRUE ~ "nenhum"))
  n_sit <- table(factor(d$situacao, names(rot_sit)))
  # exposição só dos não homologados; os demais municípios ficam em cor neutra
  n_ex <- table(factor(d$expo[d$situacao == "nao_homologado"], names(rot_ex)))
  niv_ex <- c(paste0(rot_ex, " (", n_ex, ")"), tr("Calamidade ou emergência", "Calamity or emergency"))
  rs <- geo_sul |> filter(uf == "RS") |> left_join(d, by = "code_muni") |>
    mutate(expo = factor(ifelse(situacao == "nao_homologado", paste0(rot_ex[expo], " (", n_ex[expo], ")"), niv_ex[5]), niv_ex),
           sit = factor(paste0(rot_sit[situacao], " (", n_sit[situacao], ")"), paste0(rot_sit, " (", n_sit, ")")))
  nh <- filter(rs, situacao == "nao_homologado")
  contorno <- rs |> st_transform(5880) |> st_buffer(300) |> summarise() |> st_buffer(-300)
  tema <- theme_void(base_size = 9) + theme(legend.position = "bottom", legend.direction = "vertical",
                                            plot.title = element_text(hjust = 0.5, size = 10))
  borda <- guides(fill = guide_legend(override.aes = list(colour = "grey40", linewidth = 0.2)))   # quadrado branco visível
  base <- function(var) ggplot() + geom_sf(data = rs, aes(fill = .data[[var]]), colour = "white", linewidth = 0.05) +
    geom_sf(data = agua, fill = "#54728C", colour = "#2D5273", linewidth = 0.3) +
    geom_sf(data = nh, fill = NA, colour = "black", linewidth = 0.3) +
    geom_sf(data = contorno, fill = NA, colour = "grey20", linewidth = 0.3)
  p1 <- base("expo") + scale_fill_manual(values = c("#7F0000", "#D7301F", "#FC8D59", "#FEE8C8", "grey85"), name = NULL) +
    labs(title = tr("(b) Exposição física dos não homologados", "(b) Physical exposure of non-recognized municipalities")) + tema + borda
  p2 <- base("sit") + scale_fill_manual(values = c("#7F0000", "#FC8D59", "white"), name = NULL) +
    labs(title = tr("(a) Classificação oficial", "(a) Official classification")) + tema + borda
  f <- file.path(pasta, "mapa_exposicao_classificacao.pdf")
  ggsave(f, patchwork::wrap_plots(p2, p1, nrow = 1), width = 9, height = 5.6, bg = "white")
  f
}
