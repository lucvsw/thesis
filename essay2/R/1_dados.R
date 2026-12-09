# Painel mensal do Novo CAGED por município. O Excel traz os 5.570 municípios do Brasil;
# ufs = NULL lê todos (doadores de fora do RS, painel do PSM)
read_caged <- function(path, ufs = "RS") {
  # ── 1. posições e nomes dos meses (linha 5 da planilha) ─────────────────────
  meses_raw <- read_xlsx(path, sheet = "Tabela 8.1", col_names = FALSE, skip = 4, n_max = 1)
  meses_vec <- unlist(meses_raw, use.names = FALSE)
  n_cols    <- length(meses_vec)
  
  # mantém apenas meses no formato "Mês/AAAA" (exclui sumários como "Acumulado...")
  mes_pos   <- which(str_detect(meses_vec, "^[A-Za-záéíóúâêîôûãõç]+/\\d{4}$"))
  mes_nomes <- meses_vec[mes_pos]
  
  # última coluna de dado mensal = posição do último mês + 4 (grupos de até 5 vars)
  ultima_col_mensal <- max(mes_pos) + 4
  
  # "Janeiro/2020" → "202001"
  meses_pt <- c(
    Janeiro = "01", Fevereiro = "02", `Março` = "03", Abril = "04",
    Maio = "05", Junho = "06", Julho = "07", Agosto = "08",
    Setembro = "09", Outubro = "10", Novembro = "11", Dezembro = "12"
  )
  to_ym <- function(s) {
    p <- str_split(s, "/")[[1]]
    paste0(p[2], meses_pt[p[1]])
  }
  mes_ym <- sapply(mes_nomes, to_ym)
  
  # propaga o código do mês para cada coluna do grupo (forward-fill)
  col_mes <- character(n_cols)
  current <- NA_character_
  for (i in 4:ultima_col_mensal) {
    if (i %in% mes_pos) current <- mes_ym[match(i, mes_pos)]
    col_mes[i] <- current
  }
  
  # ── 2. lê dados ──────────────────────────────────────────────────────────────
  dados <- read_xlsx(path, sheet = "Tabela 8.1", skip = 5) |>
    rename(uf = 1, code_muni = 2, name_muni = 3) |>
    clean_names()
  
  # remove sufixo numérico que clean_names adiciona aos nomes duplicados
  var_base <- str_remove(names(dados), "_\\d+$")
  
  # ── 3. renomeia colunas para "YYYYMM__variavel" ──────────────────────────────
  novos_nomes <- names(dados)
  for (i in seq(4, ultima_col_mensal)) {
    novos_nomes[i] <- paste0(col_mes[i], "__", var_base[i])
  }
  names(dados) <- novos_nomes
  
  # ── 4. pivot: wide → long, filtra as UFs ─────────────────────────────────────
  dados |>
    filter(!is.na(code_muni), uf != "Total", is.null(ufs) | uf %in% ufs) |>
    select(uf, code_muni, name_muni, matches("^\\d{6}__")) |>
    pivot_longer(
      cols      = matches("^\\d{6}__"),
      names_to  = c("mes", ".value"),
      names_sep = "__"
    ) |>
    mutate(mes = as.Date(paste0(mes, "01"), format = "%Y%m%d")) |>
    select(code_muni, name_muni, mes, estoque, admissoes, desligamentos, saldos, variacao_relativa_percent)
}

# Shapefile dos municípios do Rio Grande do Sul
read_geo_rs <- function() {
  read_municipality(code_muni = "RS", year = 2022, simplified = TRUE) |>
    select(code_muni, name_muni, geom) |>
    clean_names() |>
    mutate(
      code_muni = as.numeric(substr(as.character(code_muni), 1, 6)), # remove dígito verificador
      name_muni = name_muni |>
        stringi::stri_trans_general("Latin-ASCII") |>
        tolower() |>
        gsub(" ", "_", x = _) # Retirar acentos e espaços entre nomes
    )
}

# Dados administrativos das enchentes (SUIMA) com geometria
read_enchentes_rs <- function(path, geo_rs) {
  read_xlsx(path) |>
    clean_names() |>
    rename(code_muni = codigo_ibge, name_muni = municipio) |>
    mutate(code_muni = as.numeric(substr(as.character(code_muni), 1, 6)),
           name_muni = name_muni |>
             stringi::stri_trans_general("Latin-ASCII") |>
             tolower() |>
             gsub(" ", "_", x = _),
           situacao_do_municipio = situacao_do_municipio |>
             stringi::stri_trans_general("Latin-ASCII") |>
             tolower() |>
             gsub(" ", "_", x = _),
    ) |>
    mutate(
      censo_2022_pop_pct       = censo_2022_pop_atingida   / censo_2022_pop_total    ,
      censo_2022_domic_pct     = censo_2022_domic_atingidos / censo_2022_domic_total  ,
      censo_2022_end_pct       = censo_2022_end_atingidos   / censo_2022_end_total    ,
      cadunico_familias_pct    = cadunico_familias_atingidas / cadunico_familias_total ,
      cadunico_pessoas_pct     = cadunico_pessoas_atingidas  / cadunico_pessoas_total  ,
      receita_cnpj_pct         = receita_cnpj_atingidos      / receita_cnpj_total      ,
      iede_equip_pct           = iede_equip_atingidos        / iede_equip_total        ,
      iede_malha_pct           = iede_malha_atingida         / iede_malha_total        ,
    ) |>
    left_join(geo_rs |> select(code_muni, geom), by = "code_muni") |>
    sf::st_as_sf()
}

# Share da área municipal inundada (MapBiomas, raster binário 0/1)
# exactextractr lê um polígono por vez (só o bounding box), sem carregar o raster inteiro
read_mapbiomas_rs <- function(path, geo_rs) {
  r <- terra::rast(path)
  shares <- exactextractr::exact_extract(r, geo_rs, fun = "mean")
  geo_rs |>
    sf::st_drop_geometry() |>
    mutate(share_area_inundada = shares) |>
    select(code_muni, name_muni, share_area_inundada)
}

# % da área urbana do município atingida (MapBiomas): fração da infraestrutura urbana
# de 2023 (Coleção 9, classe 24, 30 m) que cai na mancha de inundação (raster de área
# atingida, 10 m). Numerador e denominador usam a mesma definição de urbano; o raster
# "Area urbana atingida" do MapBiomas usa outra máscara urbana e dá > 100% em
# municípios com pouca área urbana (ex.: Mampituba), por isso não é usado.
read_urbano_atingido_rs <- function(path_mapbiomas, path_cobertura, geo_rs) {
  geo <- sf::st_transform(geo_rs, 4326)
  area_km2 <- as.numeric(sf::st_area(geo)) / 1e6

  urbano <- terra::classify(terra::rast(path_cobertura), cbind(24, 1), others = 0)
  frac_urbana <- exactextractr::exact_extract(urbano, geo, fun = "mean", progress = FALSE)
  share <- exactextractr::exact_extract(terra::rast(path_mapbiomas), geo,
                                        fun = "weighted_mean", weights = urbano, progress = FALSE)

  geo_rs |>
    sf::st_drop_geometry() |>
    mutate(
      urbano_km2 = frac_urbana * area_km2,
      # sem área urbana na Coleção 9 (4 municípios): exposição urbana = 0
      share_urbano_atingido = ifelse(is.na(share) | urbano_km2 == 0, 0, share)
    ) |>
    select(code_muni, name_muni, urbano_km2, share_urbano_atingido)
}

