# Covariáveis municipais e painel do PSM. As covariáveis vêm de download/covariaveis_psm.R (IBGE e Atlas Digital
# de Desastres).

# Covariáveis municipais anteriores à enchente (código de 6 dígitos):
#   altitude da sede (IBGE, Localidades 2010); população e área (Censo 2022);
#   PIB per capita de 2021 e participação de agropecuária, indústria e administração pública no valor
#   adicionado (média de 2019–2021);
#   anos com desastre de chuva (inundação, enxurrada, alagamento, chuvas intensas) e com estiagem ou seca
#   em 1991–2022 (Atlas Digital de Desastres: registros e reconhecimentos);
#   marcas de desastre de chuva ou movimento de massa em set–dez/2023, jan–abr/2024, mai–jul/2024 e depois;
#   centralidade na rede urbana (REGIC 2018: número de cidades que se ligam diretamente ao polo do município;
#   os municípios de um arranjo populacional recebem o valor do arranjo);
#   distância da sede à capital do estado e ao litoral (Natural Earth, escala média), em km.
covariaveis_municipios <- function(arquivo_localidades, arquivo_pop, arquivos_pib, arquivo_atlas,
                                   arquivo_ligacoes, arquivo_arranjos) {
  cod6 <- function(x) as.numeric(x) %/% 10
  loc <- sf::st_read(arquivo_localidades, quiet = TRUE, options = "ENCODING=LATIN1") |>
    sf::st_drop_geometry() |>
    filter(NM_CATEGOR == "CIDADE") |>
    transmute(code_muni = cod6(CD_GEOCODM), alt = as.numeric(ALT), lat = as.numeric(LAT), lon = as.numeric(LONG))
  # municípios criados depois de 2010: sede do município de origem (Pinto Bandeira ← Bento Gonçalves,
  # Balneário Rincão ← Içara, Pescaria Brava ← Laguna, Mojuí dos Campos ← Santarém, Paraíso das Águas ← Costa Rica)
  origem <- c(`431454` = 430210, `422000` = 420700, `421265` = 420940, `150475` = 150680, `500627` = 500325)
  loc <- bind_rows(loc, tibble(code_muni = as.numeric(names(origem)), o = unname(origem)) |>
                     left_join(loc, by = c(o = "code_muni")) |> select(-o))

  sidra <- function(f) utils::read.csv(f, check.names = FALSE, fileEncoding = "UTF-8") |>
    transmute(code_muni = cod6(`Município (Código)`), var = as.character(`Variável (Código)`), ano = Ano,
              v = suppressWarnings(as.numeric(Valor)))
  pop <- sidra(arquivo_pop) |> select(-ano) |> tidyr::pivot_wider(names_from = var, values_from = v) |>
    transmute(code_muni, pop = `93`, area_km2 = `6318`)
  pib <- bind_rows(lapply(arquivos_pib, sidra)) |>
    tidyr::pivot_wider(names_from = var, values_from = v) |>
    mutate(va = `513` + `517` + `6575` + `525`) |>
    group_by(code_muni) |>
    summarise(sh_agro = mean(`513` / va), sh_ind = mean(`517` / va), sh_adm = mean(`525` / va),
              pib_2021 = `37`[ano == 2021], .groups = "drop")

  at <- data.table::fread(arquivo_atlas, encoding = "Latin-1", sep = ";",
                          select = c("Data_Evento", "Cod_Cobrade", "Cod_IBGE_Mun")) |>
    as_tibble() |>
    transmute(code_muni = cod6(Cod_IBGE_Mun), data = as.Date(Data_Evento, format = "%d/%m/%Y"),
              chuva = Cod_Cobrade %/% 1000 == 12 | Cod_Cobrade == 13214,  # hidrológicos e chuvas intensas
              massa = Cod_Cobrade %/% 1000 == 11,                         # movimento de massa e erosão
              seca  = Cod_Cobrade %in% c(14110, 14120))                   # estiagem e seca
  hist <- at |> filter(data <= as.Date("2022-12-31")) |> group_by(code_muni) |>
    summarise(anos_enchente = n_distinct(format(data[chuva], "%Y")), anos_seca = n_distinct(format(data[seca], "%Y")))
  marca <- function(ini, fim) unique(at$code_muni[(at$chuva | at$massa) & at$data >= as.Date(ini) & at$data <= as.Date(fim)])

  grau <- readxl::read_xlsx(arquivo_ligacoes, sheet = "2018") |> distinct(codorig, coddest) |>
    count(coddest, name = "grau") |> transmute(polo = cod6(coddest), grau)
  arranjo <- readxl::read_xlsx(arquivo_arranjos) |> transmute(code_muni = cod6(CodMunic), polo = cod6(CodConsidAnalise))
  central <- loc |> select(code_muni) |> left_join(arranjo, by = "code_muni") |>
    mutate(polo = coalesce(polo, code_muni)) |> left_join(grau, by = "polo") |>
    transmute(code_muni, grau_regic = coalesce(grau, 0L))

  sedes <- sf::st_as_sf(loc, coords = c("lon", "lat"), crs = 4326)
  capitais <- c(1100205, 1200401, 1302603, 1400100, 1501402, 1600303, 1721000, 2111300, 2211001, 2304400, 2408102,
                2507507, 2611606, 2704302, 2800308, 2927408, 3106200, 3205309, 3304557, 3550308, 4106902, 4205407,
                4314902, 5002704, 5103403, 5208707, 5300108) %/% 10
  capital_uf <- setNames(capitais, capitais %/% 10000)
  i_cap <- match(capital_uf[as.character(loc$code_muni %/% 10000)], loc$code_muni)
  costa <- rnaturalearth::ne_coastline(scale = "medium", returnclass = "sf") |>
    sf::st_crop(c(xmin = -75, ymin = -35, xmax = -30, ymax = 6))
  dist <- tibble(code_muni = loc$code_muni,
                 dist_capital = as.numeric(sf::st_distance(sedes, sedes[i_cap, ], by_element = TRUE)) / 1000,
                 dist_costa = apply(sf::st_distance(sedes, costa), 1, min) / 1000)

  loc |> full_join(pop, by = "code_muni") |> left_join(pib, by = "code_muni") |> left_join(hist, by = "code_muni") |>
    left_join(central, by = "code_muni") |> left_join(dist, by = "code_muni") |>
    mutate(across(c(anos_enchente, anos_seca), ~ coalesce(.x, 0L)),
           pib_pc = 1000 * pib_2021 / pop, dens = pop / area_km2,
           desastre_2023   = code_muni %in% marca("2023-09-01", "2023-12-31"),
           desastre_pre    = code_muni %in% marca("2024-01-01", "2024-04-30"),
           desastre_curto  = code_muni %in% marca("2024-05-01", "2024-07-31"),
           desastre_depois = code_muni %in% marca("2024-08-01", "2025-12-31"))
}

# Painel jan/2021–dez/2025 (série completa e positiva), sem o código 999999 (não identificado).
# A estimação usa 2022–2025; 2021 entra só no teste para trás.
montar_painel_psm <- function(caged_br, painel_em) {
  meses <- seq(as.Date("2021-01-01"), as.Date("2025-12-01"), by = "month")
  df <- caged_br |>
    filter(mes >= min(meses), mes <= max(meses), code_muni != 999999) |>
    group_by(code_muni) |> filter(n() == length(meses), all(estoque > 0)) |> ungroup() |>
    arrange(code_muni, mes)
  codes <- unique(df$code_muni)
  Y <- matrix(log(df$estoque), nrow = length(codes), byrow = TRUE, dimnames = list(codes, format(meses, "%Y-%m")))
  # rotatividade de 2022: média mensal de admissões e desligamentos sobre o estoque médio do ano
  rot <- df |> filter(format(mes, "%Y") == "2022") |> group_by(code_muni) |>
    summarise(rotat = sum((admissoes + desligamentos) / 2) / mean(estoque), .groups = "drop")
  munis <- tibble(code_muni = codes) |>
    left_join(select(painel_em$munis, -uf), by = "code_muni") |>
    left_join(rot, by = "code_muni") |>
    mutate(uf = unname(.uf_ibge[as.character(code_muni %/% 10000)]))
  list(Y = Y, meses = meses, munis = munis)
}

