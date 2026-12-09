# Painel balanceado de emprego formal do Brasil (base do painel do PSM, 7_psm.R) e funções de formatação de
# números usadas nas tabelas e figuras.

# código IBGE da UF (dois primeiros dígitos do município) → sigla
.uf_ibge <- c(`11` = "RO", `12` = "AC", `13` = "AM", `14` = "RR", `15` = "PA", `16` = "AP", `17` = "TO",
              `21` = "MA", `22` = "PI", `23` = "CE", `24` = "RN", `25` = "PB", `26` = "PE", `27` = "AL",
              `28` = "SE", `29` = "BA", `31` = "MG", `32` = "ES", `33` = "RJ", `35` = "SP", `41` = "PR",
              `42` = "SC", `43` = "RS", `50` = "MS", `51` = "MT", `52` = "GO", `53` = "DF")

# Painel balanceado do Brasil: matriz de log do estoque (município × mês) e características
# dos municípios do RS (situação, exposição em unidades de 10 p.p., estoque de abr/2024)
painel_efeito_medio <- function(caged_br, enchentes_rs, mapbiomas_rs, urbano_rs,
                                inicio = as.Date("2022-01-01"),
                                fim    = as.Date("2025-12-01")) {
  meses <- seq(inicio, fim, by = "month")
  df <- caged_br |>
    filter(mes >= inicio, mes <= fim) |>
    group_by(code_muni) |>
    filter(n() == length(meses), all(estoque > 0)) |>
    ungroup() |>
    arrange(code_muni, mes)

  expo <- enchentes_rs |>
    sf::st_drop_geometry() |>
    transmute(code_muni, situacao = coalesce(situacao_do_municipio, "nao_homologado"),
              pop = 10 * coalesce(censo_2022_pop_pct, 0)) |>
    left_join(mapbiomas_rs |> transmute(code_muni, area = 10 * share_area_inundada), by = "code_muni") |>
    left_join(urbano_rs |> transmute(code_muni, urbano = 10 * share_urbano_atingido), by = "code_muni")

  munis <- df |>
    filter(mes == as.Date("2024-04-01")) |>
    transmute(code_muni, uf = unname(.uf_ibge[as.character(code_muni %/% 10000)]), estoque_abr24 = estoque) |>
    left_join(expo, by = "code_muni") |>
    mutate(across(c(pop, area, urbano), ~ ifelse(uf == "RS", coalesce(.x, 0), NA_real_)))

  Y <- matrix(log(df$estoque), nrow = nrow(munis), byrow = TRUE,
              dimnames = list(munis$code_muni, format(meses, "%Y-%m")))
  list(Y = Y, meses = meses, munis = munis)
}

# números: vírgula decimal em português, ponto em inglês; sinal de menos matemático
.num_em <- function(x, d = 2, idioma = "pt") {
  x <- round(x, d); x[x == 0] <- 0  # evita "-0,00"
  pt <- idioma == "pt"
  sub("^-", "$-$", formatC(x, format = "f", digits = d, decimal.mark = if (pt) "," else ".",
                           big.mark = if (pt) "." else ","))
}
.int_em <- function(x, idioma = "pt") formatC(x, format = "d", big.mark = if (idioma == "pt") "." else ",")

