# ── Robustez: covariáveis alternativas no escore de propensão (corte de 5%) ───────────────────────────
# Mesmos tratados (área inundada de 5% ou mais), mesmos candidatos a doadores (SC e PR sem desastre de chuva ou
# movimento de massa em mai–jul/2024), mesmo pareamento (vizinho mais próximo 1:1 no logit do escore, com reposição)
# e mesmo event study da especificação principal (sazonalidade de cada município retirada, referência abr/2024,
# erros agrupados por município); só mudam as covariáveis do escore. Pedido do Ricardo (reunião de 29/out e
# WhatsApp de 16/nov): mudar o pareamento, por exemplo com variáveis socioeconômicas ou com o emprego no passado.
# Tudo o que entra no escore é anterior às enchentes do Taquari de set e nov/2023: Censo de 2022 (31/jul/2022), PIB
# de 2019–2021, REGIC 2018 e emprego formal de jan/2022 a ago/2023.

# ── Novas variáveis de risco: as do exemplo do Ricardo (22/out) que ainda não estavam no pipeline ──────────
# chuva anual: média 1991–2020 da chuva total do ano (soma das 72 pêntadas do CHIRPS v3), em mm, média das células
# no município ponderada pela fração de cada célula dentro dele; município sem célula com dado recebe a mais próxima
chuva_anual <- function(arquivos_chirps, geo_sul) {
  r1 <- rast(arquivos_chirps[1])
  geo <- st_transform(geo_sul, crs(r1))
  tot <- Reduce(`+`, lapply(arquivos_chirps, function(f) { r <- rast(f); stopifnot(nlyr(r) == 72); sum(r) })) / length(arquivos_chirps)
  out <- st_drop_geometry(geo)[, c("code_muni", "name_muni", "uf")]
  out$chuva_anual <- exact_extract(tot, geo, "mean", progress = FALSE)
  sem <- which(is.na(out$chuva_anual))
  if (length(sem)) {
    celulas <- st_as_sf(as.points(tot, na.rm = TRUE))
    out$chuva_anual[sem] <- celulas[[1]][st_nearest_feature(geo[sem, ], celulas)]
  }
  out
}

# temperatura média: média 1991–2020 de (máxima + mínima) / 2 mensais do TerraClimate (~4 km, °C), por célula e
# depois no município; município sem célula com dado recebe a mais próxima
temperatura_media <- function(arquivos_tmax, arquivos_tmin, geo_sul) {
  tx <- rast(arquivos_tmax); tn <- rast(arquivos_tmin)
  stopifnot(nlyr(tx) == 360, nlyr(tn) == 360)
  tm <- (mean(tx) + mean(tn)) / 2
  geo <- st_transform(geo_sul, crs(tm))
  out <- st_drop_geometry(geo)[, c("code_muni", "name_muni", "uf")]
  out$temp_media <- exact_extract(tm, geo, "mean", progress = FALSE)
  sem <- which(is.na(out$temp_media))
  if (length(sem)) {
    celulas <- st_as_sf(as.points(tm, na.rm = TRUE))
    out$temp_media[sem] <- celulas[[1]][st_nearest_feature(geo[sem, ], celulas)]
  }
  out
}

# superfície de água: parcela da área do município coberta por água no MapBiomas de 2023 (Coleção 9, 30 m; classes
# 33, rio, lago e oceano, e 31, aquicultura), ponderada pela fração de cada célula dentro dele
agua_municipios <- function(arquivo_cobertura_sul, geo_sul) {
  cob <- rast(arquivo_cobertura_sul)
  geo <- st_transform(geo_sul, crs(cob))
  out <- st_drop_geometry(geo)[, c("code_muni", "name_muni", "uf")]
  out$agua <- exact_extract(cob, geo, function(v, w) {
    ok <- !is.na(v) & v != 0
    sum(w[ok & v %in% c(31, 33)]) / sum(w[ok])
  }, progress = FALSE)
  out
}

# ── Censo Demográfico de 2022 (download/censo2022_trabalho_renda.R) ──────────────────────────────────────
# renda_pc: rendimento nominal médio mensal domiciliar per capita (R$); informal: parcela dos ocupados de 14 anos
# ou mais que não contribuem para a previdência oficial no trabalho principal; ocup: nível da ocupação das pessoas
# de 14 anos ou mais; urbano: parcela da população em situação urbana; medio: parcela das pessoas de 25 anos ou mais
# com médio completo ou mais; sh_ocup_*: parcela dos ocupados de 14 anos ou mais na agropecuária, na indústria
# (extrativa, de transformação, eletricidade e gás), na construção, no comércio e na administração pública
censo2022_municipios <- function(arquivos) {
  # o target de arquivos (format = "file") perde os nomes do vetor: cada tabela é achada pelo número no nome
  tabela <- c(renda = "10295", previdencia = "10264", ocupacao = "10268", urbana = "10211", instrucao = "10061", secao = "10262")
  arquivos <- setNames(vapply(tabela, function(t) grep(paste0("sidra_", t, "_"), arquivos, value = TRUE), ""), names(tabela))
  le <- function(f) utils::read.csv(f, check.names = FALSE, fileEncoding = "UTF-8") |>
    mutate(code_muni = as.numeric(`Município (Código)`) %/% 10, v = suppressWarnings(as.numeric(Valor)))
  col <- function(x, nome) x[[paste0(nome, " (Código)")]]
  renda <- le(arquivos[["renda"]]) |> transmute(code_muni, renda_pc = v)
  prev <- le(arquivos[["previdencia"]])
  prev <- prev |> mutate(k = col(prev, "Condição de contribuição para instituto de previdência oficial no trabalho principal")) |>
    group_by(code_muni) |> summarise(informal = v[k == 15351] / v[k == 15349], .groups = "drop")
  ocup <- le(arquivos[["ocupacao"]]) |> transmute(code_muni, ocup = v / 100)
  urb <- le(arquivos[["urbana"]])
  urb <- urb |> mutate(k = col(urb, "Situação do domicílio")) |> group_by(code_muni) |>
    summarise(urbano = v[k == 1] / v[k == 6795], .groups = "drop")
  ins <- le(arquivos[["instrucao"]])
  ins <- ins |> mutate(k = col(ins, "Nível de instrução")) |> group_by(code_muni) |>
    summarise(medio = sum(v[k %in% c(9495, 99713)]) / v[k == 120704], .groups = "drop")
  sec <- le(arquivos[["secao"]])
  sec <- sec |> mutate(k = col(sec, "Seção de atividade do trabalho principal")) |> group_by(code_muni) |>
    summarise(sh_ocup_agro = v[k == 12640] / v[k == 95371], sh_ocup_ind = sum(v[k %in% c(12641, 12642, 12643)], na.rm = TRUE) / v[k == 95371],
              sh_ocup_cons = v[k == 95377] / v[k == 95371], sh_ocup_com = v[k == 12645] / v[k == 95371],
              sh_ocup_adm = v[k == 95383] / v[k == 95371], .groups = "drop")
  renda |> full_join(prev, by = "code_muni") |> full_join(ocup, by = "code_muni") |> full_join(urb, by = "code_muni") |>
    full_join(ins, by = "code_muni") |> full_join(sec, by = "code_muni")
}

# base dos testes: a do PSM de risco + as novas variáveis de risco + características socioeconômicas + emprego formal
# antes das enchentes do Taquari (porte, emprego por habitante e crescimento em jan/2022–ago/2023; rotatividade de 2022)
base_robustez <- function(px, b, cov, censo, anual, temp, agua) {
  aj <- px$meses >= as.Date("2022-01-01") & px$meses <= as.Date("2023-08-01")
  m22 <- px$meses >= as.Date("2022-01-01") & px$meses <= as.Date("2022-08-01")
  m23 <- px$meses >= as.Date("2023-01-01") & px$meses <= as.Date("2023-08-01")
  trab <- tibble(code_muni = px$munis$code_muni, log_emp = rowMeans(px$Y[, aj]),
                 g_2223 = rowMeans(px$Y[, m23]) - rowMeans(px$Y[, m22]), rotat = px$munis$rotat)
  b |>
    left_join(select(anual, code_muni, chuva_anual), by = "code_muni") |>
    left_join(select(temp, code_muni, temp_media), by = "code_muni") |>
    left_join(select(agua, code_muni, agua), by = "code_muni") |>
    left_join(transmute(cov, code_muni, alt, anos_enchente, log_pop = log(pop), log_dens = log(dens), log_pib_pc = log(pib_pc),
                        sh_agro, sh_ind, sh_adm, log_central = log1p(grau_regic), log_dist_cap = log1p(dist_capital), pop),
              by = "code_muni") |>
    left_join(mutate(censo, log_renda_pc = log(renda_pc)), by = "code_muni") |>
    left_join(trab, by = "code_muni") |>
    mutate(emp_pc = exp(log_emp) / pop)
}

# ── Conjuntos de covariáveis ────────────────────────────────────────────────────────────────────────
.vars_principal <- strsplit("chuva_forte+solo_lencol_raso+plano+twi_medio+dist_rio_1000+hand5_5000", "\\+")[[1]]
.blocos_rob <- list(
  classicas = c("chuva_anual", "temp_media", "alt", "agua"),             # exemplos do Ricardo (22/out)
  porte     = c("log_pop", "log_dens", "urbano"),                         # Censo 2022
  renda     = c("log_renda_pc", "medio"),                                 # Censo 2022
  estrutura = c("log_pib_pc", "sh_agro", "sh_ind", "sh_adm"),             # PIB dos Municípios, 2019–2021
  trabalho  = c("ocup", "informal"),                                      # Censo 2022
  rede      = c("log_central", "log_dist_cap"),                           # REGIC 2018 e distância à capital
  emprego   = c("log_emp", "emp_pc", "g_2223", "rotat"))                  # Novo CAGED, jan/2022–ago/2023
.socio_rob <- with(.blocos_rob, c(porte, renda, estrutura, trabalho, rede))
.todas_rob <- unique(c(.vars_principal, "cwd_medio", "umidade_solo", "dist_rio_20000", "hand5_20000", "anos_enchente",
                       unlist(.blocos_rob)))

# id, painel, rótulo (inglês) e covariáveis de cada teste; "Main +" = as seis da especificação principal mais as listadas
.conjuntos_rob <- function() {
  P <- .vars_principal; B <- .blocos_rob
  troca <- function(de, para) replace(P, match(de, P), para)
  tibble::tribble(
    ~id, ~painel, ~rotulo, ~vars, ~vars_curto,
    "principal", "Main", "Main specification", P, "",
    "A1", "A", "Classic flood predictors only", B$classicas, "annual rainfall, mean temperature, elevation of the seat, water surface share",
    "A2", "A", "Main + classic flood predictors", c(P, B$classicas), "main + annual rainfall, mean temperature, elevation of the seat, water surface share",
    "A3", "A", "Main + other climate measures", c(P, "cwd_medio", "umidade_solo"), "main + prolonged rainfall, soil moisture",
    "A4", "A", "Annual instead of heavy rainfall", troca("chuva_forte", "chuva_anual"), "main, with annual rainfall instead of heavy rainfall",
    "A5", "A", "Larger rivers", troca(c("dist_rio_1000", "hand5_5000"), c("dist_rio_20000", "hand5_20000")),
      "main, with distance to river and HAND share for rivers above 20,000 square km",
    "A6", "A", "Main + past rainfall disasters", c(P, "anos_enchente"), "main + years with recorded rainfall disasters, 1991-2022",
    "B1", "B", "Main + size and urbanization", c(P, B$porte), "main + population, population density, urban share",
    "B2", "B", "Main + income and education", c(P, B$renda), "main + household income per capita, adults with secondary education",
    "B3", "B", "Main + production structure", c(P, B$estrutura), "main + GDP per capita, value-added shares of agriculture, industry, public administration",
    "B4", "B", "Main + labor market (Census)", c(P, B$trabalho), "main + employment rate, informality rate",
    "B5", "B", "Main + urban network", c(P, B$rede), "main + urban centrality, distance to the state capital",
    "B6", "B", "Main + all socioeconomic", c(P, .socio_rob), "main + all variables in B1-B5",
    "B7", "B", "Main + income, education, and production structure", c(P, B$renda, B$estrutura), "main + all variables in B2 and B3",
    "C1", "C", "Main + formal employment level", c(P, "log_emp"), "main + formal employment (log), Jan 2022-Aug 2023",
    "C2", "C", "Main + formal employment per capita", c(P, "emp_pc"), "main + formal employment per capita, Jan 2022-Aug 2023",
    "C3", "C", "Main + formal employment growth and turnover", c(P, "g_2223", "rotat"), "main + formal employment growth 2022-23, turnover 2022",
    "C4", "C", "Main + all formal employment measures", c(P, B$emprego), "main + all variables in C1-C3",
    "D1", "D", "Main + all socioeconomic + all employment", c(P, .socio_rob, B$emprego), "main + all variables in B1-B5 and C1-C3",
    "E1", "E", "Income, education, and production structure only", c(B$renda, B$estrutura), "all variables in B2 and B3, without the flood risk factors",
    "E2", "E", "Formal employment level only", "log_emp", "formal employment (log), Jan 2022-Aug 2023, without the flood risk factors",
    "E3", "E", "Socioeconomic and employment level only", c(B$renda, B$estrutura, "log_emp"), "all variables in B2, B3, and C1, without the flood risk factors",
    "E4", "E", "All socioeconomic and employment only", c(.socio_rob, B$emprego), "all variables in B1-B5 and C1-C3, without the flood risk factors")
}

# ATT agregado: média simples dos coeficientes de ini a fim, com o erro-padrão da combinação linear (covariância
# agrupada por município) e p pela t com G - 1 graus de liberdade, como em att_agregado_principal
.att_es <- function(es, ini = "2024-05", fim = "2025-12") {
  cf <- coef(es); V <- vcov(es); m <- sub("^m::(.*):D$", "\\1", names(cf))
  a <- as.numeric(m >= ini & m <= fim); a <- a / sum(a)
  est <- sum(a * cf); ep <- sqrt(drop(t(a) %*% V %*% a)); G <- es$fixef_sizes[["u"]]
  tibble(att = est, ep = ep, p = 2 * pt(-abs(est / ep), df = G - 1))
}

# um teste: balanceamento, event study com a sazonalidade retirada e ATT agregado
.um_rob <- function(px, b, vars, corte = 0.05) {
  g <- suppressWarnings(.um_psm_risco(px, b, corte, NA, conj = "rob", vars = vars, todas = .todas_rob))
  r <- .modelo_es_saz(px, b, corte, vars)
  bal <- g$bal[[1]]
  bind_cols(select(g, n_trat, n_doad, n_pares, reuso_max, smd_max, p_min_depois, rmse_pre_saz, p_pre_saz, bal, coefs_saz),
            .att_es(r$es),
            tibble(smd_principal = max(abs(bal$dp_depois[bal$var %in% .vars_principal]))))
}

robustez_covariaveis <- function(px, b) {
  cj <- .conjuntos_rob()
  bind_rows(lapply(seq_len(nrow(cj)), function(k) bind_cols(cj[k, ], .um_rob(px, b, cj$vars[[k]]))))
}

# ── Figura única da robustez por lógica (16/nov; protótipo A escolhido pelo Lucas) ─────────────────────────
# Um painel por lógica, com o event study mensal de cada escore alternativo sobreposto ao da especificação principal.
# A principal mantém as cores da figura de resultados (linha #0C447C, faixa #378ADD com alpha 0,2); as alternativas
# usam laranja, verde-água e violeta da paleta de referência da skill de visualização. As quatro cores juntas passam
# no cálculo de distâncias (OKLab, simulação de daltonismo de Machado et al., 2009): menor distância de 18 em visão
.paineis_rob <- list(`(a) Other flood risk measures` = c("A4", "A6"),
                     `(b) Matches also similar in the economy` = c("B2", "B3"),
                     `(c) Pre-flood formal employment` = "C1",
                     `(d) Without the flood risk factors` = c("E1", "E2", "E3"))
.rot_fig_rob <- c(principal = "Main specification", A4 = "Annual instead of heavy rainfall",
                  A6 = "Main + past rainfall disasters", B2 = "Main + income and education",
                  B3 = "Main + production structure", C1 = "Main + formal employment level",
                  E1 = "Socioeconomic", E2 = "Formal employment level", E3 = "Socioeconomic and formal employment level")

figura_robustez_logicas <- function(r, pasta, paineis = .paineis_rob, rot = .rot_fig_rob) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  linha <- c("#0C447C", "#eb6834", "#1baf7a", "#6250d6")
  faixa <- c("#378ADD", "#eb6834", "#1baf7a", "#6250d6")
  opac  <- c(0.2, 0.13, 0.13, 0.13)
  tipos <- c("solid", "solid", "42", "13")
  num <- function(x) formatC(x, format = "f", digits = 2)   # texto simples para o pdf()
  rotulo <- function(id) { x <- r[r$id == id, ]; paste0(rot[[id]], ":  ", num(100 * x$att), .estrelas(x$p), " (", num(100 * x$ep), ")") }
  tema <- theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          plot.title = element_text(size = 9, face = "bold"), legend.position = "inside",
          legend.position.inside = c(0.01, 0.02), legend.justification = c(0, 0), legend.title = element_blank(),
          legend.text = element_text(size = 7), legend.key.width = unit(1.4, "lines"), legend.key.height = unit(0.75, "lines"),
          legend.background = element_rect(fill = alpha("white", 0.85), colour = NA), legend.spacing.y = unit(0, "pt"))
  painel <- function(tit, ids) {
    ids <- c("principal", ids); labs_ <- unname(vapply(ids, rotulo, "")); k <- seq_along(ids)
    d <- bind_rows(lapply(k, function(j) mutate(r$coefs_saz[[which(r$id == ids[j])]], serie = labs_[j])))
    d$serie <- factor(d$serie, labs_)
    ggplot(d, aes(mes, beta, colour = serie, linetype = serie)) +
      geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
      geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3, colour = "grey30") +
      geom_ribbon(aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep, fill = serie, alpha = serie), colour = NA) +
      geom_line(data = filter(d, serie != labs_[1]), linewidth = 0.5) +
      geom_line(data = filter(d, serie == labs_[1]), linewidth = 0.55) +       # principal por cima
      scale_colour_manual(values = linha[k], limits = labs_) + scale_fill_manual(values = faixa[k], limits = labs_) +
      scale_alpha_manual(values = opac[k], limits = labs_) + scale_linetype_manual(values = tipos[k], limits = labs_) +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = 0.01)) +
      coord_cartesian(ylim = c(-15, 8)) + labs(title = tit, x = NULL, y = "Treated minus matches (p.p.)") + tema
  }
  g <- patchwork::wrap_plots(Map(painel, names(paineis), paineis), ncol = 2)
  f <- file.path(pasta, "rob_cov_logicas_es_en.pdf")
  ggsave(f, g, width = 7.5, height = 5.8)
  f
}

# ── Robustez: nível de agrupamento dos erros-padrão (16/nov) ───────────────────────────────────────────────
# Mesmo pareamento e mesmo event study da especificação principal (os coeficientes não mudam); só muda a matriz de
# covariância. Microrregião e mesorregião do IBGE (Localidades 2010, a sede de cada município); os municípios criados
# depois de 2010 recebem as da sede mais próxima. Centroides dos municípios para os erros de Conley (1999).
regioes_ibge <- function(arquivo_localidades, geo_sul) {
  loc <- sf::read_sf(arquivo_localidades) |> sf::st_drop_geometry() |> filter(CD_NIVEL == "1") |>
    transmute(code_muni = as.numeric(substr(CD_GEOCODM, 1, 6)), micro = paste(substr(CD_GEOCODM, 1, 2), NM_MICRO),
              meso = paste(substr(CD_GEOCODM, 1, 2), NM_MESO))
  geo <- sf::st_make_valid(geo_sul)
  cen <- suppressWarnings(sf::st_centroid(sf::st_transform(geo, 5880)))
  xy <- sf::st_coordinates(sf::st_transform(cen, 4326))
  out <- tibble(code_muni = geo$code_muni, uf = geo$uf, lon = xy[, 1], lat = xy[, 2]) |> left_join(loc, by = "code_muni")
  sem <- which(is.na(out$micro))
  if (length(sem)) {
    com <- which(!is.na(out$micro))
    viz <- com[sf::st_nearest_feature(cen[sem, ], cen[com, ])]
    out$micro[sem] <- out$micro[viz]; out$meso[sem] <- out$meso[viz]
  }
  out
}

robustez_cluster <- function(px, b, reg, corte = 0.05, ini = "2024-05", fim = "2025-12",
                             conley_km = c(50, 100, 200)) {
  vars <- strsplit(.principal_risco, "\\+")[[1]]
  d <- b |> filter((uf == "RS" & inund >= corte) | (uf != "RS" & !desastre_curto)) |>
    mutate(D = as.integer(uf == "RS")) |> filter(if_all(all_of(vars), ~ !is.na(.x)))
  d$lp <- predict(glm(reformulate(vars, "D"), family = binomial, data = d), type = "link")
  t <- which(d$D == 1); c0 <- which(d$D == 0)
  par <- c0[vapply(t, function(i) which.min(abs(d$lp[c0] - d$lp[i])), 1L)]
  usos <- table(par); jc <- as.integer(names(usos)); wc <- as.numeric(usos)
  idx <- c(t, jc); un <- d$linha[idx]; w <- c(rep(1, length(t)), wc); D <- c(rep(1, length(t)), rep(0, length(jc)))
  nm <- length(px$meses)
  r <- reg[match(d$code_muni[idx], reg$code_muni), ]
  stopifnot(!anyNA(r$micro), !anyNA(r$lat))
  es_d <- tibble(u = rep(seq_along(un), each = nm), mes = rep(px$meses, length(un)),
                 y = as.vector(t(px$Y[un, ])), D = rep(D, each = nm), w = rep(w, each = nm),
                 micro = rep(r$micro, each = nm), meso = rep(r$meso, each = nm),
                 lat = rep(r$lat, each = nm), lon = rep(r$lon, each = nm)) |>
    mutate(m = format(mes, "%Y-%m"), cm = format(mes, "%m")) |> group_by(u, cm) |>
    mutate(y_saz = y - mean(y[mes <= as.Date("2024-04-01")])) |> ungroup()
  es <- fixest::feols(y_saz ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u)
  cf <- coef(es); m <- sub("^m::(.*):D$", "\\1", names(cf))
  # confere com a especificação principal
  ref <- .modelo_es_saz(px, b, corte, vars)$es
  stopifnot(max(abs(cf - coef(ref))) < 1e-10, max(abs(sqrt(diag(vcov(ref))) - sqrt(diag(vcov(es))))) < 1e-10)
  a <- as.numeric(m >= ini & m <= fim); a <- a / sum(a)
  G_mun <- length(un)
  versoes <- c(list(
    list(id = "municipio", rotulo = "Municipality", V = vcov(es, cluster = ~u), G = G_mun),
    list(id = "micro", rotulo = "Microregion", V = vcov(es, cluster = ~micro), G = length(unique(r$micro))),
    list(id = "meso", rotulo = "Mesoregion", V = vcov(es, cluster = ~meso), G = length(unique(r$meso)))),
    lapply(conley_km, function(k) list(id = paste0("conley", k), rotulo = paste0("Conley, ", k, " km"),
                                       V = vcov(es, vcov = fixest::conley(k)), G = G_mun)))
  bind_rows(lapply(versoes, function(v) {
    ep_m <- sqrt(diag(v$V)); est <- sum(a * cf); ep <- sqrt(drop(t(a) %*% v$V %*% a))
    tibble(id = v$id, rotulo = v$rotulo, clusters = v$G, att = est, ep = ep,
           p = 2 * pt(-abs(est / ep), df = v$G - 1),
           coefs = list(tibble(mes = as.Date(paste0(m, "-01")), beta = 100 * cf, ep = 100 * ep_m) |>
                          bind_rows(tibble(mes = as.Date("2024-04-01"), beta = 0, ep = 0)) |> arrange(mes)))
  })) |> mutate(n_trat = length(t), n_pares = length(jc))
}

# Figura: o mesmo event study, com a faixa de IC de 95% do agrupamento por município (cores da figura de resultados) e
# os limites do IC com agrupamento por microrregião e por mesorregião; legenda com o ATT (EP) e o número de grupos.
figura_robustez_cluster <- function(rc, pasta, ids = c("municipio", "micro", "meso")) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  rc <- rc[match(ids, rc$id), ]
  num <- function(x) formatC(x, format = "f", digits = 2)
  labs_ <- paste0(rc$rotulo, " (", rc$clusters, " clusters):  ", num(100 * rc$att), vapply(rc$p, .estrelas, ""),
                  " (", num(100 * rc$ep), ")")
  d <- bind_rows(lapply(seq_len(nrow(rc)), function(j) mutate(rc$coefs[[j]], serie = labs_[j])))
  d$serie <- factor(d$serie, labs_)
  base <- filter(d, serie == labs_[1])
  lim <- filter(d, serie != labs_[1])
  cores <- setNames(c("#0C447C", "#eb6834", "#1baf7a"), labs_)
  tipos <- setNames(c("solid", "solid", "42"), labs_)
  g <- ggplot() +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3) +
    geom_ribbon(data = base, aes(mes, ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep), fill = "#378ADD", alpha = 0.2) +
    geom_line(data = lim, aes(mes, beta - 1.96 * ep, colour = serie, linetype = serie), linewidth = 0.45) +
    geom_line(data = lim, aes(mes, beta + 1.96 * ep, colour = serie, linetype = serie), linewidth = 0.45) +
    geom_line(data = base, aes(mes, beta, colour = serie, linetype = serie), linewidth = 0.45) +
    scale_colour_manual(values = cores, limits = labs_) + scale_linetype_manual(values = tipos, limits = labs_) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(x = NULL, y = "Treated minus matches (p.p.)") +
    theme_minimal(base_size = 10) +
    theme(panel.grid.minor = element_blank(), legend.position = "inside", legend.position.inside = c(0.995, 0.99),
          legend.justification = c(1, 1), legend.title = element_blank(), legend.text = element_text(size = 7.5),
          legend.key.width = unit(1.6, "lines"), legend.key.height = unit(0.8, "lines"),
          legend.background = element_rect(fill = alpha("white", 0.85), colour = NA))
  f <- file.path(pasta, "rob_cluster_es_en.pdf")
  ggsave(f, g, width = 7, height = 2.7)
  f
}

# ── Robustez: série sem retirar a sazonalidade (16/nov) ────────────────────────────────────────────────────
# Mesmo pareamento e mesmo event study da especificação principal, com o log do estoque de emprego como está, sem
# subtrair a média de cada mês do calendário (jan/2021–abr/2024) de cada município. Os efeitos fixos de mês continuam
# no modelo, então só a parte da sazonalidade comum a todos os municípios sai. Confere os coeficientes com os da
# série original de .um_psm_risco e os da série dessazonalizada com .modelo_es_saz.
robustez_sazonalidade <- function(px, b, corte = 0.05, ini = "2024-05", fim = "2025-12") {
  vars <- strsplit(.principal_risco, "\\+")[[1]]
  d <- b |> filter((uf == "RS" & inund >= corte) | (uf != "RS" & !desastre_curto)) |>
    mutate(D = as.integer(uf == "RS")) |> filter(if_all(all_of(vars), ~ !is.na(.x)))
  d$lp <- predict(glm(reformulate(vars, "D"), family = binomial, data = d), type = "link")
  t <- which(d$D == 1); c0 <- which(d$D == 0)
  par <- c0[vapply(t, function(i) which.min(abs(d$lp[c0] - d$lp[i])), 1L)]
  usos <- table(par); jc <- as.integer(names(usos)); wc <- as.numeric(usos)
  un <- c(d$linha[t], d$linha[jc]); w <- c(rep(1, length(t)), wc); D <- c(rep(1, length(t)), rep(0, length(jc)))
  nm <- length(px$meses)
  es_d <- tibble(u = rep(seq_along(un), each = nm), mes = rep(px$meses, length(un)),
                 y = as.vector(t(px$Y[un, ])), D = rep(D, each = nm), w = rep(w, each = nm)) |>
    mutate(m = format(mes, "%Y-%m"), cm = format(mes, "%m")) |> group_by(u, cm) |>
    mutate(y_saz = y - mean(y[mes <= as.Date("2024-04-01")])) |> ungroup()
  orig <- fixest::feols(y ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u)
  saz  <- fixest::feols(y_saz ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u)
  stopifnot(max(abs(coef(saz) - coef(.modelo_es_saz(px, b, corte, vars)$es))) < 1e-10)
  ref <- suppressWarnings(.um_psm_risco(px, b, corte, 5, conj = "sub", vars = vars))$coefs[[1]]
  m <- sub("^m::(.*):D$", "\\1", names(coef(orig)))
  stopifnot(max(abs(100 * coef(orig) - ref$beta[match(m, format(ref$mes, "%Y-%m"))])) < 1e-8)
  a <- as.numeric(m >= ini & m <= fim); a <- a / sum(a); G <- length(un)
  pre <- which(m < "2024-04")
  bind_rows(lapply(list(list("removida", "Seasonality removed (main specification)", saz),
                        list("mantida", "Seasonality kept", orig)), function(v) {
    es <- v[[3]]; cf <- coef(es); V <- vcov(es)
    est <- sum(a * cf); ep <- sqrt(drop(t(a) %*% V %*% a))
    wpre <- fixest::wald(es, keep = paste0("^m::(", paste(m[pre], collapse = "|"), "):D$"), print = FALSE)
    tibble(id = v[[1]], rotulo = v[[2]], att = est, ep = ep, p = 2 * pt(-abs(est / ep), df = G - 1), p_pre = wpre$p,
           coefs = list(tibble(mes = as.Date(paste0(m, "-01")), beta = 100 * cf, ep = 100 * sqrt(diag(V))) |>
                          bind_rows(tibble(mes = as.Date("2024-04-01"), beta = 0, ep = 0)) |> arrange(mes)))
  }))
}

# Figura: as duas séries sobrepostas, a principal nas cores da figura de resultados e a série original em laranja
figura_robustez_sazonalidade <- function(rs, pasta) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  num <- function(x) formatC(x, format = "f", digits = 2)
  labs_ <- paste0(rs$rotulo, ":  ", num(100 * rs$att), vapply(rs$p, .estrelas, ""), " (", num(100 * rs$ep), ")")
  d <- bind_rows(lapply(seq_len(nrow(rs)), function(j) mutate(rs$coefs[[j]], serie = labs_[j])))
  d$serie <- factor(d$serie, labs_)
  g <- ggplot(d, aes(mes, beta, colour = serie, linetype = serie)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3) +
    geom_ribbon(aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep, fill = serie, alpha = serie), colour = NA) +
    geom_line(data = filter(d, serie == labs_[2]), linewidth = 0.45) +
    geom_line(data = filter(d, serie == labs_[1]), linewidth = 0.45) +            # principal por cima
    scale_colour_manual(values = c("#0C447C", "#eb6834"), limits = labs_) +
    scale_fill_manual(values = c("#378ADD", "#eb6834"), limits = labs_) +
    scale_alpha_manual(values = c(0.2, 0.13), limits = labs_) +
    scale_linetype_manual(values = c("solid", "42"), limits = labs_) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(x = NULL, y = "Treated minus matches (p.p.)") +
    theme_minimal(base_size = 10) +
    theme(panel.grid.minor = element_blank(), legend.position = "inside", legend.position.inside = c(0.01, 0.02),
          legend.justification = c(0, 0), legend.title = element_blank(), legend.text = element_text(size = 7.5),
          legend.key.width = unit(1.6, "lines"), legend.key.height = unit(0.8, "lines"),
          legend.background = element_rect(fill = alpha("white", 0.85), colour = NA))
  f <- file.path(pasta, "rob_sazonalidade_es_en.pdf")
  ggsave(f, g, width = 7, height = 2.7)
  f
}

# ── Robustez: outros cortes de tratamento (16/nov) ─────────────────────────────────────────────────────────
# Só muda o corte da área inundada (10%, 15%, 20%); as covariáveis do escore, os candidatos a doadores, o pareamento e
# o event study são os da especificação principal (.coefs_principal e att_agregado_principal, já no pipeline). Um
# painel por corte, com a principal (5%) nas cores da figura de resultados e o corte alternativo em laranja; o ATT de
# cada corte vai no painel, o da principal na legenda.
figura_robustez_cortes <- function(px, b, att, pasta, cortes = c(0.10, 0.15, 0.20)) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  num <- function(x) formatC(x, format = "f", digits = 2)
  txt_att <- function(cc) { a <- att[abs(att$corte - cc) < 1e-9, ]; paste0(num(100 * a$att), .estrelas(a$p), " (", num(100 * a$ep), ")") }
  rot_p <- paste0("(", letters[seq_along(cortes)], ") Flooded area of ", round(100 * cortes), "% or more\nATT: ",
                  vapply(cortes, txt_att, ""))
  nomes <- c(paste0("Main specification, 5% or more:  ", txt_att(0.05)), "Alternative cutoff")
  pega <- function(cc) filter(.coefs_principal(px, b, cc), versao == "Seasonality removed") |> select(mes, beta, ep)
  principal <- pega(0.05)
  d <- bind_rows(lapply(seq_along(cortes), function(j)
    bind_rows(mutate(principal, serie = nomes[1]), mutate(pega(cortes[j]), serie = nomes[2])) |> mutate(painel = rot_p[j])))
  d$serie <- factor(d$serie, nomes); d$painel <- factor(d$painel, rot_p)
  g <- ggplot(d, aes(mes, beta, colour = serie, linetype = serie)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3) +
    geom_ribbon(aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep, fill = serie, alpha = serie), colour = NA) +
    geom_line(data = filter(d, serie == nomes[2]), linewidth = 0.45) +
    geom_line(data = filter(d, serie == nomes[1]), linewidth = 0.45) +          # principal por cima
    facet_wrap(~ painel, nrow = 1) +
    scale_colour_manual(values = c("#0C447C", "#eb6834"), limits = nomes) +
    scale_fill_manual(values = c("#378ADD", "#eb6834"), limits = nomes) +
    scale_alpha_manual(values = c(0.2, 0.13), limits = nomes) +
    scale_linetype_manual(values = c("solid", "42"), limits = nomes) +
    scale_x_date(breaks = as.Date(paste0(2021:2025, "-01-01")), date_labels = "%Y") +
    labs(x = NULL, y = "Treated minus matches (p.p.)") +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), strip.text = element_text(hjust = 0, face = "bold"),
          legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(size = 7.5),
          legend.key.width = unit(1.6, "lines"), axis.text.x = element_text(size = 7))
  f <- file.path(pasta, "rob_cortes_es_en.pdf")
  ggsave(f, g, width = 7, height = 2.9)
  f
}

