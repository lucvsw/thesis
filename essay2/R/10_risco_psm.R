# Covariáveis do PSM de risco de enchente (diretrizes do Ricardo, 22/out/2026): cross-section,
# só variáveis geográficas e climáticas fixas no tempo, para os municípios de RS, SC e PR.

# Municípios de RS, SC e PR (IBGE 2022, geobr), código de 6 dígitos como no resto do pipeline
read_geo_sul <- function() {
  lapply(c("RS", "SC", "PR"), function(uf) read_municipality(code_muni = uf, year = 2022, simplified = TRUE)) |>
    bind_rows() |>
    transmute(code_muni = as.numeric(substr(as.character(code_muni), 1, 6)),
              name_muni, uf = abbrev_state, geom)
}

# Maior número de dias consecutivos com chuva >= 1 mm numa série diária (CWD do ETCCDI).
# Sequências contadas dentro do ano civil: uma que atravessa 31/dez é cortada.
maior_sequencia_umida <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  s <- rle(x >= 1)
  if (!any(s$values)) return(0)
  max(s$lengths[s$values])
}

# Chuva prolongada: CWD calculado em cada célula do BR-DWGD (0,1°) em cada ano de 1991 a 2020,
# média dos 30 anos por célula e, só então, média das células no município, ponderada pela
# fração de cada célula dentro dele. Calcular na célula antes de agregar evita que o tamanho do
# município entre no índice (num município grande, a média diária mistura células com e sem
# chuva). Células fora do Brasil (sem dado) não entram na média. A grade recorta a costa: um
# município sem nenhuma célula com dado (Bombinhas, SC) recebe o valor da célula mais próxima.
chuva_prolongada <- function(arquivos_brdwgd, geo_sul) {
  cwd_anos <- rast(lapply(arquivos_brdwgd, function(f) app(rast(f), maior_sequencia_umida)))
  cwd_rast <- mean(cwd_anos)
  geo <- st_transform(geo_sul, crs(cwd_rast))
  out <- geo |>
    st_drop_geometry() |>
    mutate(
      cwd_medio = exact_extract(cwd_rast, geo, "mean", progress = FALSE),
      cobertura_cwd = exact_extract(!is.na(cwd_rast), geo, "mean", progress = FALSE),
      cwd_celula_vizinha = is.na(cwd_medio)
    )
  if (any(out$cwd_celula_vizinha)) {
    celulas <- st_as_sf(as.points(cwd_rast, na.rm = TRUE))
    sem <- which(out$cwd_celula_vizinha)
    out$cwd_medio[sem] <- celulas[[1]][st_nearest_feature(geo[sem, ], celulas)]
  }
  out
}

# Chuva forte: média 1991–2020 da maior chuva acumulada em um bloco de cinco dias (pêntada) em cada ano,
# em mm (análoga ao Rx5day do ETCCDI). CHIRPS v3 por pêntada (0,05°), não o diário: no CHIRPS o valor
# diário é a pêntada repartida por um modelo, não observação. Primeiro agrega ao município (chuva de cada
# pêntada = média das células, ponderada pela fração de cada célula dentro dele), depois calcula o índice:
# mede a chuva sobre o território como um todo. Células sem dado (mar) não entram; município sem nenhuma
# célula com dado recebe a série da célula mais próxima.
chuva_forte <- function(arquivos_chirps, geo_sul) {
  r1 <- rast(arquivos_chirps[1])
  geo <- st_transform(geo_sul, crs(r1))
  out <- st_drop_geometry(geo)[, c("code_muni", "name_muni", "uf")]
  out$cobertura_chirps <- exact_extract(!is.na(r1[[1]]), geo, "mean", progress = FALSE)
  sem <- which(out$cobertura_chirps == 0)
  if (length(sem)) {
    celulas <- st_as_sf(as.points(r1[[1]], na.rm = TRUE))
    viz <- st_coordinates(celulas)[st_nearest_feature(geo[sem, ], celulas), , drop = FALSE]
  }
  maximos <- sapply(arquivos_chirps, function(f) {
    r <- rast(f)
    stopifnot(nlyr(r) == 72)
    p <- as.matrix(exact_extract(r, geo, "mean", progress = FALSE))
    if (length(sem)) p[sem, ] <- as.matrix(extract(r, viz))
    apply(p, 1, max)
  })
  stopifnot(ncol(maximos) == 30, !anyNA(maximos))
  out$chuva_forte <- rowMeans(maximos)
  out$chuva_forte_celula_vizinha <- out$cobertura_chirps == 0
  out
}

# Umidade do solo: média 1991–2020 da água armazenada no solo ao fim de cada mês (TerraClimate,
# ~4 km, mm), primeiro por célula e depois no município, ponderada pela fração de cada célula
# dentro dele. É a umidade climática da região: o balanço hídrico é feito célula a célula, sem
# água escorrendo para os vales, então não separa terras perto e longe dos rios. Células sem dado
# (mar, lagoas) não entram na média; município sem nenhuma célula com dado recebe a mais próxima.
umidade_solo <- function(arquivos_terraclimate, geo_sul) {
  soil <- rast(arquivos_terraclimate)
  stopifnot(nlyr(soil) == 360)
  umid_rast <- mean(soil)
  geo <- st_transform(geo_sul, crs(umid_rast))
  out <- geo |>
    st_drop_geometry() |>
    mutate(
      umidade_solo = exact_extract(umid_rast, geo, "mean", progress = FALSE),
      cobertura_umidade = exact_extract(!is.na(umid_rast), geo, "mean", progress = FALSE),
      umidade_celula_vizinha = is.na(umidade_solo)
    )
  if (any(out$umidade_celula_vizinha)) {
    celulas <- st_as_sf(as.points(umid_rast, na.rm = TRUE))
    sem <- which(out$umidade_celula_vizinha)
    out$umidade_solo[sem] <- celulas[[1]][st_nearest_feature(geo[sem, ], celulas)]
  }
  out
}

# Características do solo: grupos hidrológicos do HYSOGs250m (Ross et al., 2018; ~250 m). Classes:
# 1–4 = A–D (potencial de escoamento baixo a alto, pela camada mais restritiva até 1 m; rocha a
# menos de 50 cm vira D); 11–14 = A/D–D/D (lençol a menos de 60 cm: alto potencial, salvo se
# drenado). Duas formas, como parcela da área do município com dado, ponderada pela fração de cada
# célula dentro dele: alto potencial (D e duplos) e só os duplos (lençol raso). Células sem dado
# (mar, lagoas) não entram; município sem nenhuma célula com dado recebe a mais próxima.
solo_hysogs <- function(arquivo_hysogs, geo_sul) {
  hsg <- rast(arquivo_hysogs)
  classes <- c(alto = "solo_alto_escoamento", duplo = "solo_lencol_raso")
  ind <- c(hsg %in% c(4, 11:14), hsg %in% 11:14)
  ind <- mask(ind, hsg)
  names(ind) <- classes
  geo <- st_transform(geo_sul, crs(hsg))
  parcelas <- exact_extract(ind, geo, "mean", progress = FALSE)
  names(parcelas) <- classes
  out <- geo |>
    st_drop_geometry() |>
    bind_cols(parcelas) |>
    mutate(cobertura_hysogs = exact_extract(!is.na(hsg), geo, "mean", progress = FALSE),
           hysogs_celula_vizinha = is.na(solo_alto_escoamento))
  if (any(out$hysogs_celula_vizinha)) {
    celulas <- st_as_sf(as.points(ind, na.rm = TRUE))
    sem <- which(out$hysogs_celula_vizinha)
    viz <- st_nearest_feature(geo[sem, ], celulas)
    for (v in classes) out[[v]][sem] <- celulas[[v]][viz]
  }
  out
}

# Distância ao rio: média, sobre o território do município, da distância ao trecho de drenagem mais
# próximo com área drenada (NUAREAMONT, BHO 2017 50k da ANA, só rios com 50 km² ou mais) acima do limiar, em km. Limiar
# principal de 20 mil km²; 1 mil e 5 mil km² como robustez. Grade de 1 km em SIRGAS 2000 / Brazil
# Polyconic (a BHO vem em Pseudo-Mercator, que estica as distâncias). Os trechos vêm de uma janela
# 300 km maior que os três estados, para que o rio mais próximo possa estar em outro estado. A
# célula cortada por um trecho tem distância zero; as lagoas (Patos, Mirim) não têm trecho na BHO.
distancia_rio <- function(arquivo_trechos, geo_sul, limiares = c(20000, 5000, 1000)) {
  geo <- st_transform(geo_sul, 5880)
  janela <- st_as_sfc(st_bbox(st_buffer(st_as_sfc(st_bbox(geo)), 300000)))
  camada <- st_layers(arquivo_trechos)$name[1]   # nome como o GDAL o lê (o acento do arquivo pode vir em outra forma Unicode)
  trechos <- st_read(arquivo_trechos, quiet = TRUE,
                     query = sprintf('SELECT NUAREAMONT FROM "%s" WHERE NUAREAMONT >= %f', camada, min(limiares)),
                     wkt_filter = st_as_text(st_transform(janela, 3857))) |>
    st_transform(5880)
  grade <- rast(ext(vect(janela)), resolution = 1000, crs = "EPSG:5880")
  out <- st_drop_geometry(geo)[, c("code_muni", "name_muni", "uf")]
  for (l in limiares) {
    rios <- rasterize(vect(trechos[trechos$NUAREAMONT >= l, ]), grade, touches = TRUE)
    out[[paste0("dist_rio_", l)]] <- exact_extract(distance(rios) / 1000, geo, "mean", progress = FALSE)
  }
  out
}

# HAND (altura acima da drenagem, Nobre et al., 2011): altura de cada célula acima do rio principal para
# onde a sua água escorre, com o ANADEM v1 (30 m, médias 3x3, ~90 m, SIRGAS 2000 / Brazil Polyconic) e os
# trechos da BHO 2017 com área drenada acima do limiar (os mesmos da distância ao rio). Mesmo método da
# versão exploratória de 22/out:
#   - mar = células sem altitude no ANADEM (saída da água); Lagoa dos Patos, Mirim, Guaíba, Saco de Tapes e
#     Lagoa do Casamento entram como canal (nível de base);
#   - os trechos (BHO 2017 50k) não coincidem com o talvegue do relevo: o canal dos rios >= 1.000 km² e das
#     lagunas, alargado para 3 células, é rebaixado em 30 m antes de abrir as depressões (WhiteboxTools,
#     BreachDepressions com incremento de 0,0001 nas áreas planas) e os 30 m são descontados fora do canal depois;
#   - onde a água chega ao mar sem passar por um rio principal, o nível de base é o mar (HAND = altitude).
# Saída: para cada limiar, a parcela da área do município com HAND <= h (h = 5, 10 e 20 m) e a parcela sem
# HAND (mar ou baía dentro do polígono). Os rasters intermediários (~10 GB) ficam numa pasta temporária,
# apagada no fim. Leva cerca de 1 h (a abertura das depressões, ~40 min, roda num núcleo).
hand_municipios <- function(arquivos_anadem, arquivo_trechos, arquivo_massa_dagua, geo_sul,
                            limiares = c(20000, 5000, 1000), hs = c(5, 10, 20), B = 30) {
  pasta <- file.path(tempdir(), "hand"); dir.create(pasta, showWarnings = FALSE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)
  terraOptions(tempdir = pasta, memfrac = 0.6, progress = 0)
  tmp <- function(x) file.path(pasta, x)
  geo <- st_transform(geo_sul, 5880)
  jan <- st_as_sfc(st_bbox(st_buffer(st_as_sfc(st_bbox(geo)), 10000)))
  modelo <- rast(ext(vect(jan)), resolution = 90, crs = "EPSG:5880")

  v <- vrt(arquivos_anadem, filename = tmp("anadem.vrt"), overwrite = TRUE); NAflag(v) <- -9999
  aggregate(v, 3, mean, na.rm = TRUE, filename = tmp("anadem_agg3.tif"), overwrite = TRUE)
  bruto <- project(rast(tmp("anadem_agg3.tif")), modelo, method = "bilinear", filename = tmp("dem90.tif"), overwrite = TRUE)

  camada <- st_layers(arquivo_trechos)$name[1]
  tr <- st_read(arquivo_trechos, quiet = TRUE,
                query = sprintf('SELECT NUAREAMONT FROM "%s" WHERE NUAREAMONT >= %f', camada, min(c(1000, limiares))),
                wkt_filter = st_as_text(st_transform(jan, 3857))) |> st_transform(5880)
  lag <- st_read(arquivo_massa_dagua, quiet = TRUE) |> st_make_valid() |>
    filter(grepl("^lagoa dos patos$|^lagoa mirim$|^rio guaiba$|saco de tapes|lagoa do casamento", nome, ignore.case = TRUE)) |>
    st_transform(5880)
  lagunas <- rasterize(vect(lag), modelo, filename = tmp("lagunas.tif"), overwrite = TRUE)
  alarga <- function(r) focal(ifel(!is.na(r) | !is.na(lagunas), 1, 0), w = 3, fun = "max", na.rm = TRUE)
  canal <- writeRaster(alarga(rasterize(vect(tr[tr$NUAREAMONT >= 1000, ]), modelo, touches = TRUE)), tmp("canal.tif"),
                       overwrite = TRUE, datatype = "INT1U")
  writeRaster(ifel(canal == 1, bruto - B, bruto), tmp("dem_queimado.tif"), overwrite = TRUE, datatype = "FLT4S", NAflag = -32768)
  whitebox::wbt_breach_depressions(dem = tmp("dem_queimado.tif"), output = tmp("dem_aberto.tif"),
                                   fill_pits = TRUE, flat_increment = 0.0001, verbose_mode = FALSE)

  out <- st_drop_geometry(geo)[, c("code_muni", "name_muni", "uf")]
  corrige <- function(hb, cn, s, z) {
    h <- hb - B * (1 - cn); h[s == 1] <- 0
    i <- is.na(h) & !is.na(z); h[i] <- pmax(z[i], 0)
    pmax(h, 0)
  }
  for (L in limiares) {
    rios <- writeRaster(alarga(rasterize(vect(tr[tr$NUAREAMONT >= L, ]), modelo, touches = TRUE)), tmp("rios.tif"),
                        overwrite = TRUE, datatype = "INT1U")
    whitebox::wbt_elevation_above_stream(dem = tmp("dem_aberto.tif"), streams = tmp("rios.tif"),
                                         output = tmp("hand_bruto.tif"), verbose_mode = FALSE)
    hand <- lapp(c(rast(tmp("hand_bruto.tif")), canal, rios, bruto), corrige,
                 filename = tmp("hand.tif"), overwrite = TRUE, wopt = list(datatype = "FLT4S"))
    parc <- exact_extract(hand, geo, function(v, w) {
      data.frame(sem = sum(w[is.na(v)]) / sum(w), t(vapply(hs, function(h) sum(w[!is.na(v) & v <= h]) / sum(w), 0)))
    }, progress = FALSE)
    out[[paste0("semhand_", L)]] <- parc$sem
    for (k in seq_along(hs)) out[[paste0("hand", hs[k], "_", L)]] <- parc[[k + 1]]
    tmpFiles(remove = TRUE)
  }
  out
}

# ── PSM de risco de enchente: grade de testes (corte de área inundada × h do HAND) ──────────────
# Tratados: municípios gaúchos com parcela da área inundada (MapBiomas) >= corte. Doadores: municípios de SC
# e PR sem desastre de chuva ou movimento de massa registrado no Atlas Digital em mai–jul/2024. Os demais
# municípios gaúchos ficam fora. Escore: logit com chuva prolongada (CWD), distância ao rio, umidade do solo
# e parcela do território com HAND <= h, rios com área drenada >= 20 mil km². Pareamento: vizinho mais
# próximo no logit do escore, 1:1, com reposição, sem caliper. Só municípios com emprego formal positivo em
# todos os meses de jan/2021 a dez/2025 (painel do PSM).
# conjunto "completo": clima e terreno; "terreno": só distância ao rio e HAND (sem as variáveis climáticas, que
# variam pouco dentro de uma região e separam o RS de SC e PR); sufixo "_lencol": mais a parcela do território
# com lençol freático raso (HYSOGs250m)
.vars_risco <- function(h, conj = "completo") {
  terreno <- c("dist_rio_20000", paste0("hand", h, "_20000"))
  v <- if (startsWith(conj, "terreno")) terreno else c("cwd_medio", "umidade_solo", terreno)
  if (endsWith(conj, "_lencol")) c(v, "solo_lencol_raso") else v
}

base_risco <- function(px, cov, mapbiomas_rs, cwd, drio, umid, hand, solo, forte, twi, plano) {
  m <- px$munis
  tibble(code_muni = m$code_muni, uf = m$uf, linha = seq_len(nrow(m))) |>
    filter(uf %in% c("RS", "SC", "PR")) |>
    left_join(select(mapbiomas_rs, code_muni, inund = share_area_inundada), by = "code_muni") |>
    left_join(select(cov, code_muni, desastre_curto), by = "code_muni") |>
    left_join(select(cwd, code_muni, cwd_medio), by = "code_muni") |>
    left_join(select(drio, code_muni, starts_with("dist_rio")), by = "code_muni") |>
    left_join(select(umid, code_muni, umidade_solo), by = "code_muni") |>
    left_join(select(hand, code_muni, starts_with("hand")), by = "code_muni") |>
    left_join(select(solo, code_muni, solo_lencol_raso), by = "code_muni") |>
    left_join(select(forte, code_muni, chuva_forte), by = "code_muni") |>
    left_join(select(twi, code_muni, twi_medio), by = "code_muni") |>
    left_join(select(plano, code_muni, plano), by = "code_muni")
}

# vars: covariáveis do escore (padrão: as do conjunto conj); todas: covariáveis em que o balanceamento também é
# medido, estejam ou não no escore; leve = TRUE devolve só o resumo e o balanceamento (sem curvas)
.um_psm_risco <- function(px, b, corte, h, conj = "completo", vars = .vars_risco(h, conj), todas = NULL, leve = FALSE) {
  d <- b |> filter((uf == "RS" & inund >= corte) | (uf != "RS" & !desastre_curto)) |>
    mutate(D = as.integer(uf == "RS")) |> filter(if_all(all_of(vars), ~ !is.na(.x)))
  fit <- glm(reformulate(vars, "D"), family = binomial, data = d)
  d$lp <- predict(fit, type = "link")
  t <- which(d$D == 1); c0 <- which(d$D == 0)
  par <- c0[vapply(t, function(i) which.min(abs(d$lp[c0] - d$lp[i])), 1L)]   # 1:1, com reposição
  usos <- table(par); jc <- as.integer(names(usos)); wc <- as.numeric(usos)
  # balanceamento: dp combinado de antes no denominador, o mesmo antes e depois; teste t de médias (Welch) dos
  # tratados contra todos os doadores (antes) e contra os pares, cada um repetido tantas vezes quanto é usado (depois)
  tt <- function(a, z) tryCatch(stats::t.test(a, z)$p.value, error = function(e) NA_real_)
  bal <- bind_rows(lapply(unique(c(vars, "lp", todas)), function(v) {
    x <- d[[v]]; xt <- x[t]; xd <- x[c0]; mp <- sum(wc * x[jc]) / sum(wc); vp <- sum(wc * (x[jc] - mp)^2) / sum(wc)
    s <- sqrt((var(xt) + var(xd)) / 2)
    tibble(var = v, media_trat = mean(xt), media_doad = mean(xd), media_pares = mp,
           dp_antes = (mean(xt) - mean(xd)) / s, dp_depois = (mean(xt) - mp) / s, razao_var = var(xt) / vp,
           p_antes = tt(xt, xd), p_depois = tt(xt, rep(x[jc], wc)))
  }))
  # event study mensal: tratados (peso 1) e pares (peso = número de vezes usados); referência abr/2024
  un <- c(d$linha[t], d$linha[jc]); w <- c(rep(1, length(t)), wc); D <- c(rep(1, length(t)), rep(0, length(jc)))
  nm <- length(px$meses)
  es_d <- tibble(u = rep(seq_along(un), each = nm), mes = rep(px$meses, length(un)),
                 y = as.vector(t(px$Y[un, ])), D = rep(D, each = nm), w = rep(w, each = nm)) |>
    mutate(m = format(mes, "%Y-%m"))
  es <- fixest::feols(y ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u)
  ct <- as.data.frame(fixest::coeftable(es))
  coefs <- tibble(mes = as.Date(paste0(sub("^m::(.*):D$", "\\1", rownames(ct)), "-01")), beta = 100 * ct[, 1], ep = 100 * ct[, 2]) |>
    bind_rows(tibble(mes = as.Date("2024-04-01"), beta = 0, ep = 0)) |> arrange(mes)
  pre <- grep("^m::(2021|2022|2023|2024-0[1-3])", names(coef(es)), value = TRUE)
  wt <- fixest::wald(es, keep = paste0("^", gsub("([:()])", "\\\\\\1", pre), "$"), print = FALSE)
  # trajetórias: média do log do emprego menos o valor de abr/2024, tratados e pares (ponderados)
  Yc <- px$Y[un, ] - px$Y[un, which(format(px$meses, "%Y-%m") == "2024-04")]
  traj <- tibble(mes = px$meses, trat = 100 * colMeans(Yc[D == 1, , drop = FALSE]),
                 pares = 100 * colSums(Yc[D == 0, , drop = FALSE] * w[D == 0]) / sum(w[D == 0]))
  # sazonalidade retirada: tira de cada município a média de cada mês do calendário nos meses anteriores
  # à enchente (jan/2021–abr/2024) e roda o mesmo event study, com abr/2024 como única referência. A base
  # sazonal usa os mesmos meses do teste de pré-tendência, o que puxa um pouco esses coeficientes para zero;
  # uma tendência diferente entre tratados e pares continua aparecendo.
  es_d <- es_d |> mutate(cm = format(mes, "%m")) |> group_by(u, cm) |>
    mutate(y_saz = y - mean(y[mes <= as.Date("2024-04-01")])) |> ungroup()
  es2 <- fixest::feols(y_saz ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u)
  ct2 <- as.data.frame(fixest::coeftable(es2))
  coefs_saz <- tibble(mes = as.Date(paste0(sub("^m::(.*):D$", "\\1", rownames(ct2)), "-01")), beta = 100 * ct2[, 1], ep = 100 * ct2[, 2]) |>
    bind_rows(tibble(mes = as.Date("2024-04-01"), beta = 0, ep = 0)) |> arrange(mes)
  wt2 <- fixest::wald(es2, keep = paste0("^", gsub("([:()])", "\\\\\\1", pre), "$"), print = FALSE)
  pc2 <- coefs_saz |> filter(mes < as.Date("2024-04-01"))
  pc <- coefs |> filter(mes < as.Date("2024-04-01"))
  res <- tibble(conj = conj, corte = corte, h = h, n_trat = length(t), n_doad = length(c0), n_pares = length(jc),
         reuso_max = max(wc), smd_max = max(abs(bal$dp_depois[bal$var %in% vars])),
         p_min_depois = suppressWarnings(min(bal$p_depois[bal$var %in% vars], na.rm = TRUE)),
         smd_todas = if (is.null(todas)) NA_real_ else max(abs(bal$dp_depois[bal$var %in% todas])),
         rmse_pre = sqrt(mean(pc$beta^2)), p_pre = wt$p, n_pre_sig = sum(abs(pc$beta / pc$ep) > 1.96),
         rmse_pre_saz = sqrt(mean(pc2$beta^2)), p_pre_saz = wt2$p,
         # erro com a sazonalidade retirada em duas metades do período anterior, para ver se o ajuste numa prevê o da outra
         rmse_saz_2122 = sqrt(mean(pc2$beta[pc2$mes < as.Date("2023-01-01")]^2)),
         rmse_saz_2324 = sqrt(mean(pc2$beta[pc2$mes >= as.Date("2023-01-01")]^2)))
  if (leve) return(mutate(res, bal = list(bal)))
  mutate(res, bal = list(bal), coefs = list(coefs), coefs_saz = list(coefs_saz), traj = list(traj),
         esc = list(tibble(D = d$D, lp = d$lp)))
}

# Parcela plana do município: fração da área com declividade inferior a 3%, o limite da classe de relevo
# "plano" do Manual Técnico de Pedologia (IBGE, 2015). Declividade calculada no ANADEM v1 a 30 m, em cada
# bloco separadamente (terra::terrain usa o tamanho real das células em lon/lat); as células da borda de cada
# bloco ficam sem declividade, o que não muda a parcela. Por bloco, soma a área coberta (pesos do
# exactextractr) com declividade válida e a com declividade < 3%; a parcela é a razão das somas nos blocos.
# Também devolve a declividade média (%). Rasters de declividade numa pasta temporária, apagada no fim.
plano_municipios <- function(arquivos_anadem, geo_sul, limiar_pct = 3) {
  pasta <- file.path(tempdir(), "plano"); dir.create(pasta, showWarnings = FALSE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)
  terraOptions(tempdir = pasta, memfrac = 0.6, progress = 0)
  geo <- st_transform(geo_sul, 4326)
  lim <- atan(limiar_pct / 100) * 180 / pi
  partes <- lapply(arquivos_anadem, function(f) {
    dem <- rast(f); NAflag(dem) <- -9999
    dec <- terrain(dem, "slope", unit = "degrees", filename = file.path(pasta, "dec.tif"), overwrite = TRUE)
    ok <- !st_is_empty(st_crop(st_geometry(geo), ext(dec)))
    r <- exact_extract(dec, geo[ok, ], function(v, w) {
      val <- !is.na(v)
      data.frame(area = sum(w[val]), plana = sum(w[val & v < lim]), soma_dec = sum(w[val] * tan(v[val] * pi / 180) * 100))
    }, progress = FALSE)
    tmpFiles(remove = TRUE)
    mutate(r, code_muni = geo$code_muni[ok])
  })
  bind_rows(partes) |> group_by(code_muni) |>
    summarise(plano = sum(plana) / sum(area), declividade = sum(soma_dec) / sum(area), .groups = "drop") |>
    right_join(st_drop_geometry(geo_sul)[, c("code_muni", "name_muni", "uf")], by = "code_muni") |>
    relocate(code_muni, name_muni, uf)
}

# Índice topográfico de umidade (TWI; Beven e Kirkby, 1979): ln(a / tan b), em que a é a área que drena para a
# célula por unidade de largura de contorno (área de contribuição específica, m) e b é a declividade local.
# Valores altos: muita área drenando para um ponto plano, onde a água se acumula e o solo fica encharcado.
# Relevo: ANADEM v1 (30 m, média 3x3, ~90 m, SIRGAS 2000 / Brazil Polyconic), como no HAND; mar = sem altitude.
# Depressões abertas (WhiteboxTools, BreachDepressions, incremento de 0,0001 nas áreas planas); área de
# contribuição específica pelo D-infinito (Tarboton, 1997); declividade em graus sobre o mesmo relevo aberto;
# WetnessIndex. Água fora: células de ~90 m com metade ou mais da área em água no MapBiomas de 2023 (Coleção 9;
# classes 33, rio, lago e oceano, e 31, aquicultura), que o relevo trataria como terreno plano. Valor do
# município: média do TWI nas células do território, ponderada pela fração de cada célula dentro dele; células
# sem TWI (água, declividade zero) não entram, e a parcela delas é guardada.
twi_municipios <- function(arquivos_anadem, arquivo_cobertura_sul, geo_sul) {
  pasta <- file.path(tempdir(), "twi"); dir.create(pasta, showWarnings = FALSE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)
  terraOptions(tempdir = pasta, memfrac = 0.6, progress = 0)
  tmp <- function(x) file.path(pasta, x)
  geo <- st_transform(geo_sul, 5880)
  jan <- st_as_sfc(st_bbox(st_buffer(st_as_sfc(st_bbox(geo)), 10000)))
  modelo <- rast(ext(vect(jan)), resolution = 90, crs = "EPSG:5880")
  v <- vrt(arquivos_anadem, filename = tmp("anadem.vrt"), overwrite = TRUE); NAflag(v) <- -9999
  aggregate(v, 3, mean, na.rm = TRUE, filename = tmp("anadem_agg3.tif"), overwrite = TRUE)
  project(rast(tmp("anadem_agg3.tif")), modelo, method = "bilinear", filename = tmp("dem90.tif"), overwrite = TRUE,
          wopt = list(datatype = "FLT4S", NAflag = -32768))
  whitebox::wbt_breach_depressions(dem = tmp("dem90.tif"), output = tmp("dem_aberto.tif"),
                                   fill_pits = TRUE, flat_increment = 0.0001, verbose_mode = FALSE)
  whitebox::wbt_d_inf_flow_accumulation(input = tmp("dem_aberto.tif"), output = tmp("sca.tif"), out_type = "sca",
                                        verbose_mode = FALSE)
  whitebox::wbt_slope(dem = tmp("dem_aberto.tif"), output = tmp("declive.tif"), units = "degrees", verbose_mode = FALSE)
  whitebox::wbt_wetness_index(sca = tmp("sca.tif"), slope = tmp("declive.tif"), output = tmp("twi.tif"), verbose_mode = FALSE)
  agua <- classify(rast(arquivo_cobertura_sul), cbind(c(31, 33), 1), others = 0)   # 1 = água, 0 = terra (fora: NA)
  agua <- project(agua, modelo, method = "average", filename = tmp("agua.tif"), overwrite = TRUE)
  twi <- ifel(!is.na(agua) & agua >= 0.5, NA, rast(tmp("twi.tif")), filename = tmp("twi_terra.tif"), overwrite = TRUE)
  out <- st_drop_geometry(geo)[, c("code_muni", "name_muni", "uf")]
  out$twi_medio <- exact_extract(twi, geo, "mean", progress = FALSE)
  out$cobertura_twi <- exact_extract(!is.na(twi), geo, "mean", progress = FALSE)
  out
}

# ── PSM de risco: todos os subconjuntos das covariáveis de risco ─────────────────────────────────
# As oito variáveis da metodologia: chuva forte, chuva prolongada, umidade do solo, lençol raso, parcela plana,
# TWI, distância ao rio e HAND (rios >= 20 mil km²; h = 5, 10 ou 20 m, ou fora). Cada subconjunto não vazio
# vira um escore (2^7 × 4 − 1 = 511 por corte), com o mesmo pareamento e os mesmos event studies da grade.
# O balanceamento é medido também nas oito variáveis (HAND com h = 10 m), estejam ou não no escore.
.pool_risco <- c("chuva_forte", "cwd_medio", "umidade_solo", "solo_lencol_raso", "plano", "twi_medio", "dist_rio_20000")
.todas_risco <- c(.pool_risco, "hand10_20000")

# ── PSM de risco: todas as combinações, com os três limiares de área drenada (23/out) ─────────────
# Benchmarks do Ricardo (WhatsApp, 23/out): diferença padronizada < 0,2 ou teste de médias antes e depois; chuva
# no escore ("qualquer revisor vai pedir"); pelo menos umas cinco variáveis. Seis variáveis entram ou não (chuva
# forte, chuva prolongada, umidade do solo, lençol raso, parcela plana, TWI); a distância ao rio entra com 1, 5 ou
# 20 mil km² de área drenada ou fica fora; o HAND entra com um dos três limiares e h = 5, 10 ou 20 m ou fica
# fora, independentemente da distância: 2^6 × 4 × 10 − 1 = 2.559 escores por corte. Tratados todos, sem caliper.
.binarias_risco <- c("chuva_forte", "cwd_medio", "umidade_solo", "solo_lencol_raso", "plano", "twi_medio")
.chuva_risco <- c("chuva_forte", "cwd_medio")

subconjuntos_todos_psm_risco <- function(px, b, cortes = c(0.05, 0.10, 0.15, 0.20), limiares = c(1000, 5000, 20000),
                                         hs = c(5, 10, 20), nucleos = 6) {
  hand_op <- c(NA, paste0("hand", rep(hs, length(limiares)), "_", rep(limiares, each = length(hs))))
  sel <- expand.grid(c(rep(list(c(FALSE, TRUE)), length(.binarias_risco)), list(c(NA, paste0("dist_rio_", limiares))),
                       list(hand_op)), stringsAsFactors = FALSE)
  names(sel) <- c(.binarias_risco, "dist", "hand")
  sel <- sel[rowSums(sel[, .binarias_risco]) > 0 | !is.na(sel$dist) | !is.na(sel$hand), ]
  trab <- expand.grid(k = seq_len(nrow(sel)), corte = cortes)
  um <- function(i) {
    k <- trab$k[i]
    vars <- c(.binarias_risco[unlist(sel[k, .binarias_risco])], na.omit(c(sel$dist[k], sel$hand[k])))
    h <- if (is.na(sel$hand[k])) NA else as.numeric(sub("^hand([0-9]+)_.*", "\\1", sel$hand[k]))
    r <- suppressWarnings(.um_psm_risco(px, b, trab$corte[i], h, conj = "todos", vars = vars, todas = .todas_risco, leve = TRUE))
    bind_cols(r, sel[k, ], tibble(n_vars = length(vars), tem_chuva = any(vars %in% .chuva_risco),
                                  vars = paste(vars, collapse = "+")))
  }
  # processos R independentes (cluster PSOCK), cada um com uma linha de execução no fixest: com fork (mclapply),
  # o fixest (OpenMP) deu segfault num dos processos. Blocos pequenos, distribuídos conforme os processos
  # ficam livres; escore que falhar é refeito no fim, e a grade só é aceita completa.
  um_seguro <- function(i) tryCatch(um(i), error = function(e) NULL)
  cl <- parallel::makeCluster(nucleos)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterEvalQ(cl, { suppressMessages(library(dplyr)); fixest::setFixest_nthreads(1); NULL })
  parallel::clusterExport(cl, c(".um_psm_risco", ".todas_risco", ".binarias_risco", ".chuva_risco"),
                          envir = environment(subconjuntos_todos_psm_risco))
  blocos <- split(seq_len(nrow(trab)), ceiling(seq_len(nrow(trab)) / 50))
  res <- bind_rows(parallel::parLapplyLB(cl, blocos, function(ix) bind_rows(lapply(ix, um_seguro))))
  falta <- setdiff(seq_len(nrow(trab)), match(paste(res$corte, res$vars), paste(trab$corte, vapply(seq_len(nrow(trab)), function(i) {
    k <- trab$k[i]; paste(c(.binarias_risco[unlist(sel[k, .binarias_risco])], na.omit(c(sel$dist[k], sel$hand[k]))), collapse = "+")
  }, ""))))
  if (length(falta)) res <- bind_rows(res, bind_rows(lapply(falta, um)))
  if (nrow(res) != nrow(trab)) stop("grade incompleta: ", nrow(res), " de ", nrow(trab), " escores")
  res |> arrange(corte, n_vars, vars)
}

# melhores de cada corte: diferença padronizada máxima depois < 0,2 nas covariáveis do escore, sem pré-tendência
# no teste com a sazonalidade retirada (p > 0,10), com pelo menos min_vars variáveis (e uma de chuva, se
# chuva = TRUE); entre esses, os de menor erro antes da enchente (sazonalidade retirada)
melhores_todos_psm_risco <- function(s, min_vars = 1, chuva = FALSE, limite = 0.2, p_min = 0.10, n = 5) {
  s |> filter(smd_max < limite, p_pre_saz > p_min, n_vars >= min_vars, !chuva | tem_chuva) |> group_by(corte) |>
    arrange(rmse_pre_saz, .by_group = TRUE) |> slice_head(n = n) |> ungroup()
}

