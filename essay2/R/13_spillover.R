# Spillover (17/nov/2026): efeito indireto da enchente sobre o emprego formal dos municípios gaúchos pouco inundados.
# Tratados: municípios do RS com menos de 5% do território inundado (MapBiomas), os que ficaram fora do tratamento da
# especificação principal. Controle: o mesmo processo da principal, isto é, doadores de SC e PR sem desastre de chuva ou
# de movimento de massa em mai–jul/2024, pareados 1:1 com reposição pelo escore de risco de enchente com as mesmas seis
# covariáveis (o logit é reestimado com os novos tratados). Event study com a sazonalidade de cada município retirada,
# referência abr/2024, erros agrupados por município, ATT = média dos coeficientes de mai/2024 a dez/2025, p-valor pela
# t com G - 1 graus de liberdade. Só mudam os tratados (e, por consequência, os pares): o método é o da principal.

# PSM e event study para um grupo de tratados do RS. tratado: vetor lógico na ordem de b (base_psm_risco).
.es_grupo_rs <- function(px, b, tratado, ini = "2024-05", fim = "2025-12") {
  vars <- strsplit(.principal_risco, "\\+")[[1]]
  d <- b |> mutate(ok_trat = tratado) |>       # "ok_trat", não ".d"/".t": o mutate casaria ".d" com ".data"
    filter((uf == "RS" & ok_trat) | (uf != "RS" & !desastre_curto)) |>
    mutate(D = as.integer(uf == "RS")) |> filter(if_all(all_of(vars), ~ !is.na(.x)))
  d$lp <- predict(glm(reformulate(vars, "D"), family = binomial, data = d), type = "link")
  t <- which(d$D == 1); c0 <- which(d$D == 0)
  par <- c0[vapply(t, function(i) which.min(abs(d$lp[c0] - d$lp[i])), 1L)]   # 1:1, com reposição
  usos <- table(par); jc <- as.integer(names(usos)); wc <- as.numeric(usos)
  # balanceamento: diferença padronizada (dp combinado de antes) antes e depois do pareamento
  bal <- bind_rows(lapply(c(vars, "lp"), function(v) {
    x <- d[[v]]; s <- sqrt((var(x[t]) + var(x[c0])) / 2); mp <- sum(wc * x[jc]) / sum(wc)
    tibble(var = v, media_trat = mean(x[t]), media_doad = mean(x[c0]), media_pares = mp,
           dp_antes = (mean(x[t]) - mean(x[c0])) / s, dp_depois = (mean(x[t]) - mp) / s)
  }))
  un <- c(d$linha[t], d$linha[jc]); w <- c(rep(1, length(t)), wc); D <- c(rep(1, length(t)), rep(0, length(jc)))
  nm <- length(px$meses)
  es_d <- tibble(u = rep(seq_along(un), each = nm), mes = rep(px$meses, length(un)),
                 y = as.vector(t(px$Y[un, ])), D = rep(D, each = nm), w = rep(w, each = nm)) |>
    mutate(m = format(mes, "%Y-%m"), cm = format(mes, "%m")) |> group_by(u, cm) |>
    mutate(y_saz = y - mean(y[mes <= as.Date("2024-04-01")])) |> ungroup()
  es <- fixest::feols(y_saz ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u)
  cf <- coef(es); V <- vcov(es); m <- sub("^m::(.*):D$", "\\1", names(cf)); G <- length(un)
  comb <- function(a0, a1) { a <- as.numeric(m >= a0 & m <= a1); a <- a / sum(a)
    est <- sum(a * cf); ep <- sqrt(drop(t(a) %*% V %*% a)); c(est, ep, 2 * pt(-abs(est / ep), df = G - 1)) }
  tot <- comb(ini, fim); a24 <- comb(ini, "2024-12"); a25 <- comb("2025-01", fim)
  pre <- m < "2024-04"
  # empregos: estoque de abr/2024 dos tratados e a perda implícita se o ATT (em log) valesse para todos eles
  e_abr <- sum(exp(px$Y[d$linha[t], which(format(px$meses, "%Y-%m") == "2024-04")]))
  tibble(n_trat = length(t), n_doad = length(c0), n_pares = length(jc), reuso_max = max(wc),
         peso_sc = sum(wc[d$uf[jc] == "SC"]) / sum(wc),
         smd_max = max(abs(bal$dp_depois[bal$var %in% vars])),
         att = tot[1], ep = tot[2], p = tot[3], att_2024 = a24[1], ep_2024 = a24[2], p_2024 = a24[3],
         att_2025 = a25[1], ep_2025 = a25[2], p_2025 = a25[3],
         p_pre = fixest::wald(es, keep = paste0("^m::(", paste(m[pre], collapse = "|"), "):D$"), print = FALSE)$p,
         n_pre_sig = sum(abs(cf[pre] / sqrt(diag(V))[pre]) > 1.96), n_pre = sum(pre),
         emprego_abr24 = e_abr, empregos_att = e_abr * (exp(tot[1]) - 1),
         bal = list(bal), tratados = list(d$code_muni[t]),
         pares = list(tibble(code_muni = d$code_muni[jc], uf = d$uf[jc], usos = wc)),
         coefs = list(tibble(mes = as.Date(paste0(m, "-01")), beta = 100 * cf, ep = 100 * sqrt(diag(V))) |>
                        bind_rows(tibble(mes = as.Date("2024-04-01"), beta = 0, ep = 0)) |> arrange(mes)))
}

# Os dois grupos: inundados (5% ou mais, a especificação principal, que a função tem de reproduzir) e pouco inundados
spillover_indireto <- function(px, b, att) {
  out <- bind_rows(.es_grupo_rs(px, b, b$inund >= 0.05) |> mutate(id = "principal", .before = 1),
                   .es_grupo_rs(px, b, b$inund < 0.05) |> mutate(id = "indireto", .before = 1))
  stopifnot(abs(out$att[1] - att$att[abs(att$corte - 0.05) < 1e-9]) < 1e-10)
  out
}

# Figura: event study dos pouco inundados (cores da figura de resultados) e, para comparação, o dos inundados
# (especificação principal) em cinza tracejado, sem faixa; ATT (EP) na legenda
figura_spillover <- function(sp, pasta) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  num <- function(x) formatC(x, format = "f", digits = 2)
  rot <- c(indireto = "Less than 5% of the territory flooded", principal = "5% or more flooded (main specification)")
  lab <- function(id) { x <- sp[sp$id == id, ]; paste0(rot[[id]], ":  ", num(100 * x$att), .estrelas(x$p), " (", num(100 * x$ep), ")") }
  labs_ <- unname(vapply(c("indireto", "principal"), lab, ""))
  d <- bind_rows(mutate(sp$coefs[[which(sp$id == "indireto")]], serie = labs_[1]),
                 mutate(sp$coefs[[which(sp$id == "principal")]], serie = labs_[2]))
  d$serie <- factor(d$serie, labs_)
  g <- ggplot(d, aes(mes, beta)) +
    geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
    geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3, colour = "grey30") +
    geom_ribbon(data = filter(d, serie == labs_[1]), aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep),
                fill = "#378ADD", alpha = 0.2) +
    geom_line(aes(colour = serie, linetype = serie), linewidth = 0.55) +
    scale_colour_manual(values = c("#0C447C", "grey45"), limits = labs_) +
    scale_linetype_manual(values = c("solid", "42"), limits = labs_) +
    scale_x_date(breaks = as.Date(paste0(2021:2025, "-01-01")), date_labels = "%Y", expand = expansion(mult = 0.01)) +
    labs(x = NULL, y = "Treated minus matches (p.p.)") +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "inside",
          legend.position.inside = c(0.01, 0.02), legend.justification = c(0, 0), legend.title = element_blank(),
          legend.text = element_text(size = 7), legend.key.width = unit(1.6, "lines"), legend.key.height = unit(0.75, "lines"),
          legend.background = element_rect(fill = alpha("white", 0.85), colour = NA))
  f <- file.path(pasta, "spillover_es_en.pdf")
  ggsave(f, g, width = 7, height = 2.9)
  f
}
