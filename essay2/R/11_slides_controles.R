# Tabelas de balanceamento (especificação principal e cinco melhores escores) e event study da especificação
# principal do PSM de risco, em inglês, para o artigo. Leem a grade completa (sub_todos_psm_risco), sem refazer os
# escores; o event study refaz o pareamento do escore principal.

# especificação principal (Ricardo, 26/out): corte de 5% e as seis variáveis abaixo
.principal_risco <- "chuva_forte+solo_lencol_raso+plano+twi_medio+dist_rio_1000+hand5_5000"

.num_en <- function(x, d = 2) .num_em(x, d, "en")
.pv_en <- function(p) if (is.na(p)) "--" else if (p < 0.001) "$<$0.001" else .num_en(p, if (p < 0.01) 3 else 2)

# rótulos em inglês de qualquer covariável de risco, com o limiar de área drenada da distância e do HAND
.rot_var_risco_en <- function(v, forma = c("simples", "tabela", "curto"), tex = TRUE) {
  forma <- match.arg(forma)
  km2 <- if (tex) "km$^2$" else "km²"; pct <- if (tex) "\\%" else "%"
  lim <- if (grepl("^(dist_rio|hand[0-9]+)_[0-9]+$", v)) paste0(.int_em(as.numeric(sub(".*_", "", v)), "en"), " ", km2) else ""
  h <- sub("^hand([0-9]+)_.*", "\\1", v)
  mil <- paste0(as.numeric(sub(".*_", "", v)) / 1000, "k")
  if (startsWith(v, "dist_rio")) return(switch(forma, simples = paste0("distance to river (", lim, ")"),
                                               curto = paste0("Distance (", mil, ")"),
                                               tabela = paste0("Distance to river, ", lim, " (km)")))
  if (startsWith(v, "hand")) return(switch(forma, simples = paste0("up to ", h, " m above river (", lim, ")"),
                                           curto = paste0("HAND ", h, " m (", mil, ")"),
                                           tabela = paste0("Share up to ", h, " m above river, ", lim, " (", pct, ")")))
  base <- switch(forma,
    curto = c(chuva_forte = "Heavy rain", cwd_medio = "Prolonged rain", umidade_solo = "Soil moisture",
              solo_lencol_raso = "Water table", plano = "Flat", twi_medio = "TWI", lp = "Score"),
    simples = c(chuva_forte = "heavy rainfall", cwd_medio = "prolonged rainfall", umidade_solo = "soil moisture",
                solo_lencol_raso = "shallow water table", plano = "flat share", twi_medio = "topographic wetness index",
                lp = "propensity score (logit)"),
    tabela = c(chuva_forte = "Heavy rainfall (mm)", cwd_medio = "Prolonged rainfall (days)", umidade_solo = "Soil moisture (mm)",
               solo_lencol_raso = paste0("Shallow water table (", pct, ")"), plano = paste0("Flat share of the municipality (", pct, ")"),
               twi_medio = "Topographic wetness index", lp = "Propensity score (logit)"))
  unname(base[[v]])
}

tabelas_slides_controles <- function(s, pasta) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  cortes <- sort(unique(s$corte))
  # 1. contagem por número de variáveis: escores, balanceados (< 0,2), sem pré-tendência (p > 0,10), com chuva
  ct <- s |> group_by(n_vars, corte) |>
    summarise(n = n(), bal = sum(smd_max < 0.2), ok = sum(smd_max < 0.2 & p_pre_saz > 0.10),
              ok_chuva = sum(smd_max < 0.2 & p_pre_saz > 0.10 & tem_chuva), .groups = "drop")
  lin <- vapply(sort(unique(ct$n_vars)), function(nv) {
    x <- ct[ct$n_vars == nv, ]; x <- x[match(cortes, x$corte), ]
    paste0(nv, " & ", .int_em(x$n[1], "en"), " & ", paste(paste0(x$bal, " & ", x$ok, " & ", x$ok_chuva), collapse = " & "), " \\\\")
  }, "")
  tot <- ct |> group_by(corte) |> summarise(n = sum(n), bal = sum(bal), ok = sum(ok), ok_chuva = sum(ok_chuva))
  tot <- tot[match(cortes, tot$corte), ]
  f1 <- file.path(pasta, "psm_risco_contagem_en.tex")
  writeLines(c(paste0("\\begin{tabular}{cc", strrep("ccc", length(cortes)), "}"), "\\toprule",
    paste0(" &  & ", paste(paste0("\\multicolumn{3}{c}{Flooded area $\\geq$ ", round(100 * cortes), "\\% (",
                                  vapply(cortes, function(cc) s$n_trat[s$corte == cc][1], 1L), " treated)}"), collapse = " & "), " \\\\"),
    paste(vapply(seq_along(cortes), function(j) paste0("\\cmidrule(lr){", 3 * j, "-", 3 * j + 2, "}"), ""), collapse = " "),
    paste0("Variables & Scores & ", paste(rep("Balanced & + no pre-trend & + rainfall", length(cortes)), collapse = " & "), " \\\\"),
    "\\midrule", lin, "\\midrule",
    paste0("Total & ", .int_em(tot$n[1], "en"), " & ", paste(paste0(tot$bal, " & ", tot$ok, " & ", tot$ok_chuva), collapse = " & "), " \\\\"),
    "\\bottomrule", "\\end{tabular}"), f1)
  # 2. melhores de cada corte com 5 ou mais variáveis e uma de chuva (mesmo filtro da tabela em português)
  m <- melhores_todos_psm_risco(s, min_vars = 5, chuva = TRUE)
  lin2 <- unlist(lapply(cortes, function(cc) {
    x <- m[m$corte == cc, ]
    c(paste0("\\multicolumn{6}{l}{\\textit{Flooded area $\\geq$ ", round(100 * cc), "\\% (", s$n_trat[s$corte == cc][1], " treated)",
             if (nrow(x)) "" else ": no score passes", "}} \\\\"),
      if (nrow(x)) vapply(seq_len(nrow(x)), function(r) with(x[r, ], paste0("\\quad ",
        paste(vapply(strsplit(vars, "\\+")[[1]], .rot_var_risco_en, "", forma = "curto"), collapse = ", "), " & ", n_pares, " & ", reuso_max, " & ", .num_en(smd_max),
        " & ", .num_en(rmse_pre_saz), " & ", .pv_en(p_pre_saz), " \\\\")), ""))
  }))
  f2 <- file.path(pasta, "psm_risco_melhores5_en.tex")
  writeLines(c("\\begin{tabular}{lccccc}", "\\toprule",
    " & Distinct & Max. & Max. $|$std. & \\multicolumn{2}{c}{Pre-trend} \\\\", "\\cmidrule(lr){5-6}",
    "Covariates in the score & matches & reuse & diff.$|$ after & Error & $p$ \\\\", "\\midrule",
    lin2, "\\bottomrule", "\\end{tabular}"), f2)
  # 3. balanceamento do escore principal no corte de 5%, com o teste de médias
  x <- s[s$vars == .principal_risco & s$corte == 0.05, ]
  vv <- strsplit(.principal_risco, "\\+")[[1]]; b <- x$bal[[1]]; b <- b[match(c(vv, "lp"), b$var), ]
  lin3 <- vapply(seq_len(nrow(b)), function(k) {
    v <- b$var[k]; ehpct <- grepl("^hand|^plano$|^solo_lencol", v)
    f <- if (ehpct) 100 else 1; d <- if (ehpct || grepl("^dist_rio|^chuva_forte$", v)) 1 else 2
    paste0(.rot_var_risco_en(v, "tabela"), " & ", .num_en(f * b$media_trat[k], d), " & ", .num_en(f * b$media_doad[k], d), " & ",
           .num_en(f * b$media_pares[k], d), " & ", .num_en(b$dp_antes[k]), " & ", .num_en(b$dp_depois[k]), " & ",
           .num_en(b$razao_var[k]), " & ", .pv_en(b$p_antes[k]), " & ", .pv_en(b$p_depois[k]), " \\\\")
  }, "")
  f3 <- file.path(pasta, "psm_risco_principal_matching_en.tex")
  writeLines(c("\\begin{tabular}{lcccccccc}", "\\toprule",
    " & \\multicolumn{3}{c}{Mean} & \\multicolumn{2}{c}{Std. difference} & Variance & \\multicolumn{2}{c}{Test of means ($p$)} \\\\",
    "\\cmidrule(lr){2-4} \\cmidrule(lr){5-6} \\cmidrule(lr){8-9}",
    " & RS & SC and PR & Matches & Before & After & ratio & Before & After \\\\", "\\midrule",
    lin3, "\\midrule",
    paste0("\\multicolumn{9}{l}{", x$n_trat, " treated in RS, ", x$n_doad, " donors in SC and PR, ", x$n_pares,
           " distinct matches (max. reuse ", x$reuso_max, ")} \\\\"),
    "\\bottomrule", "\\end{tabular}"), f3)
  # 3b. o mesmo balanceamento no formato passado pelo Ricardo (27/out): médias de tratados, de todos os doadores e
  # dos pares, e as diferenças com estrelas do teste t de Welch (antes e depois)
  estr <- function(p) if (is.na(p)) "" else if (p < 0.01) "***" else if (p < 0.05) "**" else if (p < 0.10) "*" else ""
  b5 <- b[b$var != "lp", ]
  lin5 <- vapply(seq_len(nrow(b5)), function(k) {
    v <- b5$var[k]; ehpct <- grepl("^hand|^plano$|^solo_lencol", v)
    f <- if (ehpct) 100 else 1; d <- if (ehpct || grepl("^dist_rio|^chuva_forte$", v)) 1 else 2
    paste0(.rot_var_risco_en(v, "tabela"), " & ", .num_en(f * b5$media_trat[k], d), " & ", .num_en(f * b5$media_doad[k], d), " & ",
           .num_en(f * b5$media_pares[k], d), " & ", .num_en(f * (b5$media_trat[k] - b5$media_doad[k]), d), estr(b5$p_antes[k]), " & ",
           .num_en(f * (b5$media_trat[k] - b5$media_pares[k]), d), estr(b5$p_depois[k]), " \\\\")
  }, "")
  f5 <- file.path(pasta, "psm_risco_principal_balanco_en.tex")
  writeLines(c("\\begin{tabular}{lccccc}", "\\toprule",
    " & (1) & (2) & (3) & (4) & (5) \\\\",
    " & Treated & Full control & Matched control & Diff (1--2) & Diff (1--3) \\\\", "\\midrule",
    lin5, "\\midrule",
    paste0("Number of municipalities & ", x$n_trat, " & ", x$n_doad, " & ", x$n_trat, " &  &  \\\\"),
    "\\bottomrule", "\\end{tabular}"), f5)
  # 2b. os melhores escores (os mesmos da tabela 2) no formato da 3b: uma coluna por escore, agrupadas por corte;
  # cada célula é a diferença tratados - pares (estrelas do teste de Welch), vazia se a variável não está no escore
  m <- m[m$corte %in% cortes, ]
  ordem <- c("chuva_forte", "cwd_medio", "umidade_solo", "solo_lencol_raso", "plano", "twi_medio")
  todas <- unique(unlist(strsplit(m$vars, "\\+")))
  extra <- setdiff(todas, ordem)
  extra <- extra[order(!startsWith(extra, "dist"), as.numeric(sub("^hand([0-9]+)_.*", "\\1", sub("^dist_rio_.*", "0", extra))),
                       as.numeric(sub(".*_", "", extra)))]
  linhas_v <- c(intersect(ordem, todas), extra)
  cel <- function(r, v) {
    bb <- m$bal[[r]]; k <- match(v, bb$var)
    if (!(v %in% strsplit(m$vars[r], "\\+")[[1]]) || is.na(k)) return("")
    ehpct <- grepl("^hand|^plano$|^solo_lencol", v)
    f <- if (ehpct) 100 else 1; d <- if (ehpct || grepl("^dist_rio|^chuva_forte$|^cwd|^umidade", v)) 1 else 2
    paste0(.num_en(f * (bb$media_trat[k] - bb$media_pares[k]), d), estr(bb$p_depois[k]))
  }
  nc <- nrow(m); cc_m <- cortes[cortes %in% m$corte]
  grupos <- vapply(cc_m, function(cc) sum(m$corte == cc), 1L)
  ini <- cumsum(c(2, grupos))[seq_along(grupos)]
  rodape <- function(rot, f) paste0(rot, " & ", paste(vapply(seq_len(nc), f, ""), collapse = " & "), " \\\\")
  f6 <- file.path(pasta, "psm_risco_melhores5_balanco_en.tex")
  writeLines(c(paste0("\\begin{tabular}{l", strrep("c", nc), "}"), "\\toprule",
    paste0(" & ", paste(paste0("\\multicolumn{", grupos, "}{c}{Flooded area $\\geq$ ", round(100 * cc_m), "\\%}"), collapse = " & "), " \\\\"),
    paste(paste0("\\cmidrule(lr){", ini, "-", ini + grupos - 1, "}"), collapse = " "),
    paste0(" & ", paste(paste0("(", seq_len(nc), ")"), collapse = " & "), " \\\\"), "\\midrule",
    vapply(linhas_v, function(v) paste0(.rot_var_risco_en(v, "tabela"), " & ",
                                         paste(vapply(seq_len(nc), cel, "", v = v), collapse = " & "), " \\\\"), ""),
    "\\midrule",
    rodape("Treated", function(r) as.character(m$n_trat[r])),
    rodape("Distinct matches", function(r) as.character(m$n_pares[r])),
    # três casas nas linhas dos critérios (diferença padronizada < 0,2 e p > 0,10), para o arredondamento não
    # mostrar 0.20 ou 0.10 em escores que cumprem os critérios
    rodape("Max.\\ $|$std.\\ diff.$|$ after", function(r) .num_en(m$smd_max[r], 3)),
    rodape("Pre-trend error (p.p.)", function(r) .num_en(m$rmse_pre_saz[r])),
    rodape("Pre-trend $p$", function(r) if (m$p_pre_saz[r] < 0.001) "$<$0.001" else .num_en(m$p_pre_saz[r], 3)),
    "\\bottomrule", "\\end{tabular}"), f6)
  # 4. o escore principal nos quatro cortes
  y <- s[s$vars == .principal_risco, ] |> arrange(corte)
  f4 <- file.path(pasta, "psm_risco_principal_cortes_en.tex")
  writeLines(c("\\begin{tabular}{lcccccccc}", "\\toprule",
    " &  & Distinct & Max. & Max. $|$std. & \\multicolumn{2}{c}{Pre-trend, seasonality kept} & \\multicolumn{2}{c}{Pre-trend, seasonality removed} \\\\",
    "\\cmidrule(lr){6-7} \\cmidrule(lr){8-9}",
    "Flooded area & Treated & matches & reuse & diff.$|$ after & Error & $p$ & Error & $p$ \\\\", "\\midrule",
    vapply(seq_len(nrow(y)), function(r) with(y[r, ], paste0("$\\geq$ ", round(100 * corte), "\\% & ", n_trat, " & ", n_pares, " & ",
      reuso_max, " & ", .num_en(smd_max), " & ", .num_en(rmse_pre), " & ", .pv_en(p_pre), " & ", .num_en(rmse_pre_saz), " & ",
      .pv_en(p_pre_saz), " \\\\")), ""),
    "\\bottomrule", "\\end{tabular}"), f4)
  # 4b. o escore principal nos quatro cortes no formato da 3b: uma coluna por corte, diferença tratados - pares
  # em cada covariável (estrelas do teste de Welch) e, no rodapé, contagens e pré-tendência com e sem sazonalidade
  cel4 <- function(r, v) {
    bb <- y$bal[[r]]; k <- match(v, bb$var)
    if (is.na(k)) return("")
    ehpct <- grepl("^hand|^plano$|^solo_lencol", v)
    f <- if (ehpct) 100 else 1; d <- if (ehpct || grepl("^dist_rio|^chuva_forte$", v)) 1 else 2
    paste0(.num_en(f * (bb$media_trat[k] - bb$media_pares[k]), d), estr(bb$p_depois[k]))
  }
  n4 <- nrow(y)
  rod4 <- function(rot, f) paste0(rot, " & ", paste(vapply(seq_len(n4), f, ""), collapse = " & "), " \\\\")
  f7 <- file.path(pasta, "psm_risco_principal_cortes_balanco_en.tex")
  writeLines(c(paste0("\\begin{tabular}{l", strrep("c", n4), "}"), "\\toprule",
    paste0(" & ", paste(paste0("(", seq_len(n4), ")"), collapse = " & "), " \\\\"),
    paste0("Flooded area & ", paste(paste0("$\\geq$ ", round(100 * y$corte), "\\%"), collapse = " & "), " \\\\"), "\\midrule",
    vapply(vv, function(v) paste0(.rot_var_risco_en(v, "tabela"), " & ",
                                  paste(vapply(seq_len(n4), cel4, "", v = v), collapse = " & "), " \\\\"), ""),
    "\\midrule",
    rod4("Treated", function(r) as.character(y$n_trat[r])),
    rod4("Distinct matches", function(r) as.character(y$n_pares[r])),
    rod4("Max.\\ $|$std.\\ diff.$|$ after", function(r) .num_en(y$smd_max[r])),
    "\\midrule",
    paste0("\\multicolumn{", n4 + 1, "}{l}{\\textit{Pre-trend, seasonality kept}} \\\\"),
    rod4("\\quad Error (p.p.)", function(r) .num_en(y$rmse_pre[r])),
    rod4("\\quad $p$", function(r) .pv_en(y$p_pre[r])),
    paste0("\\multicolumn{", n4 + 1, "}{l}{\\textit{Pre-trend, seasonality removed}} \\\\"),
    rod4("\\quad Error (p.p.)", function(r) .num_en(y$rmse_pre_saz[r])),
    rod4("\\quad $p$", function(r) .pv_en(y$p_pre_saz[r])),
    "\\bottomrule", "\\end{tabular}"), f7)
  c(f1, f2, f3, f4, f5, f6, f7)
}

# event study do escore principal: no corte de 5%, sazonalidade mantida e retirada lado a lado; nos quatro
# cortes, só com a sazonalidade retirada
.coefs_principal <- function(px, b, corte) {
  vv <- strsplit(.principal_risco, "\\+")[[1]]
  g <- suppressWarnings(.um_psm_risco(px, b, corte, 5, conj = "sub", vars = vv))
  bind_rows(mutate(g$coefs[[1]], versao = "Seasonality kept (original series)"),
            mutate(g$coefs_saz[[1]], versao = "Seasonality removed")) |>
    mutate(corte = corte, versao = factor(versao, c("Seasonality kept (original series)", "Seasonality removed")))
}
.grafico_es_en <- function(co) {
  ggplot(co, aes(mes, beta)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3) +
    geom_ribbon(aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep), fill = "#378ADD", alpha = 0.2) +
    geom_line(colour = "#0C447C", linewidth = 0.45) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(x = NULL, y = "Treated minus matches (p.p.), reference Apr 2024") +
    theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank())
}
# ── ATT agregado da especificação principal ───────────────────────────────────────────────────────
# Como no artigo de deslizamentos do orientador, os ATT de depois do choque são resumidos num único ATT pela agregação
# dinâmica de Callaway e Sant'Anna (2021): média simples dos ATT por tempo de exposição. Com uma única coorte, o ATT de
# cada tempo de exposição é o coeficiente do mês no event study com a sazonalidade retirada (referência abr/2024), e a
# agregação é a média simples dos 20 coeficientes de mai/2024 a dez/2025. Erro-padrão da combinação linear com a matriz de
# covariância agrupada por município (analítica; o artigo de referência usa o bootstrap multiplicador do pacote did) e
# p-valor pela t com G - 1 graus de liberdade, como o fixest. O pareamento e o event study repetem os de .um_psm_risco;
# a função confere que os coeficientes mensais são os mesmos.
.modelo_es_saz <- function(px, b, corte, vars) {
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
  list(es = fixest::feols(y_saz ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u),
       n_trat = length(t), n_pares = length(jc))
}

att_agregado_principal <- function(px, b, cortes = c(0.05, 0.10, 0.15, 0.20), ini = "2024-05", fim = "2025-12") {
  vv <- strsplit(.principal_risco, "\\+")[[1]]
  bind_rows(lapply(cortes, function(cc) {
    r <- .modelo_es_saz(px, b, cc, vv); es <- r$es
    cf <- coef(es); V <- vcov(es); m <- sub("^m::(.*):D$", "\\1", names(cf))
    ref <- suppressWarnings(.um_psm_risco(px, b, cc, 5, conj = "sub", vars = vv))$coefs_saz[[1]]
    stopifnot(max(abs(100 * cf - ref$beta[match(m, format(ref$mes, "%Y-%m"))])) < 1e-8)
    a <- as.numeric(m >= ini & m <= fim); a <- a / sum(a)
    est <- sum(a * cf); ep <- sqrt(drop(t(a) %*% V %*% a)); G <- es$fixef_sizes[["u"]]
    tibble(corte = cc, ini = ini, fim = fim, meses = sum(a > 0), att = est, ep = ep,
           p = 2 * pt(-abs(est / ep), df = G - 1), n_trat = r$n_trat, n_pares = r$n_pares, clusters = G)
  }))
}

.estrelas <- function(p) if (p < 0.01) "***" else if (p < 0.05) "**" else if (p < 0.10) "*" else ""

figuras_slides_controles <- function(px, b, pasta, att = NULL) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  co5 <- .coefs_principal(px, b, 0.05)
  f1 <- file.path(pasta, "psm_risco_principal_es_en.pdf")
  ggsave(f1, .grafico_es_en(co5) + facet_wrap(~ versao), width = 9.5, height = 3.6)
  # só a série com a sazonalidade retirada (figura de resultados do artigo), com o ATT agregado no canto, como no
  # artigo de referência (em pontos percentuais do log, a mesma unidade do eixo)
  f3 <- file.path(pasta, "psm_risco_principal_es_saz_en.pdf")
  g3 <- .grafico_es_en(filter(co5, versao == "Seasonality removed")) + labs(y = "Treated minus matches (p.p.)")
  if (!is.null(att)) {
    a5 <- att[att$corte == 0.05, ]
    num <- function(x) formatC(x, format = "f", digits = 2)   # texto simples: o .num_en devolve código LaTeX
    g3 <- g3 + annotate("text", x = as.Date("2021-10-01"), y = -6.2, hjust = 0.5, size = 3.2, lineheight = 0.95,
                        label = paste0("ATT\n", num(100 * a5$att), .estrelas(a5$p), "\n(", num(100 * a5$ep), ")"))
  }
  ggsave(f3, g3, width = 7, height = 2.7)
  co <- bind_rows(lapply(c(0.05, 0.10, 0.15, 0.20), function(cc) .coefs_principal(px, b, cc))) |>
    filter(versao == "Seasonality removed") |>
    mutate(painel = factor(paste0("Flooded area of ", round(100 * corte), "% or more"),
                           paste0("Flooded area of ", c(5, 10, 15, 20), "% or more")))
  f2 <- file.path(pasta, "psm_risco_principal_cortes_es_en.pdf")
  ggsave(f2, .grafico_es_en(co) + facet_wrap(~ painel, ncol = 2), width = 9.5, height = 4.6)
  c(f1, f2, f3)
}

