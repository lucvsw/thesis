# ── Heterogeneidade do efeito por características anteriores à enchente (20/dez/2026) ─────────────────────────────
# Mantém os pares da especificação principal (corte de 5%, escore .principal_risco, 1:1 com reposição) e divide os
# tratados em dois grupos pela mediana de uma característica medida antes da enchente; cada controle vai para o grupo
# do tratado a que foi pareado (um controle usado por tratados dos dois grupos aparece nos dois, com o número de usos
# em cada grupo como peso). Regressão única, empilhada: coeficientes mensais por grupo (tratado × mês × grupo), efeito
# fixo de unidade (grupo × município) e de mês × grupo, de modo que cada grupo tem o seu contrafactual e os
# coeficientes são os de duas regressões separadas; erros agrupados pelo município original, porque o mesmo controle
# pode estar nos dois grupos. Série com a sazonalidade de cada município retirada (médias por mês do calendário em
# jan/2021–abr/2024), referência abr/2024, como na especificação principal. A média dos ATT dos grupos ponderada pelo
# número de tratados reproduz o ATT principal (a função confere).

.pares_principal <- function(b, corte = 0.05, vars = strsplit(.principal_risco, "\\+")[[1]]) {
  d <- b |> filter((uf == "RS" & inund >= corte) | (uf != "RS" & !desastre_curto)) |>
    mutate(D = as.integer(uf == "RS")) |> filter(if_all(all_of(vars), ~ !is.na(.x)))
  d$lp <- predict(glm(reformulate(vars, "D"), family = binomial, data = d), type = "link")
  t <- which(d$D == 1); c0 <- which(d$D == 0)
  par <- c0[vapply(t, function(i) which.min(abs(d$lp[c0] - d$lp[i])), 1L)]
  list(d = d, t = t, par = par)
}

heterogeneidade_psm <- function(px, b, moderadores, var, corte = 0.05, ini = "2024-05", fim = "2025-12",
                                rotulos = c(acima = "High", abaixo = "Low")) {
  pp <- .pares_principal(b, corte); d <- pp$d; t <- pp$t; par <- pp$par
  x <- moderadores[[var]][match(d$code_muni, moderadores$code_muni)]
  stopifnot(!anyNA(x[t]), !anyNA(x[par]))
  corte_mod <- median(x[t])
  grp_t <- ifelse(x[t] > corte_mod, "acima", "abaixo")
  # unidades por grupo: tratados (peso 1) e controles usados pelos tratados do grupo (peso = usos no grupo)
  un <- bind_rows(lapply(c("acima", "abaixo"), function(k) {
    tk <- t[grp_t == k]; usos <- table(par[grp_t == k])
    bind_rows(tibble(grupo = k, linha_d = tk, D = 1L, w = 1),
              tibble(grupo = k, linha_d = as.integer(names(usos)), D = 0L, w = as.numeric(usos)))
  })) |> mutate(muni = d$linha[linha_d], u = row_number())
  nm <- length(px$meses)
  es_d <- tibble(u = rep(un$u, each = nm), muni = rep(un$muni, each = nm), grupo = rep(un$grupo, each = nm),
                 D = rep(un$D, each = nm), w = rep(un$w, each = nm), mes = rep(px$meses, nrow(un)),
                 y = as.vector(t(px$Y[un$muni, ]))) |>
    mutate(m = format(mes, "%Y-%m"), cm = format(mes, "%m"),
           D_acima = D * (grupo == "acima"), D_abaixo = D * (grupo == "abaixo")) |>
    group_by(u, cm) |> mutate(y_saz = y - mean(y[mes <= as.Date("2024-04-01")])) |> ungroup()
  es <- fixest::feols(y_saz ~ i(m, D_acima, ref = "2024-04") + i(m, D_abaixo, ref = "2024-04") | u + m^grupo,
                      data = es_d, weights = ~w, cluster = ~muni)
  cf <- coef(es); V <- vcov(es); G <- length(unique(un$muni))
  nomes <- names(cf); mes_cf <- sub("^m::(.*):D_.*$", "\\1", nomes); grp_cf <- sub("^.*:D_", "", nomes)
  vetor <- function(k, de, ate) { a <- as.numeric(grp_cf == k & mes_cf >= de & mes_cf <= ate); a / sum(a) }
  comb <- function(a) { est <- sum(a * cf); ep <- sqrt(drop(t(a) %*% V %*% a))
    tibble(est = est, ep = ep, p = 2 * pt(-abs(est / ep), df = G - 1)) }
  pre_wald <- function(k) {
    keep <- nomes[grp_cf == k & mes_cf < "2024-04"]
    fixest::wald(es, keep = paste0("^", gsub("([:()])", "\\\\\\1", keep), "$"), print = FALSE)$p
  }
  coefs <- tibble(grupo = grp_cf, mes = as.Date(paste0(mes_cf, "-01")), beta = 100 * cf, ep = 100 * sqrt(diag(V))) |>
    bind_rows(tibble(grupo = c("acima", "abaixo"), mes = as.Date("2024-04-01"), beta = 0, ep = 0)) |>
    arrange(grupo, mes) |> mutate(rotulo = rotulos[grupo])
  resumo <- bind_rows(lapply(c("acima", "abaixo"), function(k) {
    a <- comb(vetor(k, ini, fim)); pc <- coefs |> filter(grupo == k, mes < as.Date("2024-04-01"))
    sel <- un |> filter(grupo == k)
    tibble(grupo = k, rotulo = rotulos[[k]], n_trat = sum(sel$D == 1), n_pares = sum(sel$D == 0),
           mod_trat = mean(x[t][grp_t == k]), mod_pares = mean(x[par][grp_t == k]),
           att = a$est, ep = a$ep, p = a$p, rmse_pre = sqrt(mean(pc$beta^2)), p_pre = pre_wald(k))
  }))
  # diferença entre os grupos (abaixo − acima) e conferência com o ATT principal
  dif <- comb(vetor("abaixo", ini, fim) - vetor("acima", ini, fim))
  att_med <- sum(resumo$n_trat * resumo$att) / sum(resumo$n_trat)
  att_ref <- .att_es(.modelo_es_saz(px, b, corte, strsplit(.principal_risco, "\\+")[[1]])$es, ini, fim)$att
  stopifnot(abs(att_med - att_ref) < 1e-8)
  list(var = var, corte_mod = corte_mod, n_trat = length(t), n_pares = length(unique(par)), clusters = G,
       resumo = resumo, dif = rename(dif, dif = est), att_principal = att_ref, coefs = coefs)
}

# Estrutura produtiva: uma divisão por setor, cada uma pela mediana da parcela do setor nos ocupados que moram no
# município (Censo 2022, por local de residência), com os mesmos pares da especificação principal
heterogeneidade_setores <- function(px, b, censo, vars = c(ind = "sh_ocup_ind", agro = "sh_ocup_agro", com = "sh_ocup_com",
                                                            cons = "sh_ocup_cons", adm = "sh_ocup_adm")) {
  lapply(vars, function(v) heterogeneidade_psm(px, b, censo, v))
}

# Figura: um painel por grupo, cada um contra a especificação principal (os 119 tratados). O grupo é o destaque, em azul
# contínuo; a principal é a referência, em cinza tracejado, com a sua faixa; ATT do grupo no título do painel, o da
# principal na legenda
figura_heterogeneidade <- function(h, px, b, att, pasta, arquivo, rotulos = c(acima = "Above median", abaixo = "Below median"),
                                   nome_grupo = "Group") {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  num <- function(x) formatC(x, format = "f", digits = 2)
  txt <- function(a, ep, p) paste0(num(100 * a), .estrelas(p), " (", num(100 * ep), ")")
  rs <- h$resumo
  rot_p <- vapply(c("acima", "abaixo"), function(k) { r <- rs[rs$grupo == k, ]
    paste0("(", c(acima = "a", abaixo = "b")[[k]], ") ", rotulos[[k]], "\nATT: ", txt(r$att, r$ep, r$p)) }, "")
  a5 <- att[abs(att$corte - 0.05) < 1e-9, ]
  nomes <- c(nome_grupo, paste0("Main specification, all ", h$n_trat, " treated:  ", txt(a5$att, a5$ep, a5$p)))
  principal <- filter(.coefs_principal(px, b, 0.05), versao == "Seasonality removed") |> select(mes, beta, ep)
  d <- bind_rows(lapply(c("acima", "abaixo"), function(k)
    bind_rows(h$coefs |> filter(grupo == k) |> select(mes, beta, ep) |> mutate(serie = nomes[1]),
              mutate(principal, serie = nomes[2])) |>
      mutate(painel = rot_p[[k]])))
  d$serie <- factor(d$serie, nomes); d$painel <- factor(d$painel, rot_p)
  g <- ggplot(d, aes(mes, beta, colour = serie, linetype = serie)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3) +
    geom_ribbon(aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep, fill = serie, alpha = serie), colour = NA) +
    geom_line(data = filter(d, serie == nomes[2]), linewidth = 0.4) +
    geom_line(data = filter(d, serie == nomes[1]), linewidth = 0.5) +           # grupo por cima
    facet_wrap(~ painel, nrow = 1) +
    scale_colour_manual(values = c("#0C447C", "grey40"), limits = nomes) +
    scale_fill_manual(values = c("#378ADD", "grey55"), limits = nomes) +
    scale_alpha_manual(values = c(0.22, 0.18), limits = nomes) +
    scale_linetype_manual(values = c("solid", "42"), limits = nomes) +
    scale_x_date(breaks = as.Date(paste0(2021:2025, "-01-01")), date_labels = "%Y") +
    labs(x = NULL, y = "Treated minus matches (p.p.)") +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), strip.text = element_text(hjust = 0, face = "bold"),
          legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(size = 7.5),
          legend.key.width = unit(1.6, "lines"), axis.text.x = element_text(size = 7))
  f <- file.path(pasta, arquivo)
  ggsave(f, g, width = 7, height = 3)
  f
}

# Figura da estrutura produtiva: cinco divisões (uma por setor), cada uma em dois grupos pela mediana da parcela do
# setor nos ocupados; dez painéis, um por grupo, cada um contra a especificação principal (os 119 tratados), como em
# figura_heterogeneidade(). Colunas = setores (indústria primeiro, a divisão principal); linha de cima = acima da
# mediana, de baixo = abaixo. Mesmas escalas em todos os painéis, para a comparação entre setores ser direta. ATT do
# grupo no título do painel, o da principal na legenda; cores, tipos de linha e tamanhos de texto os da figura de
# urbanização.
figura_heterogeneidade_setores <- function(hs, px, b, att, pasta, arquivo,
                                           setores = c(ind = "Industry", agro = "Agriculture", com = "Commerce",
                                                       cons = "Construction", adm = "Public admin."),
                                           rotulos = c(acima = "above", abaixo = "below"),
                                           nome_grupo = "Sector-share group", largura = 7, altura = 4.4) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  stopifnot(all(names(setores) %in% names(hs)))
  num <- function(x) formatC(x, format = "f", digits = 2)
  txt <- function(a, ep, p) paste0(num(100 * a), .estrelas(p), " (", num(100 * ep), ")")
  n_trat <- unique(vapply(hs[names(setores)], function(h) h$n_trat, 1L)); stopifnot(length(n_trat) == 1)
  a5 <- att[abs(att$corte - 0.05) < 1e-9, ]
  nomes <- c(nome_grupo, paste0("Main specification, all ", n_trat, " treated:  ", txt(a5$att, a5$ep, a5$p)))
  principal <- filter(.coefs_principal(px, b, 0.05), versao == "Seasonality removed") |> select(mes, beta, ep)
  # painéis em ordem de leitura (linha de cima: acima da mediana), letras (a)–(j)
  grade <- expand.grid(s = names(setores), k = c("acima", "abaixo"), stringsAsFactors = FALSE)
  grade$rot <- vapply(seq_len(nrow(grade)), function(j) {
    r <- hs[[grade$s[j]]]$resumo; r <- r[r$grupo == grade$k[j], ]
    paste0("(", letters[j], ") ", setores[[grade$s[j]]], ", ", rotulos[[grade$k[j]]], "\nATT: ", txt(r$att, r$ep, r$p))
  }, "")
  d <- bind_rows(lapply(seq_len(nrow(grade)), function(j)
    bind_rows(hs[[grade$s[j]]]$coefs |> filter(grupo == grade$k[j]) |> select(mes, beta, ep) |> mutate(serie = nomes[1]),
              mutate(principal, serie = nomes[2])) |>
      mutate(painel = grade$rot[j])))
  d$serie <- factor(d$serie, nomes); d$painel <- factor(d$painel, grade$rot)
  g <- ggplot(d, aes(mes, beta, colour = serie, linetype = serie)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3) +
    geom_ribbon(aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep, fill = serie, alpha = serie), colour = NA) +
    geom_line(data = filter(d, serie == nomes[2]), linewidth = 0.35) +
    geom_line(data = filter(d, serie == nomes[1]), linewidth = 0.45) +          # grupo por cima
    facet_wrap(~ painel, nrow = 2) +
    scale_colour_manual(values = c("#0C447C", "grey40"), limits = nomes) +
    scale_fill_manual(values = c("#378ADD", "grey55"), limits = nomes) +
    scale_alpha_manual(values = c(0.22, 0.18), limits = nomes) +
    scale_linetype_manual(values = c("solid", "42"), limits = nomes) +
    scale_x_date(breaks = as.Date(paste0(c(2021, 2023, 2025), "-01-01")), date_labels = "%Y") +
    scale_y_continuous(breaks = seq(-10, 10, 5)) +
    labs(x = NULL, y = "Treated minus matches (p.p.)") +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), strip.text = element_text(hjust = 0, face = "bold", size = 7),
          legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(size = 7.5),
          legend.key.width = unit(1.6, "lines"), axis.text = element_text(size = 7),
          panel.spacing.x = unit(0.7, "lines"), panel.spacing.y = unit(0.6, "lines"))
  f <- file.path(pasta, arquivo)
  ggsave(f, g, width = largura, height = altura)
  f
}
