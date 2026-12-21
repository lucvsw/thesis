# ── Robustez: escolha do escore e teste de pré-tendência em períodos separados (corte de 5%) ──────────
# Sugestão do Sandy (reunião de 17/dez/2026). No artigo, o escore é escolhido pelo menor erro de pré-tendência
# em jan/2021–mar/2024, então a pré-tendência plana sai da escolha e não testa as tendências paralelas. Aqui a
# escolha usa só jan/2021–dez/2022 e os meses de jan/2023 a mar/2024 ficam de fora, para um teste fora da amostra.
# Desenho fixado antes de rodar (Daily log do Ensaio 2, 2026-12-20):
#   - candidatos: os escores do artigo (corte de 5%, cinco ou mais variáveis, uma de chuva); mesmo pareamento
#     (vizinho mais próximo 1:1 no logit, com reposição) e mesmo balanceamento (diferença padronizada < 0,2);
#   - escolha: sazonalidade de cada município retirada com as médias de cada mês do calendário em 2021–2022, event
#     study só com esses 24 meses (referência dez/2022), teste conjunto não rejeitado a 10% e menor erro (raiz da
#     média dos quadrados das diferenças mensais, em p.p.);
#   - teste fora da amostra: painel inteiro, sazonalidade das médias de 2021–2022 (nada de 2023–2024 entra),
#     referência abr/2024 como no artigo; nula = todas as diferenças de jan/2023 a mar/2024 são zero;
#   - efeito: ATT de mai/2024 a dez/2025 com o estimador do artigo (só o escore muda).

.fim_escolha <- as.Date("2022-12-01")

# um escore: estatísticas da janela de escolha e do teste fora da amostra, e o ATT com a sazonalidade de 2021–2022
.um_validacao <- function(px, b, corte, vars, curvas = FALSE) {
  d <- b |> dplyr::filter((uf == "RS" & inund >= corte) | (uf != "RS" & !desastre_curto)) |>
    dplyr::mutate(D = as.integer(uf == "RS")) |> dplyr::filter(dplyr::if_all(dplyr::all_of(vars), ~ !is.na(.x)))
  d$lp <- predict(glm(reformulate(vars, "D"), family = binomial, data = d), type = "link")
  t <- which(d$D == 1); c0 <- which(d$D == 0)
  par <- c0[vapply(t, function(i) which.min(abs(d$lp[c0] - d$lp[i])), 1L)]
  usos <- table(par); jc <- as.integer(names(usos)); wc <- as.numeric(usos)
  un <- c(d$linha[t], d$linha[jc]); w <- c(rep(1, length(t)), wc); D <- c(rep(1, length(t)), rep(0, length(jc)))
  nm <- length(px$meses)
  es_d <- dplyr::tibble(u = rep(seq_along(un), each = nm), mes = rep(px$meses, length(un)),
                        y = as.vector(t(px$Y[un, ])), D = rep(D, each = nm), w = rep(w, each = nm)) |>
    dplyr::mutate(m = format(mes, "%Y-%m"), cm = format(mes, "%m")) |>
    dplyr::group_by(u, cm) |> dplyr::mutate(y_saz = y - mean(y[mes <= .fim_escolha])) |> dplyr::ungroup()
  # teste conjunto (F, como no artigo) das diferenças cujos nomes casam com o padrão
  teste <- function(es, padrao) {
    nn <- grep(padrao, names(coef(es)), value = TRUE)
    fixest::wald(es, keep = paste0("^", gsub("([:()])", "\\\\\\1", nn), "$"), print = FALSE)$p
  }
  rmse <- function(es, padrao) sqrt(mean((100 * coef(es)[grep(padrao, names(coef(es)))])^2))
  # 1. janela de escolha: só 2021–2022, referência dez/2022
  es1 <- fixest::feols(y_saz ~ i(m, D, ref = "2022-12") | u + m, data = dplyr::filter(es_d, mes <= .fim_escolha),
                       weights = ~w, cluster = ~u)
  # 2. painel inteiro, referência abr/2024: teste fora da amostra (jan/2023–mar/2024) e ATT
  es2 <- fixest::feols(y_saz ~ i(m, D, ref = "2024-04") | u + m, data = es_d, weights = ~w, cluster = ~u)
  fora <- "^m::(2023|2024-0[1-3])"
  cf <- coef(es2); m <- sub("^m::(.*):D$", "\\1", names(cf))
  a <- as.numeric(m >= "2024-05" & m <= "2025-12"); a <- a / sum(a)
  att <- sum(a * cf); ep <- sqrt(drop(t(a) %*% vcov(es2) %*% a)); G <- es2$fixef_sizes[["u"]]
  res <- dplyr::tibble(corte = corte, vars = paste(vars, collapse = "+"), n_trat = length(t), n_pares = length(jc),
                       rmse_escolha = rmse(es1, "^m::"), p_escolha = teste(es1, "^m::"),
                       rmse_fora = rmse(es2, fora), p_fora = teste(es2, fora),
                       # acrescentado depois do primeiro resultado: a janela do teste contém as enchentes do Taquari
                       # (set e nov/2023), registradas em 71% dos tratados e 41% dos doadores; o teste é refeito
                       # antes delas (jan–ago/2023) e depois (set/2023–mar/2024)
                       p_fora_antes_taquari = teste(es2, "^m::2023-0[1-8]"), rmse_fora_antes_taquari = rmse(es2, "^m::2023-0[1-8]"),
                       p_fora_taquari = teste(es2, "^m::(2023-(09|1[0-2])|2024-0[1-3])"),
                       att_saz2122 = att, ep_saz2122 = ep, p_att_saz2122 = 2 * pt(-abs(att / ep), df = G - 1))
  if (!curvas) return(res)
  ct <- as.data.frame(fixest::coeftable(es2))
  co <- dplyr::tibble(mes = as.Date(paste0(sub("^m::(.*):D$", "\\1", rownames(ct)), "-01")),
                      beta = 100 * ct[, 1], ep = 100 * ct[, 2]) |>
    dplyr::bind_rows(dplyr::tibble(mes = as.Date("2024-04-01"), beta = 0, ep = 0)) |> dplyr::arrange(mes)
  dplyr::mutate(res, coefs = list(co))
}

# os 1.258 candidatos do artigo no corte de 5%, em paralelo (cluster PSOCK, como a grade dos escores)
validacao_periodo <- function(px, b, s, corte = 0.05, nucleos = 6) {
  cand <- s |> dplyr::filter(corte == !!corte, n_vars >= 5, tem_chuva) |> dplyr::select(vars, smd_max, rmse_pre_saz, p_pre_saz)
  cl <- parallel::makeCluster(nucleos)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterEvalQ(cl, { suppressMessages(library(dplyr)); fixest::setFixest_nthreads(1); NULL })
  parallel::clusterExport(cl, c(".um_validacao", ".fim_escolha"), envir = environment(validacao_periodo))
  vv <- strsplit(cand$vars, "\\+", fixed = FALSE)
  res <- dplyr::bind_rows(parallel::parLapplyLB(cl, vv, function(v) suppressWarnings(.um_validacao(px, b, corte, v))))
  stopifnot(nrow(res) == nrow(cand), identical(res$vars, cand$vars))
  dplyr::bind_cols(res, dplyr::select(cand, -vars))
}

# ATT com o estimador do artigo (sazonalidade de jan/2021–abr/2024, referência abr/2024) para um escore qualquer
.att_artigo <- function(px, b, corte, vars, ini = "2024-05", fim = "2025-12") {
  r <- .modelo_es_saz(px, b, corte, vars); es <- r$es
  cf <- coef(es); m <- sub("^m::(.*):D$", "\\1", names(cf))
  a <- as.numeric(m >= ini & m <= fim); a <- a / sum(a)
  est <- sum(a * cf); ep <- sqrt(drop(t(a) %*% vcov(es) %*% a)); G <- es$fixef_sizes[["u"]]
  dplyr::tibble(att = est, ep = ep, p = 2 * pt(-abs(est / ep), df = G - 1))
}

# resumo: o escore escolhido em 2021–2022, os cinco melhores dessa janela e o escore principal do artigo, com o
# teste fora da amostra e o ATT; e a relação, entre todos os candidatos, entre o erro na janela de escolha e fora dela
validacao_resumo <- function(px, b, v, corte = 0.05, n = 5) {
  ok <- v |> dplyr::filter(smd_max < 0.2, p_escolha > 0.10) |> dplyr::arrange(rmse_escolha)
  top <- dplyr::slice_head(ok, n = n) |> dplyr::mutate(papel = c("escolhido", rep("top5", dplyr::n() - 1)))
  princ <- v |> dplyr::filter(vars == .principal_risco) |> dplyr::mutate(papel = "principal do artigo")
  tab <- dplyr::bind_rows(top, princ)
  att <- dplyr::bind_rows(lapply(strsplit(tab$vars, "\\+"), function(vv) .att_artigo(px, b, corte, vv)))
  tab <- dplyr::bind_cols(tab, att)
  curvas <- suppressWarnings(.um_validacao(px, b, corte, strsplit(top$vars[1], "\\+")[[1]], curvas = TRUE))$coefs[[1]]
  curvas_princ <- suppressWarnings(.um_validacao(px, b, corte, strsplit(.principal_risco, "\\+")[[1]], curvas = TRUE))$coefs[[1]]
  bal <- dplyr::filter(v, smd_max < 0.2)
  # ATT com o estimador do artigo para todos os escores que passam na janela de escolha
  att_ok <- dplyr::bind_cols(dplyr::select(ok, vars, p_fora, p_fora_antes_taquari),
                             dplyr::bind_rows(lapply(strsplit(ok$vars, "\\+"), function(vv) .att_artigo(px, b, corte, vv))))
  list(tabela = tab, att_passam = att_ok, n_candidatos = nrow(v), n_passam = nrow(ok),
       cor_todos = cor(v$rmse_escolha, v$rmse_fora, method = "spearman"),
       cor_balanceados = cor(bal$rmse_escolha, bal$rmse_fora, method = "spearman"),
       rejeita_fora = c(todos = mean(v$p_fora < 0.10), passam = mean(ok$p_fora < 0.10)),
       rejeita_antes_taquari = c(todos = mean(v$p_fora_antes_taquari < 0.10), passam = mean(ok$p_fora_antes_taquari < 0.10)),
       rejeita_taquari = c(todos = mean(v$p_fora_taquari < 0.10), passam = mean(ok$p_fora_taquari < 0.10)),
       cor_antes_taquari = cor(v$rmse_escolha, v$rmse_fora_antes_taquari, method = "spearman"),
       curvas = curvas, curvas_principal = curvas_princ)
}

# figura do artigo: event study do escore escolhido só com 2021–2022 (esquerda) e do escore principal (direita), lado a
# lado como a figura das covariáveis alternativas, com a sazonalidade retirada pelas médias de 2021–2022 (os meses do teste
# não entram). Cores dentro de cada painel: azul na janela de escolha e depois da enchente, laranja nos meses deixados de
# fora (teste fora da amostra), para destacar que o escore é escolhido antes deles. Sem faixas sombreadas de fundo.
figura_validacao_periodo <- function(r, pasta) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  num <- function(x) formatC(x, format = "f", digits = 2)
  tab <- r$tabela
  azul <- "#0C447C"; azul_faixa <- "#378ADD"; laranja <- "#eb6834"
  tema <- theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          plot.title = element_text(size = 9, face = "bold"), legend.position = "none")
  ini_fora <- as.Date("2022-12-01"); fim_fora <- as.Date("2024-04-01")   # pontos de junção incluídos nos dois trechos
  painel <- function(co, tit, p) {
    d <- bind_rows(mutate(filter(co, mes <= ini_fora), trecho = "escolha"),
                   mutate(filter(co, mes >= ini_fora, mes <= fim_fora), trecho = "fora"),
                   mutate(filter(co, mes >= fim_fora), trecho = "depois"))
    cores <- c(escolha = azul, fora = laranja, depois = azul)
    faixas <- c(escolha = azul_faixa, fora = laranja, depois = azul_faixa)
    ggplot(d, aes(mes, beta, group = trecho)) +
      geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
      geom_vline(xintercept = as.Date("2024-04-01"), linetype = 2, linewidth = 0.3, colour = "grey30") +
      geom_ribbon(aes(ymin = beta - 1.96 * ep, ymax = beta + 1.96 * ep, fill = trecho, alpha = trecho), colour = NA) +
      geom_line(aes(colour = trecho), linewidth = 0.55) +
      annotate("text", x = as.Date("2021-12-16"), y = 6.6, label = "Score choice", size = 2.5, colour = azul) +
      annotate("text", x = as.Date("2023-07-01"), y = 6.6, label = paste0("Out-of-sample test\np = ", num(p)),
               size = 2.5, colour = laranja, lineheight = 0.9) +
      scale_colour_manual(values = cores) + scale_fill_manual(values = faixas) +
      scale_alpha_manual(values = c(escolha = 0.2, fora = 0.18, depois = 0.2)) +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = 0.01)) +
      coord_cartesian(ylim = c(-7.5, 7.5)) + labs(title = tit, x = NULL, y = "Treated minus matches (p.p.)") + tema
  }
  g <- patchwork::wrap_plots(
    painel(r$curvas, "Score chosen with 2021 and 2022 only", tab$p_fora[tab$papel == "escolhido"]),
    painel(r$curvas_principal, "Main specification score", tab$p_fora[tab$papel == "principal do artigo"]), ncol = 2)
  f <- file.path(pasta, "rob_validacao_periodo_es_en.pdf")
  ggsave(f, g, width = 7.5, height = 3)
  f
}
