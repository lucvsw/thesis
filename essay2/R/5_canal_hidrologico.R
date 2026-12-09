# Rede hidrológica e características físicas dos municípios do RS. W^hydro vem do artigo da disciplina (linha =
# município receptor, coluna = município a montante; (W x)_i = média de x nos municípios logo acima de i, ponderada
# pelo fluxo). Usadas na exposição física (6_exposicao.R).

.padroniza_linhas_ch <- function(M) { r <- rowSums(M); r[r == 0] <- 1; M / r }

# bacia Pfafstetter de cada município: o prefixo de nd dígitos com maior área sobreposta
.bacia_mun_ch <- function(ins, nd) {
  area_kj <- as.matrix(ins$S) * ins$ottobacias$a_km2
  agg <- rowsum(area_kj, substr(ins$ottobacias$COBACIA, 1, nd))
  rownames(agg)[apply(agg, 2, which.max)]
}

# Rede hidrológica na ordem dos municípios de W^hydro
rede_hidrologica <- function(arquivo_W_hydro, arquivo_W_geo, arquivo_insumos) {
  Wh  <- readRDS(arquivo_W_hydro)
  Wg  <- readRDS(arquivo_W_geo)
  ins <- readRDS(arquivo_insumos)
  stopifnot(identical(Wh$mun$CD_MUN, ins$mun$CD_MUN))
  Wup <- as.matrix(Wh$W)
  n <- nrow(Wup)
  alcance <- solve(diag(n) - Wup) - diag(n)  # > 0 se j está a montante de i, em qualquer ordem
  list(code_muni   = as.integer(substr(Wh$mun$CD_MUN, 1, 6)),
       Wup         = Wup,
       Wdown       = .padroniza_linhas_ch(t(Wh$flux_final)),  # linha i: municípios logo abaixo de i
       Wq          = as.matrix(Wg$queen),
       Aq          = as.matrix(Wg$A_queen) > 0,
       R           = (alcance > 1e-12) * 1,
       cabeceira   = as.integer(rowSums(Wup) == 0),
       sem_jusante = as.integer(colSums(Wh$flux_final) == 0),
       bacia3      = .bacia_mun_ch(ins, 3),
       bacia4      = .bacia_mun_ch(ins, 4))
}

