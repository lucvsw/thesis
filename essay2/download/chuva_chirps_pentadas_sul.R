# Baixa os totais de chuva em blocos de cinco dias (pêntadas) do CHIRPS v3 (0,05°, ~5,5 km),
# de 1991 a 2020, só a janela de RS, SC e PR. Base da covariável de chuva forte do PSM: média
# 1991–2020 da maior chuva acumulada em um bloco de cinco dias em cada ano.
# Usa as pêntadas e não o diário porque, no CHIRPS, o valor diário é a pêntada repartida entre os
# dias por um modelo (ERA5 ou IMERG no v3), não observação diária (README do diário do v3).
# Pêntadas: seis por mês, dias 1–5, 6–10, 11–15, 16–20, 21–25 e de 26 ao fim do mês.
# Cada arquivo global (COG) é lido direto do servidor (/vsicurl/), só no retângulo de RS, SC e PR
# com 0,1° de folga; o resto do mundo não é baixado. Um GeoTIFF por ano, 72 camadas
# (nome = AAAA.MM.P), em mm por pêntada. Anos já salvos são pulados, então dá para retomar.
#
# Fonte: Funk et al. (2026), "The Climate Hazards Center Infrared Precipitation with Stations,
#        Version 3", Scientific Data 13, 718. Dados: https://doi.org/10.15780/G2JQ0P
#        https://data.chc.ucsb.edu/products/CHIRPS/v3.0/pentads/global/cogs/
# Rodar a partir de essay2/:  Rscript download/chuva_chirps_pentadas_sul.R

library(terra)
# O servidor bane IPs com muitas requisições (CrowdSec): sem listar a pasta a cada arquivo
# (o GDAL lista por padrão, e a pasta tem milhares de arquivos), com pausa entre arquivos
# (assim são 3 requisições por arquivo) e parando no primeiro erro, sem insistir
setGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")
setGDALconfig("CPL_VSIL_CURL_ALLOWED_EXTENSIONS", ".cog")
setGDALconfig("GDAL_HTTP_MAX_RETRY", "1")
setGDALconfig("GDAL_HTTP_RETRY_DELAY", "60")
pausa <- 3  # segundos entre arquivos

anos <- 1991:2020
pasta <- "data/CHIRPS v3 - pentadas 1991-2020 RS SC PR"
dir.create(pasta, showWarnings = FALSE)

# Malha completa de RS, SC e PR (geo_sul). Não usar estados_vizinhos.shp: é o contexto de mapa,
# recortado a 3° do RS, e corta o norte do PR em 24,2°S
janela <- targets::tar_read(geo_sul, store = "_targets") |> sf::st_transform(4326) |> sf::st_bbox()
janela <- ext(janela[["xmin"]] - 0.1, janela[["xmax"]] + 0.1, janela[["ymin"]] - 0.1, janela[["ymax"]] + 0.1)

for (ano in anos) {
  destino <- file.path(pasta, sprintf("chirps-v3.0.%d.pentadas.tif", ano))
  if (file.exists(destino)) { message(ano, " já salvo"); next }
  rotulos <- sprintf("%d.%02d.%d", ano, rep(1:12, each = 6), rep(1:6, 12))
  camadas <- lapply(rotulos, function(p) {
    url <- sprintf("/vsicurl/https://data.chc.ucsb.edu/products/CHIRPS/v3.0/pentads/global/cogs/chirps-v3.0.%s.cog", p)
    r <- tryCatch(crop(rast(url), janela), error = function(e)
      stop("falhou em ", p, " (servidor bloqueou?); parei sem insistir. Rodar de novo depois retoma em ", ano, call. = FALSE))
    r[r < 0] <- NA  # -9999 = sem dado (oceano)
    names(r) <- p
    Sys.sleep(pausa)
    r
  })
  writeRaster(rast(camadas), destino, overwrite = TRUE, gdal = c("COMPRESS=LZW", "TILED=YES"))
  message(ano, " ok")
}
message("salvo em: ", pasta)
