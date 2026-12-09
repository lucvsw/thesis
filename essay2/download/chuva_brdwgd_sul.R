# Baixa a chuva diária do BR-DWGD (Brazilian Daily Weather Gridded Data, v_3.2.4, 0,1°) e recorta
# 1991–2020 na janela de RS, SC e PR. Base da covariável de chuva prolongada do PSM: média
# 1991–2020 do CWD do ETCCDI (maior número de dias consecutivos com chuva >= 1 mm em cada ano).
# Usa o BR-DWGD e não o CHIRPS porque o CWD depende do valor de cada dia: no BR-DWGD ele vem de
# pluviômetros da ANA e do INMET interpolados (ADW, 5 mais próximos); no CHIRPS, é a pêntada
# repartida entre os dias por um modelo.
#
# O BR-DWGD só existe como arquivos do Brasil inteiro (NetCDF, um por período): baixa os dois que
# cobrem 1991–2020 (1981–2000, ~2,1 GB; 2001–2025, ~2,6 GB), um por vez, do Dropbox do autor.
# São duas requisições, sem risco de bloqueio como no servidor do CHIRPS. Os brutos ficam em
# data/BR-DWGD v3.2.4 - brutos Brasil/ e não são baixados de novo se já existirem.
# Saída: um GeoTIFF por ano (uma camada por dia, nome = AAAA-MM-DD), em mm/dia.
#
# Fonte: Xavier, Scanlon, King & Alves (2022), "New improved Brazilian daily weather gridded data
#        (1961–2020)", International Journal of Climatology 42(16): 8390–8404.
#        Página dos dados: https://sites.google.com/site/alexandrecandidoxavierufes/brazilian-daily-weather-gridded-data
# Rodar a partir de essay2/:  Rscript download/chuva_brdwgd_sul.R

library(terra)
options(timeout = 4 * 3600)

anos <- 1991:2020
pasta_bruto <- "data/BR-DWGD v3.2.4 - brutos Brasil"
pasta <- "data/BR-DWGD v3.2.4 - chuva diaria 1991-2020 RS SC PR"
dir.create(pasta_bruto, showWarnings = FALSE)
dir.create(pasta, showWarnings = FALSE)

# Links diretos (dl=1) da pasta pública do Dropbox indicada na página dos dados
base <- "https://www.dropbox.com/scl/fo/t225fii1ir4o5ozga0o3u"
rlkey <- "rlkey=93nkonzxn08c4wioztkjq0x52&dl=1"
brutos <- c(
  "pr_19810101_20001231_BR-DWGD_UFES_UTEXAS_v_3.2.4.nc" = "AMFKLuR8XyieVC7SbeuuT6s",
  "pr_20010101_20251231_BR-DWGD_UFES_UTEXAS_v_3.2.4.nc" = "AH82qHClvBB1tPTvnccaKn8"
)
for (arq in names(brutos)) {
  destino <- file.path(pasta_bruto, arq)
  if (file.exists(destino)) { message(arq, " já baixado"); next }
  url <- sprintf("%s/%s/%s?%s", base, brutos[[arq]], arq, rlkey)
  parcial <- paste0(destino, ".parcial")
  download.file(url, parcial, mode = "wb", method = "curl", extra = "-L --fail --retry 2")
  file.rename(parcial, destino)
  message(arq, " ok")
}

# Janela = municípios de RS, SC e PR (target geo_sul), com 0,1° de folga. Não usar
# Estados Vizinhos - RS/estados_vizinhos.shp: ele corta o Paraná em 24°S (o estado vai a 22,5°S).
geo_sul <- targets::tar_read(geo_sul, store = "_targets") |> sf::st_transform(4326)
janela <- sf::st_bbox(geo_sul)
janela <- ext(janela[["xmin"]] - 0.1, janela[["xmax"]] + 0.1, janela[["ymin"]] - 0.1, janela[["ymax"]] + 0.1)

pr <- crop(rast(file.path(pasta_bruto, names(brutos))), janela)
datas <- time(pr)
for (ano in anos) {
  destino <- file.path(pasta, sprintf("brdwgd-v3.2.4.pr.%d.tif", ano))
  # pula só se o arquivo salvo já tem a janela atual (recortes antigos, menores, são refeitos)
  if (file.exists(destino) && isTRUE(all.equal(as.vector(ext(rast(destino))), as.vector(ext(pr))))) {
    message(ano, " já salvo"); next
  }
  r <- pr[[format(datas, "%Y") == ano]]
  names(r) <- format(time(r), "%Y-%m-%d")
  writeRaster(r, destino, overwrite = TRUE, gdal = c("COMPRESS=LZW", "TILED=YES"))
  message(ano, " ok (", nlyr(r), " dias)")
}
message("salvo em: ", pasta)
