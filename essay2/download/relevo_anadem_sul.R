# Baixa o ANADEM v1 (modelo digital de terreno da América do Sul, 30 m) recortado na janela de
# RS, SC e PR. Base da covariável de altura acima da drenagem (HAND) do PSM de risco: altura de
# cada célula acima do rio principal para onde a água dela escorre.
# O ANADEM parte do Copernicus GLO-30 e tira o viés da vegetação (árvores) com aprendizado de
# máquina treinado no GEDI; o Copernicus puro inclui copas e prédios, que levantam o chão das
# várzeas com mata, justamente onde o HAND importa.
#
# Os blocos do ANADEM são COG (GeoTIFF com blocos de 512 x 512 e compressão DEFLATE) no servidor
# do SNIRH/ANA. Em vez de baixar os seis blocos inteiros (~8 GB), lê de cada um só a janela dos
# três estados (com 0,2° de folga) via /vsicurl/ e grava um GeoTIFF recortado por bloco.
# Blocos usados: 21H, 22H, 21J, 22J, 21K, 22K (os que cruzam a janela).
# Saída: data/ANADEM v1 - relevo 30m RS SC PR/anadem_v1_<bloco>.tif (m, WGS 84, NoData -9999).
#
# Fonte: Laipelt, Andrade, Collischonn, Teixeira, Paiva & Ruhoff (2024), "ANADEM: A Digital
#        Terrain Model for South America", Remote Sensing 16(13): 2321, doi:10.3390/rs16132321.
#        Página dos dados: https://hge-iph.github.io/anadem/
# Rodar a partir de essay2/:  Rscript download/relevo_anadem_sul.R

library(terra)

pasta <- "data/ANADEM v1 - relevo 30m RS SC PR"
dir.create(pasta, showWarnings = FALSE)

# janela de RS, SC e PR com 0,2° de folga
janela <- ext(-57.85, -47.85, -33.95, -22.30)

setGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")
setGDALconfig("GDAL_HTTP_MERGE_CONSECUTIVE_RANGES", "YES")
setGDALconfig("GDAL_HTTP_MULTIRANGE", "YES")
setGDALconfig("GDAL_HTTP_MAX_RETRY", "3")
setGDALconfig("GDAL_HTTP_RETRY_DELAY", "5")

blocos <- c("21H", "22H", "21J", "22J", "21K", "22K")
for (b in blocos) {
  destino <- file.path(pasta, paste0("anadem_v1_", b, ".tif"))
  if (file.exists(destino)) next
  r <- rast(paste0("/vsicurl/https://metadados.snirh.gov.br/files/anadem_v1_tiles/anadem_v1_", b, ".tif"))
  e <- intersect(ext(r), janela)
  if (is.null(e)) next
  message(format(Sys.time(), "%H:%M"), "  bloco ", b)
  # grava num arquivo temporário e só renomeia no fim: um bloco interrompido não fica pela metade
  tmp <- paste0(destino, ".parcial.tif")
  crop(r, e, filename = tmp, overwrite = TRUE,
       wopt = list(gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "TILED=YES"), NAflag = -9999))
  file.rename(tmp, destino)
}
message("fim: ", length(list.files(pasta, "\\.tif$")), " blocos")
