# Baixa os grupos hidrológicos de solo do HYSOGs250m (1/480°, ~250 m) e recorta a janela de RS, SC
# e PR. Base da covariável de características do solo do PSM: parcela do município com alto
# potencial de escoamento (grupo D e grupos duplos A/D a D/D).
# Classes (guia da ORNL DAAC): 1 = A, 2 = B, 3 = C, 4 = D (potencial de escoamento baixo,
# moderadamente baixo, moderadamente alto, alto); 11–14 = A/D, B/D, C/D, D/D (lençol a menos de
# 60 cm da superfície: alto potencial, salvo se drenado); 255 = sem dado. Textura até 1 m e
# profundidade da rocha do SoilGrids250m (Hengl et al., 2017); rocha a menos de 50 cm vira D;
# lençol de Fan et al. (2013).
#
# O dado só existe como um GeoTIFF global (~572 MB): baixa uma vez para
# data/HYSOGs250m - bruto global/ (não baixa de novo se já existir) e salva o recorte em
# data/HYSOGs250m - RS SC PR/. O download exige login do NASA Earthdata (HTTP 401 sem ele,
# 22/out/2026): o curl lê as credenciais de ~/.netrc (linha "machine urs.earthdata.nasa.gov login
# ... password ..."). Alternativa: baixar o arquivo no navegador, em
# https://daac.ornl.gov/cgi-bin/dsviewer.pl?ds_id=1566, e pôr HYSOGs250m.tif na pasta do bruto.
#
# Fonte: Ross, Prihodko, Anchang, Kumar, Ji & Hanan (2018), "HYSOGs250m, global gridded hydrologic
#        soil groups for curve-number-based runoff modeling", Scientific Data 5: 180091.
#        Dados: https://doi.org/10.3334/ORNLDAAC/1566
# Rodar a partir de essay2/:  Rscript download/solo_hysogs_sul.R

library(terra)
options(timeout = 3600)

pasta_bruto <- "data/HYSOGs250m - bruto global"
pasta <- "data/HYSOGs250m - RS SC PR"
dir.create(pasta_bruto, showWarnings = FALSE)
dir.create(pasta, showWarnings = FALSE)

bruto <- file.path(pasta_bruto, "HYSOGs250m.tif")
if (!file.exists(bruto)) {
  url <- "https://data.ornldaac.earthdata.nasa.gov/protected/global_soil/Global_Hydrologic_Soil_Group/data/HYSOGs250m.tif"
  parcial <- paste0(bruto, ".parcial")
  cookies <- tempfile()
  download.file(url, parcial, mode = "wb", method = "curl",
                extra = sprintf("-L --fail --retry 2 --netrc -c %s -b %s", cookies, cookies))
  file.rename(parcial, bruto)
}

# Janela = municípios de RS, SC e PR (target geo_sul), com 0,1° de folga, como nas outras covariáveis
geo_sul <- targets::tar_read(geo_sul, store = "_targets") |> sf::st_transform(4326)
janela <- sf::st_bbox(geo_sul)
janela <- ext(janela[["xmin"]] - 0.1, janela[["xmax"]] + 0.1, janela[["ymin"]] - 0.1, janela[["ymax"]] + 0.1)

r <- crop(rast(bruto), janela)
names(r) <- "hsg"
destino <- file.path(pasta, "HYSOGs250m_RS_SC_PR.tif")
writeRaster(r, destino, overwrite = TRUE, datatype = "INT1U", NAflag = 255,
            gdal = c("COMPRESS=LZW", "TILED=YES"))
message("salvo em: ", destino)
