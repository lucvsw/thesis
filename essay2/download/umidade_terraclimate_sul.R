# Baixa a umidade do solo mensal do TerraClimate (variável soil, ~4 km, 1/24°) de 1991 a 2020 na
# janela de RS, SC e PR. Base da covariável de umidade do solo do PSM: média 1991–2020 por município.
# O valor é a água armazenada no solo ao fim de cada mês, em mm, saída de um balanço hídrico
# Thornthwaite-Mather modificado, com a capacidade de água do solo numa grade de 0,5°
# (Wang-Erlandsson et al., 2016). Na v1.1, o clima mensal vem de anomalias do ERA5 interpoladas
# sobre as normais do WorldClim v2.0 (atributo method dos arquivos).
#
# Usa o NetCDF Subset Service (NCSS) do THREDDS do Northwest Knowledge Network sobre os arquivos
# anuais da versão atual (v1.1, que começa em 1950): um pedido por ano, só com o recorte, em vez dos
# arquivos globais. O pedido sobre o arquivo agregado 1950–presente deu HTTP 500 (22/out/2026).
# Não usar a cópia do Planetary Computer: é a v1.0 (1958–2021), e a página pede não misturar versões.
# Saída: um NetCDF por ano (12 camadas, mm) em data/TerraClimate - umidade do solo 1991-2020 RS SC PR/.
# Anos já baixados não são pedidos de novo.
#
# Fonte: Abatzoglou, Dobrowski, Parks & Hegewisch (2018), "TerraClimate, a high-resolution global
#        dataset of monthly climate and climatic water balance from 1958–2015", Scientific Data 5: 170191.
#        Página dos dados: https://www.climatologylab.org/terraclimate.html
# Rodar a partir de essay2/:  Rscript download/umidade_terraclimate_sul.R

options(timeout = 3600)

anos <- 1991:2020
pasta <- "data/TerraClimate - umidade do solo 1991-2020 RS SC PR"
dir.create(pasta, showWarnings = FALSE)

# Janela = municípios de RS, SC e PR (target geo_sul), com 0,1° de folga, como no BR-DWGD e no CHIRPS
geo_sul <- targets::tar_read(geo_sul, store = "_targets") |> sf::st_transform(4326)
b <- sf::st_bbox(geo_sul)

ncss <- "http://thredds.northwestknowledge.net:8080/thredds/ncss/TERRACLIMATE_ALL/data/TerraClimate_soil_%d.nc"
for (ano in anos) {
  destino <- file.path(pasta, sprintf("TerraClimate_soil_%d_RS_SC_PR.nc", ano))
  if (file.exists(destino)) { message(ano, " já baixado"); next }
  url <- sprintf("%s?var=soil&north=%.2f&south=%.2f&west=%.2f&east=%.2f&horizStride=1&temporal=all&accept=netcdf",
                 sprintf(ncss, ano), b[["ymax"]] + 0.1, b[["ymin"]] - 0.1, b[["xmin"]] - 0.1, b[["xmax"]] + 0.1)
  parcial <- paste0(destino, ".parcial")
  download.file(url, parcial, mode = "wb", method = "curl", extra = "--fail", quiet = TRUE)
  r <- terra::rast(parcial)
  stopifnot(terra::nlyr(r) == 12)
  file.rename(parcial, destino)
  message(ano, " ok")
  Sys.sleep(2)
}
message("salvo em: ", pasta)
