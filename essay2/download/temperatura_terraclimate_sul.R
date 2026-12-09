# Baixa as temperaturas máxima e mínima mensais do TerraClimate (variáveis tmax e tmin, ~4 km, 1/24°, °C) de 1991
# a 2020 na janela de RS, SC e PR. Base da covariável de temperatura média do PSM (robustez): média 1991–2020 de
# (tmax + tmin) / 2 por município. Mesmo serviço, versão (v1.1) e recorte da umidade do solo
# (download/umidade_terraclimate_sul.R): um pedido por ano e variável ao NetCDF Subset Service do THREDDS do
# Northwest Knowledge Network.
# Saída: um NetCDF por ano e variável (12 camadas) em data/TerraClimate - temperatura 1991-2020 RS SC PR/.
# Anos já baixados não são pedidos de novo.
#
# Fonte: Abatzoglou, Dobrowski, Parks & Hegewisch (2018), "TerraClimate, a high-resolution global
#        dataset of monthly climate and climatic water balance from 1958–2015", Scientific Data 5: 170191.
#        Página dos dados: https://www.climatologylab.org/terraclimate.html
# Rodar a partir de essay2/:  Rscript download/temperatura_terraclimate_sul.R

options(timeout = 3600)

anos <- 1991:2020
pasta <- "data/TerraClimate - temperatura 1991-2020 RS SC PR"
dir.create(pasta, showWarnings = FALSE)

# Janela = municípios de RS, SC e PR (target geo_sul), com 0,1° de folga, como na umidade do solo
geo_sul <- targets::tar_read(geo_sul, store = "_targets") |> sf::st_transform(4326)
b <- sf::st_bbox(geo_sul)

ncss <- "http://thredds.northwestknowledge.net:8080/thredds/ncss/TERRACLIMATE_ALL/data/TerraClimate_%s_%d.nc"
for (v in c("tmax", "tmin")) for (ano in anos) {
  destino <- file.path(pasta, sprintf("TerraClimate_%s_%d_RS_SC_PR.nc", v, ano))
  if (file.exists(destino)) { message(v, " ", ano, " já baixado"); next }
  url <- sprintf("%s?var=%s&north=%.2f&south=%.2f&west=%.2f&east=%.2f&horizStride=1&temporal=all&accept=netcdf",
                 sprintf(ncss, v, ano), v, b[["ymax"]] + 0.1, b[["ymin"]] - 0.1, b[["xmin"]] - 0.1, b[["xmax"]] + 0.1)
  parcial <- paste0(destino, ".parcial")
  ok <- FALSE
  for (i in 1:4) {   # o THREDDS às vezes recusa um pedido; tenta de novo
    ok <- tryCatch({ download.file(url, parcial, mode = "wb", method = "curl", extra = "--fail", quiet = TRUE); TRUE },
                   error = function(e) FALSE)
    if (ok) break
    Sys.sleep(15)
  }
  if (!ok) stop("falhou: ", v, " ", ano)
  r <- terra::rast(parcial)
  stopifnot(terra::nlyr(r) == 12)
  file.rename(parcial, destino)
  message(v, " ", ano, " ok")
  Sys.sleep(2)
}
message("salvo em: ", pasta)
