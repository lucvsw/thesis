# Baixa a cobertura e uso do solo de 2023 do MapBiomas (Coleção 9) para RS, SC e PR.
# Lê do bucket público apenas a janela dos três estados (o raster nacional, ~1 GB, não é
# baixado) e mascara pelo contorno deles; o resto do Brasil não é salvo.
# Usado como máscara de água (classes 33, rio, lago e oceano, e 31, aquicultura) no índice
# topográfico de umidade (R/10_risco_psm.R, twi_municipios()).
#
# Fonte: MapBiomas Brasil, Coleção 9, cobertura e uso anual
#        https://brasil.mapbiomas.org/colecoes-mapbiomas/
# Rodar a partir de essay2/:  Rscript download/cobertura_mapbiomas_sul.R

library(terra)

url <- "/vsicurl/https://storage.googleapis.com/mapbiomas-public/initiatives/brasil/collection_9/lclu/coverage/brasil_coverage_2023.tif"
destino <- "data/MapBiomas - Cobertura 2023 RS SC PR.tif"

contorno <- targets::tar_read(geo_sul, store = "_targets") |>
  sf::st_union() |>
  sf::st_transform(4326) |>
  terra::vect()

cobertura <- crop(rast(url), contorno, mask = TRUE)
writeRaster(cobertura, destino, datatype = "INT1U", overwrite = TRUE,
            gdal = c("COMPRESS=LZW", "TILED=YES"))
message("salvo: ", destino, " (", paste(dim(cobertura)[1:2], collapse = " x "), " pixels)")
