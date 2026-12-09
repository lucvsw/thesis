# Baixa a cobertura e uso do solo de 2023 do MapBiomas (Coleção 9) só para o RS.
# Lê do bucket público apenas a janela do estado (o raster nacional, ~1 GB, não é
# baixado) e mascara pelo contorno do RS; o resto do Brasil não é salvo.
# Usado como denominador da % da área urbana atingida (classe 24 = infraestrutura urbana).
#
# Fonte: MapBiomas Brasil, Coleção 9, cobertura e uso anual
#        https://brasil.mapbiomas.org/colecoes-mapbiomas/
# Rodar a partir de essay2/:  Rscript download/cobertura_mapbiomas_rs.R

library(terra)

url <- "/vsicurl/https://storage.googleapis.com/mapbiomas-public/initiatives/brasil/collection_9/lclu/coverage/brasil_coverage_2023.tif"
destino <- "data/MapBiomas - Cobertura 2023 RS.tif"

contorno_rs <- targets::tar_read(geo_rs, store = "_targets") |>
  sf::st_union() |>
  sf::st_transform(4326) |>
  terra::vect()

cobertura <- crop(rast(url), contorno_rs, mask = TRUE)
writeRaster(cobertura, destino, datatype = "INT1U", overwrite = TRUE,
            gdal = c("COMPRESS=LZW", "TILED=YES"))
message("salvo: ", destino, " (", paste(dim(cobertura)[1:2], collapse = " x "), " pixels)")
