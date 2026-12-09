# Covariáveis municipais do Brasil para o propensity score matching (doadores de SC e PR e do resto
# do país). Baixa três fontes públicas, cada uma na sua pasta em data:
#  1. Atlas Digital de Desastres no Brasil (MIDR/Sedec e CEPED-UFSC), base completa 1991–2025, CSV
#     com um registro por desastre reconhecido (município, data, tipo COBRADE, danos):
#     https://atlasdigital.mdr.gov.br/paginas/downloads.xhtml
#  2. IBGE, Cadastro de Localidades Selecionadas 2010: coordenadas e altitude das sedes municipais
#     https://geoftp.ibge.gov.br/organizacao_do_territorio/estrutura_territorial/localidades/
#  3. IBGE, API do SIDRA: tabela 4714 (Censo 2022: população residente e área) e tabela 5938
#     (PIB dos Municípios: PIB e valor adicionado por setor, 2019–2021)
# Rodar a partir de essay2/:  Rscript download/covariaveis_psm.R

options(timeout = 3600)
baixar <- function(url, destino) {
  dir.create(dirname(destino), showWarnings = FALSE, recursive = TRUE)
  if (!file.exists(destino)) download.file(url, destino, mode = "wb", quiet = TRUE)
  message("ok: ", destino, " (", round(file.size(destino) / 1e6, 1), " MB)")
}

# 1. Atlas Digital de Desastres
baixar("https://atlasdigital.mdr.gov.br/arquivos/2026/BD_Atlas_1991_2025_v1.1_2026.08.06_Consolidado.csv",
       "data/Atlas Digital de Desastres/BD_Atlas_1991_2025_v1.1_2026.08.06_Consolidado.csv")

# 2. Localidades do IBGE (2010)
loc <- "https://geoftp.ibge.gov.br/organizacao_do_territorio/estrutura_territorial/localidades/cadastro_de_localidades_selecionadas_2010"
for (ext in c("dbf", "shp", "shx", "prj"))
  baixar(sprintf("%s/Shapefile_SHP/BR_Localidades_2010_v1.%s", loc, ext),
         sprintf("data/IBGE Localidades 2010/BR_Localidades_2010_v1.%s", ext))
baixar(paste0(loc, "/descritivo_campos_localidades_2010.xls"),
       "data/IBGE Localidades 2010/descritivo_campos_localidades_2010.xls")

# 3. SIDRA: uma consulta por ano no PIB, para ficar abaixo do limite de valores por consulta
sidra <- function(caminho, destino) {
  dir.create(dirname(destino), showWarnings = FALSE, recursive = TRUE)
  if (file.exists(destino)) return(message("ok: ", destino))
  x <- jsonlite::fromJSON(paste0("https://apisidra.ibge.gov.br/values", caminho))
  names(x) <- unlist(x[1, ]); x <- x[-1, ]
  utils::write.csv(x, destino, row.names = FALSE, fileEncoding = "UTF-8")
  message("ok: ", destino, " (", nrow(x), " linhas)")
}
sidra("/t/4714/n6/all/v/93,6318/p/2022", "data/IBGE SIDRA/sidra_4714_censo2022_pop_area.csv")
for (ano in 2019:2021)
  sidra(sprintf("/t/5938/n6/all/v/37,513,517,6575,525,543/p/%d", ano),
        sprintf("data/IBGE SIDRA/sidra_5938_pib_%d.csv", ano))
