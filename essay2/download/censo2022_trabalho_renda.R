# Características socioeconômicas dos municípios no Censo Demográfico de 2022 (data de referência: 31/jul/2022,
# antes das enchentes do Taquari de set e nov/2023), para os testes de robustez do PSM com covariáveis
# socioeconômicas. Baixa seis tabelas da API do SIDRA, todas por município (N6), com os totais das outras
# classificações (sexo, cor ou raça):
#   10295: rendimento nominal médio mensal domiciliar per capita (R$);
#   10264: pessoas de 14 anos ou mais ocupadas, total e não contribuintes para a previdência oficial no trabalho
#          principal (informalidade);
#   10268: nível da ocupação das pessoas de 14 anos ou mais (%);
#   10211: população residente, total e urbana;
#   10061: pessoas de 25 anos ou mais, total e com médio completo ou mais (médio completo e superior incompleto;
#          superior completo);
#   10262: pessoas de 14 anos ou mais ocupadas, total e por seção de atividade do trabalho principal (agropecuária,
#          indústrias extrativas, de transformação, eletricidade e gás, construção, comércio, administração pública).
# Saída: um CSV por tabela em data/IBGE SIDRA/, no mesmo formato dos da tabela 4714 e do PIB.
# Rodar a partir de essay2/:  Rscript download/censo2022_trabalho_renda.R

options(timeout = 3600)
sidra <- function(caminho, destino) {
  dir.create(dirname(destino), showWarnings = FALSE, recursive = TRUE)
  if (file.exists(destino)) return(message("ok: ", destino))
  x <- NULL
  for (i in 1:5) {   # a API devolve erro 5xx de vez em quando
    x <- tryCatch(jsonlite::fromJSON(paste0("https://apisidra.ibge.gov.br/values", caminho)), error = function(e) NULL)
    if (!is.null(x)) break
    Sys.sleep(10)
  }
  if (is.null(x)) stop("SIDRA não respondeu: ", caminho)
  names(x) <- unlist(x[1, ]); x <- x[-1, ]
  utils::write.csv(x, destino, row.names = FALSE, fileEncoding = "UTF-8")
  message("ok: ", destino, " (", nrow(x), " linhas)")
}
pasta <- "data/IBGE SIDRA"
sidra("/t/10295/n6/all/v/13431/p/2022/c2/6794/c86/95251/c58/95253",
      file.path(pasta, "sidra_10295_censo2022_renda_pc.csv"))
sidra("/t/10264/n6/all/v/4090/p/2022/c2/6794/c86/95251/c526/15349,15351/c12064/100971",
      file.path(pasta, "sidra_10264_censo2022_previdencia.csv"))
sidra("/t/10268/n6/all/v/675/p/2022/c2/6794/c86/95251/c58/82072",
      file.path(pasta, "sidra_10268_censo2022_nivel_ocupacao.csv"))
sidra("/t/10211/n6/all/v/93/p/2022/c2661/32776/c1/6795,1",
      file.path(pasta, "sidra_10211_censo2022_urbana.csv"))
sidra("/t/10061/n6/all/v/2667/p/2022/c1568/120704,9495,99713/c58/108866/c2/6794/c86/95251",
      file.path(pasta, "sidra_10061_censo2022_instrucao.csv"))
sidra("/t/10262/n6/all/v/4090/p/2022/c11913/96165/c11805/95371,12640,12641,12642,12643,95377,12645,95383",
      file.path(pasta, "sidra_10262_censo2022_ocupados_secao.csv"))
