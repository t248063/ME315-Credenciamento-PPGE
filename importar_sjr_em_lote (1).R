# ME315 - Importacao em lote de arquivos CSV do SCImago para SQLite
# Execute no RStudio/Posit Cloud. Os arquivos devem estar no projeto
# (ou em subpastas), com nomes como:
# scimagojr 2025  Subject Area - Mathematics.csv
# R faz apenas leitura/preparo e carga; analises continuam no SQLite.

library(DBI)
library(RSQLite)

banco <- "scimago_2025_matematica_economia.sqlite"
if (!file.exists(banco)) stop("Banco SQLite nao encontrado no projeto: ", banco)

# Se voce enviar os CSVs como sjr_csvs.zip, descompacte automaticamente.
if (file.exists("sjr_csvs.zip")) {
  dir.create("dados_sjr", showWarnings = FALSE)
  unzip("sjr_csvs.zip", exdir = "dados_sjr")
}

# Busca CSVs na pasta do projeto e nas subpastas.
arquivos <- list.files(".", pattern = "^scimagojr.*\\.csv$",
                       full.names = TRUE, recursive = TRUE,
                       ignore.case = TRUE)
if (length(arquivos) == 0L) stop("Nenhum CSV do Scimago encontrado no projeto.")

# Mantem a mesma conexao 'con' que os chunks SQL usam, agora em modo de escrita.
if (exists("con") && DBI::dbIsValid(con)) DBI::dbDisconnect(con)
con <- dbConnect(RSQLite::SQLite(), dbname = banco)
if (!("sjr_ranking" %in% dbListTables(con))) {
  stop("A tabela sjr_ranking nao existe no banco indicado.")
}

for (arquivo in arquivos) {
  nome <- basename(arquivo)
  partes <- regmatches(
    nome,
    regexec("^scimagojr\\s+(2022|2023|2024|2025)\\s+Subject Area - (.+)\\.csv$",
            nome, ignore.case = TRUE, perl = TRUE)
  )[[1]]
  if (length(partes) != 3L) {
    stop("Nome inesperado: ", nome, ". Confira o ano e a area no nome do arquivo.")
  }
  ano <- as.integer(partes[2])
  area <- trimws(partes[3])

  dados <- read.csv2(arquivo, colClasses = "character",
                     check.names = FALSE, stringsAsFactors = FALSE,
                     fileEncoding = "UTF-8")
  obrigatorias <- c("Rank", "Sourceid", "Title", "Type", "Issn",
                    "SJR", "SJR Best Quartile", "Categories", "Areas")
  faltantes <- setdiff(obrigatorias, names(dados))
  if (length(faltantes)) {
    stop("Colunas ausentes em ", nome, ": ", paste(faltantes, collapse = ", "))
  }

  valor_sjr <- trimws(dados[["SJR"]])
  valor_sjr[valor_sjr %in% c("", "-", "N/A")] <- NA_character_
  quartil <- trimws(dados[["SJR Best Quartile"]])
  quartil[quartil %in% c("", "-")] <- NA_character_

  base <- data.frame(
    ano = rep(ano, nrow(dados)),
    area_download = rep(area, nrow(dados)),
    posicao = as.integer(dados[["Rank"]]),
    # Texto preserva Sourceid grande: as.integer() no R estoura acima de 2^31-1.
    # A coluna INTEGER do SQLite converte o texto numerico sem perda.
    sourceid = trimws(dados[["Sourceid"]]),
    titulo = trimws(dados[["Title"]]),
    tipo = tolower(trimws(dados[["Type"]])),
    issn_raw = trimws(dados[["Issn"]]),
    sjr = as.numeric(gsub(",", ".", valor_sjr, fixed = TRUE)),
    quartil = quartil,
    categorias = dados[["Categories"]],
    areas = dados[["Areas"]],
    stringsAsFactors = FALSE
  )
  base <- base[base$tipo == "journal", , drop = FALSE]
  if (anyNA(base$posicao) || any(!grepl("^[0-9]+$", base$sourceid))) {
    stop("Rank ou Sourceid invalido em: ", nome)
  }
  if (anyDuplicated(base$sourceid)) {
    stop("Sourceid duplicado na mesma area/ano: ", nome)
  }

  # Substitui apenas a combinacao ano + area em cada reexecucao.
  DBI::dbWithTransaction(con, {
    dbExecute(con,
              "DELETE FROM sjr_ranking WHERE ano = ? AND area_download = ?",
              params = list(ano, area))
    dbWriteTable(con, "sjr_ranking", base, append = TRUE, row.names = FALSE)
  })
  message(sprintf("Importado: %s | %s | %d registros", ano, area, nrow(base)))
}

cat("\nImportacao concluida. Verifique a base com o chunk SQL.\n")
