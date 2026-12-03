# ME315 — Preparacao da estrutura SQLite para importacao do SJR
# Executar uma vez, na mesma pasta que importar_sjr_em_lote.R
# Nao apaga dados existentes.
library(DBI)
library(RSQLite)

banco <- "scimago_2025_matematica_economia.sqlite"
con <- dbConnect(RSQLite::SQLite(), dbname = banco)
on.exit(dbDisconnect(con), add = TRUE)

dbExecute(con, "
CREATE TABLE IF NOT EXISTS sjr_ranking (
  ano INTEGER NOT NULL,
  area_download TEXT NOT NULL,
  posicao INTEGER NOT NULL,
  sourceid INTEGER NOT NULL,
  titulo TEXT NOT NULL,
  tipo TEXT NOT NULL,
  issn_raw TEXT,
  sjr REAL,
  quartil TEXT,
  categorias TEXT,
  areas TEXT,
  PRIMARY KEY (ano, area_download, sourceid)
)")

dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_sjr_area_ano_posicao ON sjr_ranking (ano, area_download, posicao)")
dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_sjr_sourceid ON sjr_ranking (sourceid)")
cat("Estrutura SQLite preparada em:", normalizePath(banco), "\n")
