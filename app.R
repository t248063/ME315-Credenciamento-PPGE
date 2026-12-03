# ==============================================================================
# app.R - Sistema de Credenciamento Docente PPGE (Case ME315)

library(bslib)
library(DBI)
library(RSQLite)
library(dplyr)
library(DT)
library(bsicons)
library(xml2)

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b

DB_PATH <- "ppge_credenciamento_v6.sqlite"
SENHA_DOCENTE <- "ppge2026"

# ------------------------------------------------------------------------------
# 1. BANCO RELACIONAL SQLITE (CRIACAO E CARGA INICIAL)
# ------------------------------------------------------------------------------
criar_tabelas_sqlite <- function(con) {
  dbExecute(con, "CREATE TABLE IF NOT EXISTS periodicos_sjr (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    issn TEXT NOT NULL,
    titulo_periodico TEXT NOT NULL,
    ano INTEGER NOT NULL,
    area_tematica TEXT NOT NULL,
    quartil TEXT NOT NULL,
    percentil REAL NOT NULL
  )")
  
  dbExecute(con, "CREATE TABLE IF NOT EXISTS lattes_repositorio (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    link_lattes TEXT NOT NULL,
    tipo_producao TEXT NOT NULL,
    titulo TEXT NOT NULL,
    issn TEXT,
    veiculo TEXT NOT NULL,
    ano INTEGER NOT NULL
  )")
  
  dbExecute(con, "CREATE TABLE IF NOT EXISTS participantes (
    id_participante INTEGER PRIMARY KEY AUTOINCREMENT,
    protocolo TEXT NOT NULL,
    perfil TEXT NOT NULL,
    nome TEXT NOT NULL,
    email TEXT,
    link_lattes TEXT,
    ano_solicitacao INTEGER DEFAULT 2026,
    parentalidade INTEGER DEFAULT 0,
    detalhe_parentalidade TEXT,
    pcd_cuidados INTEGER DEFAULT 0,
    detalhe_pcd TEXT,
    meses_licenca_medica INTEGER DEFAULT 0,
    data_submissao TEXT
  )")
  
  dbExecute(con, "CREATE TABLE IF NOT EXISTS producoes (
    id_producao INTEGER PRIMARY KEY AUTOINCREMENT,
    id_participante INTEGER NOT NULL,
    titulo_artigo TEXT NOT NULL,
    issn TEXT,
    periodico_informado TEXT NOT NULL,
    ano_publicacao INTEGER NOT NULL,
    FOREIGN KEY (id_participante) REFERENCES participantes(id_participante)
  )")
  
  dbExecute(con, "CREATE TABLE IF NOT EXISTS planejamento_docente (
    id_plano INTEGER PRIMARY KEY AUTOINCREMENT,
    titulo_artigo TEXT NOT NULL,
    palavras_chave TEXT,
    areas_escolhidas TEXT NOT NULL,
    melhor_revista TEXT NOT NULL,
    melhor_area TEXT NOT NULL,
    nota_individual REAL NOT NULL,
    quartil TEXT NOT NULL,
    data_registro TEXT
  )")
}

popular_dados_sjr_e_lattes <- function(con) {
  # Base SJR com historico (2020-2025) e multiplas areas tematicas por periodico
  sjr_seed <- data.frame(
    issn = c(
      # JASA (0162-1459)
      "0162-1459","0162-1459","0162-1459","0162-1459","0162-1459",
      # Annals of Statistics (0090-5364)
      "0090-5364","0090-5364","0090-5364",
      # Journal of Statistical Software (1548-7660)
      "1548-7660","1548-7660","1548-7660","1548-7660",
      # Biometrika (0006-3444)
      "0006-3444","0006-3444","0006-3444",
      # Journal of Econometrics (0304-4076)
      "0304-4076","0304-4076","0304-4076",
      # Computational Statistics & Data Analysis (0167-9473)
      "0167-9473","0167-9473","0167-9473","0167-9473","0167-9473",
      # Cadernos de Saude Publica (0102-311X)
      "0102-311X","0102-311X","0102-311X",
      # Communications in Statistics - Theory and Methods (0361-0926)
      "0361-0926","0361-0926","0361-0926",
      # Revista Brasileira de Estatistica (1980-5373)
      "1980-5373","1980-5373"
    ),
    titulo_periodico = c(
      rep("Journal of the American Statistical Association", 5),
      rep("Annals of Statistics", 3),
      rep("Journal of Statistical Software", 4),
      rep("Biometrika", 3),
      rep("Journal of Econometrics", 3),
      rep("Computational Statistics & Data Analysis", 5),
      rep("Cadernos de Saúde Pública", 3),
      rep("Communications in Statistics - Theory and Methods", 3),
      rep("Revista Brasileira de Estatística", 2)
    ),
    ano = c(
      2023,2024,2025,2025,2025,
      2020,2025,2025,
      2021,2025,2025,2025,
      2021,2025,2025,
      2021,2025,2025,
      2022,2024,2025,2025,2025,
      2022,2024,2025,
      2023,2025,2025,
      2024,2025
    ),
    area_tematica = c(
      "Statistics and Probability","Statistics and Probability",
      "Statistics, Probability and Uncertainty","Statistics and Probability","Applied Mathematics",
      "Statistics and Probability","Mathematics (miscellaneous)","Statistics and Probability",
      "Software","Software","Statistics and Probability","Computer Science Applications",
      "Statistics and Probability","Applied Mathematics","Statistics and Probability",
      "Econometrics and Finance","Statistics and Probability","Econometrics and Finance",
      "Computational Mathematics","Statistics and Probability",
      "Computer Science Applications","Statistics and Probability","Computational Mathematics",
      "Public Health, Environmental and Occupational Health","Epidemiology","Public Health, Environmental and Occupational Health",
      "Statistics and Probability","Applied Mathematics","Statistics and Probability",
      "Statistics and Probability","Statistics and Probability"
    ),
    quartil = c(
      "Q1","Q1","Q1","Q1","Q1",
      "Q1","Q1","Q1",
      "Q1","Q1","Q1","Q1",
      "Q1","Q1","Q1",
      "Q1","Q1","Q1",
      "Q1","Q1","Q1","Q1","Q1",
      "Q2","Q2","Q2",
      "Q3","Q3","Q3",
      "Q4","Q4"
    ),
    percentil = c(
      0.96,0.97,0.98,0.97,0.96,
      0.94,0.95,0.94,
      0.93,0.95,0.93,0.92,
      0.90,0.92,0.90,
      0.88,0.90,0.88,
      0.78,0.81,0.83,0.81,0.79,
      0.62,0.65,0.63,
      0.41,0.44,0.41,
      0.18,0.21
    ),
    stringsAsFactors = FALSE
  )
  dbWriteTable(con, "periodicos_sjr", sjr_seed, append = TRUE)
  
  lattes_seed <- data.frame(
    link_lattes = c(rep("http://lattes.cnpq.br/8899776655443322", 7),
                    rep("http://lattes.cnpq.br/1122334455667788", 6)),
    tipo_producao = c(
      "Artigo em Periódico", "Artigo em Periódico", "Artigo em Periódico",
      "Trabalho em Congresso", "Capítulo de Livro", "Artigo em Periódico", "Artigo em Periódico",
      "Artigo em Periódico", "Artigo em Periódico", "Trabalho em Congresso",
      "Artigo em Periódico", "Relatório Técnico / Preprint", "Artigo em Periódico"
    ),
    titulo = c(
      "Bayesian Semiparametric Models for Longitudinal Biomarkers",
      "Penalized Likelihood Estimation in High-Dimensional Survival Data",
      "Spatial Epidemiology of Vector-Borne Diseases in Brazil",
      "Anais do SINAPE: Estimação Robusta em Modelos Mistos",
      "Capítulo 4: Métodos Computacionais em Estatística Aplicada",
      "Notas Introdutórias sobre Amostragem Estratificada",
      "Asymptotic Theory for Non-Stationary Random Fields",
      "Deep State-Space Models for Financial Volatility",
      "Fast Variational Inference for Generalized Linear Mixed Models",
      "Proceedings of JSM: Scalable Bootstrap Algorithms",
      "Estudo Descritivo sobre Evasão Escolar Regional",
      "Preprint arXiv: New Bounds on Concentration Inequalities",
      "Kernel Density Estimation on Riemannian Manifolds"
    ),
    issn = c("0006-3444","1548-7660","0102-311X","0000-0000","0000-0000","1980-5373","0090-5364",
             "0304-4076","0167-9473","0000-0000","1980-5373","0000-0000","0162-1459"),
    veiculo = c(
      "Biometrika", "Journal of Statistical Software", "Cadernos de Saúde Pública",
      "Simpósio Nacional de Probabilidade e Estatística (SINAPE)", "Editora Universitária",
      "Revista Brasileira de Estatística", "Annals of Statistics",
      "Journal of Econometrics", "Computational Statistics & Data Analysis",
      "Joint Statistical Meetings (JSM)", "Revista Brasileira de Estatística",
      "Repositório arXiv.org", "Journal of the American Statistical Association"
    ),
    ano = c(2021, 2021, 2024, 2024, 2023, 2025, 2018, 2025, 2024, 2024, 2023, 2025, 2019),
    stringsAsFactors = FALSE
  )
  dbWriteTable(con, "lattes_repositorio", lattes_seed, append = TRUE)
}

popular_dados_candidatos <- function(con) {
  cand_seed <- data.frame(
    id_participante = 1:2,
    protocolo = c("PPGE-CAND-101", "PPGE-CAND-102"),
    perfil = c("Candidato", "Candidato"),
    nome = c("Dr. Roberto Lima Sousa", "Dra. Fernanda Ribeiro Nogueira"),
    email = c("roberto.sousa@gmail.com", "fernanda@pesquisa.br"),
    link_lattes = c("http://lattes.cnpq.br/4567891230456789", "http://lattes.cnpq.br/7418529630123456"),
    ano_solicitacao = c(2026, 2026),
    parentalidade = c(0, 0),
    detalhe_parentalidade = c("", ""),
    pcd_cuidados = c(0, 1),
    detalhe_pcd = c("", "Dependente com cuidados especiais contínuos"),
    meses_licenca_medica = c(0, 0),
    data_submissao = c("2026-02-10", "2026-02-12"),
    stringsAsFactors = FALSE
  )
  dbWriteTable(con, "participantes", cand_seed, append = TRUE)
  
  prod_seed <- data.frame(
    id_participante = c(1, 1, 1, 2, 2, 2),
    titulo_artigo = c(
      "Survey Sampling Methods in Regional Economics",
      "Bayesian Variable Selection in Linear Regression",
      "Notes on Descriptive Statistics for Undergraduates",
      "Nonparametric Inference for Functional Time Series",
      "Spatial Econometrics in Urban Mobility",
      "Public Health Surveillance with Spatio-Temporal Models"
    ),
    issn = c("0167-9473", "0361-0926", "1980-5373",
             "0090-5364", "0304-4076", "0102-311X"),
    periodico_informado = c(
      "Computational Statistics & Data Analysis",
      "Communications in Statistics - Theory and Methods",
      "Revista Brasileira de Estatística",
      "Annals of Statistics",
      "Journal of Econometrics",
      "Cadernos de Saúde Pública"
    ),
    ano_publicacao = c(2024, 2023, 2025, 2020, 2021, 2024),
    stringsAsFactors = FALSE
  )
  dbWriteTable(con, "producoes", prod_seed, append = TRUE)
}

inicializar_banco <- function(db_path = DB_PATH) {
  con <- dbConnect(RSQLite::SQLite(), db_path)
  on.exit(dbDisconnect(con))
  criar_tabelas_sqlite(con)
  if (dbGetQuery(con, "SELECT COUNT(*) AS n FROM periodicos_sjr")$n == 0) {
    popular_dados_sjr_e_lattes(con)
    popular_dados_candidatos(con)
  }
}

inicializar_banco(DB_PATH)

# ------------------------------------------------------------------------------
# 2. REGRAS DE NEGOCIO (JANELA TEMPORAL, BUSCA SJR EXATA E TOP 4 ARTIGOS)
# ------------------------------------------------------------------------------
calcular_janela_avaliacao <- function(ano_solicitacao = 2026, parentalidade = FALSE, pcd = FALSE, meses_licenca = 0) {
  extra_50 <- if (isTRUE(parentalidade) || isTRUE(pcd)) 2 else 0
  extra_med <- ceiling(as.numeric(meses_licenca %||% 0) / 12)
  janela_total <- 4 + extra_50 + extra_med
  list(janela_total = janela_total, ano_inicio = ano_solicitacao - janela_total, ano_fim = ano_solicitacao - 1)
}

descrever_enquadramento <- function(p) {
  crit <- c()
  if (p$parentalidade == 1) crit <- c(crit, "Parentalidade (+50%)")
  if (p$pcd_cuidados == 1) crit <- c(crit, "PcD/Cuidados (+50%)")
  if (p$meses_licenca_medica > 0) crit <- c(crit, paste0("Lic. Médica (", p$meses_licenca_medica, "m)"))
  if (length(crit) == 0) "Regular (4 anos)" else paste(crit, collapse = " + ")
}

# Busca o melhor percentil SJR para um ISSN especifico e ano de publicacao
consultar_sjr_artigo <- function(sjr_base, issn_alvo, ano_alvo) {
  issn_limpo <- toupper(trimws(as.character(issn_alvo %||% "")))
  if (is.na(issn_limpo) || issn_limpo == "" || issn_limpo == "0000-0000") {
    return(list(percentil = 0, info = "Não indexado no SJR (0 pts)"))
  }
  
  sub_issn <- sjr_base[toupper(trimws(sjr_base$issn)) == issn_limpo, , drop = FALSE]
  if (nrow(sub_issn) == 0) {
    return(list(percentil = 0, info = "Não indexado no SJR (0 pts)"))
  }
  
  sub_ano <- sub_issn[sub_issn$ano == ano_alvo, , drop = FALSE]
  if (nrow(sub_ano) == 0) {
    ano_mais_proximo <- sub_issn$ano[which.min(abs(sub_issn$ano - ano_alvo))]
    sub_ano <- sub_issn[sub_issn$ano == ano_mais_proximo, , drop = FALSE]
  }
  
  idx_top <- which.max(sub_ano$percentil)
  top_row <- sub_ano[idx_top, ]
  list(
    percentil = as.numeric(top_row$percentil),
    info = paste0(top_row$area_tematica, " (", top_row$quartil, " - ", top_row$ano, ")")
  )
}

normalizar_nome_lattes <- function(x) {
  x <- iconv(ifelse(is.na(x), "", x), from = "", to = "ASCII//TRANSLIT")
  x[is.na(x)] <- ""
  tolower(gsub("[^a-z0-9]", "", x))
}

extrair_producoes_lattes <- function(caminho_xml, nome_candidato, ano_inicio, ano_fim) {
  if (!file.exists(caminho_xml)) stop("Arquivo XML do Lattes não encontrado.")
  doc <- xml2::read_xml(caminho_xml)
  dados_gerais <- xml2::xml_find_first(doc, ".//DADOS-GERAIS")
  if (inherits(dados_gerais, "xml_missing")) {
    stop("O XML não contém o bloco DADOS-GERAIS esperado do Currículo Lattes.")
  }

  nome_titular <- xml2::xml_attr(dados_gerais, "NOME-COMPLETO")
  citacoes <- xml2::xml_attr(dados_gerais, "NOME-EM-CITACOES-BIBLIOGRAFICAS")
  if (is.na(nome_titular) || !nzchar(trimws(nome_titular))) {
    stop("Não foi possível identificar o titular no XML.")
  }

  # Confere o nome informado na candidatura com o titular do currículo.
  nome_informado <- normalizar_nome_lattes(nome_candidato)
  nomes_titular <- c(nome_titular, if (!is.na(citacoes))
    trimws(unlist(strsplit(citacoes, ";", fixed = TRUE))) else character())
  chaves_titular <- normalizar_nome_lattes(nomes_titular)
  if (!nzchar(nome_informado) || !nome_informado %in% chaves_titular) {
    stop(paste0("O nome informado na candidatura ('", nome_candidato,
                "') não corresponde ao titular identificado no XML ('", nome_titular,
                "'). Confira o nome antes de continuar."))
  }

  nos <- xml2::xml_find_all(
    doc,
    ".//PRODUCAO-BIBLIOGRAFICA/ARTIGOS-PUBLICADOS/ARTIGO-PUBLICADO"
  )
  if (length(nos) == 0) stop("Nenhum artigo publicado foi encontrado no XML.")

  saida <- lapply(nos, function(no) {
    dados <- xml2::xml_find_first(no, "./DADOS-BASICOS-DO-ARTIGO")
    detalhe <- xml2::xml_find_first(no, "./DETALHAMENTO-DO-ARTIGO")
    if (inherits(dados, "xml_missing") || inherits(detalhe, "xml_missing")) return(NULL)

    natureza <- xml2::xml_attr(dados, "NATUREZA")
    if (is.na(natureza) || toupper(natureza) != "COMPLETO") return(NULL)

    titulo <- xml2::xml_attr(dados, "TITULO-DO-ARTIGO")
    ano <- suppressWarnings(as.integer(xml2::xml_attr(dados, "ANO-DO-ARTIGO")))
    periodico <- xml2::xml_attr(detalhe, "TITULO-DO-PERIODICO-OU-REVISTA")
    issn <- xml2::xml_attr(detalhe, "ISSN")
    doi <- xml2::xml_attr(dados, "DOI")

    if (is.na(titulo) || !nzchar(trimws(titulo)) || is.na(ano) ||
        is.na(periodico) || !nzchar(trimws(periodico))) return(NULL)

    autores <- xml2::xml_find_all(no, "./AUTORES")
    nomes_autores <- unlist(lapply(autores, function(a) {
      c(xml2::xml_attr(a, "NOME-COMPLETO-DO-AUTOR"),
        xml2::xml_attr(a, "NOME-PARA-CITACAO"))
    }))
    nomes_autores <- nomes_autores[!is.na(nomes_autores)]
    autorias_norm <- normalizar_nome_lattes(nomes_autores)
    titular_autor <- any(autorias_norm %in% chaves_titular)
    if (!titular_autor) return(NULL)

    issn <- if (is.na(issn)) NA_character_ else toupper(gsub("[[:space:]]", "", issn))
    if (!is.na(issn) && grepl("^[0-9]{8}$", issn)) {
      issn <- paste0(substr(issn, 1, 4), "-", substr(issn, 5, 8))
    }

    data.frame(
      tipo_producao = "Artigo em Periódico",
      titulo = trimws(titulo),
      issn = issn,
      veiculo = trimws(periodico),
      ano = ano,
      doi = if (is.na(doi)) NA_character_ else trimws(doi),
      stringsAsFactors = FALSE
    )
  })

  itens <- dplyr::bind_rows(saida)
  if (nrow(itens) == 0) {
    stop("Não foram encontrados artigos completos em que o titular apareça entre os autores.")
  }

  # Mantém todos os artigos na triagem; a regra temporal e o corte SJR
  # continuam sendo aplicados pela função de avaliação já existente.
  con <- dbConnect(RSQLite::SQLite(), DB_PATH)
  on.exit(dbDisconnect(con))
  sjr_base <- dbGetQuery(con, "SELECT * FROM periodicos_sjr")

  itens %>%
    rowwise() %>%
    mutate(
      na_janela = (ano >= ano_inicio & ano <= ano_fim),
      eh_artigo = TRUE,
      percentil_sjr = if (!na_janela) 0 else {
        consultar_sjr_artigo(sjr_base, issn, ano)$percentil
      },
      elegivel = (na_janela & percentil_sjr >= 0.25),
      triagem_lattes = case_when(
        !na_janela ~ paste0("Descartado (Fora da janela ", ano_inicio, "–", ano_fim, ")"),
        percentil_sjr == 0 ~ "Descartado (Sem SJR)",
        percentil_sjr < 0.25 ~ sprintf("Descartado (pᵢ = %.2f < 0,25)", percentil_sjr),
        TRUE ~ sprintf("Elegível SJR (pᵢ = %.2f)", percentil_sjr)
      )
    ) %>%
    ungroup() %>%
    arrange(desc(elegivel), desc(percentil_sjr), desc(ano))
}

avaliar_participante <- function(id_part) {
  con <- dbConnect(RSQLite::SQLite(), DB_PATH)
  on.exit(dbDisconnect(con))
  
  part <- dbGetQuery(con, "SELECT * FROM participantes WHERE id_participante = ?", params = list(id_part))
  if (nrow(part) == 0) return(NULL)
  
  janela <- calcular_janela_avaliacao(part$ano_solicitacao[1], as.logical(part$parentalidade[1]),
                                      as.logical(part$pcd_cuidados[1]), part$meses_licenca_medica[1])
  producoes <- dbGetQuery(con, "SELECT * FROM producoes WHERE id_participante = ?", params = list(id_part))
  sjr_base <- dbGetQuery(con, "SELECT * FROM periodicos_sjr")
  
  if (nrow(producoes) == 0) {
    return(list(participante = part, tabela = data.frame(), pontuacao_total = 0, aprovado = FALSE, janela = janela))
  }
  
  avaliados <- producoes %>%
    rowwise() %>%
    mutate(
      dentro_janela = (ano_publicacao >= janela$ano_inicio & ano_publicacao <= janela$ano_fim),
      maior_percentil = if (!dentro_janela) 0 else {
        consultar_sjr_artigo(sjr_base, issn, ano_publicacao)$percentil
      },
      melhor_area = if (!dentro_janela) "Fora da janela temporal" else {
        consultar_sjr_artigo(sjr_base, issn, ano_publicacao)$info
      },
      pontuacao_valida = ifelse(dentro_janela & maior_percentil >= 0.25, maior_percentil, 0)
    ) %>%
    ungroup() %>%
    arrange(desc(pontuacao_valida), desc(ano_publicacao)) %>%
    mutate(
      ranking = row_number(),
      selecionado_top4 = (ranking <= 4 & pontuacao_valida > 0),
      status_artigo = case_when(
        !dentro_janela ~ "Ignorado (Fora da janela)",
        maior_percentil == 0 ~ "Ignorado (Sem SJR)",
        maior_percentil < 0.25 ~ "Ignorado (pᵢ < 0,25)",
        selecionado_top4 ~ "Computado (Top 4)",
        TRUE ~ "Excedente (Além dos 4)"
      )
    )
  
  pontuacao_total <- round(sum(avaliados$pontuacao_valida[avaliados$selecionado_top4]), 2)
  list(participante = part, tabela = avaliados, pontuacao_total = pontuacao_total,
       aprovado = (pontuacao_total >= 1.25), janela = janela)
}

listar_candidatos_resumo <- function() {
  con <- dbConnect(RSQLite::SQLite(), DB_PATH)
  ids <- dbGetQuery(con, "SELECT id_participante FROM participantes WHERE perfil = 'Candidato' ORDER BY id_participante DESC")$id_participante
  dbDisconnect(con)
  if (length(ids) == 0) return(data.frame())
  
  bind_rows(lapply(ids, function(id) {
    av <- avaliar_participante(id)
    p <- av$participante
    data.frame(
      id_participante = p$id_participante, Protocolo = p$protocolo, Nome = p$nome,
      Email = p$email, Lattes = p$link_lattes,
      Janela = paste0(av$janela$ano_inicio, "–", av$janela$ano_fim, " (", av$janela$janela_total, "a)"),
      Enquadramento = descrever_enquadramento(p),
      Artigos_Computados = sprintf("%d / 4", sum(av$tabela$selecionado_top4)),
      Pontuacao = av$pontuacao_total,
      Status = ifelse(av$aprovado, "APROVADO", "REPROVADO"), stringsAsFactors = FALSE
    )
  }))
}

# Funcao de analise para o Professor: dado um conjunto de areas escolhidas,
# avalia qual revista e qual area oferecem a melhor nota individual SJR (sem somar)
analisar_onde_publicar_docente <- function(areas_escolhidas) {
  if (length(areas_escolhidas) == 0) return(NULL)
  
  con <- dbConnect(RSQLite::SQLite(), DB_PATH)
  sjr <- dbGetQuery(con, "SELECT * FROM periodicos_sjr")
  dbDisconnect(con)
  
  # Pega a edicao SJR mais recente disponivel para cada (issn, area_tematica)
  sjr_recente <- sjr %>%
    group_by(issn, titulo_periodico, area_tematica) %>%
    slice_max(order_by = ano, n = 1, with_ties = FALSE) %>%
    ungroup()
  
  # Melhor area global de cada periodico (independentemente das areas escolhidas)
  melhor_global_por_issn <- sjr_recente %>%
    group_by(issn) %>%
    slice_max(order_by = percentil, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(
      issn,
      area_max_global = area_tematica,
      percentil_max_global = percentil,
      quartil_max_global = quartil
    )
  
  # Filtra apenas as entradas nas areas escolhidas pelo professor
  sub_areas <- sjr_recente %>%
    filter(area_tematica %in% areas_escolhidas)
  
  if (nrow(sub_areas) == 0) return(NULL)
  
  # 1. Comparativo por Area Escolhida (qual area eh mais vantajosa)
  ranking_areas <- sub_areas %>%
    group_by(area_tematica) %>%
    arrange(desc(percentil), titulo_periodico) %>%
    summarise(
      melhor_revista_na_area = first(titulo_periodico),
      issn_melhor = first(issn),
      nota_maxima_area = max(percentil),
      quartil_topo = first(quartil),
      qtd_elegiveis = sum(percentil >= 0.25),
      total_revistas = n(),
      .groups = "drop"
    ) %>%
    arrange(desc(nota_maxima_area), desc(qtd_elegiveis)) %>%
    mutate(
      rank_area = paste0(row_number(), "ª"),
      vantagem_area = case_when(
        nota_maxima_area < 0.25 ~ "Sem revistas elegíveis (pᵢ < 0,25)",
        row_number() == 1 ~ "Área mais vantajosa (maior teto SJR)",
        nota_maxima_area >= 0.85 ~ "Excelente alternativa (Q1 alto)",
        TRUE ~ "Alternativa elegível (pᵢ ≥ 0,25)"
      )
    )
  
  # 2. Ranking de Revistas nas Areas Escolhidas (qual revista eh mais vantajosa)
  ranking_revistas <- sub_areas %>%
    group_by(issn, titulo_periodico) %>%
    arrange(desc(percentil)) %>%
    summarise(
      melhor_area_escolhida = first(area_tematica),
      nota_nas_areas_escolhidas = max(percentil),
      quartil_nas_areas = first(quartil),
      detalhe_areas_escolhidas = paste0(area_tematica, " (", sprintf("%.2f", percentil), ")", collapse = " | "),
      n_areas_atendidas = n(),
      .groups = "drop"
    ) %>%
    left_join(melhor_global_por_issn, by = "issn") %>%
    arrange(desc(nota_nas_areas_escolhidas), desc(percentil_max_global), titulo_periodico) %>%
    mutate(
      posicao = paste0(row_number(), "º"),
      vantagem_multiarea = ifelse(
        percentil_max_global > nota_nas_areas_escolhidas,
        sprintf("Bônus SJR: atinge %.2f em %s", percentil_max_global, area_max_global),
        sprintf("Nota máxima já na área escolhida (%s)", melhor_area_escolhida)
      ),
      indicacao_ppge = case_when(
        nota_nas_areas_escolhidas >= 0.85 ~ "Mais Vantajosa (Q1 Top)",
        nota_nas_areas_escolhidas >= 0.50 ~ "Vantajosa (Elegível)",
        nota_nas_areas_escolhidas >= 0.25 ~ "Elegível (Acima do corte 0,25)",
        TRUE ~ "Não Pontua (pᵢ < 0,25)"
      )
    )
  
  list(
    ranking_areas = ranking_areas,
    ranking_revistas = ranking_revistas,
    top_revista = ranking_revistas[1, ],
    top_area = ranking_areas[1, ]
  )
}

# ------------------------------------------------------------------------------
# 3. TELAS MODULARES DO WIZARD DE CANDIDATURA
# ------------------------------------------------------------------------------
render_etapa_1_ui <- function(input) {
  card(
    class = "border-0 shadow-sm rounded-4 p-2",
    card_header(class = "bg-white border-0 pt-3", h5("Etapa 1 de 4 — Identificação e Currículo Lattes", class = "fw-bold mb-0")),
    card_body(
      p("Informe seus dados básicos e o link público do seu Currículo Lattes para importação automática.", class = "text-muted small mb-4"),
      layout_columns(
        col_widths = c(8, 4),
        textInput("cand_nome", "Nome Completo *", value = isolate(input$cand_nome %||% ""), placeholder = "Ex: Dra. Ana Beatriz Oliveira"),
        numericInput("cand_ano_sol", "Ano do Edital (Fev)", value = isolate(input$cand_ano_sol %||% 2026), min = 2024, max = 2030)
      ),
      layout_columns(
        col_widths = c(5, 7),
        textInput("cand_email", "E-mail para Contato *", value = isolate(input$cand_email %||% ""), placeholder = "ana.oliveira@instituicao.br"),
        textInput("cand_lattes", "Link do Currículo Lattes (CNPq) *", value = isolate(input$cand_lattes %||% ""), placeholder = "http://lattes.cnpq.br/0000000000000000")
      )
    ),
    card_footer(class = "bg-white border-0 d-flex justify-content-end pb-3",
                actionButton("btn_ir_etapa2", "Continuar para Ampliação de Período →", class = "btn-primary px-4 fw-semibold"))
  )
}

render_etapa_2_ui <- function(input, janela_ui) {
  card(
    class = "border-0 shadow-sm rounded-4 p-2",
    card_header(class = "bg-white border-0 pt-3", h5("Etapa 2 de 4 — Janela Temporal e Critérios de Equidade", class = "fw-bold mb-0")),
    card_body(
      p("A avaliação considera até 4 artigos publicados nos últimos 4 anos. Caso tenha direito à ampliação por licença ou PcD, informe abaixo.", class = "text-muted small"),
      div(class = "p-3 bg-light rounded-3 border mb-3",
          radioButtons("cand_solicita_y", strong("Você se enquadra em alguma condição de ampliação do período de avaliação?"),
                       choices = c("Não se aplica — Utilizar o período regular de 4 anos" = "nao",
                                   "Sim — Solicitar ampliação do período de avaliação (licenças ou PcD)" = "sim"),
                       selected = isolate(input$cand_solicita_y %||% "nao"))),
      conditionalPanel(
        condition = "input.cand_solicita_y == 'sim'",
        div(class = "card mb-3 border-primary-subtle",
            div(class = "card-body",
                checkboxInput("cand_parental", strong("1. Licenças relacionadas à parentalidade (Maternidade, Paternidade ou Adoção)"),
                              value = isolate(isTRUE(input$cand_parental))),
                p("Amplia em 50% o período de análise, totalizando até 6 anos.", class = "text-muted small ms-4 mb-2"),
                conditionalPanel("input.cand_parental == true",
                                 div(class = "ms-4 mt-2", textInput("cand_parental_detalhe", "Ano / Observação (opcional):",
                                                                    value = isolate(input$cand_parental_detalhe %||% "")))))),
        div(class = "card mb-3 border-primary-subtle",
            div(class = "card-body",
                checkboxInput("cand_pcd", strong("2. Docente com deficiência (PcD) ou cônjuge/dependentes com deficiência ou cuidados contínuos"),
                              value = isolate(isTRUE(input$cand_pcd))),
                p("Amplia em 50% o período de análise, totalizando até 6 anos.", class = "text-muted small ms-4 mb-2"),
                conditionalPanel("input.cand_pcd == true",
                                 div(class = "ms-4 mt-2", selectInput("cand_pcd_detalhe", "Enquadramento:",
                                                                      choices = c("Próprio(a) docente com deficiência (PcD)",
                                                                                  "Cônjuge com deficiência ou cuidados contínuos",
                                                                                  "Dependente com deficiência ou cuidados contínuos"),
                                                                      selected = isolate(input$cand_pcd_detalhe %||% "Próprio(a) docente com deficiência (PcD)")))))),
        div(class = "card mb-3 border-primary-subtle",
            div(class = "card-body",
                checkboxInput("cand_medica", strong("3. Licença médica durante o período avaliativo"),
                              value = isolate(isTRUE(input$cand_medica))),
                p("Amplia o período de análise por tempo equivalente à duração da licença.", class = "text-muted small ms-4 mb-2"),
                conditionalPanel("input.cand_medica == true",
                                 div(class = "ms-4 mt-2", style = "max-width: 280px;",
                                     numericInput("cand_meses_medica", "Duração da licença (meses):",
                                                  value = isolate(input$cand_meses_medica %||% 6), min = 1, max = 36)))))
      ),
      janela_ui
    ),
    card_footer(class = "bg-white border-0 d-flex justify-content-between pb-3",
                actionButton("btn_voltar_etapa1", "← Voltar", class = "btn-outline-secondary"),
                actionButton("btn_ir_etapa3", "Continuar para Extração do Lattes →", class = "btn-primary px-4 fw-semibold"))
  )
}

render_etapa_3_ui <- function(input, j, triagem_ui) {
  con <- dbConnect(RSQLite::SQLite(), DB_PATH)
  per <- dbGetQuery(con, "SELECT DISTINCT issn, titulo_periodico FROM periodicos_sjr ORDER BY titulo_periodico")
  dbDisconnect(con)
  choices_per <- c(setNames(per$issn, paste0(per$titulo_periodico, " (ISSN: ", per$issn, ")")),
                   "Outro periódico não indexado no SJR" = "0000-0000")
  
  card(
    class = "border-0 shadow-sm rounded-4 p-2",
    card_header(class = "bg-white border-0 pt-3 d-flex justify-content-between align-items-center",
                h5("Etapa 3 de 4 — Seleção de até 4 Artigos Publicados (Lattes)", class = "fw-bold mb-0"),
                span(class = "badge bg-primary", sprintf("Janela ativa: %d–%d (%d anos)", j$ano_inicio, j$ano_fim, j$janela_total))),
    card_body(
      p("A plataforma lê as produções do Lattes na janela de ",
        strong(paste0(j$janela_total, " anos (", j$ano_inicio, "–", j$ano_fim, ")")),
        ", filtra artigos publicados em periódicos com percentil SJR ≥ 0,25 e seleciona automaticamente os ",
        strong("até 4 melhores artigos"), " para compor a nota.", class = "text-muted small"),
      div(class = "p-3 bg-primary-subtle rounded-3 border border-primary-subtle mb-3",
          div(class = "row g-2 align-items-end",
              div(class = "col-md-8", textInput("lattes_url_extracao", "Link do Currículo Lattes Conectado:", value = isolate(input$cand_lattes %||% ""))),
              div(class = "col-md-4", actionButton("btn_puxar_lattes", "Puxar Publicações do Lattes",
                                                   class = "btn-primary w-100 fw-semibold", icon = icon("cloud-download-alt"))))),
      div(class = "p-3 bg-light rounded-3 border mb-3",
          div(class = "row g-3 align-items-center",
              div(class = "col-md-7",
                  fileInput("arquivo_lattes_upload", "Envie o XML exportado do Currículo Lattes:",
                            accept = c(".xml", "text/xml", "application/xml"),
                            buttonLabel = "Selecionar Arquivo...", placeholder = "Nenhum arquivo selecionado")),
              div(class = "col-md-5 small text-muted",
                  bs_icon("file-earmark-code", class = "me-1 text-primary"),
                  "Selecione o XML exportado pelo titular do currículo ou obtido por meio institucional autorizado. O link informado na etapa anterior identifica o currículo, mas não substitui o arquivo XML.")),
          tags$details(class = "mt-1",
                       tags$summary(class = "small text-primary fw-semibold", style = "cursor:pointer;", "+ Adicionar artigo manualmente"),
                       div(class = "pt-3",
                           layout_columns(col_widths = c(5, 5, 2),
                                          textInput("art_titulo_in", "Título do Artigo", placeholder = "Ex: Spatial Models in Epidemiology"),
                                          selectInput("art_issn_in", "Periódico (Base SJR)", choices = choices_per),
                                          numericInput("art_ano_in", "Ano", value = 2025, min = 2015, max = 2026)),
                           actionButton("btn_add_artigo_cand", "Incluir Artigo Manual", class = "btn-sm btn-outline-primary", icon = icon("plus"))))),
      triagem_ui
    ),
    card_footer(class = "bg-white border-0 d-flex justify-content-between pb-3",
                actionButton("btn_voltar_etapa2", "← Voltar", class = "btn-outline-secondary"),
                actionButton("btn_ir_etapa4", "Revisar Candidatura →", class = "btn-primary px-4 fw-semibold"))
  )
}

render_etapa_4_ui <- function(input, j, df) {
  aplicar_y <- identical(input$cand_solicita_y, "sim"); desc_y <- c()
  if (aplicar_y && isTRUE(input$cand_parental)) desc_y <- c(desc_y, "Licença Parentalidade (+50%)")
  if (aplicar_y && isTRUE(input$cand_pcd)) desc_y <- c(desc_y, paste0("PcD/Cuidados: ", input$cand_pcd_detalhe))
  if (aplicar_y && isTRUE(input$cand_medica)) desc_y <- c(desc_y, paste0("Licença Médica (", input$cand_meses_medica, " meses)"))
  if (length(desc_y) == 0) desc_y <- "Período regular de 4 anos (sem ampliação)"
  
  card(
    class = "border-0 shadow-sm rounded-4 p-2",
    card_header(class = "bg-white border-0 pt-3", h5("Etapa 4 de 4 — Revisão Final e Confirmação de Envio", class = "fw-bold mb-0")),
    card_body(
      div(class = "row g-3 mb-3",
          div(class = "col-md-6", div(class = "p-3 bg-light rounded-3 h-100",
                                      h6("Dados do Candidato", class = "fw-bold text-primary"),
                                      p(class = "mb-1 small", strong("Nome: "), input$cand_nome),
                                      p(class = "mb-1 small", strong("E-mail: "), input$cand_email),
                                      p(class = "mb-0 small", strong("Lattes: "), input$cand_lattes))),
          div(class = "col-md-6", div(class = "p-3 bg-light rounded-3 h-100",
                                      h6("Período de Avaliação & Critérios de Equidade", class = "fw-bold text-primary"),
                                      p(class = "mb-1 small", strong("Condição: "), paste(desc_y, collapse = "; ")),
                                      p(class = "mb-0 small", strong("Janela Avaliada: "), sprintf("%d a %d (%d anos)", j$ano_inicio, j$ano_fim, j$janela_total))))),
      h6(sprintf("Relação dos Artigos Selecionados para Envio (%d de até 4):", nrow(df)), class = "fw-bold mt-3"),
      tags$ul(class = "list-group mb-3", lapply(seq_len(nrow(df)), function(i) {
        tags$li(class = "list-group-item d-flex justify-content-between align-items-center small",
                div(strong(df$titulo[i]), br(), tags$span(class = "text-muted", paste0(df$periodico[i], " • ISSN: ", df$issn[i]))),
                span(class = "badge bg-primary rounded-pill", df$ano[i]))
      })),
      checkboxInput("cand_termo", "Declaro que as informações prestadas e o Currículo Lattes informado são verídicos.", value = FALSE)
    ),
    card_footer(class = "bg-white border-0 d-flex justify-content-between pb-3",
                actionButton("btn_voltar_etapa3", "← Voltar", class = "btn-outline-secondary"),
                actionButton("btn_submeter_candidatura", "Confirmar e Enviar Candidatura", class = "btn-success px-4 fw-bold", icon = icon("paper-plane")))
  )
}

# ------------------------------------------------------------------------------
# 4. INTERFACE PRINCIPAL (3 ABAS)
# ------------------------------------------------------------------------------
tema_ppge <- bs_theme(
  version = 5, bootswatch = "zephyr",
  primary = "#1E40AF", success = "#15803D", danger = "#B91C1C",
  base_font = font_google("Inter"), heading_font = font_google("Plus Jakarta Sans")
)

ui <- page_navbar(
  id = "nav_principal",
  title = span(bs_icon("mortarboard-fill", class = "me-2"), "PPGE • Credenciamento Docente"),
  theme = tema_ppge, bg = "#0F172A", inverse = TRUE,
  
  nav_panel(
    title = "Nova Candidatura", value = "aba_candidato", icon = icon("user-graduate"),
    div(
      class = "container py-3", style = "max-width: 960px;",
      div(class = "alert alert-light border shadow-sm rounded-4 d-flex flex-wrap align-items-center justify-content-between gap-2 mb-4",
          div(bs_icon("play-circle-fill", class = "text-primary me-2"),
              strong("Modo Demonstração: "),
              span("Preencha um perfil de teste com Lattes completo:", class = "text-muted small")),
          div(class = "d-flex gap-2",
              actionButton("btn_demo_parental", "Demo 1: Parentalidade (6 anos)", class = "btn-sm btn-outline-primary fw-semibold"),
              actionButton("btn_demo_padrao", "Demo 2: Regular (4 anos)", class = "btn-sm btn-outline-secondary fw-semibold"))),
      div(class = "mb-4 text-center",
          h3("Solicitação de Credenciamento Docente — PPGE", class = "fw-bold mb-1"),
          p("Preencha sua candidatura em 4 etapas. O sistema seleciona até 4 artigos publicados no Lattes e calcula a pontuação SJR.", class = "text-muted")),
      uiOutput("stepper_ui"),
      uiOutput("wizard_conteudo_ui")
    )
  ),
  
  nav_panel(
    title = "Acompanhar Candidatura", value = "aba_acompanhar", icon = icon("clipboard-check"),
    div(class = "container py-3", style = "max-width: 1020px;",
        uiOutput("acompanhar_candidato_ui"))
  ),
  
  nav_panel(
    title = "Área Docente & Comissão", value = "aba_docente", icon = icon("lock"),
    uiOutput("area_docente_container")
  )
)

# ------------------------------------------------------------------------------
# 5. MODULO SERVIDOR: SUBMISSAO DE CANDIDATURA
# ------------------------------------------------------------------------------
server_candidato <- function(input, output, session, gatilho_db, protocolo_consulta) {
  etapa_wizard <- reactiveVal(1)
  submissao_concluida <- reactiveVal(NULL)
  itens_lattes_extraidos <- reactiveVal(data.frame())
  artigos_candidato <- reactiveVal(data.frame(
    titulo = character(), issn = character(), periodico = character(), ano = integer(), stringsAsFactors = FALSE
  ))
  
  observeEvent(input$btn_demo_parental, {
    submissao_concluida(NULL); itens_lattes_extraidos(data.frame()); artigos_candidato(artigos_candidato()[0, ]); etapa_wizard(1)
    updateTextInput(session, "cand_nome", value = "Dra. Juliana Vasconcelos")
    updateNumericInput(session, "cand_ano_sol", value = 2026)
    updateTextInput(session, "cand_email", value = "juliana.vasconcelos@estatistica.br")
    updateTextInput(session, "cand_lattes", value = "http://lattes.cnpq.br/8899776655443322")
    updateRadioButtons(session, "cand_solicita_y", selected = "sim")
    updateCheckboxInput(session, "cand_parental", value = TRUE)
    updateTextInput(session, "cand_parental_detalhe", value = "Licença Maternidade (2022)")
    updateCheckboxInput(session, "cand_pcd", value = FALSE); updateCheckboxInput(session, "cand_medica", value = FALSE)
    showNotification("Demo 1 carregada! Avance pelas etapas e clique em 'Puxar Publicações do Lattes'.", type = "message")
  })
  
  observeEvent(input$btn_demo_padrao, {
    submissao_concluida(NULL); itens_lattes_extraidos(data.frame()); artigos_candidato(artigos_candidato()[0, ]); etapa_wizard(1)
    updateTextInput(session, "cand_nome", value = "Dr. Lucas Ferreira Almeida")
    updateNumericInput(session, "cand_ano_sol", value = 2026)
    updateTextInput(session, "cand_email", value = "lucas.almeida@dados.br")
    updateTextInput(session, "cand_lattes", value = "http://lattes.cnpq.br/1122334455667788")
    updateRadioButtons(session, "cand_solicita_y", selected = "nao")
    updateCheckboxInput(session, "cand_parental", value = FALSE); updateCheckboxInput(session, "cand_pcd", value = FALSE); updateCheckboxInput(session, "cand_medica", value = FALSE)
    showNotification("Demo 2 carregada! Avance até a Etapa 3 para puxar as produções dos últimos 4 anos.", type = "message")
  })
  
  janela_cand_reativa <- reactive({
    aplicar_y <- identical(input$cand_solicita_y, "sim")
    calcular_janela_avaliacao(input$cand_ano_sol %||% 2026, aplicar_y && isTRUE(input$cand_parental),
                              aplicar_y && isTRUE(input$cand_pcd),
                              if (aplicar_y && isTRUE(input$cand_medica)) (input$cand_meses_medica %||% 0) else 0)
  })
  
  output$stepper_ui <- renderUI({
    if (!is.null(submissao_concluida())) return(NULL)
    passo <- etapa_wizard()
    etapas <- c("1. Identificação & Lattes", "2. Ampliação de Período", "3. Seleção de Artigos (Até 4)", "4. Revisão & Envio")
    div(class = "card border-0 shadow-sm mb-4 rounded-4",
        div(class = "card-body p-3",
            div(class = "d-flex justify-content-between mb-2", lapply(1:4, function(i) {
              cls <- if (i == passo) "fw-bold text-primary" else if (i < passo) "fw-semibold text-success" else "text-muted"
              span(class = paste("small", cls), if (i < passo) bs_icon("check-circle-fill", class = "me-1") else NULL, etapas[i])
            })),
            div(class = "progress", style = "height: 8px;", div(class = "progress-bar bg-primary", style = paste0("width: ", passo * 25, "%;")))))
  })
  
  output$feedback_janela_candidato <- renderUI({
    j <- janela_cand_reativa()
    div(class = "alert alert-primary border-0 d-flex align-items-center justify-content-between mt-3 mb-0",
        div(strong("Janela de Avaliação Resultante: "), sprintf("%d a %d (%d anos)", j$ano_inicio, j$ano_fim, j$janela_total)),
        span(class = "badge bg-primary", "Limite: até 4 artigos publicados"))
  })
  
  output$resultado_triagem_lattes_ui <- renderUI({
    tri <- itens_lattes_extraidos(); elig <- artigos_candidato()
    if (nrow(tri) == 0 && nrow(elig) == 0) {
      return(div(class = "text-center text-muted py-4 border rounded-3", "Selecione o XML do Currículo Lattes e clique em 'Puxar Publicações do Lattes' para iniciar a importação."))
    }
    tagList(
      if (nrow(tri) > 0) tagList(
        h6("Triagem Automática das Produções Encontradas no Lattes:", class = "fw-bold mt-2 mb-2"),
        tags$ul(class = "list-group mb-3", lapply(seq_len(nrow(tri)), function(i) {
          ok <- isTRUE(tri$elegivel[i])
          tags$li(class = paste("list-group-item d-flex justify-content-between align-items-center",
                                if (ok) "list-group-item-success" else "list-group-item-light text-muted"),
                  div(strong(tri$titulo[i]), br(), tags$small(paste0(tri$tipo_producao[i], " • ", tri$veiculo[i], " (", tri$ano[i], ")"))),
                  span(class = paste("badge", if (ok) "bg-success" else "bg-secondary"), tri$triagem_lattes[i]))
        }))
      ),
      div(class = "alert alert-info border-0 py-2 mb-0 d-flex justify-content-between align-items-center",
          strong(sprintf("Artigos selecionados para envio: %d (máximo de 4)", nrow(elig))),
          tags$small("Corte mínimo de credenciamento: 1,25 pts"))
    )
  })
  
  output$wizard_conteudo_ui <- renderUI({
    recibo <- submissao_concluida()
    if (!is.null(recibo)) {
      arts <- recibo$artigos
      return(card(class = "border-0 shadow-lg rounded-4 p-4", card_body(
        div(class = "text-center",
            bs_icon("patch-check-fill", size = "4rem", class = "text-success mb-2"),
            h3("Candidatura Registrada com Sucesso!", class = "fw-bold text-success"),
            p("Sua solicitação e os artigos abaixo foram gravados na base da Comissão PPGE.", class = "text-muted"),
            div(class = "alert alert-light border d-inline-block px-4 py-3 my-2",
                span("Protocolo de Acompanhamento: ", class = "text-muted"), strong(recibo$protocolo, class = "fs-5 text-primary")),
            p(class = "small text-muted mb-3", sprintf("Janela avaliada: %d–%d (%d anos) | Pontuação calculada (Top 4): %.2f pts",
                                                       recibo$ano_inicio, recibo$ano_fim, recibo$janela_total, recibo$pontuacao))),
        hr(),
        h6(sprintf("Artigos Enviados nesta Candidatura (%d):", nrow(arts)), class = "fw-bold mb-2"),
        tags$ul(class = "list-group mb-4 text-start", lapply(seq_len(nrow(arts)), function(i) {
          tags$li(class = "list-group-item d-flex justify-content-between align-items-center small",
                  div(strong(arts$titulo[i]), br(), tags$span(class = "text-muted", paste0(arts$periodico[i], " • ISSN: ", arts$issn[i]))),
                  span(class = "badge bg-secondary rounded-pill", arts$ano[i]))
        })),
        div(class = "d-flex justify-content-center gap-3",
            actionButton("btn_ir_acompanhar_recibo", "Acompanhar Progresso e Ver Minhas Notas →", class = "btn-primary px-4 fw-semibold", icon = icon("clipboard-check")),
            actionButton("btn_nova_candidatura", "Iniciar Nova Submissão", class = "btn-outline-secondary"))
      )))
    }
    passo <- etapa_wizard()
    if (passo == 1) return(render_etapa_1_ui(input))
    if (passo == 2) return(render_etapa_2_ui(input, uiOutput("feedback_janela_candidato")))
    if (passo == 3) return(render_etapa_3_ui(input, janela_cand_reativa(), uiOutput("resultado_triagem_lattes_ui")))
    render_etapa_4_ui(input, janela_cand_reativa(), artigos_candidato())
  })
  
  observeEvent(input$btn_ir_etapa2, {
    if (trimws(input$cand_nome %||% "") == "" || trimws(input$cand_lattes %||% "") == "") {
      showNotification("Preencha seu Nome Completo e o Link do Currículo Lattes.", type = "warning")
    } else etapa_wizard(2)
  })
  observeEvent(input$btn_voltar_etapa1, { etapa_wizard(1) })
  observeEvent(input$btn_ir_etapa3, { etapa_wizard(3) })
  observeEvent(input$btn_voltar_etapa2, { etapa_wizard(2) })
  observeEvent(input$btn_ir_etapa4, {
    if (nrow(artigos_candidato()) == 0) showNotification("Clique em 'Puxar Publicações do Lattes' ou adicione 1 artigo.", type = "warning")
    else etapa_wizard(4)
  })
  observeEvent(input$btn_voltar_etapa3, { etapa_wizard(3) })
  
  observeEvent(input$btn_puxar_lattes, {
    url_in <- trimws(input$lattes_url_extracao %||% input$cand_lattes %||% "")
    if (url_in == "") {
      showNotification("Informe o link do Currículo Lattes na Etapa 1.", type = "warning")
      return()
    }
    if (!grepl("^https?://(www\\.)?lattes\\.cnpq\\.br/", url_in, ignore.case = TRUE)) {
      showNotification("Informe um link válido do domínio lattes.cnpq.br.", type = "warning")
      return()
    }
    if (is.null(input$arquivo_lattes_upload)) {
      showNotification("Selecione o arquivo XML exportado do Currículo Lattes.", type = "warning")
      return()
    }
    if (!grepl("\\.xml$", input$arquivo_lattes_upload$name, ignore.case = TRUE)) {
      showNotification("O arquivo enviado precisa estar no formato XML.", type = "error")
      return()
    }

    updateTextInput(session, "cand_lattes", value = url_in)
    j <- janela_cand_reativa()
    tryCatch({
      triagem <- extrair_producoes_lattes(
        input$arquivo_lattes_upload$datapath,
        input$cand_nome,
        j$ano_inicio,
        j$ano_fim
      )
      itens_lattes_extraidos(triagem)
      elegiveis <- triagem %>%
        filter(elegivel) %>%
        slice_head(n = 4) %>%
        transmute(titulo = titulo, issn = issn, periodico = veiculo,
                  ano = as.integer(ano))
      artigos_candidato(elegiveis)
      showNotification(
        sprintf("Currículo processado! %d artigos completos analisados; %d artigo(s) elegível(is) selecionado(s) (Top 4).",
                nrow(triagem), nrow(elegiveis)),
        type = "message"
      )
    }, error = function(e) {
      itens_lattes_extraidos(data.frame())
      artigos_candidato(artigos_candidato()[0, ])
      showNotification(paste("Não foi possível processar o XML:", conditionMessage(e)),
                       type = "error", duration = NULL)
    })
  })

  observeEvent(input$btn_add_artigo_cand, {
    if (nrow(artigos_candidato()) >= 4) {
      showNotification("Você já selecionou o máximo de 4 artigos publicados.", type = "warning")
      return()
    }
    titulo <- trimws(input$art_titulo_in %||% "")
    if (titulo == "") { showNotification("Informe o título do artigo.", type = "warning"); return() }
    con <- dbConnect(RSQLite::SQLite(), DB_PATH)
    per_row <- dbGetQuery(con, "SELECT DISTINCT titulo_periodico FROM periodicos_sjr WHERE issn = ?", params = list(input$art_issn_in))
    dbDisconnect(con)
    nome_per <- if (nrow(per_row) > 0) per_row$titulo_periodico[1] else "Periódico Não Indexado (SJR)"
    artigos_candidato(bind_rows(artigos_candidato(), data.frame(
      titulo = titulo, issn = input$art_issn_in, periodico = nome_per, ano = as.integer(input$art_ano_in), stringsAsFactors = FALSE)))
    updateTextInput(session, "art_titulo_in", value = "")
  })
  
  observeEvent(input$btn_submeter_candidatura, {
    if (!isTRUE(input$cand_termo)) { showNotification("Marque a declaração de veracidade.", type = "warning"); return() }
    aplicar_y <- identical(input$cand_solicita_y, "sim")
    par_val <- if (aplicar_y && isTRUE(input$cand_parental)) 1 else 0
    pcd_val <- if (aplicar_y && isTRUE(input$cand_pcd)) 1 else 0
    med_val <- if (aplicar_y && isTRUE(input$cand_medica)) as.integer(input$cand_meses_medica %||% 0) else 0
    
    con <- dbConnect(RSQLite::SQLite(), DB_PATH)
    prox_id <- dbGetQuery(con, "SELECT COALESCE(MAX(id_participante), 0) + 1 AS prox FROM participantes")$prox
    proto <- sprintf("PPGE-CAND-%03d", prox_id + 100)
    dbExecute(con, "INSERT INTO participantes (protocolo, perfil, nome, email, link_lattes, ano_solicitacao,
      parentalidade, detalhe_parentalidade, pcd_cuidados, detalhe_pcd, meses_licenca_medica, data_submissao)
      VALUES (?, 'Candidato', ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
              params = list(proto, input$cand_nome, input$cand_email %||% "", input$cand_lattes, as.integer(input$cand_ano_sol %||% 2026),
                            par_val, if (par_val == 1) (input$cand_parental_detalhe %||% "Declarado") else "",
                            pcd_val, if (pcd_val == 1) (input$cand_pcd_detalhe %||% "Declarado") else "", med_val, as.character(Sys.Date())))
    id_ins <- dbGetQuery(con, "SELECT MAX(id_participante) AS id FROM participantes")$id
    df_art <- artigos_candidato() %>% slice_head(n = 4)
    for (i in seq_len(nrow(df_art))) {
      dbExecute(con, "INSERT INTO producoes (id_participante, titulo_artigo, issn, periodico_informado, ano_publicacao) VALUES (?, ?, ?, ?, ?)",
                params = list(id_ins, df_art$titulo[i], df_art$issn[i], df_art$periodico[i], df_art$ano[i]))
    }
    dbDisconnect(con)
    av <- avaliar_participante(id_ins); gatilho_db(gatilho_db() + 1)
    submissao_concluida(list(protocolo = proto, ano_inicio = av$janela$ano_inicio, ano_fim = av$janela$ano_fim,
                             janela_total = av$janela$janela_total, pontuacao = av$pontuacao_total, artigos = df_art))
  })
  
  observeEvent(input$btn_ir_acompanhar_recibo, {
    rec <- submissao_concluida()
    if (!is.null(rec)) {
      protocolo_consulta(rec$protocolo)
      updateNavbarPage(session, "nav_principal", selected = "aba_acompanhar")
    }
  })
  
  observeEvent(input$btn_nova_candidatura, {
    submissao_concluida(NULL); itens_lattes_extraidos(data.frame()); artigos_candidato(artigos_candidato()[0, ]); etapa_wizard(1)
  })
}

# ------------------------------------------------------------------------------
# 6. MODULO SERVIDOR: ABA ACOMPANHAR CANDIDATURA (PROGRESSO E NOTAS DO CANDIDATO)
# ------------------------------------------------------------------------------
server_acompanhar_candidato <- function(input, output, session, gatilho_db, protocolo_consulta) {
  observeEvent(input$btn_buscar_candidatura, {
    chave <- trimws(input$cand_busca_chave %||% "")
    if (chave == "") {
      showNotification("Digite seu protocolo (ex: PPGE-CAND-101) ou e-mail cadastrado.", type = "warning")
      return()
    }
    protocolo_consulta(chave)
  })
  
  observeEvent(input$btn_atalho_cand101, {
    updateTextInput(session, "cand_busca_chave", value = "PPGE-CAND-101")
    protocolo_consulta("PPGE-CAND-101")
  })
  
  observeEvent(input$btn_atalho_cand102, {
    updateTextInput(session, "cand_busca_chave", value = "PPGE-CAND-102")
    protocolo_consulta("PPGE-CAND-102")
  })
  
  observeEvent(input$btn_sair_acompanhar, {
    protocolo_consulta(NULL)
  })
  
  candidato_encontrado <- reactive({
    gatilho_db()
    chave <- trimws(protocolo_consulta() %||% "")
    if (chave == "") return(NULL)
    
    con <- dbConnect(RSQLite::SQLite(), DB_PATH)
    res <- dbGetQuery(con, "SELECT id_participante FROM participantes WHERE perfil = 'Candidato' AND (UPPER(protocolo) = UPPER(?) OR LOWER(email) = LOWER(?)) ORDER BY id_participante DESC LIMIT 1",
                      params = list(chave, chave))
    dbDisconnect(con)
    if (nrow(res) == 0) return("NAO_ENCONTRADO")
    avaliar_participante(res$id_participante[1])
  })
  
  output$acompanhar_candidato_ui <- renderUI({
    av <- candidato_encontrado()
    
    if (is.null(av) || identical(av, "NAO_ENCONTRADO")) {
      return(div(class = "d-flex flex-column align-items-center justify-content-center py-4",
                 card(width = "540px", class = "border-0 shadow-lg rounded-4 p-3", card_body(
                   div(class = "text-center mb-3",
                       bs_icon("person-badge-fill", size = "3rem", class = "text-primary mb-2"),
                       h4("Portal do Candidato — Progresso & Notas", class = "fw-bold mb-1"),
                       p("Consulte o andamento da sua solicitação, os até 4 artigos avaliados e a sua pontuação final.", class = "text-muted small")),
                   if (identical(av, "NAO_ENCONTRADO")) {
                     div(class = "alert alert-danger py-2 small", "Nenhuma candidatura encontrada para o protocolo ou e-mail informado.")
                   },
                   textInput("cand_busca_chave", "Protocolo ou E-mail de Inscrição:",
                             value = isolate(protocolo_consulta() %||% ""),
                             placeholder = "Ex: PPGE-CAND-101 ou seu e-mail"),
                   actionButton("btn_buscar_candidatura", "Consultar Minha Candidatura", class = "btn-primary w-100 fw-semibold py-2 mt-1", icon = icon("search")),
                   hr(class = "my-3"),
                   div(class = "text-center",
                       p("Acesso rápido para demonstração:", class = "text-muted small mb-2"),
                       div(class = "d-flex justify-content-center gap-2 flex-wrap",
                           actionButton("btn_atalho_cand101", "PPGE-CAND-101 (Dr. Roberto)", class = "btn-sm btn-outline-secondary"),
                           actionButton("btn_atalho_cand102", "PPGE-CAND-102 (Dra. Fernanda)", class = "btn-sm btn-outline-primary")))
                 ))))
    }
    
    p <- av$participante
    tab <- av$tabela
    n_comp <- sum(tab$selecionado_top4)
    
    tagList(
      div(class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-3",
          div(h4(paste0("Acompanhamento de Candidatura — ", p$nome), class = "fw-bold mb-0"),
              p(class = "text-muted small mb-0", paste0("Protocolo: ", p$protocolo, " • Submetido em: ", p$data_submissao))),
          actionButton("btn_sair_acompanhar", "Consultar Outro Protocolo", class = "btn-outline-secondary btn-sm", icon = icon("exchange-alt"))),
      
      card(class = "border-0 shadow-sm rounded-4 mb-4",
           card_header(class = "bg-white fw-bold", "Etapas do Processamento e Avaliação"),
           card_body(
             div(class = "row text-center g-3",
                 div(class = "col-md-3",
                     div(class = "p-2 rounded-3 bg-success-subtle text-success fw-semibold small",
                         bs_icon("check-circle-fill", class = "me-1"), "1. Inscrição Recebida")),
                 div(class = "col-md-3",
                     div(class = "p-2 rounded-3 bg-success-subtle text-success fw-semibold small",
                         bs_icon("check-circle-fill", class = "me-1"), "2. Lattes & Janela Validados")),
                 div(class = "col-md-3",
                     div(class = "p-2 rounded-3 bg-success-subtle text-success fw-semibold small",
                         bs_icon("check-circle-fill", class = "me-1"), "3. Cruzamento SJR Concluído")),
                 div(class = "col-md-3",
                     div(class = paste("p-2 rounded-3 fw-semibold small",
                                       if (av$aprovado) "bg-success text-white" else "bg-danger text-white"),
                         bs_icon(if (av$aprovado) "award-fill" else "exclamation-triangle-fill", class = "me-1"),
                         if (av$aprovado) "4. Apto ao Credenciamento" else "4. Nota Abaixo do Mínimo")))
           )),
      
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        value_box(title = "Janela Avaliada", value = sprintf("%d–%d", av$janela$ano_inicio, av$janela$ano_fim),
                  p(descrever_enquadramento(p), class = "small mb-0"), showcase = bs_icon("calendar-range"), theme = "primary"),
        value_box(title = "Artigos Computados", value = sprintf("%d de 4", n_comp),
                  p(sprintf("%d artigo(s) enviado(s)", nrow(tab)), class = "small mb-0"), showcase = bs_icon("journal-check"), theme = "info"),
        value_box(title = "Pontuação Final", value = sprintf("%.2f pts", av$pontuacao_total),
                  p("Nota mínima: 1,25 pts", class = "small mb-0"), showcase = bs_icon("calculator-fill"),
                  theme = if (av$aprovado) "success" else "warning"),
        value_box(title = "Resultado", value = if (av$aprovado) "APROVADO" else "REPROVADO",
                  p(if (av$aprovado) "Critério atingido" else "Faltaram pontos", class = "small mb-0"),
                  showcase = bs_icon(if (av$aprovado) "patch-check-fill" else "x-circle-fill"),
                  theme = if (av$aprovado) "success" else "danger")
      ),
      
      card(class = "border-0 shadow-sm rounded-4 mt-4",
           card_header(class = "bg-white d-flex justify-content-between align-items-center",
                       span(class = "fw-bold", "Detalhamento dos Artigos Enviados e Notas Individuais (SJR)"),
                       tags$small(class = "text-muted", "Considera o maior percentil do periódico no ano da publicação (mín. 0,25)")),
           card_body(
             if (nrow(tab) > 0) {
               renderTable(
                 tab %>% transmute(
                   Ano = ano_publicacao,
                   `Artigo Enviado` = titulo_artigo,
                   Periódico = periodico_informado,
                   `Melhor Área / Quartil SJR` = melhor_area,
                   `Percentil (pᵢ)` = sprintf("%.2f", maior_percentil),
                   `Nota Computada` = sprintf("%.2f", pontuacao_valida),
                   Situação = status_artigo
                 ),
                 striped = TRUE, hover = TRUE, width = "100%"
               )
             } else {
               p("Nenhum artigo encontrado nesta submissão.", class = "text-muted")
             }
           ))
    )
  })
}

# ------------------------------------------------------------------------------
# 7. MODULO SERVIDOR: AREA DOCENTE & COMISSAO
#    - Aba 1: Candidatos Inscritos (Comissao)
#    - Aba 2: Onde Publicar? (Planejador de Submissao Docente — sem soma de notas)
# ------------------------------------------------------------------------------
server_docente <- function(input, output, session, gatilho_db) {
  autenticado_docente <- reactiveVal(FALSE)
  gatilho_planos <- reactiveVal(0)
  
  observeEvent(input$btn_login_docente, {
    if (identical(input$senha_docente_in, SENHA_DOCENTE)) {
      autenticado_docente(TRUE)
    } else {
      showNotification("Senha institucional inválida. Use: ppge2026", type = "error")
    }
  })
  
  observeEvent(input$btn_logout_docente, {
    autenticado_docente(FALSE)
  })
  
  todas_areas_sjr <- reactive({
    con <- dbConnect(RSQLite::SQLite(), DB_PATH)
    areas <- dbGetQuery(con, "SELECT DISTINCT area_tematica FROM periodicos_sjr ORDER BY area_tematica")$area_tematica
    dbDisconnect(con)
    areas
  })
  
  output$area_docente_container <- renderUI({
    if (!autenticado_docente()) {
      return(div(class = "container d-flex align-items-center justify-content-center", style = "min-height: 75vh;",
                 card(width = "440px", class = "border-0 shadow-lg rounded-4 p-3", card_body(
                   div(class = "text-center mb-3", bs_icon("shield-lock-fill", size = "3rem", class = "text-primary mb-2"),
                       h4("Acesso Restrito — Docentes & Comissão", class = "fw-bold mb-1"),
                       p("Área institucional para avaliação de candidatos e planejamento estratégico de publicação (SJR).", class = "text-muted small")),
                   passwordInput("senha_docente_in", "Senha Institucional PPGE:", placeholder = "Digite a senha geral..."),
                   actionButton("btn_login_docente", "Acessar Área Docente", class = "btn-primary w-100 fw-semibold py-2 mt-2", icon = icon("unlock")),
                   div(class = "text-center mt-3", tags$small(class = "text-muted", "Senha de demonstração: ", tags$code("ppge2026")))
                 ))))
    }
    
    areas_disp <- todas_areas_sjr()
    
    div(class = "container-fluid py-3 px-4",
        div(class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-3",
            div(h4("Área Docente & Comissão de Credenciamento PPGE", class = "fw-bold mb-0"),
                p("Avaliação dos candidatos inscritos e consultor estratégico de revistas e áreas temáticas SJR.", class = "text-muted small mb-0")),
            actionButton("btn_logout_docente", "Encerrar Sessão", class = "btn-outline-danger btn-sm", icon = icon("sign-out-alt"))),
        
        navset_card_tab(
          selected = "aba_onde_publicar",
          
          nav_panel(
            title = "Onde Publicar? (Planejador Docente)", value = "aba_onde_publicar", icon = icon("compass"),
            div(class = "mt-3",
                layout_columns(
                  col_widths = c(4, 8),
                  
                  # Painel Esquerdo: Entrada do Artigo e Escolha das Possiveis Areas
                  card(
                    class = "border-0 shadow-sm rounded-4 bg-light",
                    card_header(class = "bg-white fw-bold d-flex align-items-center justify-content-between",
                                span(bs_icon("journal-text", class = "me-2 text-primary"), "1. Dados do Seu Artigo & Áreas"),
                                span(class = "badge bg-primary-subtle text-primary", "Análise Individual")),
                    card_body(
                      p("Informe o artigo que você pretende submeter e selecione todas as possíveis áreas temáticas em que ele se encaixa. O sistema compara as notas individuais SJR para apontar a revista e a área mais vantajosas.", class = "text-muted small"),
                      
                      textInput("prof_artigo_titulo", "Título do Artigo / Manuscrito *",
                                value = "Modelos Espaço-Temporais Bayesianos para Vigilância em Saúde",
                                placeholder = "Digite o título do artigo que deseja publicar..."),
                      
                      textInput("prof_artigo_keywords", "Foco / Palavras-chave (opcional)",
                                value = "Estatística Espacial, Epidemiologia, Inferência Bayesiana",
                                placeholder = "Ex: Séries Temporais, Software R, Machine Learning"),
                      
                      selectizeInput(
                        "prof_areas_escolhidas",
                        "Possíveis Áreas Temáticas para Publicação (SJR) *",
                        choices = areas_disp,
                        selected = intersect(c("Statistics and Probability", "Epidemiology", "Public Health, Environmental and Occupational Health", "Applied Mathematics"), areas_disp),
                        multiple = TRUE,
                        options = list(placeholder = "Escolha uma ou mais áreas temáticas...")
                      ),
                      
                      div(class = "d-flex flex-wrap gap-2 mb-3",
                          actionButton("btn_prof_todas_areas", "Todas as Áreas", class = "btn-xs btn-outline-secondary btn-sm"),
                          actionButton("btn_prof_limpar_areas", "Limpar Áreas", class = "btn-xs btn-outline-secondary btn-sm")),
                      
                      hr(class = "my-2"),
                      p("Exemplos rápidos para testar cenários:", class = "text-muted small mb-2 fw-semibold"),
                      div(class = "d-flex flex-column gap-1 mb-3",
                          actionButton("btn_ex_prof_saude", "Exemplo 1: Bioestatística & Saúde Pública", class = "btn-sm btn-outline-primary text-start"),
                          actionButton("btn_ex_prof_comp", "Exemplo 2: Estatística Computacional & Software", class = "btn-sm btn-outline-primary text-start"),
                          actionButton("btn_ex_prof_econ", "Exemplo 3: Econometria & Métodos Teóricos", class = "btn-sm btn-outline-primary text-start")),
                      
                      actionButton("btn_prof_salvar_artigo", "Salvar Artigo na Minha Lista de Planejamento",
                                   class = "btn-primary w-100 fw-semibold", icon = icon("bookmark"))
                    )
                  ),
                  
                  # Painel Direito: Recomendacao de Revista e Area Mais Vantajosa (Sem Soma)
                  div(
                    uiOutput("resultado_onde_publicar_ui")
                  )
                ),
                
                # Lista de artigos salvos pelo professor (comparacao individual por artigo, sem soma)
                uiOutput("lista_artigos_planejados_ui")
            )
          ),
          
          nav_panel(
            title = "Candidatos Inscritos (Comissão)", value = "aba_candidatos_comissao", icon = icon("users"),
            div(class = "mt-3", uiOutput("kpis_candidatos_docente_ui")),
            div(class = "my-2 text-end",
                tags$small(class = "text-muted", "Clique em um candidato abaixo para auditar Lattes, janela temporal e notas dos 4 artigos.")),
            DTOutput("tabela_candidatos_docente"),
            hr(class = "my-4"),
            uiOutput("auditoria_candidato_docente_ui")
          )
        ))
  })
  
  # Botoes auxiliares do planejador docente
  observeEvent(input$btn_prof_todas_areas, {
    updateSelectizeInput(session, "prof_areas_escolhidas", selected = todas_areas_sjr())
  })
  
  observeEvent(input$btn_prof_limpar_areas, {
    updateSelectizeInput(session, "prof_areas_escolhidas", selected = character(0))
  })
  
  observeEvent(input$btn_ex_prof_saude, {
    areas_disp <- todas_areas_sjr()
    updateTextInput(session, "prof_artigo_titulo", value = "Modelos Espaço-Temporais Bayesianos para Vigilância em Saúde")
    updateTextInput(session, "prof_artigo_keywords", value = "Estatística Espacial, Epidemiologia, Inferência Bayesiana")
    updateSelectizeInput(session, "prof_areas_escolhidas",
                         selected = intersect(c("Statistics and Probability", "Epidemiology", "Public Health, Environmental and Occupational Health", "Applied Mathematics"), areas_disp))
  })
  
  observeEvent(input$btn_ex_prof_comp, {
    areas_disp <- todas_areas_sjr()
    updateTextInput(session, "prof_artigo_titulo", value = "Algoritmos Variacionais Escaláveis e Pacote R para Modelos Mistos")
    updateTextInput(session, "prof_artigo_keywords", value = "Software Estatístico, Computação Científica, Aprendizado Estatístico")
    updateSelectizeInput(session, "prof_areas_escolhidas",
                         selected = intersect(c("Statistics and Probability", "Software", "Computer Science Applications", "Computational Mathematics"), areas_disp))
  })
  
  observeEvent(input$btn_ex_prof_econ, {
    areas_disp <- todas_areas_sjr()
    updateTextInput(session, "prof_artigo_titulo", value = "Inferência Não-Paramétrica em Séries Temporais Financeiras")
    updateTextInput(session, "prof_artigo_keywords", value = "Econometria, Volatilidade, Processos Estocásticos")
    updateSelectizeInput(session, "prof_areas_escolhidas",
                         selected = intersect(c("Econometrics and Finance", "Statistics and Probability", "Mathematics (miscellaneous)"), areas_disp))
  })
  
  analise_docente_reativa <- reactive({
    req(autenticado_docente())
    analisar_onde_publicar_docente(input$prof_areas_escolhidas)
  })
  
  observeEvent(input$btn_prof_salvar_artigo, {
    titulo <- trimws(input$prof_artigo_titulo %||% "")
    areas <- input$prof_areas_escolhidas
    if (titulo == "") {
      showNotification("Informe o título do artigo antes de salvar.", type = "warning")
      return()
    }
    if (length(areas) == 0) {
      showNotification("Selecione pelo menos uma área temática possível.", type = "warning")
      return()
    }
    res <- analise_docente_reativa()
    req(!is.null(res))
    
    top_rev <- res$top_revista
    top_ar <- res$top_area
    
    con <- dbConnect(RSQLite::SQLite(), DB_PATH)
    dbExecute(con, "INSERT INTO planejamento_docente (titulo_artigo, palavras_chave, areas_escolhidas, melhor_revista, melhor_area, nota_individual, quartil, data_registro)
                    VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
              params = list(
                titulo,
                trimws(input$prof_artigo_keywords %||% ""),
                paste(areas, collapse = "; "),
                sprintf("%s (ISSN: %s)", top_rev$titulo_periodico, top_rev$issn),
                top_ar$area_tematica,
                as.numeric(top_rev$nota_nas_areas_escolhidas),
                top_rev$quartil_nas_areas,
                as.character(Sys.Date())
              ))
    dbDisconnect(con)
    gatilho_planos(gatilho_planos() + 1)
    showNotification("Artigo salvo na sua lista individual de planejamento!", type = "message")
  })
  
  observeEvent(input$btn_limpar_planos, {
    con <- dbConnect(RSQLite::SQLite(), DB_PATH)
    dbExecute(con, "DELETE FROM planejamento_docente")
    dbDisconnect(con)
    gatilho_planos(gatilho_planos() + 1)
    showNotification("Lista de planejamento limpa.", type = "message")
  })
  
  output$resultado_onde_publicar_ui <- renderUI({
    areas <- input$prof_areas_escolhidas
    titulo_art <- trimws(input$prof_artigo_titulo %||% "")
    if (titulo_art == "") titulo_art <- "(Artigo sem título informado)"
    
    if (length(areas) == 0) {
      return(card(
        class = "border-0 shadow-sm rounded-4 p-4 text-center",
        card_body(
          bs_icon("signpost-split", size = "3rem", class = "text-primary mb-2"),
          h5("Selecione as possíveis áreas temáticas ao lado", class = "fw-bold"),
          p("Escolha uma ou mais áreas em que seu manuscrito pode ser submetido para descobrir qual revista e qual área oferecem a maior nota individual SJR.", class = "text-muted mb-0")
        )
      ))
    }
    
    res <- analise_docente_reativa()
    if (is.null(res)) {
      return(div(class = "alert alert-warning", "Nenhum periódico encontrado para as áreas selecionadas."))
    }
    
    top_rev <- res$top_revista
    top_ar <- res$top_area
    df_areas <- res$ranking_areas
    df_rev <- res$ranking_revistas
    
    tagList(
      # Cabecalho contextual do artigo analisado
      div(class = "alert alert-light border shadow-sm rounded-4 mb-3 d-flex flex-wrap justify-content-between align-items-center gap-2",
          div(
            span("Artigo em Análise: ", class = "text-muted small fw-semibold"),
            strong(titulo_art, class = "text-dark"),
            if (trimws(input$prof_artigo_keywords %||% "") != "") {
              div(tags$small(class = "text-muted", paste0("Foco: ", trimws(input$prof_artigo_keywords))))
            }
          ),
          span(class = "badge bg-secondary", sprintf("%d área(s) comparada(s)", length(areas)))),
      
      # Cards de Destaque: Melhor Revista e Melhor Area (Notas estritamente individuais)
      layout_columns(
        col_widths = c(6, 6),
        card(
          class = "border-0 shadow-sm rounded-4 border-start border-4 border-success h-100",
          card_body(
            div(class = "d-flex justify-content-between align-items-start mb-1",
                span(class = "text-uppercase small fw-bold text-success",
                     bs_icon("trophy-fill", class = "me-1"), "Revista Mais Vantajosa"),
                span(class = "badge bg-success fs-6", sprintf("Nota: %.2f (%s)", top_rev$nota_nas_areas_escolhidas, top_rev$quartil_nas_areas))),
            h5(top_rev$titulo_periodico, class = "fw-bold mb-1"),
            p(class = "small text-muted mb-2", paste0("ISSN: ", top_rev$issn, " • ", top_rev$vantagem_multiarea)),
            div(class = "small bg-success-subtle text-success-emphasis rounded-3 p-2",
                strong("Por que escolher: "),
                sprintf("Entre as áreas selecionadas, atinge %.2f pts em %s (corte mínimo PPGE: 0,25).",
                        top_rev$nota_nas_areas_escolhidas, top_rev$melhor_area_escolhida))
          )
        ),
        card(
          class = "border-0 shadow-sm rounded-4 border-start border-4 border-primary h-100",
          card_body(
            div(class = "d-flex justify-content-between align-items-start mb-1",
                span(class = "text-uppercase small fw-bold text-primary",
                     bs_icon("layers-fill", class = "me-1"), "Área Mais Vantajosa"),
                span(class = "badge bg-primary fs-6", sprintf("Teto: %.2f (%s)", top_ar$nota_maxima_area, top_ar$quartil_topo))),
            h5(top_ar$area_tematica, class = "fw-bold mb-1"),
            p(class = "small text-muted mb-2",
              sprintf("Melhor opção na área: %s • %d revista(s) elegível(is) (≥ 0,25)",
                      top_ar$melhor_revista_na_area, top_ar$qtd_elegiveis)),
            div(class = "small bg-primary-subtle text-primary-emphasis rounded-3 p-2",
                strong("Vantagem estratégica: "),
                "Dentre as áreas escolhidas para este artigo, esta é a área que oferece o maior percentil individual SJR.")
          )
        )
      ),
      
      # Tabela 1: Comparacao entre as Areas Escolhidas (Qual Area Vale Mais a Pena)
      card(
        class = "border-0 shadow-sm rounded-4 mt-3",
        card_header(class = "bg-white d-flex justify-content-between align-items-center",
                    span(class = "fw-bold", bs_icon("bar-chart-steps", class = "me-2 text-primary"),
                         "2. Comparativo entre as Áreas Escolhidas (Qual Área é Mais Vantajosa?)"),
                    tags$small(class = "text-muted", "Notas individuais por área (sem soma)")),
        card_body(
          renderTable(
            df_areas %>% transmute(
              Posição = rank_area,
              `Área Temática SJR` = area_tematica,
              `Revista Topo na Área` = melhor_revista_na_area,
              Quartil = quartil_topo,
              `Nota Máxima da Área (pᵢ)` = sprintf("%.2f", nota_maxima_area),
              `Revistas Elegíveis (≥ 0,25)` = sprintf("%d de %d", qtd_elegiveis, total_revistas),
              Avaliação = vantagem_area
            ),
            striped = TRUE, hover = TRUE, width = "100%"
          )
        )
      ),
      
      # Tabela 2: Ranking de Revistas nas Areas Escolhidas (Qual Revista Escolher)
      card(
        class = "border-0 shadow-sm rounded-4 mt-3",
        card_header(class = "bg-white d-flex justify-content-between align-items-center",
                    span(class = "fw-bold", bs_icon("journal-check", class = "me-2 text-success"),
                         "3. Ranking de Revistas nas Áreas Selecionadas (Qual Revista Publicar?)"),
                    tags$small(class = "text-muted", "Ordenado pela maior nota individual SJR nas áreas escolhidas")),
        card_body(
          DTOutput("tabela_ranking_revistas_docente")
        )
      )
    )
  })
  
  output$tabela_ranking_revistas_docente <- renderDT({
    res <- analise_docente_reativa()
    req(!is.null(res))
    df_rev <- res$ranking_revistas %>%
      transmute(
        Rank = posicao,
        Periódico = titulo_periodico,
        ISSN = issn,
        `Área Mais Vantajosa (Escolhida)` = melhor_area_escolhida,
        `Notas por Área Escolhida` = detalhe_areas_escolhidas,
        Quartil = quartil_nas_areas,
        `Nota Individual (pᵢ)` = round(nota_nas_areas_escolhidas, 2),
        `Indicação PPGE` = indicacao_ppge
      )
    
    datatable(
      df_rev,
      selection = "none",
      rownames = FALSE,
      options = list(pageLength = 10, dom = "ftip", ordering = FALSE)
    ) %>%
      formatStyle(
        "Indicação PPGE",
        backgroundColor = styleEqual(
          c("Mais Vantajosa (Q1 Top)", "Vantajosa (Elegível)", "Elegível (Acima do corte 0,25)", "Não Pontua (pᵢ < 0,25)"),
          c("#DCFCE7", "#DBEAFE", "#FEF9C3", "#FEE2E2")
        ),
        fontWeight = "bold"
      ) %>%
      formatStyle(
        "Nota Individual (pᵢ)",
        fontWeight = "bold",
        color = styleInterval(0.249, c("#B91C1C", "#15803D"))
      )
  })
  
  output$lista_artigos_planejados_ui <- renderUI({
    req(autenticado_docente())
    gatilho_planos()
    con <- dbConnect(RSQLite::SQLite(), DB_PATH)
    planos <- dbGetQuery(con, "SELECT * FROM planejamento_docente ORDER BY id_plano DESC")
    dbDisconnect(con)
    
    if (nrow(planos) == 0) return(NULL)
    
    card(
      class = "border-0 shadow-sm rounded-4 mt-4",
      card_header(class = "bg-white d-flex justify-content-between align-items-center",
                  span(class = "fw-bold", bs_icon("bookmarks-fill", class = "me-2 text-primary"),
                       "Meus Artigos em Planejamento (Comparação Individual — Sem Soma de Notas)"),
                  actionButton("btn_limpar_planos", "Limpar Lista", class = "btn-sm btn-outline-danger", icon = icon("trash"))),
      card_body(
        renderTable(
          planos %>% transmute(
            `Artigo Planejado` = titulo_artigo,
            `Áreas Consideradas` = areas_escolhidas,
            `Revista Mais Vantajosa` = melhor_revista,
            `Área Mais Vantajosa` = melhor_area,
            Quartil = quartil,
            `Nota Individual Esperada (pᵢ)` = sprintf("%.2f", nota_individual)
          ),
          striped = TRUE, hover = TRUE, width = "100%"
        )
      )
    )
  })
  
  # Aba 2 da Area Docente: Avaliacao dos Candidatos Inscritos (Comissao)
  candidatos_para_docente <- reactive({
    req(autenticado_docente())
    gatilho_db()
    listar_candidatos_resumo()
  })
  
  output$kpis_candidatos_docente_ui <- renderUI({
    df <- candidatos_para_docente(); req(nrow(df) > 0)
    layout_columns(col_widths = c(4, 4, 4),
                   value_box(title = "Candidatos Inscritos", value = nrow(df), showcase = bs_icon("person-plus-fill"), theme = "info"),
                   value_box(title = "Candidatos Aprovados (≥ 1,25)", value = sum(df$Status == "APROVADO"), showcase = bs_icon("check-circle-fill"), theme = "success"),
                   value_box(title = "Pontuação Média", value = sprintf("%.2f pts", mean(df$Pontuacao)), showcase = bs_icon("graph-up"), theme = "secondary"))
  })
  
  output$tabela_candidatos_docente <- renderDT({
    df <- candidatos_para_docente(); req(nrow(df) > 0)
    datatable(df %>% select(Protocolo, Nome, Janela, Enquadramento, Artigos_Computados, Pontuacao, Status),
              selection = list(mode = "single", selected = 1), rownames = FALSE, options = list(pageLength = 10, dom = "ftip")) %>%
      formatStyle("Status", backgroundColor = styleEqual(c("APROVADO", "REPROVADO"), c("#DCFCE7", "#FEE2E2")), fontWeight = "bold")
  })
  
  output$auditoria_candidato_docente_ui <- renderUI({
    df <- candidatos_para_docente(); sel <- input$tabela_candidatos_docente_rows_selected; req(nrow(df) > 0, length(sel) > 0)
    av <- avaliar_participante(df$id_participante[sel[1]]); p <- av$participante
    card(class = "border-0 shadow-sm rounded-4 bg-light",
         card_header(class = "bg-white d-flex justify-content-between align-items-center",
                     span(class = "fw-bold", paste0("Auditoria do Candidato: ", p$nome, " (", p$protocolo, ")")),
                     span(class = ifelse(av$aprovado, "badge bg-success fs-6", "badge bg-danger fs-6"),
                          sprintf("%s — %.2f pts", ifelse(av$aprovado, "APROVADO", "REPROVADO"), av$pontuacao_total))),
         card_body(
           div(class = "row mb-3 small",
               div(class = "col-md-4", strong("Enquadramento: "), descrever_enquadramento(p)),
               div(class = "col-md-4", strong("Janela Avaliada: "), sprintf("%d–%d (%d anos)", av$janela$ano_inicio, av$janela$ano_fim, av$janela$janela_total)),
               div(class = "col-md-4", strong("Currículo Lattes: "), tags$a(href = p$link_lattes, target = "_blank", p$link_lattes))),
           if (nrow(av$tabela) > 0) renderTable(av$tabela %>% transmute(
             Ano = ano_publicacao, Artigo = titulo_artigo, Periódico = periodico_informado,
             `Melhor Área/Quartil SJR` = melhor_area, `Percentil (pᵢ)` = sprintf("%.2f", maior_percentil),
             Nota = sprintf("%.2f", pontuacao_valida), Situação = status_artigo),
             striped = TRUE, hover = TRUE, width = "100%")
           else p("Nenhuma produção cadastrada.", class = "text-muted")))
  })
}

server <- function(input, output, session) {
  gatilho_db <- reactiveVal(0)
  protocolo_consulta <- reactiveVal(NULL)
  server_candidato(input, output, session, gatilho_db, protocolo_consulta)
  server_acompanhar_candidato(input, output, session, gatilho_db, protocolo_consulta)
  server_docente(input, output, session, gatilho_db)
}

shinyApp(ui, server)
