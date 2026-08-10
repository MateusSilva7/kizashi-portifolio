# ============================================================
# MIRAI OKR — modules/database.R  v3
# Tipologia de indicadores + consolidação anual 2026
# ============================================================
#
# TIPOLOGIA DE INDICADORES (regra de consolidação):
#
#  "acumulado"  — soma dos meses no ano (ex: Faturamento, Novos
#                 clientes, Retorno ao cliente acumulado)
#                 → valor_anual = SUM(valores mensais)
#                 → meta anual comparada ao acumulado
#
#  "media"      — média dos meses registrados (ex: NPS, e-NPS,
#                 PMR — refletem estado pontual, não acumulam)
#                 → valor_anual = AVG(valores mensais)
#                 → cada mês pode ser comparado à meta
#
#  "taxa"       — taxa/percentual de período (ex: Turnover,
#                 Renovação — calculada sobre um universo)
#                 → valor_anual = último valor ou média ponderada
#                 → comparado à meta pontual
#
#  "estoque"    — estado de estoque no momento (ex: Solução
#                 agêntica, Ofertas suportadas — contagem de
#                 ativos existentes)
#                 → valor_anual = MAX(valor mais recente)
#                 → meta é o patamar a atingir
#
# ============================================================

library(DBI)
library(RSQLite)

DB_PATH <- "data/portfolio_okr.sqlite"

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x
}

# KRs com polaridade "menor_melhor" (quanto menor, melhor)
KRS_MENOR_MELHOR <- c(4L, 8L)  # PMR médio, Turnover voluntário

is_menor_melhor <- function(id_kr) {
  as.integer(id_kr) %in% KRS_MENOR_MELHOR
}

calc_pct <- function(valor, meta, id_kr) {
  if (is.na(valor) || is.na(meta)) return(0)
  if (is_menor_melhor(id_kr)) {
    if (valor == 0) return(if (meta == 0) 100 else 999.9)
    round(meta / valor * 100, 1)
  } else {
    if (meta == 0) return(0)
    round(valor / meta * 100, 1)
  }
}

get_con <- function() {
  if (!dir.exists("data")) dir.create("data", recursive = TRUE)
  dbConnect(SQLite(), DB_PATH)
}

# ── Detecção de schema legado ───────────────────────────────
.schema_precisa_migrar <- function(con) {
  tabs <- dbListTables(con)
  if (!"dim_krs" %in% tabs) return(FALSE)
  cols_krs  <- dbListFields(con, "dim_krs")
  cols_fact <- if ("fact_indicadores" %in% tabs) dbListFields(con, "fact_indicadores") else c()
  !("tipo_consolidacao" %in% cols_krs) || !("competencia" %in% cols_fact)
}

.reset_db <- function(con) {
  message("[MIRAI OKR] Schema desatualizado — recriando banco v3...")
  for (t in dbListTables(con))
    dbExecute(con, paste0("DROP TABLE IF EXISTS [", t, "]"))
}

# ============================================================
# INICIALIZAÇÃO
# ============================================================
init_database <- function() {
  con <- get_con()
  on.exit(dbDisconnect(con), add = TRUE)
  
  if (.schema_precisa_migrar(con)) .reset_db(con)
  
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS dim_objetivos (
      id_objetivo INTEGER PRIMARY KEY AUTOINCREMENT,
      nome        TEXT NOT NULL,
      descricao   TEXT,
      letra       TEXT,
      cor         TEXT DEFAULT '#3271FE',
      categoria   TEXT DEFAULT 'Resultado'
    )")
  
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS dim_krs (
      id_kr              INTEGER PRIMARY KEY AUTOINCREMENT,
      id_objetivo        INTEGER NOT NULL,
      nome               TEXT NOT NULL,
      descricao          TEXT,
      meta               REAL NOT NULL,       -- meta anual do indicador
      unidade            TEXT DEFAULT '%',
      frequencia         TEXT DEFAULT 'Mensal',
      responsavel_padrao TEXT,
      tipo_consolidacao  TEXT DEFAULT 'media', -- acumulado | media | taxa | estoque
      FOREIGN KEY (id_objetivo) REFERENCES dim_objetivos(id_objetivo)
    )")
  
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS fact_indicadores (
      id_registro             INTEGER PRIMARY KEY AUTOINCREMENT,
      id_kr                   INTEGER NOT NULL,
      competencia             TEXT NOT NULL,   -- YYYY-MM
      valor_realizado         REAL NOT NULL,   -- valor bruto do mês
      meta                    REAL NOT NULL,   -- meta mensal de referência
      percentual_atingimento  REAL,            -- vs meta mensal
      status                  TEXT,            -- verde | amarelo | vermelho
      responsavel             TEXT,
      timestamp_preenchimento TEXT,
      UNIQUE(id_kr, competencia),
      FOREIGN KEY (id_kr) REFERENCES dim_krs(id_kr)
    )")
  
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS fact_qualitativo (
      id_registro             INTEGER PRIMARY KEY AUTOINCREMENT,
      id_kr                   INTEGER NOT NULL,
      competencia             TEXT NOT NULL,
      responsavel             TEXT,
      contexto_resultado      TEXT,
      acoes_andamento         TEXT,
      resultados_esperados    TEXT,
      confianca               INTEGER DEFAULT 3,
      timestamp_preenchimento TEXT,
      UNIQUE(id_kr, competencia),
      FOREIGN KEY (id_kr) REFERENCES dim_krs(id_kr)
    )")
  
  seed_dimensoes(con)

  # Migration: KR1 — corrigir unidade e meta para razão financeira
  dbExecute(con, "
    UPDATE dim_krs SET
      meta = 1.30,
      unidade = 'R$/R$',
      descricao = 'Retorno financeiro ao cliente: R$ gerado para cada R$ 1,00 investido em até 12 meses'
    WHERE id_kr = 1 AND unidade = '%' AND meta = 30")

  # Tabela de clientes em negociação (CRUD — substitui KR6_PIPELINE hardcoded)
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS dim_clientes_negociacao (
      id                          INTEGER PRIMARY KEY AUTOINCREMENT,
      nome_cliente                TEXT NOT NULL,
      kr_relacionado              INTEGER NOT NULL DEFAULT 6,
      status                      TEXT NOT NULL DEFAULT 'Em Negociação',
      valor_estimado              REAL,
      data_prevista_fechamento    TEXT,
      observacoes                 TEXT,
      timestamp_atualizacao       TEXT,
      FOREIGN KEY (kr_relacionado) REFERENCES dim_krs(id_kr)
    )")

  # Seed inicial — dados fictícios para demonstração de portfólio
  existing <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM dim_clientes_negociacao")$n
  if (existing == 0) {
    now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    for (nm in c("Nexus Consultoria", "Vórtice Digital", "Prisma Educação")) {
      dbExecute(con, sprintf("
        INSERT INTO dim_clientes_negociacao
          (nome_cliente, kr_relacionado, status, timestamp_atualizacao)
        VALUES ('%s', 6, 'Em Negociação', '%s')", nm, now))
    }
  }
}

# ============================================================
# SEED — dimensões estratégicas (sem dados históricos)
# ============================================================
seed_dimensoes <- function(con) {
  if (dbGetQuery(con, "SELECT COUNT(*) AS n FROM dim_objetivos")$n > 0)
    return(invisible(NULL))
  
  # Estrutura fictícia (demonstração de portfólio) — inspirada em um
  # framework genérico de balanced scorecard, sem relação com a
  # estratégia real de nenhuma empresa.
  objetivos <- data.frame(
    nome = c(
      "Elevar a satisfação e o valor entregue aos Clientes",
      "Crescer a receita recorrente com saúde Financeira",
      "Otimizar Processos e reduzir prazos operacionais",
      "Desenvolver e reter talentos (Gente)",
      "Investir em Inovação e novos produtos"
    ),
    descricao = c(
      "Propósito — Geração de valor percebido pela base de clientes",
      "Resultado — Crescimento financeiro sustentável",
      "Resultado — Eficiência operacional e comercial",
      "Fundações — Desenvolvimento e retenção de talentos",
      "Fundações — Construção de produtos e automações"
    ),
    letra     = c("C", "F", "P", "G", "I"),
    cor       = c("#3271FE", "#FF5460", "#663B8E", "#FF9E62", "#34C3D0"),
    categoria = c("Propósito", "Resultado", "Resultado", "Fundações", "Fundações"),
    stringsAsFactors = FALSE
  )
  dbAppendTable(con, "dim_objetivos", objetivos)

  # ── Tipologia:
  #  acumulado → soma no ano (receita, novos contratos)
  #  media     → média dos meses (satisfação, prazos, engajamento)
  #  taxa      → média do percentual por período (rotatividade)
  #  estoque   → valor mais recente / patamar (automações, novas ofertas)

  krs <- data.frame(
    id_objetivo = c(1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L, 5L, 5L),
    nome = c(
      "Índice de Satisfação do Cliente (CSAT)",
      "Retenção de Contas-Chave",
      "Receita Recorrente Anual",
      "Prazo Médio de Recebimento",
      "Novos Contratos Fechados",
      "Taxa de Renovação de Contratos",
      "Índice de Engajamento Interno",
      "Rotatividade Voluntária",
      "Automação de Processos-Chave",
      "Novas Ofertas Lançadas"
    ),
    descricao = c(
      "Percepção de satisfação medida em pesquisa periódica com a base ativa",
      "% de contas estratégicas mantidas ativas no período",
      "Receita recorrente acumulada no ano",
      "Prazo médio entre emissão e recebimento das faturas, em dias corridos",
      "Qtd. acumulada de novos contratos fechados no ano",
      "% de contratos renovados no vencimento",
      "Pesquisa interna de clima e engajamento do time",
      "Taxa de saída voluntária do time em relação ao quadro médio",
      "Número de processos críticos automatizados em operação",
      "Qtd. de novas ofertas sustentadas por tecnologia própria"
    ),
    meta = c(
      85,         # CSAT: manter >= 85 pontos
      95,         # Retenção contas-chave: 95%
      10000000,   # Receita recorrente: R$ 10M acumulado no ano
      40,         # Prazo médio de recebimento: <= 40 dias
      5,          # Novos contratos: 5 no ano (acumulado)
      100,        # Renovação: 100% (média por período)
      75,         # Engajamento interno: >= 75 pontos
      12,         # Rotatividade voluntária: <= 12% (taxa)
      2,          # Automação de processos: 2 unidades em operação
      3           # Novas ofertas: 3 unidades
    ),
    unidade = c(
      "pontos", "%", "R$", "dias",
      "contratos", "%", "pontos", "%",
      "unidades", "unidades"
    ),
    frequencia = c(
      "Trimestral", "Mensal", "Mensal", "Mensal",
      "Trimestral", "Semestral", "Semestral", "Semestral",
      "Anual", "Anual"
    ),
    responsavel_padrao = rep("", 10),  # campo não exibido na interface
    tipo_consolidacao = c(
      "media",      # CSAT: média dos meses
      "media",      # Retenção contas-chave: média do período
      "acumulado",  # Receita recorrente: soma no ano
      "media",      # Prazo médio de recebimento: média dos meses
      "acumulado",  # Novos contratos: contagem acumulada no ano
      "media",      # Renovação: média do percentual por período
      "media",      # Engajamento interno: média dos períodos
      "taxa",       # Rotatividade voluntária: taxa por período
      "estoque",    # Automação de processos: valor atual (patamar)
      "estoque"     # Novas ofertas: valor atual (patamar)
    ),
    stringsAsFactors = FALSE
  )
  dbAppendTable(con, "dim_krs", krs)
}

# ============================================================
# QUERIES — LEITURA
# ============================================================

get_objetivos <- function() {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbGetQuery(con, "SELECT * FROM dim_objetivos ORDER BY id_objetivo")
}

get_krs <- function(id_objetivo = NULL) {
  con  <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  cond <- if (!is.null(id_objetivo))
    sprintf("WHERE k.id_objetivo = %d", as.integer(id_objetivo)) else ""
  dbGetQuery(con, sprintf("
    SELECT k.*, o.nome AS nome_objetivo, o.letra, o.cor, o.categoria
    FROM dim_krs k
    JOIN dim_objetivos o ON k.id_objetivo = o.id_objetivo
    %s ORDER BY k.id_objetivo, k.id_kr", cond))
}

# Status do mês (ou mais recente) por KR
get_ultimo_status <- function(competencia = NULL) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  comp_cond <- if (!is.null(competencia))
    sprintf("AND f.competencia = '%s'", competencia)
  else
    "AND f.competencia = (SELECT MAX(f2.competencia) FROM fact_indicadores f2 WHERE f2.id_kr = k.id_kr)"
  dbGetQuery(con, sprintf("
    SELECT k.id_kr, k.nome AS nome_kr, k.meta, k.unidade, k.descricao,
           k.responsavel_padrao, k.tipo_consolidacao, k.id_objetivo,
           o.nome AS nome_objetivo, o.letra, o.cor, o.categoria,
           f.valor_realizado, f.percentual_atingimento, f.status,
           f.competencia, f.responsavel, f.timestamp_preenchimento
    FROM dim_krs k
    JOIN dim_objetivos o ON k.id_objetivo = o.id_objetivo
    LEFT JOIN fact_indicadores f ON f.id_kr = k.id_kr %s
    ORDER BY k.id_objetivo, k.id_kr", comp_cond))
}

# Série mensal bruta de um KR (todos os meses registrados)
get_serie_kr <- function(id_kr) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbGetQuery(con, sprintf("
    SELECT f.competencia, f.valor_realizado, f.meta AS meta_mensal,
           f.percentual_atingimento, f.status,
           k.nome AS nome_kr, k.unidade, k.meta AS meta_kr,
           k.tipo_consolidacao, o.nome AS nome_objetivo, o.cor
    FROM fact_indicadores f
    JOIN dim_krs k ON f.id_kr = k.id_kr
    JOIN dim_objetivos o ON k.id_objetivo = o.id_objetivo
    WHERE f.id_kr = %d
    ORDER BY f.competencia ASC", as.integer(id_kr)))
}

# Série com valor consolidado anual calculado por tipo
# Retorna mês a mês + coluna valor_anual (acumulado/media/taxa/estoque)
get_serie_kr_anual <- function(id_kr, ano = 2026) {
  df <- get_serie_kr(id_kr)
  if (nrow(df) == 0) return(df)
  
  # Filtra o ano de interesse
  df <- df[substr(df$competencia, 1, 4) == as.character(ano), ]
  if (nrow(df) == 0) return(df)
  
  tipo <- df$tipo_consolidacao[1]
  meta_anual <- df$meta_kr[1]
  
  # Calcula valor consolidado conforme tipologia
  df$valor_anual <- switch(tipo,
                           "acumulado" = cumsum(df$valor_realizado),
                           "media"     = {
                             vapply(seq_len(nrow(df)), function(i)
                               mean(df$valor_realizado[1:i]), numeric(1))
                           },
                           "taxa"      = {
                             # Média móvel simples (taxa recorrente)
                             vapply(seq_len(nrow(df)), function(i)
                               mean(df$valor_realizado[1:i]), numeric(1))
                           },
                           "estoque"   = {
                             # Patamar máximo atingido (estoque cresce ou se mantém)
                             cummax(df$valor_realizado)
                           },
                           df$valor_realizado  # fallback: valor bruto
  )
  
  # % de atingimento anual (vs meta anual) — respeita polaridade
  df$pct_anual <- vapply(df$valor_anual, function(v)
    calc_pct(v, meta_anual, id_kr), numeric(1))
  
  # Trajetória esperada da meta no ano (linear ou distribuída)
  # Para acumulado: distribui a meta anual igualmente por 12 meses
  # Para media/taxa/estoque: a meta já é o alvo pontual
  n_meses <- nrow(df)
  df$meta_trajetoria <- switch(tipo,
                               "acumulado" = round(seq(meta_anual / 12, meta_anual,
                                                       length.out = 12)[seq_len(n_meses)], 2),
                               # Para os demais: meta horizontal (alvo constante)
                               rep(meta_anual, n_meses)
  )
  
  df
}

# ── Série consolidada ACUMULADA (para o gráfico da Visão Geral) ──────────────
# Para cada mês disponível, calcula o atingimento consolidado acumulado
# de jan/ano até aquele mês — exatamente como get_resumo_anual_krs faz para os cards.
# Isso garante que a curva NUNCA despenca entre meses.
get_serie_consolidada <- function(ano = 2026) {
  # Busca todos os meses com dados no ano
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  meses <- dbGetQuery(con, sprintf(
    "SELECT DISTINCT competencia FROM fact_indicadores
     WHERE substr(competencia,1,4)='%s'
     ORDER BY competencia ASC", as.character(ano)))$competencia
  
  if (length(meses) == 0)
    return(data.frame(competencia=character(), avg_pct=numeric(),
                      n_verde=integer(), n_amarelo=integer(), n_vermelho=integer()))
  
  # Para cada mês, calcula o consolidado acumulado jan→mês
  do.call(rbind, lapply(meses, function(m) {
    raw <- dbGetQuery(con, sprintf(
      "SELECT f.id_kr, f.competencia, f.valor_realizado,
              k.meta AS meta_kr, k.tipo_consolidacao
       FROM fact_indicadores f
       JOIN dim_krs k ON f.id_kr = k.id_kr
       WHERE substr(f.competencia,1,4)='%s' AND f.competencia <= '%s'
       ORDER BY f.id_kr, f.competencia ASC", as.character(ano), m))
    
    if (nrow(raw) == 0)
      return(data.frame(competencia=m, avg_pct=0,
                        n_verde=0L, n_amarelo=0L, n_vermelho=0L))
    
    # Consolida por KR (igual a get_resumo_anual_krs)
    krs_consol <- do.call(rbind, lapply(unique(raw$id_kr), function(kid) {
      d    <- raw[raw$id_kr == kid, ]
      tipo <- d$tipo_consolidacao[1]
      meta <- d$meta_kr[1]
      v    <- switch(tipo,
                     acumulado = sum(d$valor_realizado),
                     media     = mean(d$valor_realizado),
                     taxa      = mean(d$valor_realizado),
                     estoque   = max(d$valor_realizado),
                     mean(d$valor_realizado))
      pct <- calc_pct(v, meta, kid)
      st  <- ifelse(pct >= 80, "verde", ifelse(pct >= 60, "amarelo", "vermelho"))
      # Cap em 100% para média do objetivo (padrão OKR: overperformance não infla o objetivo)
      data.frame(pct_anual=min(pct, 100), status=st, stringsAsFactors=FALSE)
    }))

    avg <- round(mean(krs_consol$pct_anual, na.rm=TRUE), 1)
    data.frame(
      competencia = m,
      avg_pct     = if(is.nan(avg)) 0 else avg,
      n_verde     = sum(krs_consol$status=="verde"),
      n_amarelo   = sum(krs_consol$status=="amarelo"),
      n_vermelho  = sum(krs_consol$status=="vermelho"),
      stringsAsFactors = FALSE
    )
  }))
}

# ── Série por objetivo ACUMULADA (para o gráfico da tela Por Objetivo) ────────
# Mesmo raciocínio: cada ponto da curva é o atingimento acumulado jan→mês
get_serie_objetivo <- function(id_objetivo, ano = 2026) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  meses <- dbGetQuery(con, sprintf(
    "SELECT DISTINCT f.competencia
     FROM fact_indicadores f
     JOIN dim_krs k ON f.id_kr = k.id_kr
     WHERE k.id_objetivo = %d AND substr(f.competencia,1,4)='%s'
     ORDER BY f.competencia ASC",
    as.integer(id_objetivo), as.character(ano)))$competencia

  if (length(meses) == 0)
    return(data.frame(competencia=character(), avg_pct=numeric(),
                      n_verde=integer(), n_amarelo=integer(), n_vermelho=integer()))

  do.call(rbind, lapply(meses, function(m) {
    raw <- dbGetQuery(con, sprintf(
      "SELECT f.id_kr, f.competencia, f.valor_realizado,
              k.meta AS meta_kr, k.tipo_consolidacao
       FROM fact_indicadores f
       JOIN dim_krs k ON f.id_kr = k.id_kr
       WHERE k.id_objetivo = %d AND substr(f.competencia,1,4)='%s'
         AND f.competencia <= '%s'
       ORDER BY f.id_kr, f.competencia ASC",
      as.integer(id_objetivo), as.character(ano), m))

    if (nrow(raw) == 0)
      return(data.frame(competencia=m, avg_pct=0,
                        n_verde=0L, n_amarelo=0L, n_vermelho=0L))

    krs_consol <- do.call(rbind, lapply(unique(raw$id_kr), function(kid) {
      d    <- raw[raw$id_kr == kid, ]
      tipo <- d$tipo_consolidacao[1]
      meta <- d$meta_kr[1]
      v    <- switch(tipo,
                     acumulado = sum(d$valor_realizado),
                     media     = mean(d$valor_realizado),
                     taxa      = mean(d$valor_realizado),
                     estoque   = max(d$valor_realizado),
                     mean(d$valor_realizado))
      pct <- calc_pct(v, meta, kid)
      st  <- ifelse(pct >= 80, "verde", ifelse(pct >= 60, "amarelo", "vermelho"))
      # Cap em 100% para média do objetivo (padrão OKR: overperformance não infla o objetivo)
      data.frame(pct_anual=min(pct, 100), status=st, stringsAsFactors=FALSE)
    }))

    avg <- round(mean(krs_consol$pct_anual, na.rm=TRUE), 1)
    data.frame(
      competencia = m,
      avg_pct     = if(is.nan(avg)) 0 else avg,
      n_verde     = sum(krs_consol$status=="verde"),
      n_amarelo   = sum(krs_consol$status=="amarelo"),
      n_vermelho  = sum(krs_consol$status=="vermelho"),
      stringsAsFactors = FALSE
    )
  }))
}

# Resumo anual consolidado por KR (usado nos cards de visão geral)
# ate_comp: filtrar consolidado ATÉ aquele mês (ex: "2026-03" = jan+fev+mar)
get_resumo_anual_krs <- function(ano = 2026, ate_comp = NULL) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  comp_cond <- if (!is.null(ate_comp) && nzchar(ate_comp))
    sprintf("AND f.competencia <= '%s'", ate_comp) else ""
  raw <- dbGetQuery(con, sprintf("
    SELECT f.id_kr, f.competencia, f.valor_realizado,
           k.meta AS meta_kr, k.tipo_consolidacao, k.nome AS nome_kr,
           k.unidade, k.id_objetivo,
           o.nome AS nome_objetivo, o.letra, o.cor, o.categoria,
           k.responsavel_padrao
    FROM fact_indicadores f
    JOIN dim_krs k ON f.id_kr = k.id_kr
    JOIN dim_objetivos o ON k.id_objetivo = o.id_objetivo
    WHERE substr(f.competencia, 1, 4) = '%s' %s
    ORDER BY f.id_kr, f.competencia ASC", as.character(ano), comp_cond))
  
  if (nrow(raw) == 0) return(raw)
  
  do.call(rbind, lapply(unique(raw$id_kr), function(kid) {
    d     <- raw[raw$id_kr == kid, ]
    tipo  <- d$tipo_consolidacao[1]
    meta  <- d$meta_kr[1]
    
    valor_consol <- switch(tipo,
                           "acumulado" = sum(d$valor_realizado),
                           "media"     = mean(d$valor_realizado),
                           "taxa"      = mean(d$valor_realizado),
                           "estoque"   = max(d$valor_realizado),
                           mean(d$valor_realizado)
    )
    
    pct_real <- calc_pct(valor_consol, meta, kid)
    st       <- ifelse(pct_real >= 80, "verde", ifelse(pct_real >= 60, "amarelo", "vermelho"))
    # pct_anual: valor real para exibição no card individual do KR (pode ultrapassar 100%)
    # pct_anual_cap: limitado a 100% para uso em médias de objetivo (padrão OKR)
    pct <- pct_real

    data.frame(
      id_kr              = kid,
      nome_kr            = d$nome_kr[1],
      unidade            = d$unidade[1],
      tipo_consolidacao  = tipo,
      meta_anual         = meta,
      valor_anual        = round(valor_consol, 2),
      pct_anual          = pct,
      pct_anual_cap      = min(pct_real, 100),   # cap para médias de objetivo
      status_anual       = st,
      n_meses_registrados= nrow(d),
      ultimo_mes         = max(d$competencia),
      id_objetivo        = d$id_objetivo[1],
      nome_objetivo      = d$nome_objetivo[1],
      letra              = d$letra[1],
      cor                = d$cor[1],
      categoria          = d$categoria[1],
      responsavel_padrao = d$responsavel_padrao[1],
      stringsAsFactors   = FALSE
    )
  }))
}

# Consolidado de % atingimento por objetivo até ate_comp
# Usa get_resumo_anual_krs internamente, agrupa por objetivo
get_consolidado_objetivos <- function(ano = 2026, ate_comp = NULL) {
  da <- get_resumo_anual_krs(ano = ano, ate_comp = ate_comp)
  
  # n_krs_total: total ABSOLUTO de KRs cadastrados em cada objetivo
  # (independente de haver dados no período — universo completo da árvore)
  con2 <- get_con(); on.exit(dbDisconnect(con2), add = TRUE)
  krs_totais <- dbGetQuery(con2,
                           "SELECT id_objetivo, COUNT(*) AS n_total FROM dim_krs GROUP BY id_objetivo")
  
  # Todos os objetivos cadastrados (para incluir objetivos sem dados no período)
  objs_todos <- dbGetQuery(con2,
                           "SELECT id_objetivo, nome AS nome_objetivo, letra, cor, categoria FROM dim_objetivos")
  
  do.call(rbind, lapply(objs_todos$id_objetivo, function(oid) {
    d     <- if (nrow(da) > 0) da[da$id_objetivo == oid, ] else data.frame()
    n_tot <- krs_totais$n_total[krs_totais$id_objetivo == oid]
    n_tot <- if (length(n_tot) == 0) 0L else as.integer(n_tot)
    ob    <- objs_todos[objs_todos$id_objetivo == oid, ]
    
    # Se não há dados coletados no período, mantém estrutura com zeros
    if (nrow(d) == 0) {
      return(data.frame(
        id_objetivo   = oid,
        nome_objetivo = ob$nome_objetivo,
        letra         = ob$letra,
        cor           = ob$cor,
        categoria     = ob$categoria,
        avg_pct       = 0,
        n_verde       = 0L,
        n_amarelo     = 0L,
        n_vermelho    = 0L,
        n_krs         = 0L,
        n_krs_total   = n_tot,  # total cadastrado no objetivo
        status        = "nd",
        stringsAsFactors = FALSE
      ))
    }
    
    # Usa pct_anual_cap (máx 100%) na média do objetivo — padrão OKR
    avg_col <- if ("pct_anual_cap" %in% names(d)) d$pct_anual_cap else d$pct_anual
    avg <- round(mean(avg_col, na.rm = TRUE), 1)
    if (is.nan(avg)) avg <- 0
    v_n <- sum(d$status_anual == "verde",    na.rm = TRUE)
    a_n <- sum(d$status_anual == "amarelo",  na.rm = TRUE)
    r_n <- sum(d$status_anual == "vermelho", na.rm = TRUE)
    st  <- if (r_n > 0) "vermelho" else if (a_n > 0) "amarelo" else "verde"
    
    data.frame(
      id_objetivo   = oid,
      nome_objetivo = d$nome_objetivo[1],
      letra         = d$letra[1],
      cor           = d$cor[1],
      categoria     = d$categoria[1],
      avg_pct       = avg,
      n_verde       = v_n,
      n_amarelo     = a_n,
      n_vermelho    = r_n,
      n_krs         = nrow(d),         # KRs com dados no período
      n_krs_total   = n_tot,           # total absoluto cadastrado
      status        = st,
      stringsAsFactors = FALSE
    )
  }))
}

# Competências disponíveis
# Retorna todos os 12 meses do ano de referência (jan→dez)
# independente de haver dados — garante que os filtros sempre
# mostram o calendário completo do ano estratégico
get_competencias <- function(ano = 2026) {
  sprintf("%d-%02d", ano, 1:12)
}

# Alias mantido para compatibilidade
get_competencias_ano <- function(ano = 2026) {
  get_competencias(ano)
}

# Qualitativo
get_qualitativo <- function(id_kr = NULL, competencia = NULL) {
  con   <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  conds <- c()
  if (!is.null(id_kr))       conds <- c(conds, sprintf("q.id_kr = %d", as.integer(id_kr)))
  if (!is.null(competencia)) conds <- c(conds, sprintf("q.competencia = '%s'", competencia))
  where <- if (length(conds)) paste("WHERE", paste(conds, collapse = " AND ")) else ""
  dbGetQuery(con, sprintf("
    SELECT q.*, k.nome AS nome_kr, k.id_objetivo,
           o.nome AS nome_objetivo
    FROM fact_qualitativo q
    JOIN dim_krs k ON q.id_kr = k.id_kr
    JOIN dim_objetivos o ON k.id_objetivo = o.id_objetivo
    %s ORDER BY q.competencia DESC", where))
}

# Tabela gerencial exportável
get_tabela_gerencial <- function(competencia = NULL, id_objetivo = NULL,
                                 status_fil = NULL, ano = 2026) {
  con   <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  conds <- c(sprintf("substr(f.competencia,1,4) = '%s'", as.character(ano)))
  if (!is.null(competencia) && nzchar(competencia))
    conds <- c(conds, sprintf("f.competencia = '%s'", competencia))
  if (!is.null(id_objetivo) && id_objetivo != "0")
    conds <- c(conds, sprintf("k.id_objetivo = %d", as.integer(id_objetivo)))
  if (!is.null(status_fil) && status_fil != "todos")
    conds <- c(conds, sprintf("f.status = '%s'", status_fil))
  where <- paste("WHERE", paste(conds, collapse = " AND "))
  
  dbGetQuery(con, sprintf("
    SELECT o.letra, o.nome AS objetivo, k.nome AS kr, k.unidade,
           k.tipo_consolidacao,
           f.competencia, f.valor_realizado, k.meta,
           f.percentual_atingimento, f.status,
           q.confianca, COALESCE(f.responsavel, k.responsavel_padrao) AS responsavel,
           q.contexto_resultado, q.acoes_andamento, q.resultados_esperados,
           f.timestamp_preenchimento
    FROM fact_indicadores f
    JOIN dim_krs k ON f.id_kr = k.id_kr
    JOIN dim_objetivos o ON k.id_objetivo = o.id_objetivo
    LEFT JOIN fact_qualitativo q
      ON q.id_kr = f.id_kr AND q.competencia = f.competencia
    %s
    ORDER BY o.id_objetivo, k.id_kr, f.competencia ASC", where))
}

# ============================================================
# ESCRITA — UPSERT
# ============================================================

upsert_indicador <- function(id_kr, competencia, valor_realizado,
                             meta, responsavel = "") {
  pct    <- calc_pct(valor_realizado, meta, id_kr)
  status <- ifelse(pct >= 80, "verde", ifelse(pct >= 60, "amarelo", "vermelho"))
  ts     <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  resp   <- gsub("'", "''", responsavel %||% "")
  
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbExecute(con, sprintf("
    INSERT INTO fact_indicadores
      (id_kr, competencia, valor_realizado, meta, percentual_atingimento,
       status, responsavel, timestamp_preenchimento)
    VALUES (%d, '%s', %f, %f, %f, '%s', '%s', '%s')
    ON CONFLICT(id_kr, competencia) DO UPDATE SET
      valor_realizado         = excluded.valor_realizado,
      meta                    = excluded.meta,
      percentual_atingimento  = excluded.percentual_atingimento,
      status                  = excluded.status,
      responsavel             = excluded.responsavel,
      timestamp_preenchimento = excluded.timestamp_preenchimento",
                         as.integer(id_kr), competencia,
                         valor_realizado, meta, pct, status, resp, ts))
  
  list(pct = pct, status = status)
}

upsert_qualitativo <- function(id_kr, competencia, responsavel,
                               contexto_resultado, acoes_andamento,
                               resultados_esperados, confianca) {
  ts  <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  esc <- function(x) gsub("'", "''", x %||% "")
  
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbExecute(con, sprintf("
    INSERT INTO fact_qualitativo
      (id_kr, competencia, responsavel, contexto_resultado, acoes_andamento,
       resultados_esperados, confianca, timestamp_preenchimento)
    VALUES (%d, '%s', '%s', '%s', '%s', '%s', %d, '%s')
    ON CONFLICT(id_kr, competencia) DO UPDATE SET
      responsavel          = excluded.responsavel,
      contexto_resultado   = excluded.contexto_resultado,
      acoes_andamento      = excluded.acoes_andamento,
      resultados_esperados = excluded.resultados_esperados,
      confianca            = excluded.confianca,
      timestamp_preenchimento = excluded.timestamp_preenchimento",
                         as.integer(id_kr), competencia, esc(responsavel),
                         esc(contexto_resultado), esc(acoes_andamento),
                         esc(resultados_esperados), as.integer(confianca), ts))
}

# ============================================================
# EXCLUSÃO DE REGISTROS
# ============================================================

# Apaga registro quantitativo (id_kr + competencia)
delete_indicador <- function(id_kr, competencia) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbExecute(con, sprintf(
    "DELETE FROM fact_indicadores WHERE id_kr = %d AND competencia = '%s'",
    as.integer(id_kr), competencia))
}

# Apaga registro qualitativo (id_kr + competencia)
delete_qualitativo <- function(id_kr, competencia) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbExecute(con, sprintf(
    "DELETE FROM fact_qualitativo WHERE id_kr = %d AND competencia = '%s'",
    as.integer(id_kr), competencia))
}

# Apaga AMBOS (quantitativo + qualitativo) de um KR+competencia
delete_registro_completo <- function(id_kr, competencia) {
  delete_indicador(id_kr, competencia)
  delete_qualitativo(id_kr, competencia)
  invisible(TRUE)
}

# Lista todos os registros do ano para o painel de gestão
get_registros_para_exclusao <- function(ano = 2026) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbGetQuery(con, sprintf("
    SELECT f.id_kr, f.competencia,
           k.nome AS nome_kr, k.unidade,
           o.nome AS nome_objetivo, o.letra,
           f.valor_realizado, f.meta,
           f.percentual_atingimento, f.status,
           f.responsavel,
           f.timestamp_preenchimento,
           CASE WHEN q.id_registro IS NOT NULL THEN 1 ELSE 0 END AS tem_qualitativo
    FROM fact_indicadores f
    JOIN dim_krs k ON f.id_kr = k.id_kr
    JOIN dim_objetivos o ON k.id_objetivo = o.id_objetivo
    LEFT JOIN fact_qualitativo q
      ON q.id_kr = f.id_kr AND q.competencia = f.competencia
    WHERE substr(f.competencia, 1, 4) = '%s'
    ORDER BY o.id_objetivo, k.id_kr, f.competencia ASC",
                          as.character(ano)))
}

# ============================================================
# HELPERS
# ============================================================

confianca_label <- function(n) {
  switch(as.character(n),
         "1" = "Muito Baixa", "2" = "Baixa",
         "3" = "Alta",        "4" = "Muito Alta", "—")
}

confianca_color <- function(n) {
  switch(as.character(n),
         "1" = "#FF3B4E", "2" = "#F5A623",
         "3" = "#3271FE", "4" = "#18B884", "#A0A6B8")
}

tipo_label <- function(tipo) {
  switch(tipo %||% "media",
         "acumulado" = "Acumulado no ano",
         "media"     = "Média do período",
         "taxa"      = "Taxa do período",
         "estoque"   = "Patamar atual",
         "—")
}

tipo_icon <- function(tipo) {
  switch(tipo %||% "media",
         "acumulado" = "∑",
         "media"     = "x̄",
         "taxa"      = "%",
         "estoque"   = "◼",
         "")
}

fmt_competencia <- function(comp) {
  tryCatch(
    format(as.Date(paste0(comp, "-01")), "%b/%Y"),
    error = function(e) comp
  )
}

# Retorna quantidade de casas decimais adequada para cada unidade
digits_para_unidade <- function(unidade) {
  if (is.null(unidade) || is.na(unidade)) return(0L)
  if (trimws(unidade) == "R$") return(2L)
  return(0L)
}

# Formata número pt-BR com casas decimais automáticas por unidade
# Uso: num_fmt(valor) → sem casas | num_fmt(valor, unidade="R$") → 2 casas
num_fmt <- function(x, digits = NULL, unidade = NULL) {
  d <- if (!is.null(digits)) digits else digits_para_unidade(unidade)
  vapply(x, function(xi) {
    v <- suppressWarnings(as.numeric(xi))
    if (is.na(v)) return("—")
    formatC(v, format = "f", digits = d,
            big.mark = ".", decimal.mark = ",")
  }, character(1))
}
# ============================================================
# PORTFÓLIO ESTRATÉGICO — tabelas e funções de acesso
# Adicionado incrementalmente ao database.R existente
# ============================================================

pm_init_tables <- function() {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  
  # Tabela de projetos — fonte da verdade editável no dashboard
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS pmo_projetos (
      id_projeto    INTEGER PRIMARY KEY AUTOINCREMENT,
      codigo        TEXT NOT NULL UNIQUE,          -- ex: '1.1', '3.4'
      nome          TEXT NOT NULL,
      area          TEXT NOT NULL,
      gestor        TEXT,
      prazo         TEXT,                          -- ex: 'Q1–Q4'
      status        TEXT DEFAULT 'Aguardando',     -- No prazo | Em risco | Atrasado | Aguardando
      pct_fisico    REAL DEFAULT 0,
      pct_plan      REAL DEFAULT 0,
      orc_previsto  REAL,
      orc_realizado REAL DEFAULT 0,
      data_inicio       TEXT,                      -- ISO: YYYY-MM-DD
      data_fim_prevista TEXT,
      acompanhamento    TEXT,                      -- campo livre para notas mensais
      id_objetivo_principal INTEGER,               -- FK para dim_objetivos (opcional)
      ativo         INTEGER DEFAULT 1,             -- 1=ativo, 0=arquivado
      timestamp_criacao    TEXT,
      timestamp_atualizacao TEXT
    )")
  
  # Tabela de lançamentos de orçamento — histórico de custos por mês
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS pmo_lancamentos (
      id_lancamento  INTEGER PRIMARY KEY AUTOINCREMENT,
      id_projeto     INTEGER NOT NULL,
      competencia    TEXT NOT NULL,                -- YYYY-MM
      valor          REAL NOT NULL,
      descricao      TEXT,
      responsavel    TEXT,
      timestamp_lancamento TEXT,
      FOREIGN KEY (id_projeto) REFERENCES pmo_projetos(id_projeto)
    )")
  
  pm_seed_projetos(con)
}

# ── Seed inicial — 57 projetos da planilha PMO 2026 ─────────
# Executado apenas se a tabela estiver vazia
pm_seed_projetos <- function(con) {
  if (dbGetQuery(con, "SELECT COUNT(*) AS n FROM pmo_projetos")$n > 0)
    return(invisible(NULL))
  
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  
  projetos <- data.frame(
    codigo = c(
      "1.1","1.2","1.3","1.4","1.5","1.6","1.7","1.8","1.9",
      "2.1","2.2","2.3","2.4","2.5","2.6","2.7",
      "3.1","3.2","3.3","3.4","3.5","3.6","3.7","3.8","3.9",
      "4.1","4.2","4.3","4.4","4.5","4.6","4.7","4.8","4.9","4.10","4.11",
      "5.1","5.2","5.3","5.4","5.5","5.6","5.7","5.8","5.9","5.10","5.11","5.12",
      "6.1","6.2","6.3","6.4","6.5","6.6","6.7","6.8","6.9"
    ),
    nome = c(
      "GTMs Verticais — Tier 1 (Educação)",
      "GTMs Verticais — Tier 2 (Fisco e Saúde)",
      "3 Experimentos em Mercados Promissores",
      "ICP + Modularização das Ofertas",
      "Núcleo Comercial + Monitoramento de Pipeline",
      "Alianças: BID / Deloitte / AWS / Microsoft / Google",
      "Comunitas (3º Setor)",
      "Expansão Credenciamento e Editais",
      "Sócios na Rua — Hunting Ativo",
      "PSA Próprio MIRAI (Discovery → R1 → Evoluções)",
      "Apontamento de Horas Provisório",
      "Apontamento de Custos Provisório",
      "S&OP — Status Report + Metodologia",
      "Forecasting da Alocação",
      "Programa de Qualidade e Formação de Lideranças",
      "Chapters e Guildas (Negócio + Design + Tech)",
      "Pitch 2.0 + Site MIRAI 2.0",
      "Conteúdos de Autoridade (reports, vídeos)",
      "Biblioteca de Cases e Templates",
      "Decks por Oferta",
      "Conteúdo Redes Sociais",
      "Visual Strategy para Projetos-Chave",
      "Kit de Relacionamento Cliente",
      "Mapeamento da Experiência + Plataforma MIRAI Experience",
      "Kits Cultura (Onboarding, Parental, etc.)",
      "Culture Code MIRAI",
      "Política de IA",
      "Processo Seletivo Estruturado (PS Técnico)",
      "Régua de Competências e Responsabilidades",
      "PDI — Plano de Desenvolvimento Individual",
      "Sistema de Avaliação de Desempenho (AD)",
      "Programa de Atração — Eventos, Hackathon, Estágio",
      "Programa de Certificações Estratégicas",
      "Comunidade de Lideranças",
      "Parceria Coworking + Política de Ausências",
      "Convenção de Fim de Ano MIRAI",
      "Knowledge Base Oficial MIRAI",
      "Playbook Modelo de Squad MIRAI",
      "Playbook Estratégia + Estrutura Organizacional",
      "Jornada do Consultor (Discovery ao Delivery com IA)",
      "Piloto IA em 1 Squad (TRL 4→6)",
      "Modelo SqaaS Replicável (Formalização)",
      "1–2 Ofertas Comerciais a partir de Assets",
      "Políticas de Segurança (MFA, VPN, ISO, Pentest)",
      "Stack Tecnológico Padrão MIRAI",
      "Gestão de Nuvem AWS (FinOps + Governança)",
      "Intranet MIRAI — Gestão de Chamados",
      "PDI e Trilhas de Capacitação em Tecnologia",
      "Refinamento do BP Financeiro",
      "Conta em Bancão + Cartão Corporativo",
      "Investimentos do Capital MIRAI",
      "Custo Médio Samurai + Reforma Tributária",
      "Separação de Custos por Centro de Custo (CC)",
      "Assessoria Jurídica + Modelo de Associação",
      "Automação de Contratos e Alertas de Renovação",
      "Benefícios PJ + Senioridade do Time",
      "Escritório Físico Brasília (Preparação 2027)"
    ),
    area = c(
      rep("GTM",9), rep("OPS",7), rep("Branding",9),
      rep("HT",11), rep("Tech & Data",12), rep("Corp Ops",9)
    ),
    gestor = c(
      "Leonardo Haag","Leonardo Haag","Leonardo Haag","Leonardo Haag / Rômulo Lima",
      "Leonardo Haag","Leonardo Haag","Leonardo Haag","Rômulo Lima","Leonardo Haag",
      "Rômulo Lima / Antônio Santos","Rômulo Lima","Rômulo Lima",
      "Rômulo Lima","Rômulo Lima","Rômulo Lima","Rômulo Lima / Vitor Delmondes",
      "Marcus Moreira","Marcus Moreira","Marcus Moreira","Marcus Moreira","Marcus Moreira",
      "Marcus Moreira","Marcus Moreira","Marcus Moreira","Marcus Moreira / HT",
      "Vitor Delmondes","Vitor Delmondes / Antônio Santos","Vitor Delmondes",
      "Vitor Delmondes","Vitor Delmondes","Vitor Delmondes","Vitor Delmondes",
      "Vitor Delmondes","Vitor Delmondes / Rômulo Lima","Vitor Delmondes","Vitor Delmondes",
      "Antônio Santos / Rômulo Lima","Rômulo Lima / Squad Leaders","Rômulo Lima / CEO",
      "Antônio Santos","Antônio Santos","Rômulo Lima / Antônio Santos",
      "Leonardo Haag / Antônio Santos","Antônio Santos","Antônio Santos",
      "Antônio Santos","Antônio Santos","Antônio Santos / Vitor Delmondes",
      "Rômulo Lima","Rômulo Lima","Rômulo Lima","Rômulo Lima",
      "Rômulo Lima","Rômulo Lima","Rômulo Lima / Antônio Santos",
      "Rômulo Lima / Vitor Delmondes","Rômulo Lima"
    ),
    prazo = c(
      "Q1–Q4","Q2–Q4","Q2–Q3","Q1–Q2","Q1–Q4","Q1–Q4","Q2–Q3","Q1–Q3","Q1–Q4",
      "Q1–Q4","Q1","Q1","Q1–Q2","Q2–Q3","Q3","Q2–Q4",
      "Q1–Q2","Q2–Q4","Q2–Q3","Q2","Q2–Q4","Q2–Q3","Q3","Q3–Q4","Q2",
      "Q1–Q2","Q2","Q1–Q2","Q1","Q2–Q4","Q2–Q3","Q2–Q4","Q2–Q4","Q2–Q4","Q1–Q2","Q4",
      "Q2–Q4","Q2","Q3–Q4","Q2–Q3","Q3","Q4","Q4","Q1–Q3","Q1–Q2","Q1–Q2","Q3","Q3",
      "Q1–Q4","Q1–Q2","Q2","Q3–Q4","Q2","Q1–Q2","Q2–Q3","Q2–Q3","Q4"
    ),
    orc_previsto = c(
      80000,30000,20000,15000,25000,15000,5000,10000,10000,
      150000,8000,5000,12000,8000,20000,15000,
      5000,25000,9000,8000,10000,11000,12000,20000,20000,
      15000,5000,8000,6000,10000,15000,20000,18000,10000,12000,40000,
      20000,12000,8000,20000,25000,20000,15000,35000,8000,20000,15000,15000,
      NA,NA,NA,NA,NA,NA,NA,NA,NA
    ),
    data_inicio = c(
      "2026-01-01","2026-04-01","2026-04-01","2026-01-01","2026-01-01",
      "2026-01-01","2026-04-01","2026-01-01","2026-01-01",
      "2026-01-01","2026-01-01","2026-01-01","2026-01-01","2026-04-01",
      "2026-07-01","2026-04-01",
      "2026-01-01","2026-04-01","2026-04-01","2026-04-01","2026-04-01",
      "2026-04-01","2026-07-01","2026-07-01","2026-04-01",
      "2026-01-01","2026-04-01","2026-01-01","2026-01-01","2026-04-01",
      "2026-04-01","2026-04-01","2026-04-01","2026-04-01","2026-01-01","2026-10-01",
      "2026-04-01","2026-04-01","2026-07-01","2026-04-01","2026-07-01",
      "2026-10-01","2026-10-01","2026-01-01","2026-01-01","2026-01-01",
      "2026-07-01","2026-07-01",
      "2026-01-01","2026-01-01","2026-04-01","2026-07-01","2026-04-01",
      "2026-01-01","2026-04-01","2026-04-01","2026-10-01"
    ),
    data_fim_prevista = c(
      "2026-12-31","2026-12-31","2026-09-30","2026-06-30","2026-12-31",
      "2026-12-31","2026-09-30","2026-09-30","2026-12-31",
      "2026-12-31","2026-03-31","2026-03-31","2026-06-30","2026-09-30",
      "2026-09-30","2026-12-31",
      "2026-06-30","2026-12-31","2026-09-30","2026-06-30","2026-12-31",
      "2026-09-30","2026-09-30","2026-12-31","2026-06-30",
      "2026-06-30","2026-06-30","2026-06-30","2026-03-31","2026-12-31",
      "2026-09-30","2026-12-31","2026-12-31","2026-12-31","2026-06-30","2026-12-31",
      "2026-12-31","2026-06-30","2026-12-31","2026-09-30","2026-09-30",
      "2026-12-31","2026-12-31","2026-09-30","2026-06-30","2026-06-30",
      "2026-09-30","2026-09-30",
      "2026-12-31","2026-06-30","2026-06-30","2026-12-31","2026-06-30",
      "2026-06-30","2026-09-30","2026-09-30","2026-12-31"
    ),
    timestamp_criacao    = rep(ts, 57),
    timestamp_atualizacao= rep(ts, 57),
    stringsAsFactors = FALSE
  )
  
  dbAppendTable(con, "pmo_projetos", projetos)
  message("[PMO] 57 projetos inseridos no banco.")
}

# ============================================================
# LEITURA
# ============================================================

pm_get_projetos <- function(area = NULL, status = NULL, apenas_ativos = TRUE) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  conds <- if (apenas_ativos) "ativo = 1" else "1=1"
  if (!is.null(area)   && area   != "todas") conds <- paste0(conds, sprintf(" AND area = '%s'",   area))
  if (!is.null(status) && status != "todos") conds <- paste0(conds, sprintf(" AND status = '%s'", status))
  dbGetQuery(con, sprintf(
    "SELECT * FROM pmo_projetos WHERE %s ORDER BY codigo ASC", conds))
}

pm_get_projeto <- function(id_projeto) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbGetQuery(con, sprintf(
    "SELECT * FROM pmo_projetos WHERE id_projeto = %d", as.integer(id_projeto)))
}

pm_get_lancamentos <- function(id_projeto = NULL) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  cond <- if (!is.null(id_projeto))
    sprintf("WHERE l.id_projeto = %d", as.integer(id_projeto)) else ""
  dbGetQuery(con, sprintf("
    SELECT l.*, p.nome AS nome_projeto, p.area, p.codigo
    FROM pmo_lancamentos l
    JOIN pmo_projetos p ON l.id_projeto = p.id_projeto
    %s ORDER BY l.competencia DESC, l.id_lancamento DESC", cond))
}

pm_get_orc_realizado_por_projeto <- function() {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbGetQuery(con, "
    SELECT id_projeto, SUM(valor) AS total_realizado
    FROM pmo_lancamentos GROUP BY id_projeto")
}

# ============================================================
# ESCRITA — CRUD DE PROJETOS
# ============================================================

pm_upsert_projeto <- function(codigo, nome, area, gestor, prazo,
                              status, pct_fisico, pct_plan,
                              orc_previsto, data_inicio, data_fim_prevista,
                              acompanhamento, id_projeto = NULL) {
  esc <- function(x) gsub("'", "''", as.character(x %||% ""))
  ts  <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  
  if (!is.null(id_projeto) && !is.na(id_projeto)) {
    # UPDATE
    dbExecute(con, sprintf("
      UPDATE pmo_projetos SET
        codigo='%s', nome='%s', area='%s', gestor='%s', prazo='%s',
        status='%s', pct_fisico=%s, pct_plan=%s, orc_previsto=%s,
        data_inicio='%s', data_fim_prevista='%s', acompanhamento='%s',
        timestamp_atualizacao='%s'
      WHERE id_projeto = %d",
                           esc(codigo), esc(nome), esc(area), esc(gestor), esc(prazo),
                           esc(status),
                           ifelse(is.na(pct_fisico), "NULL", as.character(pct_fisico)),
                           ifelse(is.na(pct_plan),   "NULL", as.character(pct_plan)),
                           ifelse(is.na(orc_previsto),"NULL", as.character(orc_previsto)),
                           esc(data_inicio), esc(data_fim_prevista), esc(acompanhamento), ts,
                           as.integer(id_projeto)))
  } else {
    # INSERT
    dbExecute(con, sprintf("
      INSERT INTO pmo_projetos
        (codigo,nome,area,gestor,prazo,status,pct_fisico,pct_plan,
         orc_previsto,data_inicio,data_fim_prevista,acompanhamento,
         timestamp_criacao,timestamp_atualizacao)
      VALUES('%s','%s','%s','%s','%s','%s',%s,%s,%s,'%s','%s','%s','%s','%s')",
                           esc(codigo), esc(nome), esc(area), esc(gestor), esc(prazo),
                           esc(status),
                           ifelse(is.na(pct_fisico), "NULL", as.character(pct_fisico)),
                           ifelse(is.na(pct_plan),   "NULL", as.character(pct_plan)),
                           ifelse(is.na(orc_previsto),"NULL", as.character(orc_previsto)),
                           esc(data_inicio), esc(data_fim_prevista), esc(acompanhamento), ts, ts))
  }
  invisible(TRUE)
}

pm_arquivar_projeto <- function(id_projeto) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbExecute(con, sprintf(
    "UPDATE pmo_projetos SET ativo=0, timestamp_atualizacao='%s' WHERE id_projeto=%d",
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"), as.integer(id_projeto)))
}

# ============================================================
# ESCRITA — LANÇAMENTOS DE ORÇAMENTO
# ============================================================

pm_add_lancamento <- function(id_projeto, competencia, valor,
                              descricao = "", responsavel = "") {
  esc <- function(x) gsub("'", "''", as.character(x %||% ""))
  ts  <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbExecute(con, sprintf("
    INSERT INTO pmo_lancamentos
      (id_projeto, competencia, valor, descricao, responsavel, timestamp_lancamento)
    VALUES(%d, '%s', %f, '%s', '%s', '%s')",
                         as.integer(id_projeto), esc(competencia), as.numeric(valor),
                         esc(descricao), esc(responsavel), ts))
  
  # Recalcula orc_realizado no projeto
  .pm_recalc_realizado(con, as.integer(id_projeto))
  invisible(TRUE)
}

pm_delete_lancamento <- function(id_lancamento) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  id_proj <- dbGetQuery(con, sprintf(
    "SELECT id_projeto FROM pmo_lancamentos WHERE id_lancamento=%d",
    as.integer(id_lancamento)))$id_projeto
  dbExecute(con, sprintf(
    "DELETE FROM pmo_lancamentos WHERE id_lancamento=%d",
    as.integer(id_lancamento)))
  if (length(id_proj)) .pm_recalc_realizado(con, id_proj[1])
  invisible(TRUE)
}

.pm_recalc_realizado <- function(con, id_projeto) {
  tot <- dbGetQuery(con, sprintf(
    "SELECT COALESCE(SUM(valor),0) AS t FROM pmo_lancamentos WHERE id_projeto=%d",
    as.integer(id_projeto)))$t
  dbExecute(con, sprintf(
    "UPDATE pmo_projetos SET orc_realizado=%f, timestamp_atualizacao='%s' WHERE id_projeto=%d",
    tot, format(Sys.time(), "%Y-%m-%d %H:%M:%S"), as.integer(id_projeto)))
}

# ============================================================
# CLIENTES EM NEGOCIAÇÃO (CRUD — dim_clientes_negociacao)
# ============================================================

get_clientes_negociacao <- function(kr_relacionado = NULL) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  cond <- if (!is.null(kr_relacionado))
    sprintf("WHERE kr_relacionado = %d", as.integer(kr_relacionado))
  else ""
  dbGetQuery(con, sprintf(
    "SELECT * FROM dim_clientes_negociacao %s ORDER BY id", cond))
}

upsert_cliente_negociacao <- function(id = NULL,
                                      nome_cliente,
                                      kr_relacionado    = 6L,
                                      status            = "Em Negociação",
                                      valor_estimado    = NA,
                                      data_prevista     = NA,
                                      observacoes       = "") {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  # sanitize inputs
  nome_cliente   <- gsub("'", "''", nome_cliente)
  status         <- gsub("'", "''", status)
  observacoes    <- gsub("'", "''", observacoes %||% "")
  val_sql  <- if (is.na(valor_estimado %||% NA))  "NULL" else as.character(valor_estimado)
  data_sql <- if (is.na(data_prevista %||% NA))   "NULL" else sprintf("'%s'", data_prevista)

  if (is.null(id) || is.na(id)) {
    dbExecute(con, sprintf("
      INSERT INTO dim_clientes_negociacao
        (nome_cliente, kr_relacionado, status, valor_estimado,
         data_prevista_fechamento, observacoes, timestamp_atualizacao)
      VALUES ('%s', %d, '%s', %s, %s, '%s', '%s')",
      nome_cliente, as.integer(kr_relacionado), status,
      val_sql, data_sql, observacoes, now))
  } else {
    dbExecute(con, sprintf("
      UPDATE dim_clientes_negociacao SET
        nome_cliente = '%s',
        kr_relacionado = %d,
        status = '%s',
        valor_estimado = %s,
        data_prevista_fechamento = %s,
        observacoes = '%s',
        timestamp_atualizacao = '%s'
      WHERE id = %d",
      nome_cliente, as.integer(kr_relacionado), status,
      val_sql, data_sql, observacoes, now, as.integer(id)))
  }
  invisible(TRUE)
}

delete_cliente_negociacao <- function(id) {
  con <- get_con(); on.exit(dbDisconnect(con), add = TRUE)
  dbExecute(con, sprintf(
    "DELETE FROM dim_clientes_negociacao WHERE id = %d", as.integer(id)))
  invisible(TRUE)
}