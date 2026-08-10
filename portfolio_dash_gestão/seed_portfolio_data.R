# ============================================================
# Seed de dados fictícios — versão de portfólio do dashboard
# Estrutura de OKRs também fictícia (ver modules/database.R)
# Execução: rodar a partir da pasta portfolio/ (working directory)
# ============================================================

if (file.exists("data/portfolio_okr.sqlite")) file.remove("data/portfolio_okr.sqlite")

source("modules/database.R")
init_database()

con <- get_con()

# ── KR11 — Margem Operacional (objetivo Financeiro) ──
existe_kr11 <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM dim_krs WHERE id_kr = 11")$n
if (existe_kr11 == 0) {
  dbExecute(con, "INSERT INTO dim_krs (id_kr, id_objetivo, nome, descricao, meta, unidade, frequencia, tipo_consolidacao)
    VALUES (11, 2, 'Margem Operacional', 'Margem operacional mensal sobre a receita líquida', 35, '%', 'Mensal', 'media')")
}
dbDisconnect(con)

# ── Dados mensais fictícios (Jan–Jun/2026) por KR ──
MESES <- sprintf("2026-%02d", 1:6)

serie <- list(
  `1`  = c(78, 80, 82, 84, 85, 87),                  # CSAT (media)
  `2`  = c(90, 92, 94, 96, 95, 97),                  # Retenção de Contas-Chave (media)
  `3`  = c(650000, 700000, 680000, 820000, 900000, 950000),  # Receita Recorrente Anual (acumulado)
  `4`  = c(38, 35, 32, 30, 28, 26),                  # Prazo Médio de Recebimento (media, menor_melhor)
  `5`  = c(0, 1, 0, 1, 1, 1),                        # Novos Contratos Fechados (acumulado)
  `6`  = c(90, 92, 95, 88, 100, 97),                 # Taxa de Renovação de Contratos (media)
  `8`  = c(9, 7, 10, 6, 8, 5),                       # Rotatividade Voluntária (taxa, menor_melhor)
  `9`  = c(0, 0, 1, 1, 2, 2),                        # Automação de Processos-Chave (estoque)
  `10` = c(1, 1, 2, 2, 3, 3),                        # Novas Ofertas Lançadas (estoque)
  `11` = c(30, 33, 36, 39, 37, 41)                   # Margem Operacional (media)
)

krs <- get_krs()

for (id_kr_chr in names(serie)) {
  id_kr <- as.integer(id_kr_chr)
  meta  <- krs$meta[krs$id_kr == id_kr]
  vals  <- serie[[id_kr_chr]]
  for (i in seq_along(MESES)) {
    upsert_indicador(id_kr, MESES[i], vals[i], meta, responsavel = "Demo")
  }
}

# KR7 — Índice de Engajamento Interno (semestral, só Jun)
meta_kr7 <- krs$meta[krs$id_kr == 7]
upsert_indicador(7, "2026-06", 78, meta_kr7, responsavel = "Demo")

# ── Registros qualitativos de exemplo (Deep Dive) ──
upsert_qualitativo(3, "2026-06", "Demo",
  contexto_resultado   = "Receita recorrente acelerando com o fechamento de dois novos contratos no trimestre.",
  acoes_andamento      = "Expansão do time comercial e revisão do funil de propostas.",
  resultados_esperados = "Atingir 60% da meta anual até o fim do terceiro trimestre.",
  confianca = 3)

upsert_qualitativo(4, "2026-06", "Demo",
  contexto_resultado   = "Prazo médio de recebimento em queda após renegociação com clientes recorrentes.",
  acoes_andamento      = "Automação de régua de cobrança e follow-up financeiro.",
  resultados_esperados = "Manter o prazo abaixo de 30 dias no próximo trimestre.",
  confianca = 4)

upsert_qualitativo(8, "2026-06", "Demo",
  contexto_resultado   = "Rotatividade voluntária estável, dentro da meta na maior parte do semestre.",
  acoes_andamento      = "Programa de retenção com trilhas de desenvolvimento individual.",
  resultados_esperados = "Manter a taxa abaixo de 12% até o fim do ano.",
  confianca = 3)

# ── Contas em negociação — variação de status para o pipeline ──
upsert_cliente_negociacao(nome_cliente = "Aurora Health", kr_relacionado = 6L,
  status = "Renovado", valor_estimado = 180000, data_prevista = "2026-05-15",
  observacoes = "Renovação fechada com upsell de módulo adicional.")

upsert_cliente_negociacao(nome_cliente = "Lumen Varejo", kr_relacionado = 6L,
  status = "Perdido", valor_estimado = 95000, data_prevista = "2026-04-01",
  observacoes = "Optou por internalizar a operação.")

cat("\n=== Seed de portfólio concluído ===\n")
con <- get_con()
cat("\nKRs cadastrados:\n")
print(dbGetQuery(con, "SELECT id_kr, nome, meta, unidade, tipo_consolidacao FROM dim_krs ORDER BY id_kr"))
cat("\nObjetivos cadastrados:\n")
print(dbGetQuery(con, "SELECT id_objetivo, nome, letra FROM dim_objetivos ORDER BY id_objetivo"))
cat("\nRegistros em fact_indicadores:", dbGetQuery(con, "SELECT COUNT(*) AS n FROM fact_indicadores")$n, "\n")
cat("Clientes em negociação:", dbGetQuery(con, "SELECT COUNT(*) AS n FROM dim_clientes_negociacao")$n, "\n")
dbDisconnect(con)
