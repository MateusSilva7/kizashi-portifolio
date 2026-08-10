# ============================================================
# gerar_dados_sinteticos.R — Gera base fictícia para o portfólio
# (Varejo / E-commerce — dashboard de vendas e conversão)
#
# NENHUM dado real de cliente é usado aqui. Produtos, pedidos e
# métricas de funil são inteiramente inventados. Roda uma única vez
# para produzir data/cache/varejo.sqlite, que é o arquivo efetivamente
# publicado no shinyapps.io.
# ============================================================

suppressPackageStartupMessages({
  library(DBI); library(RSQLite); library(dplyr)
})

set.seed(20260810)  # reprodutibilidade

# ── Catálogo de produtos fictício ───────────────────────────────
CATEGORIAS <- c("Eletrônicos", "Casa e Decoração", "Moda", "Beleza", "Esporte e Lazer")

PRODUTOS <- tibble::tribble(
  ~nome,                        ~categoria,          ~preco_unit, ~custo_unit,
  "Fone Bluetooth Aero",        "Eletrônicos",         189.90,      98.00,
  "Carregador Rápido 30W",      "Eletrônicos",          69.90,      31.00,
  "Caixa de Som Portátil",      "Eletrônicos",         249.90,     132.00,
  "Smartwatch Fit 2",           "Eletrônicos",         399.90,     215.00,
  "Luminária de Mesa LED",      "Casa e Decoração",     89.90,      42.00,
  "Jogo de Panelas Antiaderente","Casa e Decoração",   329.90,     178.00,
  "Organizador de Gaveta Kit",  "Casa e Decoração",     44.90,      19.00,
  "Difusor de Aromas",          "Casa e Decoração",     79.90,      35.00,
  "Camiseta Básica Algodão",    "Moda",                 59.90,      24.00,
  "Jaqueta Corta-Vento",        "Moda",                219.90,     104.00,
  "Tênis Casual Urbano",        "Moda",                259.90,     129.00,
  "Óculos de Sol Polarizado",   "Moda",                149.90,      61.00,
  "Sérum Facial Vitamina C",    "Beleza",              109.90,      46.00,
  "Kit Skincare Noturno",       "Beleza",              179.90,      82.00,
  "Perfume Contratipo 100ml",   "Beleza",              139.90,      58.00,
  "Garrafa Térmica 1L",         "Esporte e Lazer",      99.90,      44.00,
  "Faixa Elástica Treino Kit",  "Esporte e Lazer",      74.90,      29.00,
  "Mochila Esportiva 25L",      "Esporte e Lazer",     179.90,      87.00
)
dim_produto <- PRODUTOS |>
  mutate(produto_id = sprintf("PRD-%02d", row_number()), .before = 1)

CANAIS <- c("Site Próprio", "Marketplace", "App Mobile", "Instagram Shopping")
CANAL_PESO   <- c(0.40, 0.30, 0.20, 0.10)

# ── Período: 9 meses, terminando no mês corrente do demo ───────
MESES <- seq(as.Date("2025-10-01"), as.Date("2026-06-01"), by = "month")
dias  <- seq(as.Date("2025-10-01"), as.Date("2026-06-30"), by = "day")

# Tendência de crescimento leve ao longo do período + sazonalidade
# semanal (fins de semana convertem mais) + ruído.
idx_dia   <- as.numeric(dias - min(dias))
tendencia <- 1 + idx_dia / max(idx_dia) * 0.35
dow       <- as.numeric(format(dias, "%u"))          # 1=seg ... 7=dom
peso_dow  <- ifelse(dow %in% c(6, 7), 1.25, 1.0)

# ── Funil diário (visitas → carrinho → checkout → compra) ──────
visitas_base <- round(rnorm(length(dias), mean = 520, sd = 70) * tendencia * peso_dow)
visitas_base <- pmax(visitas_base, 80)

fact_funil <- tibble::tibble(
  data     = dias,
  visitas  = visitas_base,
  carrinho = round(visitas * runif(length(dias), 0.08, 0.14)),
  checkout = NA_integer_,
  compra   = NA_integer_
)
fact_funil$checkout <- round(fact_funil$carrinho * runif(nrow(fact_funil), 0.55, 0.70))
fact_funil$compra   <- round(fact_funil$checkout * runif(nrow(fact_funil), 0.60, 0.78))

# ── Pedidos: um pedido por "compra" do funil, produto sorteado ──
n_pedidos <- sum(fact_funil$compra)
pedidos_por_dia <- fact_funil |> select(data, compra) |> filter(compra > 0)

fact_pedidos <- pedidos_por_dia |>
  tidyr::uncount(compra) |>
  mutate(
    pedido_id  = sprintf("PED-%06d", row_number()),
    produto_id = sample(dim_produto$produto_id, n(), replace = TRUE,
                         prob = c(14,10,9,7, 8,6,10,9, 12,7,8,9, 9,7,8, 8,9,7)),
    canal      = sample(CANAIS, n(), replace = TRUE, prob = CANAL_PESO),
    quantidade = sample(1:3, n(), replace = TRUE, prob = c(0.72, 0.22, 0.06))
  ) |>
  left_join(dim_produto |> select(produto_id, preco_unit), by = "produto_id") |>
  mutate(
    desconto_pct = sample(c(0, 0, 0, 0.05, 0.10, 0.15), n(), replace = TRUE,
                           prob = c(0.55, 0.1, 0.1, 0.1, 0.1, 0.05)),
    valor_unit  = round(preco_unit * (1 - desconto_pct), 2),
    valor_total = round(valor_unit * quantidade, 2)
  ) |>
  select(pedido_id, data, produto_id, canal, quantidade, valor_unit, valor_total)

# ── Grava SQLite ─────────────────────────────────────────────────
out_dir  <- file.path("data", "cache")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_path <- file.path(out_dir, "varejo.sqlite")
if (file.exists(out_path)) file.remove(out_path)

con <- dbConnect(RSQLite::SQLite(), out_path)
dbWriteTable(con, "dim_produto", dim_produto |> mutate(data_geracao = as.character(Sys.time())))
dbWriteTable(con, "fact_pedidos", fact_pedidos |> mutate(data = as.character(data)))
dbWriteTable(con, "fact_funil",   fact_funil   |> mutate(data = as.character(data)))
dbDisconnect(con)

cat("Base sintética de varejo gerada em:", out_path, "\n")
cat("Produtos:", nrow(dim_produto), "| Pedidos:", nrow(fact_pedidos),
    "| Dias de funil:", nrow(fact_funil), "\n")
