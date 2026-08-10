# ============================================================
# data_helpers.R — camada de dados do dashboard de Varejo (portfólio)
# Equivalente enxuto do gdrive_public.R usado nos outros demos: só lê
# o SQLite sintético local, sem nenhuma integração externa.
# ============================================================

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x

# Vetorizada — segura para uso em dplyr::mutate/transmute sobre colunas inteiras.
brl <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  ifelse(is.na(v), "R$ —",
         paste0("R$ ", formatC(v, format = "f", digits = 2, big.mark = ".", decimal.mark = ",")))
}

# Escalar — para KPI cards (renderUI), que recebem 1 valor.
s_brl <- function(x) {
  v <- suppressWarnings(as.numeric(x[1]))
  if (is.na(v)) return("R$ —")
  paste0("R$ ", formatC(v, format = "f", digits = 2, big.mark = ".", decimal.mark = ","))
}

# Vetorizada — segura para uso em plot_ly(text = ~brl_compact(coluna)) etc.
brl_compact <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  ifelse(is.na(v), "R$ —",
         ifelse(abs(v) >= 1e6,
                paste0("R$ ", formatC(v / 1e6, format = "f", digits = 2, decimal.mark = ","), "M"),
                ifelse(abs(v) >= 1e3,
                       paste0("R$ ", formatC(v / 1e3, format = "f", digits = 1, decimal.mark = ","), "k"),
                       paste0("R$ ", formatC(v, format = "f", digits = 2, big.mark = ".", decimal.mark = ",")))))
}

# Escalar — para KPI cards (renderUI/kcard), que recebem 1 valor.
s_brl_compact <- function(x) {
  v <- suppressWarnings(as.numeric(x[1]))
  if (is.na(v)) return("R$ —")
  if (abs(v) >= 1e6) paste0("R$ ", formatC(v / 1e6, format = "f", digits = 2, decimal.mark = ","), "M")
  else if (abs(v) >= 1e3) paste0("R$ ", formatC(v / 1e3, format = "f", digits = 1, decimal.mark = ","), "k")
  else brl(v)
}

fmt_pct <- function(x, decimals = 1) {
  v <- suppressWarnings(as.numeric(x[1]))
  if (is.na(v)) return("—")
  paste0(formatC(round(v, decimals), format = "f", digits = decimals, decimal.mark = ","), "%")
}

fmt_mes_pt <- function(data_str) {
  meses <- c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez")
  d <- as.Date(paste0(data_str, "-01"))
  paste0(meses[as.integer(format(d, "%m"))], "/", format(d, "%Y"))
}

sqlite_path <- function() {
  cache_dir <- Sys.getenv("APP_CACHE_DIR", file.path("data", "cache"))
  file.path(cache_dir, "varejo.sqlite")
}

sqlite_connect <- function() {
  DBI::dbConnect(RSQLite::SQLite(), sqlite_path())
}

# ── Monta os objetos que o app consome, a partir do SQLite ─────
carregar_dados_varejo <- function(con) {
  produtos <- DBI::dbGetQuery(con, "SELECT * FROM dim_produto")
  pedidos  <- DBI::dbGetQuery(con, "SELECT * FROM fact_pedidos")
  funil    <- DBI::dbGetQuery(con, "SELECT * FROM fact_funil")

  pedidos <- pedidos |>
    dplyr::mutate(data = as.Date(data)) |>
    dplyr::left_join(produtos |> dplyr::select(produto_id, nome, categoria, custo_unit),
                      by = "produto_id") |>
    dplyr::mutate(
      mes    = format(data, "%Y-%m"),
      lucro  = valor_total - custo_unit * quantidade
    )

  funil <- funil |> dplyr::mutate(data = as.Date(data), mes = format(data, "%Y-%m"))

  list(produtos = produtos, pedidos = pedidos, funil = funil)
}
