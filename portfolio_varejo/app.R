# ============================================================
# app.R — Painel de Vendas & Conversão (Varejo/E-commerce)
# VERSÃO PORTFÓLIO / DEMONSTRAÇÃO
#
# Todos os dados (produtos, pedidos, funil de conversão) são
# fictícios — gerados por gerar_dados_sinteticos.R. Nenhuma
# integração externa: o app lê apenas o SQLite sintético
# empacotado em data/cache/varejo.sqlite. Sem login — dashboard
# público de demonstração.
# ============================================================

suppressPackageStartupMessages({
  library(shiny); library(dplyr); library(plotly); library(DT); library(shinycssloaders)
})

APP_ROOT <- normalizePath(".", winslash = "/", mustWork = FALSE)
Sys.setenv(APP_CACHE_DIR = file.path(APP_ROOT, "data", "cache"))
source(file.path(APP_ROOT, "R", "data_helpers.R"), local = FALSE)

DADOS <- tryCatch({
  con <- sqlite_connect()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  carregar_dados_varejo(con)
}, error = function(e) {
  message("[Demo] Erro ao carregar base sintética: ", e$message)
  list(produtos = data.frame(), pedidos = data.frame(), funil = data.frame())
})

CORES <- c(primaria = "#1a6ef7", sucesso = "#00b388", alerta = "#d97706", roxo = "#7c3aed")

demo_css <- "
  *{box-sizing:border-box;}
  body{margin:0;font-family:'Inter',sans-serif;background:#f0f2f5;color:#1e2d3d;font-size:14px;}
  .demo-banner{background:linear-gradient(90deg,#1a6ef7,#7c3aed);color:#fff;text-align:center;
    padding:8px 12px;font-size:12.5px;font-weight:700;letter-spacing:.3px;}
  .hdr{background:#0a1622;padding:20px 32px;}
  .hdr-title{color:#f0f6ff;font-size:20px;font-weight:800;}
  .hdr-sub{color:#7d97b3;font-size:12px;margin-top:4px;}
  .kpi-row{display:grid;grid-template-columns:repeat(4,1fr);gap:14px;padding:24px 32px 0;}
  @media(max-width:1000px){.kpi-row{grid-template-columns:repeat(2,1fr);}}
  .kcard{background:#fff;border-radius:12px;padding:16px 18px;border:1px solid #e2e8f0;
    box-shadow:0 1px 4px rgba(0,0,0,.04);}
  .klbl{font-size:10px;font-weight:700;color:#6b7280;letter-spacing:.8px;text-transform:uppercase;}
  .kval{font-size:24px;font-weight:800;color:#0f1c2e;margin-top:6px;}
  .ksub{font-size:11px;color:#8ea7c2;margin-top:4px;}
  .body-wrap{padding:24px 32px 48px;}
  .panel{background:#fff;border-radius:12px;padding:20px 24px;border:1px solid #e2e8f0;
    box-shadow:0 1px 4px rgba(0,0,0,.04);margin-bottom:20px;}
  .panel h3{margin:0 0 14px;font-size:14px;font-weight:800;color:#0f1c2e;}
  .funnel-step{display:flex;align-items:center;gap:14px;padding:10px 0;
    border-bottom:1px solid #f0f2f5;}
  .funnel-step:last-child{border-bottom:none;}
  .funnel-lbl{width:140px;font-size:12.5px;font-weight:700;color:#374151;flex-shrink:0;}
  .funnel-bar-wrap{flex:1;background:#f0f2f5;border-radius:6px;height:26px;position:relative;}
  .funnel-bar{height:100%;border-radius:6px;background:linear-gradient(90deg,#1a6ef7,#7c3aed);
    display:flex;align-items:center;padding:0 10px;color:#fff;font-size:11.5px;font-weight:700;
    white-space:nowrap;}
  .funnel-conv{width:80px;text-align:right;font-size:11.5px;color:#6b7280;flex-shrink:0;}
  .nav-tabs>li>a{font-weight:700;color:#374151;}
  .nav-tabs>li.active>a{color:#1a6ef7 !important;}
"

ui <- fluidPage(
  tags$head(
    tags$title("Varejo — Painel de Vendas (Portfólio)"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700;800&display=swap"),
    tags$style(HTML(demo_css))
  ),
  div(class = "demo-banner",
      "🔎 VERSÃO PORTFÓLIO — dados 100% fictícios, gerados para demonstração. Dashboard público, sem login."),
  div(class = "hdr",
      div(class = "hdr-title", "🛒 Painel de Vendas & Conversão"),
      div(class = "hdr-sub", "Loja de e-commerce fictícia — visão de receita, funil e produtos")),
  uiOutput("kpi_row"),
  div(class = "body-wrap",
      tabsetPanel(
        tabPanel("Receita & Ticket Médio",
                 br(),
                 div(class = "panel",
                     h3("Receita mensal"),
                     withSpinner(plotlyOutput("plot_receita_mensal", height = "340px"), color = "#1a6ef7")),
                 div(class = "panel",
                     h3("Ticket médio por mês"),
                     withSpinner(plotlyOutput("plot_ticket_mensal", height = "300px"), color = "#1a6ef7"))
        ),
        tabPanel("Funil de Conversão",
                 br(),
                 div(class = "panel",
                     h3("Funil — período completo"),
                     uiOutput("funil_ui")),
                 div(class = "panel",
                     h3("Taxa de conversão (visita → compra) por mês"),
                     withSpinner(plotlyOutput("plot_conversao_mensal", height = "300px"), color = "#1a6ef7"))
        ),
        tabPanel("Top Produtos",
                 br(),
                 div(class = "panel",
                     h3("Receita por categoria"),
                     withSpinner(plotlyOutput("plot_categoria", height = "300px"), color = "#1a6ef7")),
                 div(class = "panel",
                     h3("Ranking de produtos"),
                     withSpinner(DTOutput("tbl_produtos"), color = "#1a6ef7"))
        )
      ))
)

server <- function(input, output, session) {

  pedidos <- DADOS$pedidos
  funil   <- DADOS$funil

  output$kpi_row <- renderUI({
    receita_total <- sum(pedidos$valor_total, na.rm = TRUE)
    n_pedidos     <- nrow(pedidos)
    ticket_medio  <- if (n_pedidos > 0) receita_total / n_pedidos else 0
    conv_geral    <- if (sum(funil$visitas) > 0) sum(funil$compra) / sum(funil$visitas) * 100 else 0

    div(class = "kpi-row",
        div(class = "kcard", div(class = "klbl", "Receita Total"),
            div(class = "kval", s_brl_compact(receita_total)),
            div(class = "ksub", "últimos 9 meses (demo)")),
        div(class = "kcard", div(class = "klbl", "Pedidos"),
            div(class = "kval", format(n_pedidos, big.mark = ".")),
            div(class = "ksub", "pedidos concluídos")),
        div(class = "kcard", div(class = "klbl", "Ticket Médio"),
            div(class = "kval", brl(ticket_medio)),
            div(class = "ksub", "por pedido")),
        div(class = "kcard", div(class = "klbl", "Conversão Geral"),
            div(class = "kval", fmt_pct(conv_geral)),
            div(class = "ksub", "visitas → compra")))
  })

  # ── Receita & Ticket Médio ──────────────────────────────────
  receita_mensal <- pedidos |>
    group_by(mes) |>
    summarise(receita = sum(valor_total), pedidos = n(), .groups = "drop") |>
    mutate(ticket = receita / pedidos) |>
    arrange(mes)

  output$plot_receita_mensal <- renderPlotly({
    plot_ly(receita_mensal, x = ~fmt_mes_pt(mes), y = ~receita, type = "bar",
            marker = list(color = CORES["primaria"]),
            text = ~brl_compact(receita), textposition = "outside",
            hovertemplate = "%{x}<br>Receita: R$ %{y:,.2f}<extra></extra>") |>
      layout(xaxis = list(title = "", categoryorder = "array",
                           categoryarray = fmt_mes_pt(receita_mensal$mes)),
             yaxis = list(title = "Receita (R$)"), margin = list(t = 10))
  })

  output$plot_ticket_mensal <- renderPlotly({
    plot_ly(receita_mensal, x = ~fmt_mes_pt(mes), y = ~ticket, type = "scatter", mode = "lines+markers",
            line = list(color = CORES["roxo"], width = 3),
            marker = list(color = CORES["roxo"], size = 8),
            hovertemplate = "%{x}<br>Ticket médio: R$ %{y:,.2f}<extra></extra>") |>
      layout(xaxis = list(title = "", categoryorder = "array",
                           categoryarray = fmt_mes_pt(receita_mensal$mes)),
             yaxis = list(title = "Ticket médio (R$)"), margin = list(t = 10))
  })

  # ── Funil de Conversão ──────────────────────────────────────
  output$funil_ui <- renderUI({
    tot <- funil |>
      summarise(visitas = sum(visitas), carrinho = sum(carrinho),
                checkout = sum(checkout), compra = sum(compra))
    etapas <- tibble::tibble(
      lbl = c("Visitas", "Adicionou ao carrinho", "Iniciou checkout", "Compra concluída"),
      val = c(tot$visitas, tot$carrinho, tot$checkout, tot$compra)
    )
    max_val <- max(etapas$val)
    tagList(lapply(seq_len(nrow(etapas)), function(i) {
      pct_largura <- max(round(etapas$val[i] / max_val * 100), 4)
      pct_conv <- if (i == 1) 100 else round(etapas$val[i] / etapas$val[1] * 100, 1)
      div(class = "funnel-step",
          div(class = "funnel-lbl", etapas$lbl[i]),
          div(class = "funnel-bar-wrap",
              div(class = "funnel-bar", style = paste0("width:", pct_largura, "%;"),
                  format(etapas$val[i], big.mark = "."))),
          div(class = "funnel-conv", paste0(pct_conv, "%")))
    }))
  })

  conv_mensal <- funil |>
    group_by(mes) |>
    summarise(visitas = sum(visitas), compra = sum(compra), .groups = "drop") |>
    mutate(conversao = compra / visitas * 100) |>
    arrange(mes)

  output$plot_conversao_mensal <- renderPlotly({
    plot_ly(conv_mensal, x = ~fmt_mes_pt(mes), y = ~conversao, type = "scatter", mode = "lines+markers",
            line = list(color = CORES["sucesso"], width = 3),
            marker = list(color = CORES["sucesso"], size = 8),
            hovertemplate = "%{x}<br>Conversão: %{y:.1f}%<extra></extra>") |>
      layout(xaxis = list(title = "", categoryorder = "array",
                           categoryarray = fmt_mes_pt(conv_mensal$mes)),
             yaxis = list(title = "Conversão (%)"), margin = list(t = 10))
  })

  # ── Top Produtos ─────────────────────────────────────────────
  receita_categoria <- pedidos |>
    group_by(categoria) |>
    summarise(receita = sum(valor_total), .groups = "drop") |>
    arrange(desc(receita))

  output$plot_categoria <- renderPlotly({
    plot_ly(receita_categoria, labels = ~categoria, values = ~receita, type = "pie", hole = 0.5,
            marker = list(colors = c("#1a6ef7", "#7c3aed", "#00b388", "#d97706", "#e03e3e")),
            hovertemplate = "%{label}<br>R$ %{value:,.2f} (%{percent})<extra></extra>") |>
      layout(margin = list(t = 10))
  })

  ranking_produtos <- pedidos |>
    group_by(produto_id, nome, categoria) |>
    summarise(unidades = sum(quantidade), receita = sum(valor_total),
              lucro = sum(lucro), .groups = "drop") |>
    arrange(desc(receita)) |>
    transmute(Produto = nome, Categoria = categoria, Unidades = unidades,
              Receita = brl(receita), Lucro = brl(lucro))

  output$tbl_produtos <- renderDT({
    datatable(ranking_produtos, rownames = FALSE, options = list(pageLength = 10, dom = "tip"))
  })
}

shinyApp(ui, server)
