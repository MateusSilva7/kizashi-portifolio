# ============================================================
# app.R — BSB.STAY Painel Mestre — VERSÃO PORTFÓLIO / DEMONSTRAÇÃO
#
# Esta é uma versão pública de demonstração do projeto BSBStay.
# TODOS os dados (proprietários, imóveis, reservas, valores) são
# fictícios — gerados por gerar_dados_sinteticos.R. Nenhum dado real
# de cliente é usado ou acessado aqui: não há conexão com Google Drive,
# não há credenciais reais, o app lê apenas o SQLite sintético
# empacotado em data/cache/bsbstay.sqlite.
#
# Login de demonstração:
#   Usuário: demo
#   Senha:   demo2026
# ============================================================

# shiny::runApp() e o shinyapps.io sempre definem o working directory como
# a raiz do app antes de sourcear app.R — normalizePath(".") é o caminho
# robusto (sys.frame(1)$ofile é frágil e varia conforme o mecanismo de boot).
APP_ROOT <- normalizePath(".", winslash = "/", mustWork = FALSE)

# Aponta o cache para a pasta local do portfólio — sqlite_connect() em
# gdrive_public.R monta o caminho como $APP_CACHE_DIR/bsbstay.sqlite,
# então isso basta para carregar a base sintética sem tocar no Drive.
Sys.setenv(APP_CACHE_DIR = file.path(APP_ROOT, "data", "cache"))
Sys.setenv(APP_ROOT      = APP_ROOT)

# Dependências explícitas (garante detecção correta pelo rsconnect no
# deploy — pacotes usados só via `::` em arquivos sourceados nem sempre
# são detectados pelo scanner estático).
suppressPackageStartupMessages({
  library(shiny); library(later); library(dplyr); library(plotly); library(DT)
  library(shinycssloaders); library(DBI); library(RSQLite); library(readxl)
  library(lubridate); library(tidyr); library(janitor); library(digest)
})

addResourcePath("assets", APP_ROOT)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x

source(file.path(APP_ROOT, "R", "gdrive_public.R"), local = FALSE)

# ── Carrega a base sintética diretamente do SQLite empacotado ──────────
# Deliberadamente NÃO usa carregar_dados_app()/baixar_db_master_publico():
# esta versão nunca deve tentar acessar o Google Drive de produção.
APP_DATA_GLOBAL <<- tryCatch({
  con <- sqlite_connect()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  montar_objeto_app_sqlite(con)
}, error = function(e) {
  message("[Demo] Erro ao carregar base sintética: ", e$message)
  structure(list(), erro_msg = e$message)
})
APP_DATA_GLOBAL_TS <<- Sys.time()

# ── Credenciais de demonstração (hardcoded — app público, dados fictícios) ──
ADMIN_USER <- "demo"
ADMIN_PASS <- "demo2026"

trim_na <- function(x) {
  x <- trimws(as.character(x %||% ""))
  x[x %in% c("", "NA", "NaN")] <- NA_character_
  x
}
is_valid_cpf_mask  <- function(x) grepl("^\\d{3}\\.\\d{3}\\.\\d{3}-\\d{2}$",    trimws(x %||% ""))
is_valid_cnpj_mask <- function(x) grepl("^\\d{2}\\.\\d{3}\\.\\d{3}/\\d{4}-\\d{2}$", trimws(x %||% ""))
is_valid_doc_mask  <- function(x) is_valid_cpf_mask(x) || is_valid_cnpj_mask(x)
only_digits <- function(x) gsub("[^0-9]", "", as.character(x %||% ""))

auth_registry <- tryCatch({
  con <- sqlite_connect(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  dim_prop <- sqlite_read_table("dim_proprietario", con)
  dim_prop |>
    dplyr::transmute(
      owner_id = as.character(owner_id),
      cpf_cnpj = trim_na(cpf_cnpj),
      nome_proprietario = trim_na(nome_proprietario)
    ) |>
    dplyr::mutate(digits = only_digits(cpf_cnpj)) |>
    dplyr::filter(!is.na(cpf_cnpj), nzchar(digits)) |>
    dplyr::distinct(digits, .keep_all = TRUE)
}, error = function(e) data.frame(owner_id=character(), cpf_cnpj=character(),
                                  nome_proprietario=character(), digits=character()))

# ── CSS ──────────────────────────────────────────────────────
demo_css <- "
  *{box-sizing:border-box;}
  body{margin:0;font-family:'Inter',sans-serif;background:#08111f;}
  .demo-banner{background:linear-gradient(90deg,#7c3aed,#1a6ef7);color:#fff;
    text-align:center;padding:8px 12px;font-size:12.5px;font-weight:700;
    letter-spacing:.3px;}
  .demo-banner b{text-decoration:underline;}
  .auth-shell{min-height:calc(100vh - 34px);display:grid;grid-template-columns:400px 1fr;}
  .auth-side{background:linear-gradient(180deg,#07101d 0%,#0f1c2e 100%);padding:40px 32px;
    border-right:1px solid rgba(255,255,255,.06);display:flex;flex-direction:column;justify-content:space-between;}
  .auth-brand-top{display:flex;flex-direction:column;gap:18px;}
  .auth-logo-wrap{width:200px;max-width:100%;}
  .auth-logo{width:100%;height:auto;display:block;border-radius:12px;box-shadow:0 8px 28px rgba(0,0,0,.25);}
  .auth-badge{display:inline-flex;align-items:center;gap:8px;background:rgba(124,58,237,.15);
    color:#c4b5fd;border:1px solid rgba(124,58,237,.35);padding:7px 12px;border-radius:999px;
    font-size:12px;font-weight:700;width:max-content;}
  .auth-title{color:#fff;font-size:26px;line-height:1.1;font-weight:800;}
  .auth-sub{color:#8ea7c2;font-size:13px;line-height:1.6;max-width:300px;}
  .auth-foot{color:#6f87a3;font-size:11px;}
  .auth-main{display:flex;align-items:center;justify-content:center;padding:32px;
    background:radial-gradient(circle at top right,rgba(124,58,237,.18),transparent 28%),
               radial-gradient(circle at bottom left,rgba(26,110,247,.12),transparent 28%),#0b1322;}
  .auth-card{width:100%;max-width:420px;background:#fff;border-radius:18px;padding:28px 26px;
    box-shadow:0 18px 56px rgba(0,0,0,.28);border:1px solid #e5e9ef;}
  .auth-card h2{margin:0 0 6px 0;color:#0f1c2e;font-size:22px;font-weight:800;}
  .auth-card p{margin:0 0 16px 0;color:#6b7280;font-size:13px;line-height:1.5;}
  .auth-form .form-group{margin-bottom:12px !important;}
  .auth-form label{font-size:12px !important;font-weight:700 !important;color:#475569 !important;margin-bottom:5px;}
  .auth-form input{border:2px solid #e2e8f0 !important;border-radius:10px !important;
    height:44px !important;font-size:14px !important;padding:10px 12px !important;}
  .auth-form input:focus{border-color:#7c3aed !important;box-shadow:0 0 0 4px rgba(124,58,237,.10) !important;outline:none !important;}
  .auth-hint{margin-bottom:12px;color:#64748b;font-size:12px;line-height:1.5;
    background:#f5f3ff;border:1px solid #ddd6fe;border-radius:10px;padding:10px 12px;}
  .auth-hint b{color:#5b21b6;}
  .auth-btn{width:100%;height:44px;border:none;border-radius:10px;
    background:linear-gradient(90deg,#7c3aed 0%,#1a6ef7 100%);color:#fff;
    font-size:14px;font-weight:800;cursor:pointer;transition:opacity .15s;}
  .auth-btn:hover{opacity:.88;}
  .auth-err{margin-top:12px;background:#fff1f0;color:#991b1b;border:1px solid #fecaca;
    border-radius:10px;padding:10px 12px;font-size:13px;font-weight:600;}
  @media(max-width:860px){.auth-shell{grid-template-columns:1fr;}.auth-side{display:none;}}
"

demo_banner <- div(class = "demo-banner",
  "🔎 VERSÃO PORTFÓLIO — dados 100% fictícios, gerados para demonstração. ",
  "Login: ", tags$b("demo"), " / senha: ", tags$b("demo2026"))

tela_login <- fluidPage(
  tags$head(
    tags$title("BSB.STAY | Portfólio — Demonstração"),
    tags$link(rel="stylesheet",
              href="https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700;800&display=swap"),
    tags$style(HTML(demo_css))
  ),
  demo_banner,
  div(class = "auth-shell",
      div(class = "auth-side",
          div(class = "auth-brand-top",
              div(class = "auth-logo-wrap",
                  tags$img(src = "assets/marca_BSB_STAY_RS_10.jpg", class = "auth-logo", alt = "BSB Stay")),
              div(class = "auth-badge", "🧪 Ambiente de demonstração"),
              div(class = "auth-title", "BSB.STAY"),
              div(class = "auth-sub",
                  "Painel de gestão de aluguel por temporada — versão portfólio com dados fictícios. ",
                  "Acesse com as credenciais de demonstração ao lado.")),
          div(class = "auth-foot", "Projeto real em produção para uma administradora de imóveis. Dados sintéticos nesta versão.")),
      div(class = "auth-main",
          div(class = "auth-card auth-form",
              h2("Entrar"),
              p("Painel administrativo — visão completa (carteira, gerencial, insights)."),
              div(class = "auth-hint",
                  HTML(paste0(
                    "<b>Painel admin:</b> usuário <code>demo</code>, senha <code>demo2026</code>.<br>",
                    "<b>Painel do proprietário:</b> CPF <code>560.410.837-46</code> ",
                    "(qualquer senha) — mostra um imóvel em copropriedade."))),
              textInput("login_doc", "Usuário ou CPF/CNPJ fictício", placeholder = "demo"),
              passwordInput("login_pass", "Senha", placeholder = "demo2026"),
              actionButton("btn_login", "Acessar", class = "auth-btn"),
              uiOutput("login_msg"))))
)

ui <- uiOutput("root_ui")

server <- function(input, output, session) {

  rv <- reactiveValues(tela = "login", auth_ok = FALSE, role = NULL, doc = NULL,
                       owner_id = NULL, owner_name = NULL,
                       login_attempts = 0L, lockout_until = NULL)
  child_env <- reactiveVal(NULL)

  output$root_ui <- renderUI({
    switch(rv$tela,
           "app" = {
             e <- child_env()
             if (is.null(e)) div(style="padding:60px;text-align:center;font-family:Inter,sans-serif;color:#333;",
                                 "⏳ Carregando painel de demonstração...")
             else tagList(demo_banner, e$ui)
           },
           tela_login)
  })

  output$login_msg <- renderUI(NULL)

  observeEvent(input$btn_login, {
    if (!is.null(rv$lockout_until) && Sys.time() < rv$lockout_until) {
      mins <- ceiling(as.numeric(difftime(rv$lockout_until, Sys.time(), units = "mins")))
      output$login_msg <- renderUI(div(class="auth-err", paste0("⛔ Aguarde ", mins, " min.")))
      return()
    }
    doc  <- trim_na(input$login_doc)
    pass <- trimws(input$login_pass %||% "")

    if (identical(doc, ADMIN_USER) && identical(pass, ADMIN_PASS)) {
      rv$login_attempts <- 0L; rv$lockout_until <- NULL
      rv$auth_ok <- TRUE; rv$role <- "admin"; rv$owner_name <- "Demo (Admin)"; rv$tela <- "app"
      return()
    }

    # Login do proprietário: bate os dígitos do CPF/CNPJ digitado contra o
    # cadastro sintético (auth_registry). Base fictícia não tem senha real,
    # então qualquer senha não vazia é aceita — deixado explícito na UI.
    digits <- only_digits(doc)
    if (nzchar(digits) && nrow(auth_registry) > 0 && nzchar(pass)) {
      match_row <- auth_registry[auth_registry$digits == digits, , drop = FALSE]
      if (nrow(match_row) > 0) {
        rv$login_attempts <- 0L; rv$lockout_until <- NULL
        rv$auth_ok    <- TRUE
        rv$role       <- "owner"
        rv$doc        <- match_row$cpf_cnpj[1]
        rv$owner_id   <- match_row$owner_id[1]
        rv$owner_name <- match_row$nome_proprietario[1]
        rv$tela       <- "app"
        return()
      }
    }

    rv$login_attempts <- rv$login_attempts + 1L
    if (rv$login_attempts >= 5L) {
      rv$lockout_until <- Sys.time() + 60
      output$login_msg <- renderUI(div(class="auth-err", "⛔ Muitas tentativas. Aguarde 1 minuto."))
    } else {
      output$login_msg <- renderUI(div(class="auth-err",
        paste0("⚠ Use \"demo\"/\"demo2026\" (admin) ou o CPF de demonstração (proprietário). (",
               5L - rv$login_attempts, " tentativa(s) restante(s))")))
    }
  }, ignoreInit = TRUE)

  observeEvent(rv$auth_ok, {
    req(isTRUE(rv$auth_ok))
    if (!is.null(child_env())) return()

    session$userData$auth_role       <- rv$role
    session$userData$auth_doc        <- rv$doc
    session$userData$auth_owner_name <- rv$owner_name
    session$userData$auth_doc_type   <- if (is_valid_cnpj_mask(rv$doc %||% "")) "CNPJ" else "CPF"

    arquivo <- if (identical(rv$role, "owner")) "app_public.R" else "app_master.R"
    e <- new.env(parent = globalenv())
    ok <- tryCatch({ sys.source(file.path(APP_ROOT, arquivo), envir = e); TRUE },
                    error = function(err) {
                      message("[Demo] Erro ao carregar ", arquivo, ": ", err$message)
                      showNotification(paste("Erro ao carregar painel:", err$message), type = "error", duration = NULL)
                      FALSE
                    })
    if (!ok) return()
    child_env(e)
    if (exists("server", envir = e, inherits = FALSE)) e$server(input, output, session)
  }, ignoreInit = TRUE, once = TRUE)
}

shinyApp(ui, server)
