# ============================================================
# MIRAI OKR - app.R  v2  (Dashboard)
# ============================================================

suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(plotly)
  library(DBI)
  library(RSQLite)
  library(DT)
})

source("modules/database.R")
init_database()
# pm_init_tables() não é chamado aqui — a tela Portfólio permanece oculta
# nesta versão de demonstração e sua tabela guardaria nomes reais de gestores.
PM_BLUE   <- "#3271FE"; PM_GREEN <- "#18B884"
PM_YELLOW <- "#F5A623"; PM_RED   <- "#FF3B4E"

# Objetivos estratégicos (demo fictícia — Portfólio/PMO não roteado nesta versão)
OBJS_MIRAI <- c(
  "C - Elevar a satisfação dos Clientes",
  "F - Crescer receita com saúde Financeira",
  "P - Otimizar Processos e prazos operacionais",
  "G - Desenvolver e reter talentos (Gente)",
  "I - Investir em Inovação e novos produtos"
)

AREAS_PMO <- c("GTM","OPS","Branding","HT","Tech & Data","Corp Ops")

STATUS_PMO <- c("Aguardando","No prazo","Em risco","Atrasado","Concluído")

# Score contribuição projeto × objetivo (1-4) — por código do projeto
pm_make_score_matrix <- function(projetos_df) {
  n   <- nrow(projetos_df)
  mat <- matrix(0L, nrow=n, ncol=5,
                dimnames=list(projetos_df$codigo, OBJS_MIRAI))
  s <- function(cod, v) {
    i <- which(projetos_df$codigo == cod)
    if (length(i)) mat[i,] <<- v
  }
  s("1.1",c(2L,4L,4L,1L,2L)); s("1.2",c(2L,4L,4L,1L,2L)); s("1.3",c(2L,3L,4L,1L,2L))
  s("1.4",c(3L,4L,4L,1L,3L)); s("1.5",c(2L,4L,4L,1L,2L)); s("1.6",c(2L,4L,3L,1L,2L))
  s("1.7",c(2L,3L,3L,1L,2L)); s("1.8",c(2L,4L,3L,1L,2L)); s("1.9",c(2L,4L,4L,2L,1L))
  s("2.1",c(2L,4L,3L,3L,4L)); s("2.2",c(2L,3L,2L,2L,3L)); s("2.3",c(2L,3L,2L,2L,3L))
  s("2.4",c(3L,4L,3L,2L,3L)); s("2.5",c(2L,4L,3L,2L,3L)); s("2.6",c(2L,2L,2L,4L,2L))
  s("2.7",c(2L,2L,2L,4L,3L))
  s("3.1",c(3L,3L,4L,2L,3L)); s("3.2",c(3L,3L,4L,2L,3L)); s("3.3",c(4L,3L,4L,2L,3L))
  s("3.4",c(3L,3L,4L,2L,3L)); s("3.5",c(2L,3L,4L,2L,2L)); s("3.6",c(4L,2L,3L,2L,3L))
  s("3.7",c(4L,2L,3L,2L,2L)); s("3.8",c(4L,3L,3L,2L,3L)); s("3.9",c(2L,2L,2L,4L,2L))
  s("4.1",c(1L,1L,1L,4L,2L)); s("4.2",c(1L,2L,2L,3L,3L)); s("4.3",c(1L,2L,2L,4L,1L))
  s("4.4",c(2L,2L,2L,4L,2L)); s("4.5",c(1L,2L,2L,4L,2L)); s("4.6",c(1L,1L,1L,4L,2L))
  s("4.7",c(1L,2L,3L,4L,1L)); s("4.8",c(2L,2L,2L,4L,3L)); s("4.9",c(2L,2L,2L,4L,2L))
  s("4.10",c(1L,1L,1L,3L,1L)); s("4.11",c(1L,1L,1L,4L,1L))
  s("5.1",c(3L,2L,2L,3L,4L)); s("5.2",c(4L,3L,3L,3L,4L)); s("5.3",c(3L,2L,2L,3L,4L))
  s("5.4",c(4L,4L,3L,3L,4L)); s("5.5",c(3L,4L,3L,3L,4L)); s("5.6",c(4L,4L,4L,2L,4L))
  s("5.7",c(3L,4L,4L,2L,4L)); s("5.8",c(2L,2L,3L,2L,4L)); s("5.9",c(2L,3L,3L,3L,4L))
  s("5.10",c(2L,3L,3L,2L,4L)); s("5.11",c(2L,3L,2L,3L,4L)); s("5.12",c(2L,2L,2L,4L,4L))
  s("6.1",c(1L,4L,2L,2L,2L)); s("6.2",c(1L,3L,2L,2L,1L)); s("6.3",c(1L,3L,2L,2L,1L))
  s("6.4",c(1L,3L,2L,2L,2L)); s("6.5",c(1L,4L,2L,2L,2L)); s("6.6",c(1L,2L,2L,2L,2L))
  s("6.7",c(2L,3L,3L,2L,3L)); s("6.8",c(1L,2L,1L,3L,1L)); s("6.9",c(1L,2L,1L,3L,1L))
  mat
}

# CSS incremental do portfólio (prefixo pm-)
PORTFOLIO_CSS <- "
.pm-panel-tabs .nav-tabs{border-bottom:2px solid #E8EBF5;margin-bottom:18px;}
.pm-panel-tabs .nav-tabs>li>a{font-family:'Manrope',sans-serif;font-size:12px;
  font-weight:700;color:#6B7080;border:none;border-radius:0;padding:8px 18px;
  border-bottom:2px solid transparent;margin-bottom:-2px;}
.pm-panel-tabs .nav-tabs>li.active>a,
.pm-panel-tabs .nav-tabs>li.active>a:focus,
.pm-panel-tabs .nav-tabs>li.active>a:hover{
  color:#3271FE;border-bottom:2px solid #3271FE;background:transparent;
  border-top:none;border-left:none;border-right:none;}
.pm-kpi-row{display:grid;grid-template-columns:repeat(4,1fr);gap:14px;margin-bottom:18px;}
@media(max-width:1100px){.pm-kpi-row{grid-template-columns:repeat(2,1fr);}}
.pm-kcard{background:#fff;border-radius:12px;padding:16px 20px;border:1px solid #E8EBF5;
  box-shadow:0 1px 4px rgba(0,0,0,.04);position:relative;overflow:hidden;}
.pm-kcard::before{content:'';position:absolute;top:0;left:0;right:0;height:3px;border-radius:12px 12px 0 0;}
.pm-kcard.pk-total::before{background:#3271FE;}
.pm-kcard.pk-ok::before{background:#18B884;}
.pm-kcard.pk-risk::before{background:#F5A623;}
.pm-kcard.pk-late::before{background:#FF3B4E;}
.pm-kcard .pk-lbl{font-size:10px;font-weight:700;color:#6B7080;letter-spacing:.9px;
  text-transform:uppercase;margin-bottom:8px;}
.pm-kcard .pk-val{font-size:28px;font-weight:800;color:#1B1B1C;line-height:1;}
.pm-kcard .pk-sub{font-size:11px;color:#A0A6B8;margin-top:5px;font-weight:500;}
.pm-kcard.pk-ok .pk-val{color:#18B884;}
.pm-kcard.pk-risk .pk-val{color:#F5A623;}
.pm-kcard.pk-late .pk-val{color:#FF3B4E;}
.pm-fbar{background:#fff;padding:12px 20px;border-radius:10px;border:1px solid #E8EBF5;
  margin-bottom:14px;display:flex;gap:14px;align-items:flex-end;flex-wrap:wrap;}
.pm-fbar-lbl{font-size:10px;font-weight:700;color:#6B7080;text-transform:uppercase;
  letter-spacing:.6px;margin-bottom:4px;}
.pm-alerta-chip{display:inline-flex;align-items:center;gap:4px;padding:2px 8px;
  border-radius:5px;font-size:10px;font-weight:800;letter-spacing:.04em;}
.pm-alerta-fis{background:rgba(245,166,35,.1);color:#F5A623;}
.pm-alerta-orc{background:rgba(255,59,78,.1);color:#FF3B4E;}
.pm-heat-wrap{overflow-x:auto;}
.pm-total-row{background:#F5F6FA;border-radius:8px;padding:10px 14px;display:flex;
  gap:24px;align-items:center;flex-wrap:wrap;margin-top:14px;border:1px solid #E8EBF5;
  font-size:12px;font-weight:700;color:#1B1B1C;}
.pm-total-row .pt-lbl{color:#6B7080;font-weight:600;}
.pm-atualizar-bar{display:flex;align-items:center;gap:10px;margin-bottom:14px;}
.pm-id-badge{display:inline-block;background:#EEF3FF;color:#3271FE;border-radius:4px;
  font-size:10px;font-weight:800;padding:1px 6px;margin-right:6px;letter-spacing:.03em;}
.pm-prazo-tag{display:inline-block;background:#F5F6FA;color:#6B7080;border-radius:4px;
  font-size:10px;font-weight:700;padding:1px 6px;border:1px solid #E8EBF5;}
.pm-orcamento-total{background:linear-gradient(135deg,#1742AD 0%,#3271FE 100%);
  border-radius:12px;padding:16px 24px;color:#fff;margin-bottom:14px;
  display:flex;gap:32px;align-items:center;flex-wrap:wrap;}
.pm-orcamento-total .pot-lbl{font-size:10px;font-weight:700;opacity:.7;
  text-transform:uppercase;letter-spacing:.08em;margin-bottom:4px;}
.pm-orcamento-total .pot-val{font-size:20px;font-weight:800;line-height:1;}
/* modal de projeto */
.pm-modal-grid{display:grid;grid-template-columns:1fr 1fr;gap:12px;}
.pm-modal-grid .form-group{margin-bottom:8px;}
.pm-modal-grid label{font-size:11px;font-weight:700;color:#6B7080;
  text-transform:uppercase;letter-spacing:.05em;}
.pm-modal-full{grid-column:1/-1;}
.pm-lancamentos-tbl{font-size:12px;}
.pm-lancamentos-tbl td,.pm-lancamentos-tbl th{padding:6px 10px;vertical-align:middle;}
.pm-btn-acao{font-size:11px;padding:3px 10px;border-radius:5px;border:1px solid;
  cursor:pointer;font-weight:700;background:#fff;}
.pm-btn-edit{color:#3271FE;border-color:#3271FE;}
.pm-btn-del{color:#FF3B4E;border-color:#FF3B4E;}
.pm-btn-lanc{color:#18B884;border-color:#18B884;}
"
# ── Cores por objetivo ─────────────────────────────────────
OBJ_CORES  <- c("#3271FE","#FF5460","#663B8E","#FF9E62","#34C3D0")
OBJ_LTRS   <- c("C","F","P","G","I")
OBJ_SHORT  <- c("Clientes","Financeiro","Processos","Pessoas","Inovação")

# Pipeline de renovação KR6 (atualizar quando houver mudança)
# ── Ano de referência estratégico ──────────────────────────
ANO_REF <- 2026

# ── helpers gerais ─────────────────────────────────────────
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x
}

status_cor <- function(st) {
  switch(st %||% "nd",
         verde    = "#18B884", amarelo = "#F5A623",
         vermelho = "#FF3B4E", "#A0A6B8")
}

status_label <- function(st) {
  switch(st %||% "nd",
         verde    = "No Alvo",
         amarelo  = "Em Risco",
         vermelho = "Critico",
         "Sem dados")
}

status_badge_cls <- function(st) {
  switch(st %||% "nd",
         verde    = "sbadge sb-verde",
         amarelo  = "sbadge sb-amarelo",
         vermelho = "sbadge sb-verm",
         "sbadge sb-nd")
}

empty_state <- function(mensagem, acao = NULL) {
  div(style = "text-align:center;padding:32px 16px;color:#A0A6B8",
      div(style = "font-size:13px;font-weight:500;margin-bottom:6px", mensagem),
      if (!is.null(acao)) acao)
}

prog_bar <- function(pct, st = "nd") {
  pct <- min(max(pct %||% 0, 0), 100)
  div(class = "pb-wrap",
      div(class = "pb-fill",
          style = paste0("width:", pct, "%;background:", status_cor(st), ";")))
}

# ── SVG Logo ───────────────────────────────────────────────
LOGO_SVG <- '
<svg viewBox="80 0 990 260" xmlns="http://www.w3.org/2000/svg"
     style="width:130px;height:auto;display:block;">
  <path fill="#fff" d="M282.36,107c17.44,0,31.28,5.29,41.52,15.87,10.4,10.58,15.6,25.27,15.6,44.07v82.1h-42.78v-76.3c0-9.07-2.43-16.03-7.3-20.9-4.7-5.04-11.24-7.55-19.63-7.55s-15.01,2.52-19.88,7.55c-4.7,4.87-7.04,11.84-7.04,20.9v76.3h-42.77v-76.3c0-9.07-2.43-16.03-7.3-20.9-4.7-5.04-11.24-7.55-19.63-7.55s-15.01,2.52-19.88,7.55c-4.7,4.87-7.05,11.84-7.05,20.9v76.3h-43.03v-140.52h43.03v17.63c4.36-5.88,10.06-10.49,17.11-13.85,7.05-3.53,15.01-5.29,23.9-5.29,10.57,0,19.96,2.27,28.18,6.8,8.39,4.53,14.93,11,19.63,19.39,4.87-7.72,11.49-14.02,19.88-18.89,8.39-4.87,17.53-7.3,27.43-7.3Z"/>
  <path fill="#fff" d="M405.05,108.5v140.52h-43.03v-140.52h43.03Z"/>
  <path fill="#fff" d="M471.7,131.9c5.03-7.72,11.32-13.77,18.87-18.13,7.55-4.53,15.94-6.8,25.16-6.8v45.58h-11.83c-10.74,0-18.79,2.35-24.15,7.05-5.37,4.53-8.05,12.59-8.05,24.18v65.22h-43.03v-140.52h43.03v23.42Z"/>
  <path fill="#fff" d="M520.2,178.5c0-14.44,2.68-27.11,8.05-38.03,5.54-10.91,13-19.31,22.39-25.18,9.39-5.88,19.88-8.81,31.45-8.81,9.9,0,18.53,2.01,25.92,6.04,7.55,4.03,13.34,9.32,17.36,15.86v-19.89h43.03v140.52h-43.03v-19.89c-4.19,6.55-10.07,11.84-17.61,15.87-7.38,4.03-16.02,6.04-25.92,6.04-11.41,0-21.81-2.94-31.2-8.81-9.39-6.04-16.86-14.52-22.39-25.43-5.37-11.08-8.05-23.84-8.05-38.28ZM625.38,178.7c0-10.74-3.02-19.22-9.06-25.43-5.87-6.21-13.09-9.32-21.64-9.32s-15.85,3.11-21.89,9.32c-5.87,6.04-8.81,14.44-8.81,25.18s2.94,19.31,8.81,25.69c6.04,6.21,13.33,9.32,21.89,9.32s15.77-3.11,21.64-9.32c6.04-6.21,9.06-14.69,9.06-25.43Z"/>
  <path fill="#fff" d="M735.01,108.5v140.52h-43.03v-140.52h43.03Z"/>
  <path fill="#3271FE" d="M1061.03,12.42h-43.64l-127.82,126.27v43.65h43.65l127.82-126.26v-43.65Z"/>
  <circle fill="#3271FE" cx="810.66" cy="44.14" r="31.8"/>
  <path fill="#3271FE" d="M950.35,12.42h-43.64l-127.82,126.27v43.65h43.65l127.82-126.26v-43.65Z"/>
</svg>'

# ── CSS ────────────────────────────────────────────────────
APP_CSS <- "
/* ═══════════════════════════════════════════════════════
   MIRAI RAE Dashboard — Design System
   Identidade: Manrope + paleta MIRAI original
   Inspiração estrutural: Qulture Rocks, Lattice, Leapsome
   ═══════════════════════════════════════════════════════ */
*{box-sizing:border-box;margin:0;padding:0;}
body{font-family:'Manrope',sans-serif;background:#F2F4F8;color:#1B1B1C;font-size:14px;}
a{color:inherit;text-decoration:none;}
.form-group{margin-bottom:0!important;}
label{font-size:11px!important;font-weight:700!important;color:#6B7080!important;}

/* ── SIDEBAR MIRAI ──────────────────────────────────────── */
.sidebar{width:220px;min-height:100vh;
  background:linear-gradient(180deg,#0C1F6B 0%,#0F2878 55%,#1742AD 100%);
  display:flex;flex-direction:column;position:fixed;left:0;top:0;bottom:0;
  z-index:100;overflow-y:auto;}
.sb-logo{padding:18px 18px 16px;border-bottom:1px solid rgba(255,255,255,.07);display:flex;align-items:center;}
.sb-nav{padding:10px 8px;flex:1;}
.sb-label{font-size:9px;font-weight:800;letter-spacing:.18em;
  color:rgba(255,255,255,.28);padding:0 10px;margin:16px 0 4px;
  text-transform:uppercase;display:block;}
.sb-item{display:flex;align-items:center;gap:9px;padding:8px 10px;border-radius:7px;
  color:rgba(255,255,255,.52);font-size:12px;font-weight:500;cursor:pointer;
  transition:all .14s;margin-bottom:1px;border:1px solid transparent;
  background:none;width:100%;text-align:left;font-family:'Manrope',sans-serif;
  letter-spacing:.01em;}
.sb-item:hover{background:rgba(255,255,255,.06);color:rgba(255,255,255,.88);}
.sb-item.active{background:rgba(50,113,254,.2);color:#fff;font-weight:700;
  border-color:rgba(50,113,254,.3);}
.sb-icon{width:26px;height:26px;border-radius:6px;display:flex;align-items:center;
  justify-content:center;font-size:8.5px;font-weight:900;letter-spacing:.02em;
  flex-shrink:0;color:#fff;}
.sb-item.active .sb-icon{background:#3271FE;}
.sb-item:not(.active) .sb-icon{background:rgba(255,255,255,.05);}
.sb-badge{margin-left:auto;background:#FF5460;color:#fff;font-size:9px;
  font-weight:800;padding:1px 6px;border-radius:99px;min-width:18px;text-align:center;}
.sb-footer{padding:12px 14px 18px;border-top:1px solid rgba(255,255,255,.07);}
.sb-user{display:flex;align-items:center;gap:9px;padding:7px 6px;border-radius:7px;cursor:pointer;}
.sb-user:hover{background:rgba(255,255,255,.06);}
.sb-avatar{width:28px;height:28px;border-radius:50%;background:#3271FE;
  display:flex;align-items:center;justify-content:center;font-size:10px;font-weight:800;color:#fff;}
.sb-uname{font-size:11.5px;font-weight:700;color:#fff;}
.sb-urole{font-size:10px;color:rgba(255,255,255,.38);}

/* ── MAIN AREA ──────────────────────────────────────────── */
.main{margin-left:220px;min-height:100vh;display:flex;flex-direction:column;}

/* ── TOPBAR ─────────────────────────────────────────────── */
.topbar{background:#fff;border-bottom:1px solid #E2E6EF;padding:0 26px;height:54px;
  display:flex;align-items:center;gap:14px;position:sticky;top:0;z-index:50;
  flex-shrink:0;box-shadow:0 1px 0 #E2E6EF;}
.tb-title{font-size:15px;font-weight:800;color:#1B1B1C;line-height:1;}
.tb-crumb{font-size:10px;color:#A0A6B8;margin-top:2px;letter-spacing:.01em;}
.tb-crumb span{color:#3271FE;font-weight:700;}
.tb-ts{font-size:10px;color:#A0A6B8;font-weight:500;white-space:nowrap;
  padding:3px 8px;background:#F2F4F8;border-radius:5px;}
.tb-spacer{flex:1;}
.tb-btn{background:#3271FE;color:#fff;border:none;border-radius:7px;padding:6px 14px;
  font-family:'Manrope',sans-serif;font-size:11px;font-weight:700;cursor:pointer;
  transition:background .13s;letter-spacing:.03em;}
.tb-btn:hover{background:#1742AD;}
.tb-ghost{background:none;border:1.5px solid #E2E6EF;border-radius:7px;padding:5px 12px;
  font-family:'Manrope',sans-serif;font-size:11px;font-weight:600;color:#6B7080;cursor:pointer;}
.tb-ghost:hover{border-color:#3271FE;color:#3271FE;}

/* ── FILTER BAR ─────────────────────────────────────────── */
.fbar{background:#fff;padding:7px 26px;border-bottom:1px solid #E2E6EF;
  display:flex;gap:14px;align-items:center;flex-wrap:wrap;
  position:sticky;top:54px;z-index:49;}
.fbar-lbl{font-size:9.5px;color:#A0A6B8;font-weight:700;letter-spacing:.1em;
  text-transform:uppercase;white-space:nowrap;}

/* ── CONTENT ─────────────────────────────────────────────── */
.content{padding:20px 26px 60px;flex:1;}

/* ── SECTION HEADERS ─────────────────────────────────────── */
.sec{font-size:9.5px;font-weight:800;color:#A0A6B8;letter-spacing:1.8px;
  text-transform:uppercase;margin:22px 0 10px;display:flex;align-items:center;gap:8px;}
.sec::after{content:'';flex:1;height:1px;background:#E2E6EF;}
.sec:first-child{margin-top:0;}

/* ── KPI GRID ────────────────────────────────────────────── */
.kgrid{display:grid;grid-template-columns:1.7fr repeat(3,1fr);gap:12px;margin-bottom:16px;}
@media(max-width:1400px){.kgrid{grid-template-columns:1.5fr repeat(2,1fr);}}
@media(max-width:1100px){.kgrid{grid-template-columns:repeat(2,1fr);}}

/* ── KPI CARDS ───────────────────────────────────────────── */
.kcard{background:#fff;border-radius:10px;padding:16px 18px;border:1px solid #E2E6EF;
  box-shadow:0 1px 2px rgba(0,0,0,.04);transition:box-shadow .14s;
  position:relative;overflow:hidden;}
.kcard::before{content:'';position:absolute;top:0;left:0;right:0;height:0;}
.kcard:hover{box-shadow:0 3px 12px rgba(50,113,254,.07);}
.kcard.hero{background:linear-gradient(145deg,#091D60 0%,#0D2570 60%,#1742AD 100%);
  border:none;box-shadow:0 6px 24px rgba(9,29,96,.28);padding:18px 22px;}
.kcard.hero::before{background:rgba(255,255,255,.08);}
.kcard.hero .klbl{color:rgba(255,255,255,.48);}
.kcard.hero .kval{color:#fff;font-size:32px;}
.kcard.hero .kval.g{color:#34D99E;}
.kcard.hero .kdelta{color:rgba(255,255,255,.42);}
.kcard.hero .kdelta.up{color:#34D99E;}
.kcard.hero .kdelta.dn{color:#FF7B85;}
.klbl{font-size:9.5px;font-weight:700;color:#6B7080;letter-spacing:.1em;
  text-transform:uppercase;margin-bottom:8px;display:flex;align-items:center;gap:4px;}
.kval{font-size:22px;font-weight:800;color:#1B1B1C;line-height:1.1;}
.kval.g{color:#18B884;} .kval.y{color:#D97706;} .kval.r{color:#FF5460;} .kval.bl{color:#3271FE;}
.kdelta{font-size:11px;margin-top:5px;font-weight:500;color:#A0A6B8;}
.kdelta.up{color:#18B884;} .kdelta.dn{color:#FF5460;}
.resumo-grid{display:grid;grid-template-columns:repeat(4,1fr);gap:5px;padding:4px 0;}
.resumo-item{display:flex;flex-direction:column;align-items:center;gap:1px;}
.resumo-num{font-size:18px;font-weight:800;line-height:1;}
.resumo-lbl{font-size:8.5px;font-weight:700;text-transform:uppercase;
  letter-spacing:.05em;color:rgba(255,255,255,.42);}

/* ── HINT TOOLTIP — position:fixed via JS para escapar de overflow:hidden ── */
.hint-wrap{position:relative;display:inline-flex;align-items:center;gap:4px;cursor:default;}
.hint-ico{width:14px;height:14px;border-radius:50%;background:rgba(107,112,128,.14);
  color:#A0A6B8;font-size:8px;font-weight:800;display:inline-flex;align-items:center;
  justify-content:center;cursor:help;border:none;padding:0;flex-shrink:0;
  font-family:'Manrope',sans-serif;transition:background .12s,color .12s;}
.hint-ico:hover{background:#3271FE;color:#fff;}
/* .hint-bubble fica oculto no DOM — é apenas fonte de dados para o JS */
.hint-bubble{display:none!important;}
/* O tooltip visível é o #hint-floating injetado no body (veja JS abaixo) */

/* ── CARDS ───────────────────────────────────────────────── */
.card{background:#fff;border-radius:10px;padding:18px;border:1px solid #E2E6EF;
  box-shadow:0 1px 3px rgba(0,0,0,.04);}
.cgrid{display:grid;grid-template-columns:1fr 288px;gap:12px;align-items:start;}
.cgrid-eq{display:grid;grid-template-columns:1fr 1fr;gap:12px;}
@media(max-width:1100px){.cgrid{grid-template-columns:1fr;}.cgrid-eq{grid-template-columns:1fr;}}
.card-hdr{display:flex;justify-content:space-between;align-items:center;
  margin-bottom:14px;padding-bottom:10px;border-bottom:1px solid #F0F2F6;}
.card-ttl{font-size:12.5px;font-weight:700;color:#1B1B1C;}
.badge{background:#F0F2F6;color:#6B7080;font-size:9.5px;padding:2px 8px;
  border-radius:5px;font-weight:700;white-space:nowrap;}
.badge-blue{background:#ECF1FF;color:#3271FE;}
.badge-green{background:#EAFAF3;color:#18B884;}
.badge-yellow{background:#FFF8EC;color:#D97706;}
.badge-red{background:#FFF0F1;color:#FF5460;}

/* ── OBJECTIVE CARDS (Qulture-inspired) ──────────────────── */
.obj-grid{display:grid;grid-template-columns:1fr 1fr;gap:10px;}
@media(max-width:900px){.obj-grid{grid-template-columns:1fr;}}
.obj-card{background:#fff;border-radius:10px;padding:14px 16px;border:1px solid #E2E6EF;
  box-shadow:0 1px 2px rgba(0,0,0,.03);transition:all .15s;cursor:pointer;
  position:relative;overflow:hidden;}
.obj-card::before{content:'';position:absolute;left:0;top:0;bottom:0;width:3px;}
.obj-card:hover{border-color:#BDD0FF;box-shadow:0 3px 14px rgba(50,113,254,.09);
  transform:translateY(-1px);}
.obj-card.full{grid-column:1/-1;}
.obj-top{display:flex;align-items:flex-start;gap:10px;margin-bottom:10px;}
.obj-letra{width:30px;height:30px;border-radius:7px;display:flex;align-items:center;
  justify-content:center;font-size:13px;font-weight:900;flex-shrink:0;color:#fff;}
.obj-nome{font-size:11.5px;font-weight:700;color:#1B1B1C;line-height:1.35;flex:1;word-break:break-word;}
.obj-pct{font-size:22px;font-weight:800;line-height:1;flex-shrink:0;margin-left:auto;}
.obj-footer{display:flex;align-items:center;justify-content:space-between;margin-top:8px;}
.obj-sub{font-size:10px;color:#A0A6B8;font-weight:500;}

/* ── STATUS BADGES ───────────────────────────────────────── */
.sbadge{display:inline-flex;align-items:center;gap:3px;padding:2px 7px;
  border-radius:5px;font-size:9.5px;font-weight:700;}
.sb-verde{background:rgba(24,184,132,.1);color:#18B884;}
.sb-amarelo{background:rgba(217,119,6,.1);color:#D97706;}
.sb-verm{background:rgba(255,84,96,.1);color:#FF5460;}
.sb-nd{background:#F0F2F6;color:#A0A6B8;}

/* ── PROGRESS BARS ───────────────────────────────────────── */
.pb-wrap{height:4px;background:#F0F2F6;border-radius:99px;overflow:hidden;margin-top:8px;}
.pb-fill{height:100%;border-radius:99px;transition:width .4s ease;}

/* ── OKR HEATMAP COVERAGE ────────────────────────────────── */
.okr-coverage-grid{display:grid;gap:3px;}
.okr-cov-cell{border-radius:3px;height:20px;display:flex;align-items:center;
  justify-content:center;font-size:9px;font-weight:700;cursor:default;}

/* ── KR ROWS (Qulture-style) ─────────────────────────────── */
.kr-row{display:flex;flex-direction:column;gap:5px;padding:12px 14px;
  background:#FAFBFD;border-radius:8px;border:1px solid #E2E6EF;
  border-left:3px solid #E2E6EF;margin-bottom:7px;transition:all .13s;
  position:relative;}
.kr-row:hover{box-shadow:0 2px 8px rgba(0,0,0,.06);border-color:#CFD5E0;}
.kr-row.st-verde{border-left-color:#18B884;}
.kr-row.st-amarelo{border-left-color:#F5A623;}
.kr-row.st-vermelho{border-left-color:#FF5460;}
.kr-row-top{display:flex;align-items:flex-start;gap:8px;}
.kr-nome{font-size:12.5px;font-weight:600;color:#1B1B1C;line-height:1.4;flex:1;}
.kr-right{display:flex;align-items:center;gap:6px;flex-shrink:0;}
.kr-meta-txt{font-size:10.5px;color:#A0A6B8;}
.kr-pct{font-size:11px;font-weight:800;padding:2px 8px;border-radius:5px;color:#fff;}
.kr-pct.bg-verde{background:#18B884;} .kr-pct.bg-amarelo{background:#D97706;}
.kr-pct.bg-vermelho{background:#FF5460;} .kr-pct.bg-nd{background:#A0A6B8;}
.kr-bottom{display:flex;align-items:center;gap:10px;margin-top:2px;}
.kr-data{font-size:9.5px;color:#A0A6B8;}
.kr-pill{font-size:9px;font-weight:700;padding:2px 7px;border-radius:4px;letter-spacing:.03em;}
.kr-pill.pill-verde{color:#18B884;background:rgba(24,184,132,.1);}
.kr-pill.pill-amarelo{color:#D97706;background:rgba(217,119,6,.1);}
.kr-pill.pill-vermelho{color:#FF5460;background:rgba(255,84,96,.1);}
.kr-pill.pill-nd{color:#A0A6B8;background:#F0F2F6;}

/* ── SPARKLINE ───────────────────────────────────────────── */
.kr-sparkline{width:68px;height:24px;flex-shrink:0;}

/* ── DEEP DIVE BUTTON ────────────────────────────────────── */
.kr-dive{display:inline-flex;align-items:center;gap:3px;font-size:9.5px;font-weight:700;
  color:#3271FE;cursor:pointer;background:#ECF1FF;border:none;border-radius:5px;
  padding:3px 8px;font-family:'Manrope',sans-serif;white-space:nowrap;transition:all .12s;}
.kr-dive:hover{background:#3271FE;color:#fff;}

/* ── ANUAL KR CARDS ──────────────────────────────────────── */
.anual-grid{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:10px;margin-bottom:12px;}
.anual-card{background:#fff;border-radius:10px;padding:14px 16px;border:1px solid #E2E6EF;
  box-shadow:0 1px 2px rgba(0,0,0,.03);cursor:pointer;transition:all .14s;}
.anual-card:hover{box-shadow:0 4px 14px rgba(50,113,254,.1);border-color:#BDD0FF;transform:translateY(-1px);}
.anual-card-top{display:flex;justify-content:space-between;align-items:flex-start;margin-bottom:9px;}
.anual-kr-nome{font-size:11px;font-weight:600;color:#1B1B1C;line-height:1.4;flex:1;margin-right:8px;}
.anual-pct{font-size:19px;font-weight:800;line-height:1;}
.anual-vals{display:flex;gap:12px;margin-top:7px;}
.anual-val-item{display:flex;flex-direction:column;gap:2px;}
.anual-val-lbl{font-size:8.5px;font-weight:700;color:#A0A6B8;text-transform:uppercase;letter-spacing:.06em;}
.anual-val-num{font-size:11.5px;font-weight:700;color:#1B1B1C;}
.anual-meses{font-size:9.5px;color:#A0A6B8;margin-top:5px;}
.anual-dive{display:inline-flex;align-items:center;gap:3px;margin-top:7px;font-size:9.5px;
  font-weight:700;color:#3271FE;cursor:pointer;background:#ECF1FF;border:none;
  border-radius:5px;padding:3px 8px;font-family:'Manrope',sans-serif;transition:all .12s;}
.anual-dive:hover{background:#3271FE;color:#fff;}
.anual-prog-wrap{height:4px;background:#F0F2F6;border-radius:99px;overflow:hidden;margin-top:5px;}
.anual-prog-fill{height:100%;border-radius:99px;}

/* ── CRIT LEGENDA ────────────────────────────────────────── */
.crit-legenda{display:flex;gap:12px;align-items:center;flex-wrap:wrap;
  padding:6px 11px;background:#F8F9FC;border-radius:7px;
  margin-bottom:9px;font-size:10.5px;border:1px solid #EBF0F8;}
.crit-dot{width:6px;height:6px;border-radius:50%;flex-shrink:0;}
.crit-item{display:flex;align-items:center;gap:5px;font-weight:500;color:#6B7080;}
.crit-item strong{color:#1B1B1C;font-weight:700;}

/* ── KR INFO COLLAPSIBLE ─────────────────────────────────── */
.kr-info-toggle{display:flex;align-items:center;justify-content:space-between;
  padding:9px 14px;cursor:pointer;background:#F8F9FC;border:none;width:100%;
  text-align:left;border-bottom:1px solid #EBF0F8;font-size:11px;font-weight:700;
  color:#6B7080;font-family:'Manrope',sans-serif;border-radius:0;}
.kr-info-toggle:hover{background:#EBF0F8;color:#1B1B1C;}
.kr-info-toggle .toggle-arrow{transition:transform .2s;font-size:9px;color:#A0A6B8;}
.kr-info-body{padding:0 14px;max-height:0;overflow:hidden;
  transition:max-height .3s ease,padding .3s ease;}
.kr-info-body.open{max-height:700px;padding:14px;}

/* ── CONF BARS ───────────────────────────────────────────── */
.conf-row{margin-bottom:9px;} .conf-row:last-child{margin-bottom:0;}
.conf-hdr{display:flex;justify-content:space-between;margin-bottom:3px;}
.conf-lbl{font-size:11px;font-weight:600;color:#1B1B1C;}

/* ── DRILL BREADCRUMB ────────────────────────────────────── */
.drill-crumb{display:flex;align-items:center;gap:5px;margin-bottom:14px;flex-wrap:wrap;}
.drill-step{font-size:11.5px;font-weight:600;color:#A0A6B8;cursor:pointer;}
.drill-step:hover{color:#3271FE;}
.drill-step.active{color:#1B1B1C;cursor:default;}
.drill-sep{color:#D5D9E4;font-size:12px;}

/* ── ALERT ITEMS ─────────────────────────────────────────── */
.al-item{display:flex;gap:10px;padding:10px 12px;border-radius:8px;
  margin-bottom:5px;border:1px solid transparent;}
.al-item:last-child{margin-bottom:0;}
.al-crit{background:rgba(255,84,96,.04);border-color:rgba(255,84,96,.12);}
.al-warn{background:rgba(245,166,35,.04);border-color:rgba(245,166,35,.14);}
.al-info{background:rgba(160,166,184,.04);border-color:rgba(160,166,184,.14);}
.al-dot{width:7px;height:7px;border-radius:50%;flex-shrink:0;margin-top:3px;}
.al-dot.red{background:#FF5460;} .al-dot.yellow{background:#F5A623;} .al-dot.grey{background:#A0A6B8;}
.al-body{flex:1;min-width:0;}
.al-kr{font-size:9.5px;font-weight:700;color:#A0A6B8;margin-bottom:1px;}
.al-title{font-size:11px;font-weight:700;margin-bottom:1px;}
.al-title.red{color:#FF5460;} .al-title.yellow{color:#D97706;} .al-title.grey{color:#6B7080;}
.al-desc{font-size:11px;color:#6B7080;line-height:1.4;}

/* ── PENDÊNCIAS ──────────────────────────────────────────── */
.pend-item{display:flex;align-items:center;gap:10px;padding:8px 0;
  border-bottom:1px solid #F2F4F8;}
.pend-item:last-child{border:none;}
.pend-kr{background:#F0F2F6;border-radius:5px;padding:2px 7px;font-size:9.5px;
  font-weight:700;color:#6B7080;flex-shrink:0;}
.pend-info{flex:1;min-width:0;}
.pend-nome{font-size:11px;font-weight:600;color:#1B1B1C;}
.pend-sub{font-size:9.5px;color:#A0A6B8;margin-top:1px;}
.pend-resp{font-size:9.5px;font-weight:700;color:#FF5460;}

/* ── FORM / INPUT ────────────────────────────────────────── */
.form-grid{display:grid;grid-template-columns:1fr 1fr;gap:16px;}
@media(max-width:900px){.form-grid{grid-template-columns:1fr;}}
.form-card{background:#fff;border-radius:10px;border:1px solid #E2E6EF;overflow:hidden;transition:box-shadow .14s;}
.form-card:hover{box-shadow:0 3px 14px rgba(50,113,254,.06);}
.form-card-accent{height:3px;}
.fa-blue{background:#3271FE;} .fa-dark{background:linear-gradient(90deg,#091D60,#1742AD);}
.form-card-body{padding:18px;}
.form-card-ttl{font-size:13px;font-weight:700;color:#1B1B1C;margin-bottom:3px;}
.form-card-sub{font-size:11.5px;color:#6B7080;margin-bottom:14px;}
.fg{margin-bottom:11px;}
.fg-lbl{display:block;font-size:9.5px;font-weight:700;color:#A0A6B8;
  text-transform:uppercase;letter-spacing:.08em;margin-bottom:4px;}
.fg-2{display:grid;grid-template-columns:1fr 1fr;gap:10px;}
.fg-hint{font-size:11px;color:#A0A6B8;margin-top:3px;line-height:1.4;}
.form-control,.selectize-input{border:1px solid #E2E6EF!important;border-radius:7px!important;
  font-family:'Manrope',sans-serif!important;font-size:13px!important;background:#F8F9FC!important;
  color:#1B1B1C!important;box-shadow:none!important;}
.form-control{padding:7px 11px!important;}
.selectize-input{min-height:34px!important;padding:5px 11px!important;}
.form-control:focus,.selectize-input.focus{outline:none!important;border-color:#3271FE!important;
  box-shadow:0 0 0 3px rgba(50,113,254,.08)!important;background:#fff!important;}
textarea.form-control{resize:vertical!important;min-height:76px!important;}

/* ── KR INFO BOX ─────────────────────────────────────────── */
.kr-info-box{background:rgba(50,113,254,.04);border:1px solid rgba(50,113,254,.11);
  border-radius:8px;padding:9px 13px;display:flex;gap:16px;flex-wrap:wrap;margin-bottom:11px;}
.ki-item{display:flex;align-items:center;gap:4px;}
.ki-lbl{font-size:10.5px;color:#A0A6B8;font-weight:600;}
.ki-val{font-size:11.5px;font-weight:700;color:#3271FE;}

/* ── PREVIEW ATINGIMENTO ─────────────────────────────────── */
.preview-box{border-radius:8px;padding:11px 13px;margin-bottom:11px;border:1px solid;}
.pv-verde{border-color:#18B884;background:rgba(24,184,132,.04);}
.pv-amarelo{border-color:#D97706;background:rgba(217,119,6,.04);}
.pv-vermelho{border-color:#FF5460;background:rgba(255,84,96,.04);}
.pv-pct{font-size:24px;font-weight:800;line-height:1;margin-bottom:4px;}
.pv-verde .pv-pct{color:#18B884;} .pv-amarelo .pv-pct{color:#D97706;} .pv-vermelho .pv-pct{color:#FF5460;}
.pv-status{font-size:11px;font-weight:700;margin-top:4px;}

/* ── CONF SELETOR ────────────────────────────────────────── */
.conf4-wrap{display:grid;grid-template-columns:repeat(4,1fr);gap:7px;margin-top:4px;}
.conf4-btn{border:2px solid #E2E6EF;border-radius:8px;padding:7px 5px;text-align:center;
  cursor:pointer;transition:all .12s;background:#fff;font-family:'Manrope',sans-serif;}
.conf4-btn:hover{border-color:#3271FE;}
.conf4-btn.sel-1{border-color:#FF5460;background:rgba(255,84,96,.05);}
.conf4-btn.sel-2{border-color:#D97706;background:rgba(217,119,6,.05);}
.conf4-btn.sel-3{border-color:#3271FE;background:rgba(50,113,254,.05);}
.conf4-btn.sel-4{border-color:#18B884;background:rgba(24,184,132,.05);}
.conf4-icon{font-size:17px;display:block;margin-bottom:3px;}
.conf4-lbl{font-size:9.5px;font-weight:700;color:#6B7080;}

/* ── QUALITATIVO ─────────────────────────────────────────── */
.qual-bloco{margin-bottom:12px;} .qual-bloco:last-child{margin-bottom:0;}
.qual-bloco-lbl{font-size:9.5px;font-weight:700;color:#A0A6B8;text-transform:uppercase;
  letter-spacing:.08em;display:block;margin-bottom:4px;}
.qual-bloco-txt{font-size:12.5px;color:#1B1B1C;line-height:1.6;background:#F8F9FC;
  border-radius:7px;padding:10px 12px;border:1px solid #E2E6EF;}

/* ── BUTTONS ─────────────────────────────────────────────── */
.btn-primary{width:100%;height:38px;border:none;border-radius:8px;background:#3271FE;color:#fff;
  font-family:'Manrope',sans-serif;font-size:13px;font-weight:700;cursor:pointer;
  margin-top:8px;transition:background .12s;}
.btn-primary:hover{background:#1742AD;}
.btn-dark{width:100%;height:38px;border:none;border-radius:8px;background:#1B1B1C;color:#fff;
  font-family:'Manrope',sans-serif;font-size:13px;font-weight:700;cursor:pointer;
  margin-top:8px;}
.btn-dark:hover{background:#333;}

/* ── TOAST ───────────────────────────────────────────────── */
.toast{padding:10px 14px;border-radius:8px;font-weight:600;font-size:12.5px;margin-top:10px;}
.toast-ok{background:rgba(24,184,132,.07);border:1px solid rgba(24,184,132,.2);color:#065f46;}
.toast-err{background:rgba(255,84,96,.07);border:1px solid rgba(255,84,96,.18);color:#7f1d1d;}

/* ── MISC ────────────────────────────────────────────────── */
.chip{display:inline-flex;align-items:center;padding:2px 8px;border-radius:99px;
  font-size:9.5px;font-weight:600;background:rgba(50,113,254,.07);color:#3271FE;
  border:1px solid rgba(50,113,254,.1);}
.sem-dados{color:#A0A6B8;font-size:12.5px;padding:20px 0;text-align:center;}
::-webkit-scrollbar{width:4px;height:4px;}
::-webkit-scrollbar-track{background:transparent;}
::-webkit-scrollbar-thumb{background:#D5D9E4;border-radius:99px;}

/* ── DATATABLE ───────────────────────────────────────────── */
.dataTables_wrapper .dataTables_filter input{border:1px solid #E2E6EF;border-radius:6px;
  padding:4px 10px;font-size:12px;}
.dataTables_wrapper .dataTables_info,.dataTables_wrapper .dataTables_paginate{
  font-size:11px;color:#A0A6B8;}
table.dataTable thead th{font-size:10px;font-weight:700;color:#A0A6B8;
  letter-spacing:.08em;text-transform:uppercase;border-bottom:2px solid #E2E6EF;}
table.dataTable tbody td{font-size:12px;border-bottom:1px solid #F0F2F6;}
table.dataTable tbody tr:hover td{background:#F8F9FC;}

/* ── EXPORT ──────────────────────────────────────────────── */
.export-bar{display:flex;align-items:center;gap:10px;margin-bottom:12px;flex-wrap:wrap;}
.btn-export{display:inline-flex;align-items:center;gap:5px;padding:6px 13px;border-radius:7px;
  border:1px solid #18B884;background:rgba(24,184,132,.05);color:#18B884;
  font-family:'Manrope',sans-serif;font-size:11px;font-weight:700;cursor:pointer;
  text-decoration:none;transition:all .12s;}
.btn-export:hover{background:#18B884;color:#fff;}

/* ── GESTÃO ──────────────────────────────────────────────── */
.gestao-row{display:flex;align-items:center;gap:10px;padding:10px 12px;
  border-radius:8px;border:1px solid #E2E6EF;margin-bottom:5px;background:#fff;transition:all .12s;}
.gestao-row:hover{border-color:#FF5460;background:rgba(255,84,96,.02);}
.gestao-info{flex:1;min-width:0;}
.gestao-kr{font-size:12px;font-weight:700;color:#1B1B1C;}
.gestao-meta{font-size:11px;color:#6B7080;margin-top:2px;}
.gestao-comp{font-size:11px;font-weight:700;color:#3271FE;white-space:nowrap;}
.gestao-val{font-size:12px;font-weight:700;text-align:right;white-space:nowrap;}
.btn-del{padding:4px 10px;border-radius:6px;border:1px solid #FF5460;
  background:rgba(255,84,96,.05);color:#FF5460;font-family:'Manrope',sans-serif;
  font-size:11px;font-weight:700;cursor:pointer;white-space:nowrap;transition:all .12s;}
.btn-del:hover{background:#FF5460;color:#fff;}
.modal-box{background:#fff;border-radius:12px;padding:24px 28px;max-width:400px;
  width:90%;box-shadow:0 20px 56px rgba(0,0,0,.16);}
.modal-title{font-size:14px;font-weight:700;color:#1B1B1C;margin-bottom:7px;}
.modal-desc{font-size:12.5px;color:#6B7080;line-height:1.6;margin-bottom:16px;}
.modal-actions{display:flex;gap:10px;justify-content:flex-end;}
.btn-cancel{padding:6px 16px;border-radius:7px;border:1px solid #E2E6EF;background:#fff;
  color:#6B7080;font-family:'Manrope',sans-serif;font-size:12px;font-weight:600;cursor:pointer;}
.btn-cancel:hover{border-color:#6B7080;}
.btn-confirm-del{padding:6px 16px;border-radius:7px;border:none;background:#FF5460;
  color:#fff;font-family:'Manrope',sans-serif;font-size:12px;font-weight:700;cursor:pointer;}
.gestao-filtro{display:flex;gap:8px;align-items:center;margin-bottom:12px;flex-wrap:wrap;}
.modal-overlay{position:fixed;inset:0;background:rgba(0,0,0,.35);z-index:9000;
  display:flex;align-items:center;justify-content:center;}

/* ── TIPO CHIP ───────────────────────────────────────────── */
.tipo-chip{display:inline-flex;align-items:center;gap:3px;padding:2px 7px;
  border-radius:5px;font-size:8.5px;font-weight:800;letter-spacing:.07em;text-transform:uppercase;}
.tipo-acumulado{background:rgba(50,113,254,.09);color:#3271FE;}
.tipo-media{background:rgba(52,195,208,.09);color:#34C3D0;}
.tipo-taxa{background:rgba(255,158,98,.09);color:#FF9E62;}
.tipo-estoque{background:rgba(102,59,142,.09);color:#663B8E;}

/* ── FILTER BAR extras ───────────────────────────────────── */
.fbar-sep{width:1px;background:#E2E6EF;align-self:stretch;margin:4px 2px;}
.fbar-acum{display:inline-flex;align-items:center;gap:4px;padding:3px 9px;
  background:rgba(50,113,254,.07);border-radius:5px;
  font-size:9.5px;font-weight:800;color:#3271FE;white-space:nowrap;
  border:1px solid rgba(50,113,254,.12);}
.fbar-period-anchor{font-size:11.5px;font-weight:700;color:#A0A6B8;
  white-space:nowrap;padding:0 2px;}

/* ── ALERT BADGE inline ──────────────────────────────────── */
.al-chip-crit{display:inline-flex;align-items:center;padding:2px 9px;border-radius:99px;
  font-size:10px;font-weight:700;background:rgba(255,84,96,.08);color:#FF5460;
  border:1px solid rgba(255,84,96,.15);}
.al-chip-warn{display:inline-flex;align-items:center;padding:2px 9px;border-radius:99px;
  font-size:10px;font-weight:700;background:rgba(217,119,6,.08);color:#D97706;
  border:1px solid rgba(217,119,6,.15);}

/* ── CHART TABS ──────────────────────────────────────────── */
.chart-tabs{display:flex;gap:2px;}
.chart-tab{padding:5px 12px;border-radius:6px;font-size:11px;font-weight:700;cursor:pointer;
  border:1px solid #E2E6EF;background:#fff;color:#6B7080;
  font-family:'Manrope',sans-serif;transition:all .12s;}
.chart-tab.active{background:#3271FE;color:#fff;border-color:#3271FE;}
.chart-tab:hover:not(.active){border-color:#3271FE;color:#3271FE;}

/* ── PORTFÓLIO (pm-) ─────────────────────────────────────── */
.pm-panel-tabs .nav-tabs{border-bottom:2px solid #E2E6EF;margin-bottom:14px;}
.pm-panel-tabs .nav-tabs>li>a{font-family:'Manrope',sans-serif;font-size:11.5px;
  font-weight:700;color:#6B7080;border:none;border-radius:0;padding:8px 16px;
  border-bottom:2px solid transparent;margin-bottom:-2px;}
.pm-panel-tabs .nav-tabs>li.active>a,
.pm-panel-tabs .nav-tabs>li.active>a:focus,
.pm-panel-tabs .nav-tabs>li.active>a:hover{
  color:#3271FE;border-bottom:2px solid #3271FE;background:transparent;
  border-top:none;border-left:none;border-right:none;}
.pm-kpi-row{display:grid;grid-template-columns:repeat(4,1fr);gap:10px;margin-bottom:14px;}
@media(max-width:1100px){.pm-kpi-row{grid-template-columns:repeat(2,1fr);}}
.pm-kcard{background:#fff;border-radius:10px;padding:15px 17px;border:1px solid #E2E6EF;
  box-shadow:0 1px 2px rgba(0,0,0,.04);position:relative;overflow:hidden;}
.pm-kcard::before{content:'';position:absolute;top:0;left:0;right:0;height:3px;border-radius:10px 10px 0 0;}
.pm-kcard.pk-total::before{background:#3271FE;}
.pm-kcard.pk-ok::before{background:#18B884;}
.pm-kcard.pk-risk::before{background:#F5A623;}
.pm-kcard.pk-late::before{background:#FF5460;}
.pm-kcard .pk-lbl{font-size:9.5px;font-weight:700;color:#6B7080;letter-spacing:.1em;
  text-transform:uppercase;margin-bottom:7px;}
.pm-kcard .pk-val{font-size:24px;font-weight:800;color:#1B1B1C;line-height:1;}
.pm-kcard .pk-sub{font-size:10px;color:#A0A6B8;margin-top:4px;font-weight:500;}
.pm-kcard.pk-ok .pk-val{color:#18B884;}
.pm-kcard.pk-risk .pk-val{color:#D97706;}
.pm-kcard.pk-late .pk-val{color:#FF5460;}
.pm-fbar{background:#fff;padding:9px 16px;border-radius:8px;border:1px solid #E2E6EF;
  margin-bottom:11px;display:flex;gap:12px;align-items:flex-end;flex-wrap:wrap;}
.pm-fbar-lbl{font-size:9.5px;font-weight:700;color:#A0A6B8;text-transform:uppercase;
  letter-spacing:.09em;margin-bottom:3px;}
.pm-alerta-chip{display:inline-flex;align-items:center;gap:4px;padding:2px 8px;
  border-radius:5px;font-size:9.5px;font-weight:800;}
.pm-alerta-fis{background:rgba(217,119,6,.1);color:#D97706;}
.pm-alerta-orc{background:rgba(255,84,96,.1);color:#FF5460;}
.pm-heat-wrap{overflow-x:auto;}
.pm-total-row{background:#F8F9FC;border-radius:8px;padding:9px 13px;display:flex;
  gap:20px;align-items:center;flex-wrap:wrap;margin-top:10px;border:1px solid #E2E6EF;
  font-size:11.5px;font-weight:700;color:#1B1B1C;}
.pm-total-row .pt-lbl{color:#A0A6B8;font-weight:600;}
.pm-atualizar-bar{display:flex;align-items:center;gap:10px;margin-bottom:10px;}
.pm-id-badge{display:inline-block;background:#ECF1FF;color:#3271FE;border-radius:4px;
  font-size:9.5px;font-weight:800;padding:1px 6px;margin-right:5px;}
.pm-orcamento-total{background:linear-gradient(135deg,#1742AD 0%,#3271FE 100%);
  border-radius:10px;padding:15px 20px;color:#fff;margin-bottom:11px;
  display:flex;gap:26px;align-items:center;flex-wrap:wrap;}
.pm-orcamento-total .pot-lbl{font-size:8.5px;font-weight:700;opacity:.62;
  text-transform:uppercase;letter-spacing:.12em;margin-bottom:3px;}
.pm-orcamento-total .pot-val{font-size:17px;font-weight:800;line-height:1;}
.pm-modal-grid{display:grid;grid-template-columns:1fr 1fr;gap:11px;}
.pm-modal-grid .form-group{margin-bottom:8px;}
.pm-modal-grid label{font-size:11px;font-weight:700;color:#6B7080;
  text-transform:uppercase;letter-spacing:.05em;}
.pm-modal-full{grid-column:1/-1;}
"


# ── UI ─────────────────────────────────────────────────────
ui <- fluidPage(
  tags$head(
    tags$title("MIRAI — Dashboard de Gestão Estratégica"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Manrope:wght@300;400;500;600;700;800&display=swap"),
    tags$style(HTML(APP_CSS)),
    tags$style(HTML(PORTFOLIO_CSS))
  ),
  
  # Sidebar
  tags$aside(class = "sidebar",
             div(class = "sb-logo", HTML(LOGO_SVG)),
             div(class = "sb-nav",
                 tags$span(class = "sb-label", "Menu"),
                 tags$button(class = "sb-item active", id = "nav_geral",
                             div(class = "sb-icon", "VG"), "Visão Geral",
                             onclick = "Shiny.setInputValue('nav_page','geral',{priority:'event'})"),
                 tags$button(class = "sb-item", id = "nav_objetivos",
                             div(class = "sb-icon", "OBJ"), "Por Objetivo",
                             onclick = "Shiny.setInputValue('nav_page','objetivos',{priority:'event'})"),
                 tags$button(class = "sb-item", id = "nav_krs",
                             div(class = "sb-icon", "KR"), "Por KR",
                             onclick = "Shiny.setInputValue('nav_page','krs',{priority:'event'})"),
                 # [OCULTO] aguardando retomada
                 # tags$button(class = "sb-item", id = "nav_portfolio",
                 #             div(class = "sb-icon", "PRJ"), "Portfólio",
                 #             onclick = "Shiny.setInputValue('nav_page','portfolio',{priority:'event'})"),
                 tags$span(class = "sb-label", "Gestão"),
                 tags$button(class = "sb-item", id = "nav_coleta",
                             div(class = "sb-icon", "COL"), "Coletar Dados",
                             onclick = "Shiny.setInputValue('nav_page','coleta',{priority:'event'})"),
                 tags$button(class = "sb-item", id = "nav_alertas",
                             div(class = "sb-icon", "ALT"), "Alertas",
                             tags$span(class = "sb-badge", id = "badge_n", ""),
                             onclick = "Shiny.setInputValue('nav_page','alertas',{priority:'event'})"),
                 tags$button(class = "sb-item", id = "nav_tabela",
                             div(class = "sb-icon", "TAB"), "Tabela Gerencial",
                             onclick = "Shiny.setInputValue('nav_page','tabela',{priority:'event'})"),
                 tags$button(class = "sb-item", id = "nav_gestao",
                             div(class = "sb-icon", "GES"), "Gestão de Dados",
                             onclick = "Shiny.setInputValue('nav_page','gestao',{priority:'event'})"),
                 tags$span(class="sb-label", "Info"),
                 tags$a(class="sb-item", style="text-decoration:none",
                        href="javascript:void(0)",
                        onclick="Shiny.setInputValue('show_sobre_dados', Math.random())",
                        div(class="sb-icon","?"), "Sobre os Dados")
             ),
             div(class = "sb-footer",
                 div(style=paste0(
                   "font-size:9px;font-weight:700;letter-spacing:.04em;color:#FF9E62;",
                   "background:rgba(255,158,98,.12);border:1px solid rgba(255,158,98,.28);",
                   "border-radius:6px;padding:6px 8px;text-align:center;margin-bottom:9px;"),
                   "PORTFÓLIO — CASE E DADOS FICTÍCIOS"),
                 div(class = "sb-user",
                     div(class = "sb-avatar", "MR"),
                     div(div(class = "sb-uname", "MIRAI Team"),
                         div(class = "sb-urole", "Demonstração de produto"))
                 ),
                 div(style="font-size:9px;color:rgba(255,255,255,.22);text-align:center;margin-top:8px",
                     paste0("v2.1 — ", format(Sys.Date(), "%b %Y")))
             )
  ),
  
  div(class = "main",
      uiOutput("topbar_ui"),
      uiOutput("fbar_ui"),
      div(class = "content", uiOutput("body_ui"))
  ),
  
  # ── Div flutuante único para todos os hints ─────────────
  # Vive no <body> fora de qualquer overflow:hidden
  tags$div(id = "hint-floating",
           style = paste0(
             "display:none;position:fixed;z-index:99999;",
             "background:#1B1B1C;color:rgba(255,255,255,.88);",
             "font-family:'Manrope',sans-serif;font-size:11px;font-weight:500;",
             "line-height:1.5;padding:9px 13px;border-radius:9px;",
             "width:210px;max-width:210px;",
             "box-shadow:0 6px 20px rgba(0,0,0,.2);pointer-events:none;",
             "white-space:normal;"
           )
  ),
  
  # ── Motor JS de tooltip: position:fixed calculado dinamicamente ──
  # Necessário porque .kcard tem overflow:hidden que clippa position:absolute
  tags$script(HTML("
(function(){
  var tip = null;
  function el(){ return tip || (tip = document.getElementById('hint-floating')); }

  function show(ico){
    var wrap = ico.closest('.hint-wrap');
    if(!wrap) return;
    var src = wrap.querySelector('.hint-bubble');
    if(!src) return;
    var t = el();
    t.textContent = src.textContent;
    t.style.display = 'block';
    t.style.left = '-9999px';
    t.style.top  = '-9999px';
    var r   = ico.getBoundingClientRect();
    var tw  = t.offsetWidth  || 210;
    var th  = t.offsetHeight || 60;
    var lft = r.left + r.width/2 - tw/2;
    lft = Math.max(8, Math.min(lft, window.innerWidth - tw - 8));
    var scrollY = window.pageYOffset || document.documentElement.scrollTop;
    t.style.left = lft + 'px';
    t.style.top  = (r.top + scrollY - th - 10) + 'px';
  }

  function hide(){ el().style.display='none'; }

  document.addEventListener('mouseover', function(e){
    var ico = e.target.closest && e.target.closest('.hint-ico');
    if(ico) show(ico);
  });
  document.addEventListener('mouseout', function(e){
    if(e.target.closest && e.target.closest('.hint-ico')) hide();
  });
  document.addEventListener('scroll', hide, true);
  window.addEventListener('resize', hide);
})();
  ")),
  
  tags$script(HTML("
    var NAV_MAP = {
      geral:'nav_geral', objetivos:'nav_objetivos', krs:'nav_krs',
      // [OCULTO] portfolio:'nav_portfolio',
      coleta:'nav_coleta', alertas:'nav_alertas', tabela:'nav_tabela', gestao:'nav_gestao'
    };
    Shiny.addCustomMessageHandler('setNav', function(page) {
      document.querySelectorAll('.sb-item').forEach(function(el) {
        el.classList.remove('active');
        var ic = el.querySelector('.sb-icon');
        if (ic) ic.style.background = 'rgba(255,255,255,.07)';
      });
      var id = NAV_MAP[page];
      if (id) {
        var el = document.getElementById(id);
        if (el) {
          el.classList.add('active');
          var ic = el.querySelector('.sb-icon');
          if (ic) ic.style.background = '#3271FE';
        }
      }
    });
    Shiny.addCustomMessageHandler('setBadge', function(n) {
      var b = document.getElementById('badge_n');
      if (b) b.textContent = n > 0 ? n : '';
    });
    Shiny.addCustomMessageHandler('clearDelKey', function(x) {
      Shiny.setInputValue('del_confirm_key', '', {priority: 'event'});
      Shiny.setInputValue('del_execute_key', '', {priority: 'event'});
    });
    Shiny.addCustomMessageHandler('setKrTab', function(tab) {
      document.querySelectorAll('.chart-tab').forEach(function(el) {
        el.classList.remove('active');
      });
      var tId = tab === 'acumulado' ? 'tab_acumulado' : 'tab_coleta';
      var el  = document.getElementById(tId);
      if (el) el.classList.add('active');
    });
  "))
)

# ── SERVER ──────────────────────────────────────────────────
server <- function(input, output, session) {
  
  rv <- reactiveValues(
    page              = "geral",
    obj_sel           = NULL,   # id_objetivo para camada 2
    kr_sel            = NULL,   # id_kr para camada 3
    kr_obj_fil        = 0L,     # filtro por objetivo nos KR cards (0 = todos)
    confianca         = 3L,
    toast             = NULL,
    neg_ts            = 0L,     # invalidate clientes_neg após CRUD
    neg_edit_id       = NULL,   # id do cliente em edição (NULL = novo)
    fil_comp_saved    = NULL,   # persiste seleção entre navegações
    fil_comp_de_saved = NULL,
    fil_status_saved  = NULL
  )
  
  refresh <- reactiveVal(Sys.time())
  observeEvent(input$btn_refresh, { refresh(Sys.time()) })
  observe({ invalidateLater(30000, session); refresh(Sys.time()) })
  
  # Navegação
  observeEvent(input$nav_page, {
    rv$page <- input$nav_page
    session$sendCustomMessage("setNav", input$nav_page)
  }, ignoreInit = TRUE)
  
  # Clientes em negociação (CRUD)
  clientes_neg <- reactive({
    rv$neg_ts  # invalida após CRUD
    get_clientes_negociacao(kr_relacionado = 6L)
  })

  # Dados reativos
  competencias_disp <- reactive({
    refresh()
    get_competencias(ano = ANO_REF)  # sempre jan-dez do ano estratégico
  })
  
  comp_sel <- reactive({
    cs <- competencias_disp()
    if (length(cs) == 0) return(NULL)
    sel <- input$fil_comp
    if (!is.null(sel) && sel %in% cs) return(sel)
    # Portfólio (demo): padrão = último mês com dados fictícios, não a data real do sistema
    cd <- tryCatch({
      con <- get_con(); on.exit(dbDisconnect(con), add=TRUE)
      dbGetQuery(con, sprintf(
        "SELECT MAX(competencia) AS m FROM fact_indicadores WHERE substr(competencia,1,4)='%d'", ANO_REF))$m
    }, error = function(e) NA_character_)
    if (!is.na(cd) && cd %in% cs) cd else cs[length(cs)]
  })
  
  df_status <- reactive({
    refresh()
    get_ultimo_status(comp_sel())
  })
  
  df_status_all <- reactive({
    refresh()
    get_ultimo_status(NULL)
  })
  
  # Resumo consolidado ATÉ o mês selecionado em fil_comp
  df_resumo_anual <- reactive({
    refresh()
    ate <- comp_sel() %||% ""
    get_resumo_anual_krs(ano = ANO_REF, ate_comp = ate)
  })
  
  # Consolidado de % por objetivo ATÉ o mês filtrado
  df_consolidado_obj <- reactive({
    refresh()
    ate <- comp_sel() %||% ""
    get_consolidado_objetivos(ano = ANO_REF, ate_comp = ate)
  })
  
  # Badge alertas
  observe({
    df <- df_status_all()
    n  <- sum(df$status %in% c("vermelho","amarelo"), na.rm = TRUE) +
      sum(is.na(df$status))
    session$sendCustomMessage("setBadge", n)
  })
  
  # ── TOPBAR ──────────────────────────────────────────────
  output$topbar_ui <- renderUI({
    info <- list(
      geral     = list(t="Visão Geral",           s="Performance consolidada da estratégia"),
      objetivos = list(t="Por Objetivo",           s="Camada 2 — Breakdown por objetivo estratégico"),
      krs       = list(t="Por KR",                 s="Camada 3 — Série temporal e análise qualitativa"),
      portfolio = list(t="Portfólio Estratégico",  s="Carteira de projetos internos — PMO 2026"),
      coleta    = list(t="Coletar Dados",           s="Registro de indicadores por competência"),
      alertas   = list(t="Central de Alertas",     s="Desempenho | Risco | Ausência de coleta"),
      tabela    = list(t="Tabela Gerencial",        s="Visão consolidada exportável"),
      gestao    = list(t="Gestão de Dados",         s="Excluir registros inseridos na plataforma")
    )[[rv$page]] %||% list(t="Dashboard", s="")
    
    # Timestamp da última coleta
    ts_lbl <- tryCatch({
      con <- get_con(); on.exit(dbDisconnect(con), add=TRUE)
      res <- dbGetQuery(con, "SELECT MAX(timestamp_preenchimento) AS ts FROM fact_indicadores")
      ts  <- res$ts[1]
      if (!is.null(ts) && !is.na(ts) && nzchar(ts))
        paste0("Atualizado em ", format(as.POSIXct(ts), "%d/%m/%Y %H:%M"))
      else "Sem dados registrados"
    }, error=function(e) "")
    
    div(class="topbar",
        div(
          div(class="tb-title", info$t),
          div(class="tb-crumb", HTML(paste0("MIRAI — Gestão Estratégica 2026 — <span>", info$s, "</span>")))
        ),
        div(class="tb-spacer"),
        # Timestamp à direita (botão Atualizar oculto — visível apenas para admins)
        div(style="display:flex;flex-direction:column;align-items:flex-end;gap:3px",
            if (nzchar(ts_lbl))
              div(class="tb-ts", ts_lbl)
            # [OCULTO] Botão Atualizar — reativar quando houver controle de permissão
            # if (rv$page != "coleta")
            #   tags$button(class="tb-ghost",
            #               onclick="Shiny.setInputValue('btn_refresh', Math.random())",
            #               "Atualizar")
        )
    )
  })
  
  # ── FILTER BAR ─────────────────────────────────────────
  output$fbar_ui <- renderUI({
    if (rv$page == "coleta") return(NULL)
    
    cs <- competencias_disp()
    if (length(cs) == 0) return(NULL)
    
    # Meses que já possuem ao menos um dado registrado
    cs_com_dados <- tryCatch({
      con <- get_con(); on.exit(dbDisconnect(con), add=TRUE)
      res <- dbGetQuery(con, sprintf(
        "SELECT DISTINCT competencia FROM fact_indicadores
         WHERE substr(competencia,1,4)='%d'
         ORDER BY competencia ASC", ANO_REF))
      res$competencia
    }, error = function(e) character(0))
    
    comp_labels  <- sapply(cs, fmt_competencia)
    comp_choices <- setNames(cs, comp_labels)
    
    # Portfólio (demo): padrão = último mês com dados fictícios
    default_comp <- if (length(cs_com_dados) > 0) cs_com_dados[length(cs_com_dados)] else cs[length(cs)]
    
    # ── Filtro de início (para o gráfico) — padrão: jan do ano_ref
    inicio_choices <- comp_choices
    default_inicio <- cs[1]  # sempre jan/ANO_REF
    
    div(class = "fbar",
        # ── DE: início do gráfico ─────────────────────────
        div(style = "display:flex;align-items:center;gap:6px",
            div(class = "fbar-lbl", "DE:"),
            selectInput("fil_comp_de", NULL,
                        choices  = inicio_choices,
                        selected = rv$fil_comp_de_saved %||% default_inicio,
                        width    = "115px")
        ),
        
        # ── ATÉ: mês de referência (controla cards + gráfico) ─
        div(style = "display:flex;align-items:center;gap:6px",
            div(class = "fbar-lbl", "ATÉ:"),
            selectInput("fil_comp", NULL,
                        choices  = comp_choices,
                        selected = rv$fil_comp_saved %||% default_comp,
                        width    = "130px"),
            div(class="hint-wrap",
                style="display:inline-flex;align-items:center;gap:4px",
                div(style = paste0(
                  "display:inline-flex;align-items:center;gap:4px;padding:3px 9px;",
                  "background:rgba(50,113,254,.07);border-radius:5px;",
                  "font-size:10px;font-weight:700;color:#3271FE"),
                  paste0("∑ Jan → Mês Selecionado")),
                hint("Os cards e KPIs calculam o acumulado de janeiro até o mês selecionado no filtro ATÉ.")
            )
        ),
        
        # ── Separador visual ──────────────────────────────
        div(style = "width:1px;height:28px;background:#E2E6EF;margin:0 4px"),
        
        # ── Filtro de status ──────────────────────────────
        div(style = "display:flex;align-items:center;gap:6px",
            div(class = "fbar-lbl", "STATUS"),
            selectInput("fil_status", NULL,
                        choices  = c("Todos"    = "todos",
                                     "No Alvo"  = "verde",
                                     "Em Risco" = "amarelo",
                                     "Crítico"  = "vermelho",
                                     "Sem dados"= "nd"),
                        selected = rv$fil_status_saved %||% "todos",
                        width    = "140px")
        )
    )
  })

  # Persiste seleções dos filtros entre navegações
  observeEvent(input$fil_comp,    { rv$fil_comp_saved    <- input$fil_comp    }, ignoreInit=TRUE)
  observeEvent(input$fil_comp_de, { rv$fil_comp_de_saved <- input$fil_comp_de }, ignoreInit=TRUE)
  observeEvent(input$fil_status,  { rv$fil_status_saved  <- input$fil_status  }, ignoreInit=TRUE)

  # ── BODY PRINCIPAL ──────────────────────────────────────
  output$body_ui <- renderUI({
    switch(rv$page,
           geral     = render_geral(),
           objetivos = render_objetivos(),
           krs       = render_krs(),
           # [OCULTO] portfolio = render_portfolio(),
           coleta    = render_coleta(),
           alertas   = render_alertas(),
           tabela    = render_tabela(),
           gestao    = render_gestao(),
           render_geral()
    )
  })
  
  # ── Helper: hint icon com tooltip ────────────────────────
  hint <- function(txt) {
    div(class="hint-wrap",
        tags$button(class="hint-ico", "?"),
        div(class="hint-bubble", txt))
  }
  
  # ══════════════════════════════════════════════════════
  # CAMADA 1 - VISÃO GERAL
  # ══════════════════════════════════════════════════════
  render_geral <- function() {
    # ── Fontes de dados ──────────────────────────────────────
    # da  = consolidado ATÉ o mês filtrado (regra tipologia por KR)
    # obj = consolidado por objetivo
    # df  = snapshot do último mês (para alertas e pendências)
    da   <- df_resumo_anual()
    obj  <- df_consolidado_obj()
    df   <- df_status()          # ainda usado para alertas/pendências
    objs <- get_objetivos()
    
    comp_lbl  <- fmt_competencia(comp_sel() %||% "")
    comp_atual <- comp_sel() %||% ""
    
    if (nrow(da) == 0)
      return(tagList(
        div(class="sec", "BEM-VINDO AO MIRAI OKR DASHBOARD"),
        div(class="card", style="max-width:560px;margin:40px auto;text-align:center;padding:40px 32px",
            tags$div(style="font-size:40px;margin-bottom:16px", "TAB"),
            tags$h3(style="font-size:18px;font-weight:700;color:#1B1B1C;margin-bottom:8px",
                    "Nenhum dado coletado ainda"),
            tags$p(style="font-size:13px;color:#6B7080;line-height:1.6;margin-bottom:20px",
                   "A base está pronta e os 10 KRs da MIRAI já estão configurados. ",
                   "Comece registrando os valores realizados na tela de Coleta de Dados."),
            tags$button(class="btn-primary", style="width:auto;padding:0 24px",
                        onclick="Shiny.setInputValue('nav_page','coleta',{priority:'event'})",
                        "Ir para Coletar Dados")
        )
      ))
    
    # ── KPIs a partir do CONSOLIDADO ATÉ o mês filtrado ──────
    verde_n   <- sum(da$status_anual == "verde",    na.rm = TRUE)
    amarelo_n <- sum(da$status_anual == "amarelo",  na.rm = TRUE)
    verm_n    <- sum(da$status_anual == "vermelho", na.rm = TRUE)
    sem_n     <- nrow(get_krs()) - nrow(da)     # KRs sem nenhum dado no período
    total     <- nrow(get_krs())
    avg_pct   <- round(mean(da$pct_anual, na.rm = TRUE), 1)
    if (is.nan(avg_pct)) avg_pct <- 0
    
    # Objetivos 100% saudáveis (todos KRs no alvo no consolidado)
    objs_saudaveis <- if (nrow(obj) > 0)
      sum(obj$status == "verde", na.rm = TRUE) else 0
    n_objs <- nrow(objs)
    
    # Cobertura: KRs com ao menos um registro no período
    cobertura_pct <- round(nrow(da) / max(total, 1) * 100)
    
    # Confiança = EXCLUSIVAMENTE do qualitativo (sem misturar com atingimento)
    qual_periodo <- get_qualitativo(competencia = comp_atual)
    conf_media <- if (nrow(qual_periodo) > 0)
      round(mean(qual_periodo$confianca, na.rm = TRUE), 1) else NA
    conf_lbl <- if (!is.na(conf_media)) confianca_label(round(conf_media)) else "Sem dados"
    conf_col <- if (!is.na(conf_media)) confianca_color(round(conf_media)) else "#A0A6B8"
    
    # Tendência: variação vs mês anterior no consolidado
    cs_ord <- get_serie_consolidada(ano = ANO_REF)
    cs_ord <- cs_ord[order(cs_ord$competencia), ]
    tendencia <- if (nrow(cs_ord) >= 2) {
      last2 <- tail(cs_ord[cs_ord$competencia <= comp_atual, ], 2)
      if (nrow(last2) == 2) {
        diff_pct <- round(last2$avg_pct[2] - last2$avg_pct[1], 1)
        if (diff_pct > 0) paste0("(+) ", diff_pct, "% vs mês anterior")
        else if (diff_pct < 0) paste0("(-) ", abs(diff_pct), "% vs mês anterior")
        else "Estavel vs mes anterior"
      } else "Histórico insuficiente"
    } else "Histórico insuficiente"
    tend_pos <- !grepl("^\\(-\\)", tendencia)
    
    tagList(
      # ── KPIs ────────────────────────────────────────────
      div(class="sec", paste0("PERFORMANCE GERAL — ATÉ ", comp_lbl)),
      div(class="kgrid",
          # Hero: KRs dentro da meta
          div(class="kcard hero",
              div(class="klbl", div(class="hint-wrap","KEY RESULTS DENTRO DA META",
                                    hint("Quantidade de KRs cujo atingimento consolidado (conforme tipologia de cada indicador) é ≥ 80% da meta anual no período filtrado."))),
              div(style="display:flex;align-items:baseline;gap:6px",
                  div(class=if(verde_n>=total*0.8)"kval g"else"kval",
                      style="font-size:36px", verde_n),
                  div(style="color:rgba(255,255,255,.5);font-size:16px;font-weight:600",
                      paste0("de ", total, " (", round(verde_n / max(total, 1) * 100), "%)"))
              ),
              div(class=if(tend_pos)"kdelta up"else"kdelta dn", tendencia)
          ),
          # KPI: Objetivos saudáveis
          div(class="kcard kc-blue",
              div(class="klbl", div(class="hint-wrap","Objetivos Saudáveis",
                                    hint("Objetivos onde TODOS os KRs filhos estão com status 'No Alvo' (≥ 80%). Um objetivo com ao menos um KR crítico não é considerado saudável."))),
              div(class="kval bl", paste0(objs_saudaveis,"/",n_objs)),
              div(class="kdelta", "Todos os KRs no alvo")
          ),
          # [REMOVIDO] Atingimento Médio — não acionável para o negócio
          # KPI: Cobertura de coleta
          div(class=paste("kcard",if(cobertura_pct==100)"kc-green"else if(cobertura_pct>=70)"kc-yellow"else"kc-red"),
              div(class="klbl", div(class="hint-wrap","Cobertura de Coleta",
                                    hint("% dos KRs que possuem ao menos um valor registrado no período selecionado. 100% = todos os 10 KRs preenchidos. Abaixo de 70% indica lacuna crítica de dados."))),
              div(class=if(cobertura_pct==100)"kval g"else if(cobertura_pct>=70)"kval y"else"kval r",
                  paste0(cobertura_pct,"%")),
              div(class="kdelta",
                  paste0(sum(!is.na(df$status))," de ",total," KRs preenchidos"))
          ),
          # [REMOVIDO] Confiança nas Metas — tratada individualmente por KR
          # KPI: Resumo rápido
          div(class="kcard kc-grad",
              div(class="klbl", div(class="hint-wrap","RESUMO",
                                    hint("Distribuição dos KRs por status no período: Crítico = atingimento < 60% | Risco = 60–79% | Alvo = ≥ 80% | S/Dados = sem registro."))),
              div(class="resumo-grid",
                  div(class="resumo-item",div(class="resumo-num",style="color:#FF3B4E",verm_n),div(class="resumo-lbl","Crítico")),
                  div(class="resumo-item",div(class="resumo-num",style="color:#F5A623",amarelo_n),div(class="resumo-lbl","Risco")),
                  div(class="resumo-item",div(class="resumo-num",style="color:#18B884",verde_n),div(class="resumo-lbl","Alvo")),
                  div(class="resumo-item",div(class="resumo-num",style="color:#A0A6B8",sem_n),div(class="resumo-lbl","S/Dados"))
              )
          )
      ),
      
      # [REMOVIDO] Alertas e Coleta Pendente — movidos para aba dedicada

      # ── OBJETIVOS ESTRATÉGICOS ─────────────────────────
      # Cards usam CONSOLIDADO ATÉ o mês filtrado (não foto do mês)
      div(class="sec", paste0("OBJETIVOS ESTRATÉGICOS — ATÉ ", comp_lbl)),
      div(
            div(class="obj-grid",
                lapply(seq_len(nrow(objs)), function(i) {
                  ob   <- objs[i,]
                  # pega dados do consolidado de objetivos
                  obj_c <- if (nrow(obj) > 0) obj[obj$id_objetivo == ob$id_objetivo, ] else NULL
                  avg   <- if (!is.null(obj_c) && nrow(obj_c) > 0) obj_c$avg_pct else 0
                  v_n   <- if (!is.null(obj_c) && nrow(obj_c) > 0) obj_c$n_verde   else 0
                  a_n   <- if (!is.null(obj_c) && nrow(obj_c) > 0) obj_c$n_amarelo else 0
                  r_n   <- if (!is.null(obj_c) && nrow(obj_c) > 0) obj_c$n_vermelho else 0
                  n_kr  <- if (!is.null(obj_c) && nrow(obj_c) > 0) obj_c$n_krs     else 0
                  st    <- if (!is.null(obj_c) && nrow(obj_c) > 0) obj_c$status     else "nd"
                  col   <- OBJ_CORES[min(i, 5)]
                  ltr   <- OBJ_LTRS[min(i, 5)]
                  cls   <- if (i == 5) "obj-card full" else "obj-card"
                  
                  n_kr_total <- if (!is.null(obj_c) && nrow(obj_c) > 0 && "n_krs_total" %in% names(obj_c))
                    obj_c$n_krs_total else n_kr  # fallback: usa coletados
                  
                  # Pipeline KR6: badge extra no card do Objetivo R (id=3)
                  pipeline_tag <- if (ob$id_objetivo == 3L)
                    div(style=paste0(
                      "margin-top:8px;padding:7px 10px;border-radius:7px;",
                      "background:rgba(102,59,142,.06);border:1px solid rgba(102,59,142,.15);",
                      "display:flex;flex-direction:column;gap:3px"),
                      div(style="font-size:8.5px;font-weight:800;color:#663B8E;letter-spacing:.08em;text-transform:uppercase",
                          "↻ RENOVAÇÕES EM NEGOCIAÇÃO — H2/2026"),
                      div(style="display:flex;gap:5px;flex-wrap:wrap;margin-top:3px",
                          lapply(clientes_neg()$nome_cliente, function(c)
                            tags$span(style=paste0(
                              "font-size:9.5px;font-weight:700;padding:2px 8px;",
                              "border-radius:5px;background:rgba(102,59,142,.1);color:#663B8E"),
                              c)
                          )
                      )
                    )
                  else NULL

                  div(class = cls,
                      onclick = sprintf("Shiny.setInputValue('click_obj','%d',{priority:'event'})",
                                        ob$id_objetivo),
                      div(class = "obj-top",
                          div(class = "obj-letra", style = paste0("background:", col), ltr),
                          div(class = "obj-nome", ob$nome),
                          div(class = "obj-pct",
                              style = paste0("color:", status_cor(st)),
                              paste0(avg, "%"))
                      ),
                      prog_bar(avg, st),
                      div(class = "obj-footer",
                          div(class = "obj-sub", {
                              cob_pct <- if (n_kr_total > 0) round(n_kr / n_kr_total * 100) else 0
                              paste0(n_kr, " de ", n_kr_total, " (", cob_pct, "%) — ",
                                     v_n, " no alvo · ", a_n, " em risco · ", r_n, " críticos")
                          }),
                          tags$span(class = status_badge_cls(st), status_label(st))
                      ),
                      pipeline_tag
                  )
                })
            )
      ),
      
      # ── CONSOLIDADO ANUAL por KR ───────────────────────────
      div(class="sec",
          paste0("KEY RESULTS — CONSOLIDADO ATÉ ", comp_lbl)),
      # Seletor pill por objetivo
      div(style="display:flex;gap:5px;margin-bottom:14px;flex-wrap:wrap;
                 padding:4px;background:#F2F4F8;border-radius:10px;width:fit-content",
          tags$button(
            style=paste0(
              "cursor:pointer;padding:6px 14px;border:none;border-radius:8px;",
              "font-family:'Manrope',sans-serif;font-size:11px;font-weight:700;",
              "transition:all .13s;",
              if (is.null(rv$kr_obj_fil) || rv$kr_obj_fil == 0)
                "background:#fff;color:#3271FE;box-shadow:0 1px 4px rgba(0,0,0,.1);"
              else "background:transparent;color:#6B7080;"
            ),
            onclick="Shiny.setInputValue('kr_obj_fil_sel','0',{priority:'event'})",
            "Todos"
          ),
          lapply(seq_len(nrow(objs)), function(i) {
            obj <- objs[i,]
            active <- !is.null(rv$kr_obj_fil) && rv$kr_obj_fil == obj$id_objetivo
            col <- OBJ_CORES[min(i,5)]
            tags$button(
              style=paste0(
                "cursor:pointer;padding:6px 14px;border:none;border-radius:8px;",
                "font-family:'Manrope',sans-serif;font-size:11px;font-weight:700;",
                "transition:all .13s;display:flex;align-items:center;gap:6px;",
                if (active)
                  paste0("background:#fff;color:",col,";box-shadow:0 1px 4px rgba(0,0,0,.1);")
                else "background:transparent;color:#6B7080;"
              ),
              onclick=sprintf("Shiny.setInputValue('kr_obj_fil_sel','%d',{priority:'event'})",
                              obj$id_objetivo),
              tags$span(style=paste0(
                "width:18px;height:18px;border-radius:4px;display:inline-flex;",
                "align-items:center;justify-content:center;font-size:9px;font-weight:900;",
                "flex-shrink:0;color:#fff;background:",col,";"),
                OBJ_LTRS[min(i,5)]),
              OBJ_SHORT[min(i, 5)]
            )
          })
      ),
      uiOutput("anual_krs_cards")
      # [REMOVIDO] Gráfico "Evolução Histórica" — não permite scroll, atrapalha usabilidade
    )
  }
  
  # ── Drill-down: clique em obj → vai para camada 2
  observeEvent(input$click_obj, {
    rv$obj_sel <- as.integer(input$click_obj)
    rv$page    <- "objetivos"
    session$sendCustomMessage("setNav","objetivos")
  }, ignoreInit=TRUE)
  
  # ── Filtro por objetivo nos KR cards da Visão Geral
  observeEvent(input$kr_obj_fil_sel, {
    rv$kr_obj_fil <- as.integer(input$kr_obj_fil_sel)
  }, ignoreInit=TRUE)

  # ── Deep dive: clique em card anual → vai para KR detalhado
  observeEvent(input$click_anual_kr, {
    rv$kr_sel <- as.integer(input$click_anual_kr)
    rv$page   <- "krs"
    session$sendCustomMessage("setNav","krs")
  }, ignoreInit=TRUE)
  
  # ── Sobre os dados modal
  observeEvent(input$show_sobre_dados, {
    showModal(modalDialog(
      title="Sobre os Dados — Demonstração de Portfólio",
      size="m", easyClose=TRUE,
      div(style="font-size:13px;line-height:1.7;color:#1B1B1C",
          div(style=paste0(
            "font-size:11.5px;font-weight:700;color:#B85C1A;background:rgba(255,158,98,.14);",
            "border:1px solid rgba(255,158,98,.3);border-radius:6px;padding:8px 10px;margin-bottom:12px"),
            "Esta é uma versão de demonstração: objetivos, KRs e valores são fictícios, criados para ilustrar a ferramenta."),
          tags$h4(style="font-size:14px;font-weight:700;margin-bottom:8px","Fonte de dados"),
          tags$p("Os indicadores são registrados manualmente na tela ",
                 tags$strong("Coletar Dados"), " por competência (mês). ",
                 "O banco é SQLite local em ", tags$code("data/portfolio_okr.sqlite"), "."),
          tags$h4(style="font-size:14px;font-weight:700;margin:12px 0 8px","Tipologia de consolidação"),
          tags$ul(style="padding-left:18px",
                  tags$li(tags$strong("Acumulado (∑):"), " soma dos meses no ano (ex: receita, novos contratos)"),
                  tags$li(tags$strong("Média (x̄):"), " média dos meses registrados (ex: satisfação, prazos)"),
                  tags$li(tags$strong("Taxa (%):"), " média do percentual por período (ex: rotatividade)"),
                  tags$li(tags$strong("Estoque (◼):"), " valor máximo atingido — patamar atual (ex: automações, novas ofertas)")
          ),
          tags$h4(style="font-size:14px;font-weight:700;margin:12px 0 8px","Critérios de status"),
          div(class="crit-legenda",style="margin:0",
              div(class="crit-item",div(class="crit-dot",style="background:#FF3B4E"),tags$strong("Crítico:"),"atingimento < 60% da meta"),
              div(class="crit-item",div(class="crit-dot",style="background:#F5A623"),tags$strong("Em Risco:"),"60% a 79%"),
              div(class="crit-item",div(class="crit-dot",style="background:#18B884"),tags$strong("No Alvo:"),"≥ 80%")
          )
      ),
      footer=modalButton("Fechar")
    ))
  }, ignoreInit=TRUE)
  
  # Chart consolidado
  output$chart_consolidado <- renderPlotly({
    refresh()
    df <- get_serie_consolidada(ano = ANO_REF)
    
    # fil_comp_de = início da janela do gráfico
    # fil_comp (comp_sel) = fim da janela — mesmo que controla os cards
    comp_de  <- input$fil_comp_de %||% ""
    comp_ate <- comp_sel()         %||% ""   # fil_comp_ate foi removido; usa comp_sel()
    if (nzchar(comp_de)  && nrow(df) > 0) df <- df[df$competencia >= comp_de,  ]
    if (nzchar(comp_ate) && nrow(df) > 0) df <- df[df$competencia <= comp_ate, ]
    
    if (nrow(df) == 0)
      return(plotly_empty() %>%
               layout(paper_bgcolor = "transparent", plot_bgcolor = "transparent",
                      annotations = list(list(
                        text      = "Sem dados — registre indicadores na tela Coletar Dados",
                        x = 0.5, y = 0.5, xref = "paper", yref = "paper",
                        showarrow = FALSE,
                        font      = list(size = 13, color = "#A0A6B8")))))
    
    df <- df[order(df$competencia), ]
    df$comp_lbl <- sapply(df$competencia, fmt_competencia)
    ordem <- df$comp_lbl
    n     <- nrow(df)
    
    # Benchmark: trajetória linear de 0% até 100% ao longo do ciclo completo.
    # Se o usuário está vendo apenas uma janela (ex: mar→jun), o benchmark
    # reflete o trecho proporcional daquela janela dentro do ano (12 meses).
    # Isso evita que o benchmark reinicie em 0 quando a janela é recortada.
    all_meses <- get_competencias(ANO_REF)   # jan→dez (12 meses fixos)
    idx_de    <- match(if(nzchar(comp_de)) comp_de else all_meses[1], all_meses)
    idx_ate   <- match(if(nzchar(comp_ate)) comp_ate else all_meses[12], all_meses)
    if (is.na(idx_de))  idx_de  <- 1L
    if (is.na(idx_ate)) idx_ate <- 12L
    bench_inicio <- round((idx_de  - 1) / 12 * 100, 1)
    bench_fim    <- round(idx_ate        / 12 * 100, 1)
    df$prog_linear <- round(seq(bench_inicio, bench_fim, length.out = max(n, 2))[seq_len(n)], 1)
    
    # Garantia monotônica: a curva realizada nunca volta atrás
    # (se mês 3 = 20%, mês 4 sem dados mantém 20%; get_serie_consolidada já garante isso
    #  pois roda sobre o acumulado — mas reforçamos com cummax como segurança)
    df$avg_pct_mono <- cummax(df$avg_pct)
    
    plot_ly(df, x = ~comp_lbl) %>%
      add_lines(y = ~prog_linear, name = "Benchmark (trajetória esperada)",
                line = list(color = "rgba(160,166,184,.45)", width = 1.5, dash = "dash"),
                hovertemplate = "%{x}: %{y}% esperado<extra></extra>") %>%
      add_trace(y = ~round(avg_pct_mono, 1), name = "Atingimento Acumulado",
                type = "scatter", mode = "lines+markers+text",
                line   = list(color = "#3271FE", width = 2.5),
                marker = list(color = "#3271FE", size = 7,
                              line = list(color = "#fff", width = 2)),
                text          = ~paste0(round(avg_pct_mono, 1), "%"),
                textposition  = "top center",
                textfont      = list(size=10, color="#3271FE", family="Manrope,sans-serif"),
                fill          = "tozeroy",
                fillcolor     = "rgba(50,113,254,.06)",
                hovertemplate = "%{x}: %{y}% acumulado<extra></extra>") %>%
      layout(
        paper_bgcolor = "transparent", plot_bgcolor = "transparent",
        font  = list(family = "Manrope,sans-serif", size = 11, color = "#A0A6B8"),
        xaxis = list(title = "", showgrid = FALSE, showline = FALSE, zeroline = FALSE,
                     categoryorder = "array", categoryarray = ordem),
        yaxis = list(title = "", showgrid = FALSE, showline = FALSE, zeroline = FALSE,
                     showticklabels = FALSE, range = c(0, 120)),
        showlegend = TRUE,
        legend     = list(orientation = "h", x = 0, y = 1.18, font = list(size = 10)),
        hovermode  = "x unified",
        margin     = list(l = 8, r = 8, t = 28, b = 28)) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── ALERTAS — renderUI condicional (só aparece com dados) ───
  # Regra: card "Em Risco e Críticos" some quando n_alertas == 0
  # Regra: card "Coleta Pendente" some quando todos os KRs estão preenchidos
  # A seção inteira some se ambos os cards estiverem sem conteúdo
  output$alertas_secao <- renderUI({
    df       <- df_status()
    comp_lbl <- fmt_competencia(comp_sel() %||% "")
    
    crit     <- df[!is.na(df$status) & df$status == "vermelho", ]
    warn     <- df[!is.na(df$status) & df$status == "amarelo",  ]
    pnd      <- df[is.na(df$status), ]
    
    n_alertas  <- nrow(crit) + nrow(warn)
    n_pendentes <- nrow(pnd)
    
    # Sem nada para mostrar → retorna NULL (seção inteira oculta)
    if (n_alertas == 0 && n_pendentes == 0) return(NULL)
    
    # Monta só os cards com conteúdo
    cards <- list()
    
    # Card de alertas — só renderiza se houver ao menos 1
    if (n_alertas > 0) {
      chip_txt <- paste0(n_alertas, if (n_alertas == 1) " ativo" else " ativos")

      # Insight resumido: identifica objetivo com mais KRs críticos
      objs_info <- get_objetivos()
      insight_txt <- tryCatch({
        df_c <- df_status()
        prob  <- df_c[df_c$status %in% c("vermelho","amarelo") & !is.na(df_c$status), ]
        if (nrow(prob) > 0 && "id_objetivo" %in% names(prob)) {
          tbl <- sort(table(prob$id_objetivo), decreasing = TRUE)
          obj_top_id <- as.integer(names(tbl)[1])
          obj_top    <- objs_info[objs_info$id_objetivo == obj_top_id, ]
          obj_nome   <- if (nrow(obj_top) > 0) obj_top$nome[1] else "um objetivo"
          n_crit_txt <- nrow(crit)
          if (n_crit_txt > 0)
            paste0(n_crit_txt, " KR", if(n_crit_txt>1)"s críticos" else " crítico",
                   " — maior concentração: ", substr(obj_nome, 1, 30))
          else
            paste0(nrow(warn), " KR", if(nrow(warn)>1)"s" else "", " em risco — atenção requerida")
        } else ""
      }, error = function(e) "")

      cards[["alertas"]] <- div(class = "card",
                                div(class = "card-hdr",
                                    div(class = "card-ttl",
                                        HTML(paste0(
                                          '<span style="display:inline-flex;align-items:center;justify-content:center;',
                                          'width:18px;height:18px;border-radius:50%;background:rgba(255,84,96,.1);',
                                          'color:#FF5460;font-size:11px;font-weight:900;margin-right:6px">!</span>',
                                          'Em Risco e Críticos — ', comp_lbl))),
                                    tags$span(
                                      style = paste0(
                                        "display:inline-flex;align-items:center;padding:2px 9px;border-radius:99px;",
                                        "font-size:10px;font-weight:700;background:rgba(255,84,96,.08);color:#FF5460;",
                                        "border:1px solid rgba(255,84,96,.15)"),
                                      chip_txt)
                                ),
                                # Insight resumido
                                if (nzchar(insight_txt))
                                  div(style=paste0(
                                    "font-size:11px;color:#6B7080;background:#FFF8F8;",
                                    "border:1px solid rgba(255,84,96,.12);border-radius:7px;",
                                    "padding:7px 10px;margin-bottom:10px;line-height:1.5"),
                                    HTML(paste0('<span style="color:#FF5460;font-weight:700">⚠ </span>',
                                               insight_txt))),
                                # Críticos
                                if (nrow(crit) > 0) tagList(
                                  div(style="font-size:9.5px;font-weight:700;color:#A0A6B8;
                     text-transform:uppercase;letter-spacing:.1em;margin-bottom:6px",
                                      "CRÍTICO"),
                                  lapply(seq_len(min(nrow(crit), 3)), function(i) make_alert(crit[i,], "red"))
                                ),
                                # Em risco
                                if (nrow(warn) > 0) tagList(
                                  div(style="font-size:9.5px;font-weight:700;color:#A0A6B8;
                     text-transform:uppercase;letter-spacing:.1em;margin:10px 0 6px",
                                      "EM RISCO"),
                                  lapply(seq_len(min(nrow(warn), 3)), function(i) make_alert(warn[i,], "yellow"))
                                )
      )
    }
    
    # Card de coleta pendente — só renderiza se houver ao menos 1
    if (n_pendentes > 0) {
      cards[["pendencias"]] <- div(class = "card",
                                   div(class = "card-hdr",
                                       div(class = "card-ttl",
                                           HTML(paste0(
                                             '<span style="display:inline-flex;align-items:center;justify-content:center;',
                                             'width:18px;height:18px;border-radius:50%;background:#F0F2F6;',
                                             'color:#A0A6B8;font-size:11px;font-weight:900;margin-right:6px">○</span>',
                                             'Coleta Pendente — ', comp_lbl))),
                                       tags$a(
                                         class = "badge badge-blue", style = "cursor:pointer",
                                         onclick = "Shiny.setInputValue('nav_page','coleta',{priority:'event'})",
                                         "Preencher →")
                                   ),
                                   lapply(seq_len(min(nrow(pnd), 5)), function(i) {
                                     r <- pnd[i, ]
                                     div(class = "pend-item",
                                         div(class = "pend-kr", paste0("KR", r$id_kr)),
                                         div(class = "pend-info",
                                             div(class = "pend-nome", substr(r$nome_kr, 1, 42)),
                                             div(class = "pend-sub",
                                                 paste0("Meta: ", num_fmt(r$meta, unidade = r$unidade),
                                                        " ", r$unidade))
                                         ),
                                         div(class = "pend-resp", "Sem coleta")
                                     )
                                   })
      )
    }
    
    # Seção com section header + grid adaptável
    n_cards <- length(cards)
    grid_style <- if (n_cards == 2)
      "display:grid;grid-template-columns:1fr 1fr;gap:12px"
    else
      "display:grid;grid-template-columns:1fr;max-width:760px;gap:12px"
    
    tagList(
      div(class = "sec",
          "ALERTAS ESTRATÉGICOS",
          div(class="hint-wrap", style="display:inline-flex;vertical-align:middle;margin-left:4px",
              tags$button(class="hint-ico","?"),
              div(class="hint-bubble",
                  "Exibe KRs com atingimento abaixo de 80% (Em Risco: 60–79% | Crítico: < 60%) e KRs sem dados registrados no período selecionado.")
          )
      ),
      if (length(cards) == 0)
        empty_state("Nenhum KR crítico neste período")
      else
        div(style = grid_style, cards)
    )
  })

  # Mantidos para compatibilidade com outras abas que ainda os usem
  output$chip_alertas <- renderUI({
    df <- df_status()
    n  <- sum(df$status %in% c("vermelho","amarelo"), na.rm=TRUE)
    tags$span(class="chip", paste(n, "ativos"))
  })
  output$alertas_resumo  <- renderUI({ NULL })  # migrado para alertas_secao
  output$pendencias_resumo <- renderUI({ NULL }) # migrado para alertas_secao
  
  output$confianca_bars <- renderUI({
    # REGRA: esta seção exibe EXCLUSIVAMENTE a métrica qualitativa de confiança
    # Não usa percentual de atingimento nem mistura com performance
    comp <- comp_sel()
    qual <- get_qualitativo(competencia = comp)
    objs <- get_objetivos()
    
    if (nrow(objs) == 0) return(NULL)
    
    has_any_qual <- nrow(qual) > 0
    
    tagList(
      if (!has_any_qual)
        div(class = "sem-dados", style = "font-size:12px;padding:8px 0",
            "Sem análises qualitativas para ", fmt_competencia(comp), ".",
            tags$br(),
            tags$a(style="color:#3271FE;cursor:pointer;font-size:11px;font-weight:700",
                   onclick="Shiny.setInputValue('nav_page','coleta',{priority:'event'})",
                   "Registrar analise"))
      else
        lapply(seq_len(nrow(objs)), function(i) {
          ob    <- objs[i,]
          q_obj <- qual[qual$id_objetivo == ob$id_objetivo, ]
          conf_avg <- if (nrow(q_obj) > 0)
            round(mean(q_obj$confianca, na.rm = TRUE), 1) else NA
          conf_lbl  <- if (!is.na(conf_avg)) confianca_label(round(conf_avg)) else "Sem dados"
          conf_col  <- if (!is.na(conf_avg)) confianca_color(round(conf_avg)) else "#E8EBF5"
          conf_fill <- if (!is.na(conf_avg)) round((conf_avg / 4) * 100) else 0
          ltr <- OBJ_LTRS[min(i, 5)]
          
          div(class = "conf-row",
              div(class = "conf-hdr",
                  div(class = "conf-lbl",
                      paste0(ltr, " | ", substr(ob$nome, 1, 28), "...")),
                  # Mostra rótulo de confiança, não percentual de atingimento
                  tags$span(
                    style = paste0("font-size:10px;font-weight:800;padding:2px 7px;",
                                   "border-radius:5px;background:", conf_col, "22;color:", conf_col),
                    conf_lbl)
              ),
              # Barra de confiança (escala 0-4 → 0-100%)
              div(class="pb-wrap",
                  div(class="pb-fill",
                      style=paste0("width:",conf_fill,"%;background:",conf_col,";")))
          )
        })
    )
  })
  
  # helper alert item
  make_alert <- function(row, tipo) {
    cls  <- switch(tipo, red="al-crit", yellow="al-warn", "al-info")
    dot  <- switch(tipo, red="red", yellow="yellow", "grey")
    ttl  <- switch(tipo, red="Crítico", yellow="Em Risco", "Sem coleta")
    pct_s<- if(!is.na(row$percentual_atingimento))
      paste0(row$percentual_atingimento,"% atingido") else "Sem dados"
    # Clicável → navega para Deep Dive do KR
    div(class=paste("al-item",cls),
        style="cursor:pointer",
        onclick=sprintf(
          "Shiny.setInputValue('click_kr','%d',{priority:'event'})",
          as.integer(row$id_kr)),
        div(class=paste("al-dot",dot)),
        div(class="al-body",
            div(class="al-kr", paste0("KR",row$id_kr," | ",substr(row$nome_kr,1,36))),
            div(class=paste("al-title",tipo), ttl),
            div(class="al-desc",
                paste0("Meta: ", num_fmt(row$meta, unidade=row$unidade), " ", row$unidade,
                       " — ", pct_s))
        ),
        tags$span(style=paste0(
          "margin-left:auto;font-size:9.5px;font-weight:700;color:#A0A6B8;",
          "padding:2px 7px;border-radius:4px;background:#F2F4F8;white-space:nowrap"),
          "↗ Ver KR")
    )
  }
  
  # ══════════════════════════════════════════════════════
  # CAMADA 2 - POR OBJETIVO
  # ══════════════════════════════════════════════════════
  render_objetivos <- function() {
    objs <- get_objetivos()
    df   <- df_status()
    comp <- comp_sel()
    
    obj_id <- rv$obj_sel %||% objs$id_objetivo[1]
    
    tagList(
      # Breadcrumb
      div(class="drill-crumb",
          tags$span(class="drill-step",
                    onclick="Shiny.setInputValue('nav_page','geral',{priority:'event'})",
                    "Visão Geral"),
          tags$span(class="drill-sep","›"),
          tags$span(class="drill-step active","Por Objetivo")
      ),
      
      # Seletor de objetivo — estilo pill compacto MIRAI
      div(style="display:flex;gap:5px;margin-bottom:16px;flex-wrap:wrap;
                 padding:4px;background:#F2F4F8;border-radius:10px;width:fit-content",
          lapply(seq_len(nrow(objs)), function(i) {
            obj <- objs[i,]
            active <- obj$id_objetivo == obj_id
            col    <- OBJ_CORES[min(i,5)]
            tags$button(
              style=paste0(
                "cursor:pointer;padding:6px 14px;border:none;border-radius:8px;",
                "font-family:'Manrope',sans-serif;font-size:11px;font-weight:700;",
                "transition:all .13s;display:flex;align-items:center;gap:6px;",
                if (active)
                  paste0("background:#fff;color:",col,";",
                         "box-shadow:0 1px 4px rgba(0,0,0,.1);")
                else "background:transparent;color:#6B7080;"
              ),
              onclick=sprintf("Shiny.setInputValue('sel_obj_tab','%d',{priority:'event'})",
                              obj$id_objetivo),
              # Letra badge
              tags$span(style=paste0(
                "width:18px;height:18px;border-radius:4px;display:inline-flex;",
                "align-items:center;justify-content:center;font-size:9px;font-weight:900;",
                "flex-shrink:0;color:#fff;background:",col,";"),
                OBJ_LTRS[min(i,5)]),
              OBJ_SHORT[min(i, 5)]
            )
          })
      ),
      
      uiOutput("obj_detalhe"),
      
      div(class="sec","EVOLUÇÃO DO OBJETIVO"),
      div(class="card",
          plotlyOutput("chart_objetivo", height="190px")
      )
    )
  }
  
  observeEvent(input$sel_obj_tab, {
    rv$obj_sel <- as.integer(input$sel_obj_tab)
  }, ignoreInit=TRUE)
  
  output$obj_detalhe <- renderUI({
    obj_id <- rv$obj_sel %||% get_objetivos()$id_objetivo[1]
    da     <- df_resumo_anual()
    objs   <- get_objetivos()
    obj    <- objs[objs$id_objetivo==obj_id,]
    krs    <- da[da$id_objetivo==obj_id,]
    i      <- match(obj_id, objs$id_objetivo)
    col    <- OBJ_CORES[min(i,5)]
    comp_lbl <- fmt_competencia(comp_sel() %||% "")

    # Inclui KRs sem dados coletados (ex: KR1 aguardando metodologia)
    # get_resumo_anual_krs usa INNER JOIN, então KRs sem fact_indicadores ficam de fora
    all_dim  <- get_krs(obj_id)
    sem_dado <- setdiff(all_dim$id_kr, krs$id_kr)
    if (length(sem_dado) > 0) {
      stub <- all_dim[all_dim$id_kr %in% sem_dado, ]
      stub_krs <- data.frame(
        id_kr               = stub$id_kr,
        nome_kr             = stub$nome,
        unidade             = stub$unidade,
        tipo_consolidacao   = stub$tipo_consolidacao,
        meta_anual          = stub$meta,
        valor_anual         = NA_real_,
        pct_anual           = NA_real_,
        pct_anual_cap       = NA_real_,
        status_anual        = "nd",
        n_meses_registrados = 0L,
        ultimo_mes          = NA_character_,
        id_objetivo         = stub$id_objetivo,
        nome_objetivo       = stub$nome_objetivo,
        letra               = stub$letra,
        cor                 = stub$cor,
        categoria           = stub$categoria,
        responsavel_padrao  = NA_character_,
        stringsAsFactors    = FALSE
      )
      if (nrow(krs) == 0) {
        krs <- stub_krs
      } else {
        # rbind seguro: usa apenas colunas comuns entre os dois data frames
        common_cols <- intersect(names(krs), names(stub_krs))
        krs <- rbind(krs[, common_cols, drop = FALSE],
                     stub_krs[, common_cols, drop = FALSE])
      }
      krs <- krs[order(krs$id_kr), ]
    }

    if (nrow(all_dim) == 0)
      return(div(class="card",
                 div(class="sem-dados", style="padding:32px 0",
                     tags$div(style="font-size:24px;margin-bottom:8px", "OBJ"),
                     tags$p("Objetivo não encontrado."),
                     tags$a(style="color:#3271FE;cursor:pointer;font-weight:700;font-size:12px",
                            onclick="Shiny.setInputValue('nav_page','coleta',{priority:'event'})",
                            "Coletar agora"))))

    # % médio do objetivo: usa apenas KRs com dado (cap 100% por KR — padrão OKR)
    krs_com_dado <- krs[!is.na(krs$pct_anual), ]
    avg_obj <- if (nrow(krs_com_dado) > 0)
      round(mean(pmin(krs_com_dado$pct_anual, 100), na.rm = TRUE))
    else 0L
    st_obj  <- krs_com_dado$status_anual
    st_obj_geral <- if (any(st_obj=="vermelho",na.rm=T)) "vermelho" else
                    if (any(st_obj=="amarelo",na.rm=T))  "amarelo"  else "verde"

    div(class="card",
        # Cabeçalho do objetivo — estilo Qulture (barra colorida + métricas inline)
        div(style=paste0("margin:-18px -18px 16px;padding:16px 18px 14px;",
                         "border-radius:10px 10px 0 0;background:linear-gradient(135deg,",
                         col, "12 0%,", col, "05 100%);",
                         "border-bottom:1px solid ", col, "22;"),
            div(style="display:flex;align-items:flex-start;gap:12px",
                # Letra badge grande
                div(style=paste0("width:38px;height:38px;border-radius:9px;flex-shrink:0;",
                                 "background:", col, ";display:flex;align-items:center;",
                                 "justify-content:center;font-size:18px;font-weight:900;color:#fff"),
                    OBJ_LTRS[min(i,5)]),
                div(style="flex:1;min-width:0",
                    div(style="font-size:14px;font-weight:800;color:#1B1B1C;line-height:1.3;margin-bottom:4px",
                        obj$nome),
                    tags$span(class="badge", style=paste0("background:", col, "18;color:", col),
                              obj$categoria)
                ),
                # Percentual consolidado acumulado (não snapshot do mês)
                div(style="flex-shrink:0;text-align:right",
                    div(style=paste0("font-size:26px;font-weight:900;color:", status_cor(st_obj_geral)),
                        paste0(avg_obj, "%")),
                    div(style="font-size:9.5px;color:#A0A6B8;font-weight:600;text-transform:uppercase;letter-spacing:.08em;margin-top:1px",
                        paste0("acumulado jan→", comp_lbl))
                )
            )
        ),
        # Legenda de criticidade
        div(class="crit-legenda",
            div(class="crit-item",div(class="crit-dot",style="background:#FF5460"),tags$strong("Crítico"),"< 60%"),
            div(class="crit-item",div(class="crit-dot",style="background:#D97706"),tags$strong("Risco"),"60–79%"),
            div(class="crit-item",div(class="crit-dot",style="background:#18B884"),tags$strong("Alvo"),"≥ 80%"),
            div(class="crit-item",div(class="crit-dot",style="background:#A0A6B8"),tags$strong("S/Dados"),"—")
        ),
        # Pipeline de renovação — exibido apenas no Objetivo R (id=3)
        if (obj_id == 3L) {
          neg_df <- clientes_neg()
          div(style=paste0(
            "margin-bottom:14px;padding:12px 14px;border-radius:9px;",
            "background:rgba(102,59,142,.05);border:1px solid rgba(102,59,142,.18)"),
            # Cabeçalho com contador e botão adicionar
            div(style="display:flex;align-items:center;justify-content:space-between;margin-bottom:10px",
                div(style="display:flex;align-items:center;gap:8px",
                    div(style=paste0("font-size:9px;font-weight:800;letter-spacing:.12em;",
                                     "text-transform:uppercase;color:#663B8E"),
                        "↻ PIPELINE — CONTRATOS EM NEGOCIAÇÃO"),
                    tags$span(style=paste0(
                      "font-size:9px;font-weight:700;padding:2px 8px;border-radius:99px;",
                      "background:rgba(102,59,142,.12);color:#663B8E"),
                      paste0(nrow(neg_df), " contratos · H2/2026"))
                ),
                tags$button(
                  style=paste0("font-size:9.5px;font-weight:700;padding:4px 10px;",
                               "border-radius:6px;border:1px solid #663B8E;",
                               "background:rgba(102,59,142,.08);color:#663B8E;cursor:pointer"),
                  onclick="Shiny.setInputValue('neg_open_modal','add',{priority:'event'})",
                  "+ Adicionar")
            ),
            # Cards dos clientes com editar/excluir
            if (nrow(neg_df) > 0)
              div(style="display:flex;flex-direction:column;gap:6px",
                  lapply(seq_len(nrow(neg_df)), function(ni) {
                    ct <- neg_df[ni, ]
                    status_col <- switch(ct$status,
                      "Fechado"        = list(bg="rgba(24,184,132,.12)", fg="#18B884"),
                      "Em Negociação"  = list(bg="rgba(245,166,35,.12)",  fg="#D97706"),
                      "Perdido"        = list(bg="rgba(255,84,96,.12)",   fg="#FF5460"),
                                         list(bg="rgba(160,166,184,.12)", fg="#A0A6B8"))
                    div(style=paste0(
                      "display:flex;align-items:center;gap:8px;padding:7px 10px;",
                      "background:#fff;border-radius:7px;border:1px solid rgba(102,59,142,.15)"),
                      div(style=paste0("width:7px;height:7px;border-radius:50%;",
                                       "flex-shrink:0;background:#663B8E")),
                      div(style="flex:1;font-size:12px;font-weight:700;color:#1B1B1C", ct$nome_cliente),
                      if (!is.na(ct$valor_estimado))
                        div(style="font-size:10px;color:#6B7080;margin-right:4px",
                            paste0("R$ ", num_fmt(ct$valor_estimado, unidade="R$"))),
                      tags$span(style=paste0(
                        "font-size:9px;font-weight:700;padding:2px 7px;border-radius:4px;",
                        "background:", status_col$bg, ";color:", status_col$fg),
                        ct$status),
                      tags$button(style=paste0(
                        "font-size:10px;padding:2px 6px;border-radius:4px;border:none;",
                        "background:transparent;color:#A0A6B8;cursor:pointer"),
                        onclick=sprintf(
                          "Shiny.setInputValue('neg_open_modal','%d',{priority:'event'})",
                          ct$id),
                        "✎"),
                      tags$button(style=paste0(
                        "font-size:10px;padding:2px 6px;border-radius:4px;border:none;",
                        "background:transparent;color:#FF5460;cursor:pointer"),
                        onclick=sprintf(
                          "Shiny.setInputValue('neg_delete_id',%d,{priority:'event'})",
                          ct$id),
                        "✕")
                    )
                  })
              )
            else
              div(style="font-size:11px;color:#A0A6B8;text-align:center;padding:8px 0",
                  "Nenhum contrato cadastrado. Clique em + Adicionar para começar."),
            div(style="font-size:10.5px;color:#6B7080;margin-top:8px;line-height:1.5",
                "KR6 será atualizado automaticamente após fechamento de contrato.")
          )
        },

        lapply(seq_len(nrow(krs)), function(j) {
          kr      <- krs[j,]
          sem_coleta <- is.na(kr$pct_anual)
          pct     <- if (sem_coleta) 0 else (kr$pct_anual %||% 0)
          if (is.na(pct)) pct <- 0
          pct_display <- min(round(pct, 1), 999)
          st      <- if (sem_coleta) "nd" else (kr$status_anual %||% "nd")

          # Mini sparkline: omite para KRs sem coleta
          sparkline_html <- if (!sem_coleta) {
            serie_kr <- get_serie_kr(kr$id_kr)
            if (nrow(serie_kr) >= 2) {
              serie_kr <- tail(serie_kr[order(serie_kr$competencia),], 6)
              vals     <- serie_kr$valor_realizado
              metas    <- serie_kr$meta_mensal
              norm_max <- max(c(vals, metas), na.rm=TRUE)
              norm_max <- if (norm_max == 0) 1 else norm_max
              pts_r    <- round(vals / norm_max * 24, 1)
              pts_m    <- round(metas / norm_max * 24, 1)
              n_pts    <- length(vals)
              xs       <- seq(0, 76, length.out = n_pts)
              path_r   <- paste0("M", paste(paste0(round(xs,1),",",24-pts_r), collapse=" L"))
              path_m   <- paste0("M", paste(paste0(round(xs,1),",",24-pts_m), collapse=" L"))
              col_sp   <- status_cor(st)
              as.character(tags$svg(
                xmlns="http://www.w3.org/2000/svg", viewBox="0 0 80 28",
                class="kr-sparkline",
                tags$path(d=path_m, stroke="rgba(160,166,184,.4)", `stroke-width`="1",
                          fill="none", `stroke-dasharray`="3,2"),
                tags$path(d=path_r, stroke=col_sp, `stroke-width`="1.8", fill="none")
              ))
            } else ""
          } else ""

          valor_txt <- if (!sem_coleta && !is.na(kr$valor_anual))
            paste0(num_fmt(kr$valor_anual, unidade = kr$unidade),
                   " / ", num_fmt(kr$meta_anual, unidade = kr$unidade),
                   " ", kr$unidade,
                   " (", kr$n_meses_registrados, " meses)")
          else
            paste0("Meta: ", num_fmt(kr$meta_anual, unidade = kr$unidade), " ", kr$unidade)

          # Badge inferior: "Aguardando metodologia" para KRs sem coleta
          bottom_label <- if (sem_coleta)
            tags$span(style=paste0(
              "font-size:9px;font-weight:700;padding:2px 9px;border-radius:4px;",
              "background:rgba(160,166,184,.15);color:#A0A6B8"),
              "Aguardando metodologia")
          else
            div(class=paste0("kr-pill pill-",st), toupper(st))

          div(class=paste0("kr-row st-",st),
              div(class="kr-row-top",
                  div(class="kr-nome", kr$nome_kr),
                  HTML(sparkline_html),
                  div(class="kr-right",
                      div(class="kr-meta-txt", valor_txt),
                      if (!sem_coleta)
                        div(class=paste0("kr-pct bg-",st), paste0(pct_display,"%"))
                  )
              ),
              prog_bar(min(pct, 100), st),
              div(class="kr-bottom",
                  div(class="kr-data",
                      if (sem_coleta) "Sem coleta registrada"
                      else paste0("Jan → ", fmt_competencia(kr$ultimo_mes %||% "-"))),
                  tags$button(class="kr-dive",
                              onclick=sprintf("event.stopPropagation();Shiny.setInputValue('click_kr','%d',{priority:'event'})",
                                              kr$id_kr),
                              "↗ Deep Dive"),
                  bottom_label
              )
          )
        })
    )
  })
  
  observeEvent(input$click_kr, {
    rv$kr_sel  <- as.integer(input$click_kr)
    rv$page    <- "krs"
    session$sendCustomMessage("setNav","krs")
  }, ignoreInit=TRUE)

  # ── CRUD clientes em negociação ──────────────────────────────
  # Abre modal: "add" = novo | "<id>" = editar
  observeEvent(input$neg_open_modal, {
    val <- input$neg_open_modal
    is_edit <- !is.null(val) && val != "add" && !is.na(suppressWarnings(as.integer(val)))
    edit_id <- if (is_edit) as.integer(val) else NULL
    rv$neg_edit_id <- edit_id
    ct <- if (is_edit) {
      all_neg <- get_clientes_negociacao()
      all_neg[all_neg$id == edit_id, ]
    } else data.frame(nome_cliente="", status="Em Negociação",
                      valor_estimado=NA, data_prevista_fechamento=NA,
                      observacoes="", stringsAsFactors=FALSE)

    showModal(modalDialog(
      title = if (is_edit) "Editar cliente" else "Adicionar cliente",
      size  = "s",
      easyClose = TRUE,
      div(style="display:flex;flex-direction:column;gap:10px",
          div(tags$label(style="font-size:11px;font-weight:700;color:#6B7080;text-transform:uppercase;letter-spacing:.06em","Nome do cliente *"),
              textInput("neg_nome", NULL, value = ct$nome_cliente %||% "", width="100%",
                        placeholder="Ex.: Empresa ABC")),
          div(tags$label(style="font-size:11px;font-weight:700;color:#6B7080;text-transform:uppercase;letter-spacing:.06em","Status"),
              selectInput("neg_status", NULL, width="100%",
                          choices = c("Em Negociação","Fechado","Perdido","Aguardando"),
                          selected = ct$status %||% "Em Negociação")),
          div(tags$label(style="font-size:11px;font-weight:700;color:#6B7080;text-transform:uppercase;letter-spacing:.06em","Valor estimado (R$)"),
              numericInput("neg_valor", NULL,
                           value  = if (!is.na(ct$valor_estimado %||% NA)) ct$valor_estimado else NA,
                           min=0, step=1000, width="100%")),
          div(tags$label(style="font-size:11px;font-weight:700;color:#6B7080;text-transform:uppercase;letter-spacing:.06em","Previsão de fechamento"),
              textInput("neg_data", NULL,
                        value = ct$data_prevista_fechamento %||% "",
                        width="100%", placeholder="AAAA-MM-DD")),
          div(tags$label(style="font-size:11px;font-weight:700;color:#6B7080;text-transform:uppercase;letter-spacing:.06em","Observações"),
              textAreaInput("neg_obs", NULL, value = ct$observacoes %||% "",
                            width="100%", rows=2, resize="none",
                            placeholder="Contexto, próximos passos..."))
      ),
      footer = div(style="display:flex;gap:8px;justify-content:flex-end",
                   modalButton("Cancelar"),
                   actionButton("neg_salvar", if (is_edit) "Salvar" else "Adicionar",
                                class="btn-primary",
                                style=paste0("background:#663B8E;border:none;color:#fff;",
                                             "font-weight:700;padding:6px 18px;border-radius:7px")))
    ))
  }, ignoreInit=TRUE)

  observeEvent(input$neg_salvar, {
    nome <- trimws(input$neg_nome %||% "")
    if (!nzchar(nome)) return()
    tryCatch({
      upsert_cliente_negociacao(
        id             = rv$neg_edit_id,
        nome_cliente   = nome,
        kr_relacionado = 6L,
        status         = input$neg_status %||% "Em Negociação",
        valor_estimado = input$neg_valor,
        data_prevista  = input$neg_data %||% NA,
        observacoes    = input$neg_obs %||% ""
      )
      rv$neg_ts <- rv$neg_ts + 1L
      removeModal()
    }, error = function(e) {
      showNotification(paste("Erro ao salvar:", e$message), type="error", duration=5)
    })
  }, ignoreInit=TRUE)

  observeEvent(input$neg_delete_id, {
    id_del <- as.integer(input$neg_delete_id)
    tryCatch({
      delete_cliente_negociacao(id_del)
      rv$neg_ts <- rv$neg_ts + 1L
    }, error = function(e) {
      showNotification(paste("Erro ao excluir:", e$message), type="error", duration=5)
    })
  }, ignoreInit=TRUE)

  output$chart_objetivo <- renderPlotly({
    obj_id <- rv$obj_sel %||% get_objetivos()$id_objetivo[1]
    # get_serie_objetivo() agora retorna valores acumulados ponto a ponto
    df <- get_serie_objetivo(obj_id, ano = ANO_REF)
    
    if (nrow(df) == 0)
      return(plotly_empty() %>% layout(
        paper_bgcolor = "transparent", plot_bgcolor = "transparent",
        annotations   = list(list(
          text      = "Sem dados históricos — registre indicadores na tela Coletar Dados",
          x = 0.5, y = 0.5, xref = "paper", yref = "paper",
          showarrow = FALSE, font = list(size = 12, color = "#A0A6B8")))))
    
    df    <- df[order(df$competencia), ]
    df$comp_lbl <- sapply(df$competencia, fmt_competencia)
    ordem <- df$comp_lbl
    objs  <- get_objetivos()
    i     <- match(obj_id, objs$id_objetivo)
    col   <- OBJ_CORES[min(i, 5)]
    n_obj <- nrow(df)
    
    # Benchmark proporcional ao ciclo anual
    all_meses  <- get_competencias(ANO_REF)
    idx_ultimo <- match(max(df$competencia), all_meses)
    if (is.na(idx_ultimo)) idx_ultimo <- n_obj
    bench_fim  <- round(idx_ultimo / 12 * 100, 1)
    df$prog_linear <- round(seq(0, bench_fim, length.out = max(n_obj, 2))[seq_len(n_obj)], 1)
    
    # Garantia monotônica na curva realizada
    df$avg_pct_mono <- cummax(df$avg_pct)
    
    plot_ly(df, x = ~comp_lbl) %>%
      add_lines(y = ~prog_linear, name = "Benchmark",
                line = list(color = "rgba(160,166,184,.45)", width = 1.5, dash = "dash"),
                hovertemplate = "%{x}: %{y}% esperado<extra></extra>") %>%
      add_trace(y = ~round(avg_pct_mono, 1), name = "Atingimento Acumulado",
                type = "scatter", mode = "lines+markers+text",
                line   = list(color = col, width = 2.5),
                marker = list(color = col, size = 7, line = list(color = "#fff", width = 2)),
                text          = ~paste0(round(avg_pct_mono, 1), "%"),
                textposition  = "top center",
                textfont      = list(size=10, color=col, family="Manrope,sans-serif"),
                hovertemplate = "%{x}: %{y:.1f}% acumulado<extra></extra>") %>%
      layout(
        paper_bgcolor = "transparent", plot_bgcolor = "transparent",
        font  = list(family = "Manrope,sans-serif", size = 11, color = "#A0A6B8"),
        xaxis = list(title = "", showgrid = FALSE, showline = FALSE, zeroline = FALSE,
                     categoryorder = "array", categoryarray = ordem),
        yaxis = list(title = "", showgrid = FALSE, showline = FALSE, zeroline = FALSE,
                     showticklabels = FALSE, range = c(0, 125)),
        showlegend = TRUE,
        legend     = list(orientation = "h", x = 0, y = 1.2, font = list(size = 10)),
        hovermode  = "x unified",
        margin     = list(l = 8, r = 8, t = 28, b = 28)) %>%
      config(displayModeBar = FALSE)
  })
  
  # ══════════════════════════════════════════════════════
  # CAMADA 3 - KR DETALHADO
  # ══════════════════════════════════════════════════════
  render_krs <- function() {
    krs  <- get_krs()
    kr_choices <- setNames(krs$id_kr,
                           paste0("[", krs$letra, "] ", krs$nome))
    
    tagList(
      div(class="drill-crumb",
          tags$span(class="drill-step",
                    onclick="Shiny.setInputValue('nav_page','geral',{priority:'event'})",
                    "Visão Geral"),
          tags$span(class="drill-sep",">"),
          tags$span(class="drill-step",
                    onclick="Shiny.setInputValue('nav_page','objetivos',{priority:'event'})",
                    "Por Objetivo"),
          tags$span(class="drill-sep",">"),
          tags$span(class="drill-step active","Por KR")
      ),
      
      # ── Seletor + tabs de modo de visualização ───────────
      div(style="display:flex;gap:12px;align-items:flex-end;margin-bottom:16px;flex-wrap:wrap",
          div(class="fg", style="max-width:440px;margin-bottom:0",
              tags$label(class="fg-lbl","Selecionar Key Result"),
              selectInput("sel_kr_det", NULL, choices=kr_choices,
                          selected=rv$kr_sel, width="100%")
          ),
          div(class="chart-tabs",
              tags$button(class="chart-tab active", id="tab_coleta",
                          onclick="Shiny.setInputValue('kr_view_tab','coleta',{priority:'event'})",
                          "Por Coleta"),
              tags$button(class="chart-tab", id="tab_acumulado",
                          onclick="Shiny.setInputValue('kr_view_tab','acumulado',{priority:'event'})",
                          paste0("Acumulado / Média"))
          )
      ),
      
      # ── Painéis de info + gráfico ─────────────────────
      div(class="cgrid-eq",
          div(class="card",
              div(class="card-hdr",
                  uiOutput("chart_kr_titulo"),
                  uiOutput("kr_tipo_badge", inline=TRUE)
              ),
              plotlyOutput("chart_kr_serie", height="260px")
          ),
          # Informações do KR — colapsável (hint)
          div(class="card",
              # Toggle button
              tags$button(class="kr-info-toggle",
                          onclick="(function(b){var body=b.closest('.card').querySelector('.kr-info-body');var arr=b.querySelector('.toggle-arrow');body.classList.toggle('open');arr.style.transform=body.classList.contains('open')?'rotate(180deg)':'rotate(0deg)'})(this)",
                          div(style="display:flex;align-items:center;gap:6px",
                              div(class="hint-ico","i"),
                              tags$span("Informações do KR")),
                          tags$span(class="toggle-arrow","▼")
              ),
              div(class="kr-info-body",  # começa fechado; open = aberto
                  uiOutput("kr_info_det")
              )
          )
      ),
      
      div(class="sec","ANÁLISE QUALITATIVA - COMPETÊNCIA SELECIONADA"),
      uiOutput("qual_display")
    )
  }
  
  observeEvent(input$sel_kr_det, {
    rv$kr_sel <- as.integer(input$sel_kr_det)
  }, ignoreInit=TRUE)
  
  # Controla o tab de visão (coleta vs acumulado)
  rv$kr_view <- "coleta"
  observeEvent(input$kr_view_tab, {
    rv$kr_view <- input$kr_view_tab
    # Atualiza estilo visual dos tabs via JS
    session$sendCustomMessage("setKrTab", input$kr_view_tab)
  }, ignoreInit=TRUE)
  
  output$chart_kr_titulo <- renderUI({
    kr_id <- rv$kr_sel %||% get_krs()$id_kr[1]
    krs   <- get_krs()
    kr    <- krs[krs$id_kr == kr_id, ]
    tipo  <- if (nrow(kr) > 0) kr$tipo_consolidacao %||% "media" else "media"

    if (is.null(rv$kr_view) || rv$kr_view == "coleta") {
      ttl <- if (tipo == "acumulado")
        "Coleta Mensal — valores que compõem o acumulado"
      else
        "Por Coleta — cada registro é uma medida independente"
      div(class="card-ttl", ttl)
    } else {
      ttl <- switch(tipo,
        "acumulado" = paste0("Acumulado no Ano ", ANO_REF, " — Soma progressiva"),
        "media"     = paste0("Média do Período ", ANO_REF, " — Evolução da média"),
        "taxa"      = paste0("Taxa Média ", ANO_REF, " — Evolução da taxa"),
        "estoque"   = paste0("Patamar Atual ", ANO_REF, " — Valor máximo atingido"),
        paste0("Consolidado ", ANO_REF))
      div(class="card-ttl", ttl)
    }
  })
  
  output$kr_tipo_badge <- renderUI({
    kr_id <- rv$kr_sel %||% get_krs()$id_kr[1]
    krs   <- get_krs()
    kr    <- krs[krs$id_kr == kr_id, ]
    if (nrow(kr) == 0) return(NULL)
    tipo  <- kr$tipo_consolidacao %||% "media"
    cls   <- paste0("tipo-chip tipo-", tipo)
    pol_badge <- if (is_menor_melhor(kr_id))
      tags$span(style="font-size:9px;font-weight:800;padding:1px 6px;border-radius:4px;background:rgba(102,59,142,.1);color:#663B8E;margin-left:6px",
                "↓ Menor = Melhor")
    else
      tags$span(style="font-size:9px;font-weight:800;padding:1px 6px;border-radius:4px;background:rgba(24,184,132,.1);color:#18B884;margin-left:6px",
                "↑ Maior = Melhor")
    tagList(
      tags$span(class=cls, paste0(tipo_icon(tipo), " ", tipo_label(tipo))),
      pol_badge
    )
  })
  
  output$chart_kr_serie <- renderPlotly({
    kr_id <- rv$kr_sel %||% get_krs()$id_kr[1]
    req(kr_id)
    view  <- rv$kr_view %||% "coleta"
    krs_all <- get_krs()
    kr_info <- krs_all[krs_all$id_kr == kr_id, ]
    tipo    <- if (nrow(kr_info) > 0) kr_info$tipo_consolidacao %||% "media" else "media"

    empty_plot <- function(msg)
      plotly_empty() %>% layout(
        paper_bgcolor = "transparent", plot_bgcolor = "transparent",
        annotations  = list(list(text = msg, x = 0.5, y = 0.5,
                                 xref = "paper", yref = "paper", showarrow = FALSE,
                                 font = list(size = 12, color = "#A0A6B8"))))

    # ── TAB "ACUMULADO / MÉDIA" ─────────────────────────────
    if (view == "acumulado") {
      da <- get_serie_kr_anual(kr_id, ano = ANO_REF)
      if (nrow(da) == 0)
        return(empty_plot(paste0("Sem dados de ", ANO_REF, " — registre na tela Coletar Dados")))

      da <- da[order(da$competencia), ]
      da$comp_lbl <- sapply(da$competencia, fmt_competencia)
      ordem_a  <- da$comp_lbl
      cor_tipo <- switch(tipo,"acumulado"="#3271FE","media"="#34C3D0",
                         "taxa"="#FF9E62","estoque"="#663B8E","#3271FE")
      unid    <- da$unidade[1]
      meta_an <- da$meta_kr[1]

      nome_serie <- switch(tipo,
                           "acumulado" = "Acumulado no Ano",
                           "media"     = paste0("Média do Período"),
                           "taxa"      = "Taxa Média do Período",
                           "estoque"   = "Patamar Atual",
                           "Consolidado")

      if (tipo == "acumulado") {
        # ACUMULADO: linha + área + projeção linear como benchmark
        p <- plot_ly(da, x = ~comp_lbl) %>%
          add_lines(y = ~meta_trajetoria, name = "Trajetória Esperada",
                    line = list(color = "rgba(160,166,184,.7)", width = 1.5, dash = "dash"),
                    hovertemplate = paste0("%{x}: esperado %{y} ", unid, "<extra></extra>")) %>%
          add_trace(y = ~valor_anual, name = nome_serie,
                    type = "scatter", mode = "lines+markers+text",
                    line   = list(color = cor_tipo, width = 3),
                    marker = list(color = cor_tipo, size = 9,
                                  line = list(color = "#fff", width = 2)),
                    text = ~num_fmt(valor_anual, unidade = unid),
                    textposition = "top center",
                    textfont = list(size=9, color=cor_tipo, family="Manrope,sans-serif"),
                    fill = "tozeroy", fillcolor = paste0(cor_tipo, "15"),
                    hovertemplate = paste0("%{x}<br>", nome_serie, ": %{y} ",
                                           unid, "<extra></extra>"))
      } else {
        # MEDIA / TAXA / ESTOQUE: barras por coleta + linha de meta horizontal
        cores_barras <- vapply(da$pct_anual, function(p) {
          if (p >= 80) "#18B884" else if (p >= 60) "#F5A623" else "#FF5460"
        }, character(1))
        p <- plot_ly(da, x = ~comp_lbl) %>%
          add_lines(y = ~meta_trajetoria, name = "Meta",
                    line = list(color = "rgba(160,166,184,.7)", width = 1.5, dash = "dash"),
                    hovertemplate = paste0("%{x}: meta %{y} ", unid, "<extra></extra>")) %>%
          add_bars(y = ~valor_anual, name = nome_serie,
                   marker = list(color = cores_barras,
                                 line = list(color = "#fff", width = 1.5)),
                   text = ~paste0(round(valor_anual, 1)),
                   textposition = "outside",
                   textfont = list(size = 9, family = "Manrope,sans-serif"),
                   hovertemplate = paste0("<b>%{x}</b><br>", nome_serie, ": %{y} ",
                                          unid, "<extra></extra>"))
      }

      p <- p %>% layout(
          paper_bgcolor = "transparent", plot_bgcolor = "transparent",
          font   = list(family = "Manrope,sans-serif", size = 11, color = "#A0A6B8"),
          barmode = "group",
          xaxis  = list(title = "", showgrid = FALSE, showline = FALSE, zeroline = FALSE,
                        categoryorder = "array", categoryarray = ordem_a),
          yaxis  = list(title = unid, showgrid = TRUE, gridcolor = "rgba(0,0,0,.04)",
                        showline = FALSE, zeroline = FALSE),
          showlegend = TRUE,
          legend = list(orientation = "h", x = 0, y = 1.2, font = list(size = 10)),
          hovermode = "x unified",
          margin = list(l = 44, r = 10, t = 28, b = 28)) %>%
        config(displayModeBar = FALSE)

      return(p)
    }

    # ── TAB "POR COLETA" — cada registro como ponto isolado ──
    df <- get_serie_kr(kr_id)
    comp_de  <- input$fil_comp_de  %||% ""
    if (nzchar(comp_de) && nrow(df) > 0) df <- df[df$competencia >= comp_de, ]
    df <- df[df$competencia <= (comp_sel() %||% max(df$competencia)), ]
    if (nrow(df) == 0)
      return(empty_plot("Sem dados para este KR — registre na tela Coletar Dados"))

    df <- df[order(df$competencia), ]
    df$comp_lbl <- sapply(df$competencia, fmt_competencia)
    ordem <- df$comp_lbl
    unid  <- df$unidade[1]

    # Cores por status (recalculadas com polaridade)
    cores_barras <- vapply(seq_len(nrow(df)), function(i) {
      pct <- calc_pct(df$valor_realizado[i], df$meta_kr[i], kr_id)
      if (pct >= 80) "#18B884" else if (pct >= 60) "#F5A623" else "#FF5460"
    }, character(1))

    # Y ceiling = max(valores) × 1.15 — nunca a meta anual (evita barras achatadas)
    y_max_coleta <- max(c(df$valor_realizado, 0), na.rm = TRUE) * 1.15
    if (y_max_coleta == 0) y_max_coleta <- (df$meta_kr[1] %||% 1) * 1.2

    plot_ly(df, x = ~comp_lbl) %>%
      add_lines(y = ~meta_kr, name = "Meta",
                line = list(color = "rgba(50,113,254,.3)", width = 1.5, dash = "dot"),
                hovertemplate = paste0("Meta: %{y} ", unid, "<extra></extra>")) %>%
      add_bars(y = ~valor_realizado, name = "Realizado",
               marker = list(color = cores_barras,
                             line = list(color = "#fff", width = 1.5)),
               text = ~num_fmt(valor_realizado, unidade = unid),
               textposition = "outside",
               textfont = list(size = 9, family = "Manrope,sans-serif"),
               hovertemplate = paste0("<b>%{x}</b><br>Realizado: %{y} ",
                                      unid, "<extra></extra>"),
               cliponaxis = FALSE) %>%
      layout(paper_bgcolor = "transparent", plot_bgcolor = "transparent",
             font     = list(family = "Manrope,sans-serif", size = 11, color = "#A0A6B8"),
             barmode  = "group",
             xaxis    = list(title = "", showgrid = FALSE, showline = FALSE, zeroline = FALSE,
                             categoryorder = "array", categoryarray = ordem),
             yaxis    = list(title = unid, showgrid = TRUE,
                             gridcolor = "rgba(0,0,0,.04)", showline = FALSE, zeroline = FALSE,
                             range = list(0, y_max_coleta)),
             showlegend = TRUE,
             legend   = list(orientation = "h", x = 0, y = 1.2, font = list(size = 10)),
             hovermode = "x unified",
             margin   = list(l = 44, r = 10, t = 36, b = 28)) %>%
      config(displayModeBar = FALSE)
  })
  
  output$kr_info_det <- renderUI({
    kr_id <- rv$kr_sel %||% get_krs()$id_kr[1]
    req(kr_id)
    krs  <- get_krs()
    kr   <- krs[krs$id_kr == kr_id, ]
    if (nrow(kr) == 0) return(NULL)
    
    df_mensal <- get_serie_kr(kr_id)
    ult <- if (nrow(df_mensal) > 0) df_mensal[nrow(df_mensal), ] else NULL
    
    # Consolidado anual
    da  <- get_serie_kr_anual(kr_id, ano = ANO_REF)
    tipo <- kr$tipo_consolidacao %||% "media"
    meta_an <- kr$meta
    
    valor_an  <- if (nrow(da) > 0) da$valor_anual[nrow(da)] else NA
    pct_an    <- if (!is.na(valor_an)) calc_pct(valor_an, meta_an, kr_id) else NA
    st_an     <- if (!is.na(pct_an))
      ifelse(pct_an >= 80, "verde", ifelse(pct_an >= 60, "amarelo", "vermelho")) else "nd"
    n_meses   <- nrow(da)
    
    tagList(
      # ── Objetivo e descrição
      div(class="fg",
          div(class="fg-lbl","Objetivo"),
          div(style="font-size:13px;font-weight:600;color:#1B1B1C", kr$nome_objetivo)
      ),
      div(class="fg",
          div(class="fg-lbl","Descrição"),
          div(style="font-size:12px;color:#6B7080;line-height:1.5", kr$descricao %||% "-")
      ),
      
      # ── Meta + tipo de consolidação
      div(class="fg-2",
          div(
            div(class="fg-lbl","Meta Anual"),
            div(style="font-size:15px;font-weight:800;color:#3271FE",
                paste(num_fmt(kr$meta, unidade=kr$unidade), kr$unidade))
          ),
          div(
            div(class="fg-lbl","Consolidação"),
            tags$span(class=paste0("tipo-chip tipo-",tipo),
                      paste0(tipo_icon(tipo), " ", tipo_label(tipo)))
          )
      ),
      
      # ── Frequência
      div(class="fg",
          div(class="fg-lbl","Frequência de Coleta"),
          div(style="font-size:12px;font-weight:600", kr$frequencia)
      ),
      
      # ── Consolidado anual em destaque
      div(style="border-top:1px solid #E8EBF5;padding-top:10px;margin-top:2px",
          div(class="fg-lbl", paste0("POSIÇÃO CONSOLIDADA - ", ANO_REF,
                                     " (", n_meses, " meses)")),
          if (!is.na(valor_an)) {
            tagList(
              div(class=paste0("preview-box pv-",st_an), style="margin-top:6px",
                  div(style="display:flex;justify-content:space-between;align-items:baseline",
                      div(class="pv-pct", paste0(pct_an, "%")),
                      div(style="font-size:12px;color:#6B7080;font-weight:600",
                          paste(num_fmt(valor_an, unidade=kr$unidade), kr$unidade))
                  ),
                  div(class="anual-prog-wrap",
                      div(class="anual-prog-fill",
                          style=paste0("width:", min(pct_an,100), "%;",
                                       "background:", status_cor(st_an), ";"))
                  ),
                  div(class="pv-status", style="margin-top:6px",
                      tags$span(class=status_badge_cls(st_an), status_label(st_an)))
              )
            )
          } else {
            empty_state("Sem dados registrados")
          }
      ),
      
      # ── Último mês registrado
      if (!is.null(ult) && !is.na(ult$percentual_atingimento)) {
        div(style="border-top:1px solid #E8EBF5;padding-top:10px;margin-top:8px",
            div(class="fg-lbl",
                paste0("ÚLTIMO MÊS - ", fmt_competencia(ult$competencia))),
            div(style="display:flex;gap:12px;margin-top:6px",
                div(
                  div(class="fg-lbl","Realizado"),
                  div(style="font-size:14px;font-weight:800;color:#1B1B1C",
                      paste(num_fmt(ult$valor_realizado, unidade=kr$unidade), kr$unidade))
                ),
                div(
                  div(class="fg-lbl","Atingimento"),
                  div(class=paste0("kval ",
                                   if(ult$percentual_atingimento>=80)"g"
                                   else if(ult$percentual_atingimento>=60)"y" else "r"),
                      style="font-size:16px",
                      paste0(ult$percentual_atingimento, "%"))
                )
            )
        )
      },

      # ── Fórmula de cálculo
      div(style="border-top:1px solid #E8EBF5;padding-top:10px;margin-top:8px",
          div(class="fg-lbl", "FÓRMULA DE CÁLCULO"),
          div(style="font-size:12px;color:#6B7080;line-height:1.6;background:#F8F9FC;border-radius:7px;padding:10px 12px;border:1px solid #E2E6EF;margin-top:4px", {
            formula_txt <- switch(tipo,
              "acumulado" = "Σ(valores coletados no ano) / meta anual × 100",
              "media"     = "Média dos valores coletados no período / meta × 100",
              "taxa"      = "Média das taxas coletadas / meta × 100",
              "estoque"   = "Valor mais recente coletado / meta × 100",
              "valor / meta × 100")
            pol_txt <- if (is_menor_melhor(kr_id))
              tags$div(style="margin-top:6px;color:#663B8E;font-weight:700",
                       "Polaridade invertida: meta / valor × 100 — quanto abaixo da meta, melhor")
            else NULL
            tagList(
              tags$div(tags$strong("Tipo: "), tipo_label(tipo)),
              tags$div(style="margin-top:4px", tags$strong("Fórmula: "), formula_txt),
              pol_txt,
              tags$div(style="margin-top:6px;font-size:10px;color:#A0A6B8",
                       "Fonte: dados coletados via tela Coletar Dados")
            )
          })
      )
    )
  })
  
  output$qual_display <- renderUI({
    kr_id <- rv$kr_sel %||% get_krs()$id_kr[1]
    req(kr_id)
    comp <- comp_sel()
    qual <- get_qualitativo(id_kr=kr_id, competencia=comp)
    if(nrow(qual)==0)
      return(div(class="card",div(class="sem-dados",
                                  "Sem análise qualitativa para esta competência.",
                                  tags$br(),
                                  tags$a(style="color:#3271FE;cursor:pointer;font-weight:700",
                                         onclick="Shiny.setInputValue('nav_page','coleta',{priority:'event'})",
                                         "Preencher agora"))))
    q <- qual[1,]
    conf_col <- confianca_color(q$confianca)
    conf_lbl <- confianca_label(q$confianca)
    
    div(class="card",
        div(class="card-hdr",
            div(class="card-ttl","Análise - ",fmt_competencia(comp)),
            tags$span(style=paste0("font-size:11px;font-weight:700;padding:3px 10px;",
                                   "border-radius:99px;background:",conf_col,"22;color:",conf_col),
                      paste0("Confiança: ", conf_lbl))
        ),
        div(class="cgrid-eq",
            div(
              div(class="qual-bloco",
                  tags$span(class="qual-bloco-lbl","Contexto do Resultado"),
                  div(class="qual-bloco-txt",q$contexto_resultado %||% "-")
              ),
              div(class="qual-bloco",
                  tags$span(class="qual-bloco-lbl","Ações em Andamento"),
                  div(class="qual-bloco-txt",q$acoes_andamento %||% "-")
              )
            ),
            div(class="qual-bloco",
                tags$span(class="qual-bloco-lbl","Resultados Esperados"),
                div(class="qual-bloco-txt",q$resultados_esperados %||% "-")
            )
        )
    )
  })
  
  # ── Cards consolidados anuais (Visão Geral) ────────────
  output$anual_krs_cards <- renderUI({
    da <- df_resumo_anual()
    if (nrow(da) == 0)
      return(empty_state("Sem dados registrados",
               tags$a(style="color:#3271FE;font-size:12px",
                      onclick="Shiny.setInputValue('nav_page','coleta',{priority:'event'})",
                      "→ Ir para Coletar Dados")))

    # Filtro por objetivo selecionado no pill
    obj_fil <- rv$kr_obj_fil %||% 0L
    if (obj_fil > 0) da <- da[da$id_objetivo == obj_fil, ]
    if (nrow(da) == 0)
      return(empty_state("Nenhum KR com dados para este objetivo no período."))
    
    div(class="anual-grid",
        lapply(seq_len(nrow(da)), function(i) {
          r      <- da[i, ]
          tipo   <- r$tipo_consolidacao
          col    <- r$cor
          pct    <- r$pct_anual
          st     <- r$status_anual
          vlbl   <- paste0(num_fmt(r$valor_anual, unidade=r$unidade),
                           if (tipo == "acumulado")
                             paste0(" / ", num_fmt(r$meta_anual, unidade=r$unidade), " ", r$unidade)
                           else
                             paste0(" ", r$unidade))
          
          div(class="anual-card",
              onclick=sprintf("Shiny.setInputValue('click_anual_kr','%d',{priority:'event'})",
                              r$id_kr),
              div(class="anual-card-top",
                  div(class="anual-kr-nome", title=r$nome_kr,
                      r$nome_kr,
                      if (is_menor_melhor(r$id_kr))
                        tags$span(style="display:inline-block;margin-left:6px;font-size:9px;font-weight:800;padding:1px 6px;border-radius:4px;background:rgba(102,59,142,.1);color:#663B8E",
                                  "↓ Menor = Melhor")
                      else
                        tags$span(style="display:inline-block;margin-left:6px;font-size:9px;font-weight:800;padding:1px 6px;border-radius:4px;background:rgba(24,184,132,.1);color:#18B884",
                                  "↑ Maior = Melhor")
                  ),
                  div(class="anual-pct", style=paste0("color:",status_cor(st)), paste0(pct,"%"))
              ),
              div(class="anual-prog-wrap",
                  div(class="anual-prog-fill",
                      style=paste0("width:",min(pct,100),"%;background:",status_cor(st),";"  ))
              ),
              div(class="anual-meses", style="margin-top:7px;display:flex;align-items:center;flex-wrap:wrap;gap:4px",
                  tags$span(style="font-weight:700;color:#1B1B1C", vlbl),
                  tags$span(style="color:#D0D5E0", "·"),
                  tags$span(title=r$nome_objetivo,
                            style=paste0("font-weight:700;color:",col),
                            paste0(r$letra, " | ", substr(r$nome_objetivo,1,18), "…")),
                  tags$span(style="color:#D0D5E0", "·"),
                  paste0(r$n_meses_registrados, "m"),
                  tags$span(style="color:#D0D5E0", "·"),
                  tags$span(class=status_badge_cls(st), status_label(st))
              ),
              tags$button(class="anual-dive",
                          onclick=sprintf("event.stopPropagation();Shiny.setInputValue('click_anual_kr','%d',{priority:'event'})",
                                          r$id_kr),
                          "↗ Deep Dive")
          )
        })
    )
  })
  
  # ══════════════════════════════════════════════════════
  # CENTRAL DE ALERTAS
  # ══════════════════════════════════════════════════════
  render_alertas <- function() {
    df   <- df_status()
    comp <- comp_sel()
    comp_lbl <- fmt_competencia(comp %||% "")
    
    crit <- df[!is.na(df$status) & df$status=="vermelho",]
    warn <- df[!is.na(df$status) & df$status=="amarelo",]
    sem  <- df[is.na(df$status),]
    
    tagList(
      div(class="sec",paste0("ALERTAS - ",comp_lbl)),
      div(class="cgrid-eq",
          # Desempenho crítico
          div(class="card",
              div(class="card-hdr",
                  div(class="card-ttl","[!] Desempenho Crítico"),
                  tags$span(class="badge badge-red",paste(nrow(crit),"KRs"))
              ),
              if(nrow(crit)==0)
                div(class="sem-dados","Nenhum KR crítico nesta competência")
              else
                tagList(lapply(seq_len(nrow(crit)), function(i) make_alert(crit[i,],"red")))
          ),
          # Em risco
          div(class="card",
              div(class="card-hdr",
                  div(class="card-ttl","Em Risco"),
                  tags$span(class="badge badge-yellow",paste(nrow(warn),"KRs"))
              ),
              if(nrow(warn)==0)
                div(class="sem-dados","Nenhum KR em risco nesta competência")
              else
                tagList(lapply(seq_len(nrow(warn)), function(i) make_alert(warn[i,],"yellow")))
          )
      ),
      div(class="sec","AUSÊNCIA DE COLETA"),
      div(class="card",
          div(class="card-hdr",
              div(class="card-ttl","[ ] KRs sem dados na competência selecionada"),
              tags$span(class="badge",paste(nrow(sem),"pendentes"))
          ),
          if(nrow(sem)==0)
            div(class="sem-dados","Todos os KRs preenchidos para esta competência")
          else {
            lapply(seq_len(nrow(sem)), function(i) {
              r <- sem[i,]
              div(class="al-item al-info",
                  div(class="al-dot grey"),
                  div(class="al-body",
                      div(class="al-kr",paste0("KR",r$id_kr)),
                      div(class="al-title grey",r$nome_kr),
                      div(class="al-desc",
                          paste0("Meta: ",num_fmt(r$meta)," ",r$unidade))
                  )
              )
            })
          }
      )
    )
  }
  
  # ══════════════════════════════════════════════════════
  # TABELA GERENCIAL
  # ══════════════════════════════════════════════════════
  render_tabela <- function() {
    tagList(
      div(class="sec","TABELA GERENCIAL - EXPORTÁVEL"),
      div(class="export-bar",
          downloadButton("btn_export_csv",
                         label = tagList(tags$span("[CSV]"), " Exportar CSV"),
                         class = "btn-export"),
          tags$span(style="font-size:11px;color:#A0A6B8",
                    "Exporta todos os registros visíveis com os filtros aplicados")
      ),
      div(class="card",
          div(class="card-hdr",
              div(class="card-ttl","Consolidado por Competência | KR | Objetivo"),
              tags$span(class="badge badge-blue","2026 - todos os meses")
          ),
          DTOutput("dt_gerencial")
      )
    )
  }
  
  output$dt_gerencial <- renderDT({
    comp   <- if (!is.null(input$fil_comp)   && nzchar(input$fil_comp))    input$fil_comp   else NULL
    obj_id <- if (!is.null(input$fil_obj)    && input$fil_obj != "0")      input$fil_obj    else NULL
    st_fil <- if (!is.null(input$fil_status) && input$fil_status != "todos") input$fil_status else NULL
    
    df <- get_tabela_gerencial(comp, obj_id, st_fil)
    if (nrow(df) == 0)
      return(datatable(
        data.frame(
          Mensagem = "Nenhum dado registrado. Utilize a tela Coletar Dados para iniciar o preenchimento."
        ),
        rownames = FALSE,
        options  = list(dom = "t", language = list(emptyTable = "Sem registros"))
      ))
    
    df_out <- data.frame(
      Objetivo             = df$objetivo,
      KR                   = df$kr,
      Competencia          = sapply(df$competencia, fmt_competencia),
      Unidade              = df$unidade,
      Realizado            = mapply(num_fmt, df$valor_realizado, unidade=df$unidade),
      Meta                 = mapply(num_fmt, df$meta,            unidade=df$unidade),
      Atingimento          = paste0(round(df$percentual_atingimento, 1), "%"),
      Status               = toupper(ifelse(is.na(df$status), "SEM DADOS", df$status)),
      Confianca            = sapply(df$confianca,
                                    function(x) if (is.na(x)) "---" else confianca_label(x)),
      Responsavel          = ifelse(is.na(df$responsavel), "---", df$responsavel),
      Contexto             = ifelse(is.na(df$contexto_resultado),   "---", df$contexto_resultado),
      Acoes                = ifelse(is.na(df$acoes_andamento),      "---", df$acoes_andamento),
      Resultados_Esperados = ifelse(is.na(df$resultados_esperados), "---", df$resultados_esperados),
      Preenchido_em        = substr(ifelse(is.na(df$timestamp_preenchimento),
                                           "---", df$timestamp_preenchimento), 1, 16),
      stringsAsFactors = FALSE
    )
    
    datatable(df_out,
              options = list(
                pageLength = 15,
                scrollX    = TRUE,
                dom        = "frtip",
                language   = list(
                  search   = "Buscar:",
                  info     = "Mostrando _START_ a _END_ de _TOTAL_ registros",
                  paginate = list(previous = "Anterior", `next` = "Proximo")
                )
              ),
              rownames = FALSE,
              class    = "compact stripe hover"
    )
  }, server = FALSE)
  
  # ── Download CSV da tabela gerencial ────────────────────
  output$btn_export_csv <- downloadHandler(
    filename = function() {
      comp_ate <- comp_sel() %||% format(Sys.Date(), "%Y-%m")
      paste0("MIRAI_OKR_", ANO_REF, "_ate_", comp_ate, ".csv")
    },
    content = function(file) {
      comp   <- comp_sel() %||% NULL
      st_fil <- if (!is.null(input$fil_status) && input$fil_status != "todos")
        input$fil_status else NULL
      df <- get_tabela_gerencial(NULL, NULL, st_fil, ano = ANO_REF)
      
      if (nrow(df) == 0) {
        write.csv(data.frame(Mensagem = "Sem dados"), file, row.names = FALSE)
        return()
      }
      
      df_exp <- data.frame(
        Objetivo             = df$objetivo,
        KR                   = df$kr,
        Tipo_Consolidacao    = df$tipo_consolidacao,
        Competencia          = df$competencia,
        Unidade              = df$unidade,
        Valor_Realizado      = df$valor_realizado,
        Meta                 = df$meta,
        Pct_Atingimento      = round(df$percentual_atingimento, 1),
        Status               = toupper(ifelse(is.na(df$status), "SEM DADOS", df$status)),
        Confianca_Qualitativa= sapply(df$confianca,
                                      function(x) if(is.na(x)) "" else confianca_label(x)),
        Responsavel          = ifelse(is.na(df$responsavel), "", df$responsavel),
        Contexto_Resultado   = ifelse(is.na(df$contexto_resultado),   "", df$contexto_resultado),
        Acoes_Andamento      = ifelse(is.na(df$acoes_andamento),      "", df$acoes_andamento),
        Resultados_Esperados = ifelse(is.na(df$resultados_esperados), "", df$resultados_esperados),
        Preenchido_em        = substr(ifelse(is.na(df$timestamp_preenchimento),
                                             "", df$timestamp_preenchimento), 1, 16),
        stringsAsFactors = FALSE
      )
      # UTF-8 com BOM via writeChar (compativel com shinyapps.io)
      bom <- "﻿"
      out <- capture.output(write.csv(df_exp, stdout(), row.names = FALSE))
      writeLines(c(bom, out), con = file, useBytes = FALSE)
    }
  )
  
  # ══════════════════════════════════════════════════════
  # COLETAR DADOS
  # ══════════════════════════════════════════════════════
  render_coleta <- function() {
    objs <- get_objetivos()
    obj_ch <- setNames(objs$id_objetivo,
                       paste0(OBJ_LTRS[seq_len(nrow(objs))], " - ", substr(objs$nome,1,45),"..."))
    
    # Todos os 12 meses do ano estratégico (jan-dez 2026)
    # Padrão: mês atual se dentro do ano, senão último mês do ano
    comp_opts  <- get_competencias(ano = ANO_REF)
    hoje_comp  <- format(Sys.Date(), "%Y-%m")
    sel_comp   <- if (hoje_comp %in% comp_opts) hoje_comp else comp_opts[length(comp_opts)]
    comp_lbls  <- setNames(comp_opts, sapply(comp_opts, fmt_competencia))
    
    tagList(
      div(class="sec","REGISTRO DE DADOS"),
      div(class="form-grid",
          # ── Card quantitativo ──────────────────────────
          div(class="form-card",
              div(class="form-card-accent fa-blue"),
              div(class="form-card-body",
                  div(class="form-card-ttl","Dados Quantitativos"),
                  div(class="form-card-sub",
                      "Registre o valor realizado por competência. O sistema sobrescreve automaticamente registros do mesmo período."),
                  
                  div(class="fg-2",
                      div(class="fg",
                          tags$label(class="fg-lbl","Objetivo"),
                          selectInput("col_obj",NULL,choices=obj_ch,width="100%")
                      ),
                      div(class="fg",
                          tags$label(class="fg-lbl","Competência"),
                          selectInput("col_comp",NULL,choices=comp_lbls,
                                      selected=sel_comp,width="100%")
                      )
                  ),
                  div(class="fg",
                      tags$label(class="fg-lbl","Key Result"),
                      selectInput("col_kr",NULL,choices=c("Selecione um objetivo..."=""),width="100%")
                  ),
                  uiOutput("col_kr_info"),
                  div(class="fg-2",
                      div(class="fg",
                          tags$label(class="fg-lbl","Valor Realizado"),
                          # Input dinâmico: step e placeholder variam por unidade
                          uiOutput("col_valor_input"),
                          uiOutput("col_unidade_hint")
                      ),
                      div(class="fg",
                          tags$label(class="fg-lbl","Responsável"),
                          textInput("col_resp",NULL,placeholder="Nome do responsável",width="100%")
                      )
                  ),
                  uiOutput("col_preview"),
                  tags$button(class="btn-primary","Salvar Registro",
                              onclick="Shiny.setInputValue('btn_salvar_quant',Math.random())")
              )
          ),
          
          # ── Card qualitativo ───────────────────────────
          div(class="form-card",
              div(class="form-card-accent fa-dark"),
              div(class="form-card-body",
                  div(class="form-card-ttl","Analise Qualitativa"),
                  div(class="form-card-sub",
                      "Estruture a análise em três blocos para sustentar a leitura estratégica na RAE."),
                  
                  div(class="fg-2",
                      div(class="fg",
                          tags$label(class="fg-lbl","Key Result"),
                          selectInput("col_kr_q",NULL,choices=c("Selecione..."=""),width="100%")
                      ),
                      div(class="fg",
                          tags$label(class="fg-lbl","Responsável"),
                          textInput("col_resp_q",NULL,placeholder="Nome",width="100%")
                      )
                  ),
                  div(class="fg",
                      tags$label(class="fg-lbl","1. Contexto do Resultado"),
                      textAreaInput("col_ctx",NULL,rows=3,width="100%",
                                    placeholder="Qual contexto explica o resultado desta competência? O que aconteceu?"),
                      div(class="fg-hint","Descreva os fatores internos/externos que influenciaram o resultado.")
                  ),
                  div(class="fg",
                      tags$label(class="fg-lbl","2. Ações em Andamento ou Planejadas"),
                      textAreaInput("col_acoes",NULL,rows=3,width="100%",
                                    placeholder="Quais ações estão em andamento ou planejadas para reverter/manter o resultado?"),
                      div(class="fg-hint","Seja específico: quem, o quê, quando.")
                  ),
                  div(class="fg",
                      tags$label(class="fg-lbl","3. Resultados Esperados"),
                      textAreaInput("col_expect",NULL,rows=3,width="100%",
                                    placeholder="Qual resultado você espera a partir dessas ações no próximo ciclo?"),
                      div(class="fg-hint","Conecte a expectativa ao nível de confiança selecionado abaixo.")
                  ),
                  div(class="fg",
                      tags$label(class="fg-lbl","Nível de Confiança no Atingimento da Meta"),
                      uiOutput("col_confianca_ui"),
                      div(class="fg-hint","Evite o neutro: escolha entre Baixa ou Alta.")
                  ),
                  tags$button(class="btn-dark","Salvar Análise",
                              onclick="Shiny.setInputValue('btn_salvar_qual',Math.random())")
              )
          )
      ),
      uiOutput("toast_ui")
    )
  }
  
  # Atualiza KRs ao mudar objetivo
  observeEvent(input$col_obj, {
    req(input$col_obj)
    krs <- get_krs(as.integer(input$col_obj))
    ch  <- setNames(krs$id_kr, krs$nome)
    updateSelectInput(session,"col_kr",  choices=ch)
    updateSelectInput(session,"col_kr_q",choices=ch)
  }, ignoreInit=TRUE)
  
  # Input de valor com step e placeholder adaptados à unidade do KR
  output$col_valor_input <- renderUI({
    kr_id <- input$col_kr
    if (is.null(kr_id) || !nzchar(kr_id)) {
      return(numericInput("col_valor", NULL, value = NULL, min = 0, width = "100%"))
    }
    krs <- get_krs()
    kr  <- krs[krs$id_kr == as.integer(kr_id), ]
    if (nrow(kr) == 0) {
      return(numericInput("col_valor", NULL, value = NULL, min = 0, width = "100%"))
    }
    unid <- kr$unidade
    
    if (unid == "R$") {
      # Monetário: 2 casas, step 0.01, placeholder "ex: 850000,00"
      tagList(
        numericInput("col_valor", NULL, value = NULL, min = 0,
                     step = 0.01, width = "100%"),
        tags$script(HTML(
          "$(document).ready(function() {
             var el = document.getElementById('col_valor');
             if (el) { el.setAttribute('step','0.01');
                       el.setAttribute('placeholder','ex: 850000,00'); }
           });"))
      )
    } else {
      # Demais unidades: inteiros ou 1 casa decimal
      step_val <- switch(unid,
                         "pontos" = 0.1, "%" = 0.1, "dias" = 0.1, 1)
      numericInput("col_valor", NULL, value = NULL, min = 0,
                   step = step_val, width = "100%")
    }
  })
  
  # Info box do KR
  # Hint de unidade de medida abaixo do campo Valor Realizado
  output$col_unidade_hint <- renderUI({
    req(input$col_kr)
    krs <- get_krs()
    kr  <- krs[krs$id_kr == as.integer(input$col_kr), ]
    if (nrow(kr) == 0) return(NULL)
    unid <- kr$unidade
    
    # Instrução de preenchimento adaptada à unidade
    instrucao <- if (unid == "R$") {
      "Use ponto como separador decimal - ex: 850000.50 (o R Shiny lê ponto)"
    } else if (unid %in% c("pontos", "%", "dias")) {
      "Use ponto para decimais se necessário - ex: 78.5"
    } else {
      "Informe um valor inteiro."
    }
    
    meta_fmt <- num_fmt(kr$meta, unidade = unid)
    
    div(class = "fg-hint", style = "margin-top:4px;line-height:1.5",
        tags$span(style = "display:block",
                  tags$strong("Unidade: "), unid,
                  tags$span(style = "margin-left:10px;color:#1B1B1C",
                            tags$strong("Meta: "), meta_fmt, " ", unid)),
        tags$span(style = paste0("display:block;margin-top:3px;",
                                 if (unid == "R$") "color:#FF9E62;font-weight:700;" else "color:#A0A6B8;"),
                  "", instrucao)
    )
  })
  
  output$col_kr_info <- renderUI({
    req(input$col_kr)
    krs <- get_krs()
    kr  <- krs[krs$id_kr==as.integer(input$col_kr),]
    if(nrow(kr)==0) return(NULL)
    div(class="kr-info-box",
        div(class="ki-item",
            tags$span(class="ki-lbl","Objetivo:"),
            tags$span(class="ki-val",substr(kr$nome_objetivo,1,30))
        ),
        div(class="ki-item",
            tags$span(class="ki-lbl","Unidade:"),
            tags$span(class="ki-val",kr$unidade)
        ),
        div(class="ki-item",
            tags$span(class="ki-lbl","Meta:"),
            tags$span(class="ki-val",
                      paste(num_fmt(kr$meta, unidade = kr$unidade), kr$unidade))
        ),
        div(class="ki-item",
            tags$span(class="ki-lbl","Frequência:"),
            tags$span(class="ki-val",kr$frequencia)
        )
    )
  })
  
  # Preview atingimento
  output$col_preview <- renderUI({
    req(input$col_kr, input$col_valor)
    krs <- get_krs()
    kr  <- krs[krs$id_kr == as.integer(input$col_kr), ]
    if (nrow(kr) == 0 || is.na(input$col_valor)) return(NULL)
    unid <- kr$unidade
    pct  <- calc_pct(input$col_valor, kr$meta, as.integer(input$col_kr))
    st   <- if (pct >= 80) "verde" else if (pct >= 60) "amarelo" else "vermelho"
    lbl  <- switch(st, verde="No Alvo", amarelo="Em Risco", "Critico")
    v_fmt  <- num_fmt(input$col_valor, unidade = unid)
    m_fmt  <- num_fmt(kr$meta,         unidade = unid)
    div(class = paste0("preview-box pv-", st),
        div(class = "pv-pct", paste0(pct, "%")),
        div(style = "font-size:11px;color:#6B7080;margin:4px 0",
            paste0(v_fmt, " ", unid, " de ", m_fmt, " ", unid)),
        prog_bar(pct, st),
        div(class = "pv-status", lbl)
    )
  })
  
  # Confiança 4 pontos
  output$col_confianca_ui <- renderUI({
    opts <- list(
      list(v=1,icon="(1)",lbl="Muito Baixa",cls="sel-1"),
      list(v=2,icon="(2)",lbl="Baixa",      cls="sel-2"),
      list(v=3,icon="(3)",lbl="Alta",        cls="sel-3"),
      list(v=4,icon="(4)",lbl="Muito Alta",  cls="sel-4")
    )
    div(class="conf4-wrap",
        lapply(opts, function(o) {
          sel <- identical(as.integer(rv$confianca), as.integer(o$v))
          tags$button(
            class=paste("conf4-btn", if(sel) o$cls else ""),
            onclick=sprintf("Shiny.setInputValue('col_conf_sel','%d',{priority:'event'})",o$v),
            tags$span(class="conf4-icon",o$icon),
            tags$span(class="conf4-lbl",o$lbl)
          )
        })
    )
  })
  
  observeEvent(input$col_conf_sel, {
    rv$confianca <- as.integer(input$col_conf_sel)
  }, ignoreInit=TRUE)
  
  # Toast
  toast_msg <- reactiveVal(NULL)
  output$toast_ui <- renderUI({
    msg <- toast_msg()
    if(is.null(msg)) return(NULL)
    div(class=paste0("toast toast-",msg$cls),msg$txt)
  })
  observe({
    req(toast_msg())
    invalidateLater(4000,session)
    toast_msg(NULL)
  })
  
  # Salvar quantitativo
  observeEvent(input$btn_salvar_quant, {
    req(input$col_kr, input$col_valor, input$col_comp)
    krs <- get_krs()
    kr  <- krs[krs$id_kr==as.integer(input$col_kr),]
    tryCatch({
      res <- upsert_indicador(
        id_kr           = as.integer(input$col_kr),
        competencia     = input$col_comp,
        valor_realizado = input$col_valor,
        meta            = kr$meta,
        responsavel     = input$col_resp %||% ""
      )
      toast_msg(list(cls="ok",
                     txt=paste0("Salvo! Competência: ",fmt_competencia(input$col_comp),
                                " | Atingimento: ",res$pct,"% - ",toupper(res$status))))
      refresh(Sys.time())
    }, error=function(e)
      toast_msg(list(cls="err",txt=paste("Erro:",e$message)))
    )
  }, ignoreInit=TRUE)
  
  # Salvar qualitativo
  observeEvent(input$btn_salvar_qual, {
    req(input$col_kr_q, input$col_ctx, input$col_comp)
    tryCatch({
      upsert_qualitativo(
        id_kr               = as.integer(input$col_kr_q),
        competencia         = input$col_comp,
        responsavel         = input$col_resp_q %||% "",
        contexto_resultado  = input$col_ctx    %||% "",
        acoes_andamento     = input$col_acoes  %||% "",
        resultados_esperados= input$col_expect %||% "",
        confianca           = rv$confianca
      )
      toast_msg(list(cls="ok",txt="Analise qualitativa salva com sucesso!"))
      refresh(Sys.time())
    }, error=function(e)
      toast_msg(list(cls="err",txt=paste("Erro:",e$message)))
    )
  }, ignoreInit=TRUE)
  
  
  # ══════════════════════════════════════════════════════
  # GESTÃO DE DADOS - Excluir registros
  # ══════════════════════════════════════════════════════
  render_gestao <- function() {
    krs  <- get_krs()
    kr_del_ch <- c("Todos os KRs" = "0",
                   setNames(krs$id_kr, paste0("[", krs$letra, "] ", krs$nome)))
    comp_all  <- get_competencias(ano = ANO_REF)
    comp_lbls <- c("Todas as competências" = "0",
                   setNames(comp_all, sapply(comp_all, fmt_competencia)))
    
    tagList(
      div(class="sec", "GESTÃO DE DADOS - EXCLUSÃO DE REGISTROS"),
      div(class="card",
          div(class="card-hdr",
              div(class="card-ttl", "Atencao: a exclusão é permanente e irreversível"),
              tags$span(class="badge badge-red", "Ação destrutiva")
          ),
          div(style="font-size:12px;color:#6B7080;margin-bottom:16px;line-height:1.6",
              "Selecione o KR e a competência que deseja apagar. ",
              "O sistema remove o registro quantitativo ", tags$strong("e"), " a análise qualitativa associada."
          ),
          div(class="gestao-filtro",
              div(style="flex:1;min-width:200px",
                  tags$label(class="fg-lbl", "Filtrar por KR"),
                  selectInput("gestao_kr_fil", NULL, choices = kr_del_ch,
                              selected = "0", width = "100%")
              ),
              div(style="flex:0 0 200px",
                  tags$label(class="fg-lbl", "Filtrar por Competência"),
                  selectInput("gestao_comp_fil", NULL, choices = comp_lbls,
                              selected = "0", width = "100%")
              )
          ),
          uiOutput("gestao_lista")
      ),
      uiOutput("gestao_modal")
    )
  }
  
  output$gestao_lista <- renderUI({
    refresh()
    registros <- get_registros_para_exclusao(ano = ANO_REF)
    
    # Aplica filtros do painel
    kr_f    <- input$gestao_kr_fil   %||% "0"
    comp_f  <- input$gestao_comp_fil %||% "0"
    if (!is.null(kr_f)   && kr_f   != "0")
      registros <- registros[registros$id_kr == as.integer(kr_f), ]
    if (!is.null(comp_f) && comp_f != "0")
      registros <- registros[registros$competencia == comp_f, ]
    
    if (nrow(registros) == 0)
      return(div(class = "sem-dados",
                 "Nenhum registro encontrado para os filtros selecionados."))
    
    lapply(seq_len(nrow(registros)), function(i) {
      r     <- registros[i, ]
      pct   <- round(r$percentual_atingimento, 1)
      st    <- r$status %||% "nd"
      key   <- paste0(r$id_kr, "__", r$competencia)
      
      div(class = "gestao-row",
          div(class = "gestao-comp", fmt_competencia(r$competencia)),
          div(class = "gestao-info",
              div(class = "gestao-kr",
                  paste0("[", r$letra, "] ", r$nome_kr)),
              div(class = "gestao-meta",
                  paste0(r$nome_objetivo,
                         if (!is.na(r$responsavel) && nzchar(r$responsavel %||% ""))
                           paste0(" | ", r$responsavel) else "",
                         if (r$tem_qualitativo == 1) " | com analise" else ""))
          ),
          div(class = "gestao-val",
              div(style = paste0("color:", status_cor(st), ";font-size:13px;font-weight:800"),
                  paste0(pct, "%")),
              div(style = "font-size:10px;color:#A0A6B8",
                  paste0(num_fmt(r$valor_realizado, unidade=r$unidade),
                         " ", r$unidade))
          ),
          tags$button(class = "btn-del",
                      onclick = sprintf(
                        "Shiny.setInputValue('del_confirm_key','%s',{priority:'event'})", key),
                      "Excluir")
      )
    })
  })
  
  # Modal de confirmação
  output$gestao_modal <- renderUI({
    key <- input$del_confirm_key %||% ""
    if (!nzchar(key)) return(NULL)
    parts <- strsplit(key, "__")[[1]]
    if (length(parts) != 2) return(NULL)
    id_kr_m <- parts[1]; comp_m <- parts[2]
    
    krs <- get_krs()
    kr  <- krs[krs$id_kr == as.integer(id_kr_m), ]
    kr_nome <- if (nrow(kr) > 0) kr$nome[1] else paste0("KR ", id_kr_m)
    
    div(class = "modal-overlay",
        onclick = "Shiny.setInputValue('del_confirm_key','',{priority:'event'})",
        div(class = "modal-box",
            onclick = "event.stopPropagation()",
            div(class = "modal-title", "Confirmar exclusao"),
            div(class = "modal-desc",
                tags$strong("KR: "), kr_nome, tags$br(),
                tags$strong("Competência: "), fmt_competencia(comp_m), tags$br(), tags$br(),
                "Esta ação removerá ", tags$strong("permanentemente"), " o registro quantitativo ",
                "e a análise qualitativa associada. Não é possível desfazer."
            ),
            div(class = "modal-actions",
                tags$button(class = "btn-cancel",
                            onclick = "Shiny.setInputValue('del_confirm_key','',{priority:'event'})",
                            "Cancelar"),
                tags$button(class = "btn-confirm-del",
                            onclick = sprintf(
                              "Shiny.setInputValue('del_execute_key','%s',{priority:'event'})", key),
                            "Sim, excluir")
            )
        )
    )
  })
  
  # Executar exclusão após confirmação
  observeEvent(input$del_execute_key, {
    key <- input$del_execute_key %||% ""
    if (!nzchar(key)) return()
    parts <- strsplit(key, "__")[[1]]
    if (length(parts) != 2) return()
    
    tryCatch({
      delete_registro_completo(
        id_kr       = as.integer(parts[1]),
        competencia = parts[2]
      )
      # Limpa modal e atualiza
      session$sendCustomMessage("clearDelKey", list())
      refresh(Sys.time())
      toast_msg(list(cls = "ok",
                     txt = paste0("Registro de ", fmt_competencia(parts[2]),
                                  " excluído com sucesso.")))
    }, error = function(e) {
      toast_msg(list(cls = "err", txt = paste("Erro ao excluir:", e$message)))
    })
  }, ignoreInit = TRUE)
  # ══════════════════════════════════════════════════════
  # PORTFÓLIO ESTRATÉGICO — servidor com CRUD completo
  # ══════════════════════════════════════════════════════
  
  # ── Reactive: recarrega dados do banco ───────────────
  pm_trigger <- reactiveVal(0)
  pm_data <- reactive({
    pm_trigger()  # invalida quando algo muda
    df <- pm_get_projetos()
    # Junta orc_realizado calculado dos lançamentos
    real <- pm_get_orc_realizado_por_projeto()
    if (nrow(real)) {
      df$orc_realizado <- NULL  # remove coluna estática
      df <- merge(df, real, by="id_projeto", all.x=TRUE)
      df$total_realizado[is.na(df$total_realizado)] <- 0
      names(df)[names(df)=="total_realizado"] <- "orc_realizado"
    }
    df
  })
  
  pm_fmt_r <- function(x) ifelse(is.na(x) | x==0, "—",
                                 paste0("R$ ", formatC(as.numeric(x), format="f", digits=0,
                                                       big.mark=".", decimal.mark=",")))
  pm_st_cor <- function(st) switch(st %||% "Aguardando",
                                   "No prazo"="#18B884","Em risco"="#F5A623",
                                   "Atrasado"="#FF3B4E","Concluído"="#3271FE","#A0A6B8")
  
  # ── Filtros dinâmicos ─────────────────────────────────
  observe({
    area_ch <- c("Todas"="todas", setNames(AREAS_PMO, AREAS_PMO))
    st_ch   <- c("Todos"="todos", setNames(STATUS_PMO, STATUS_PMO))
    obj_ch  <- c("Todos"="todos", setNames(OBJS_MIRAI, OBJS_MIRAI))
    updateSelectInput(session, "pm_fil_area",     choices=area_ch)
    updateSelectInput(session, "pm_fil_area2",    choices=area_ch)
    updateSelectInput(session, "pm_fil_status",   choices=st_ch)
    updateSelectInput(session, "pm_fil_obj",      choices=obj_ch)
    updateSelectInput(session, "pm_fil_obj_heat",
                      choices=c("Nenhum (mostrar todos)"="todos", setNames(OBJS_MIRAI, OBJS_MIRAI)))
  })
  
  # ── Dados filtrados ───────────────────────────────────
  pm_df_p1 <- reactive({
    df  <- pm_data()
    af  <- input$pm_fil_area   %||% "todas"
    sf  <- input$pm_fil_status %||% "todos"
    ojf <- input$pm_fil_obj    %||% "todos"
    if (af  != "todas") df <- df[df$area   == af, ]
    if (sf  != "todos") df <- df[df$status == sf, ]
    if (ojf != "todos") {
      mat  <- pm_make_score_matrix(df)
      oi   <- match(ojf, OBJS_MIRAI)
      if (!is.na(oi)) {
        eleg <- rownames(mat)[mat[,oi] >= 3]
        df   <- df[df$codigo %in% eleg, ]
      }
    }
    df
  })
  
  pm_df_p2 <- reactive({
    df <- pm_data()
    af <- input$pm_fil_area2 %||% "todas"
    if (af != "todas") df <- df[df$area == af, ]
    df
  })
  
  # ══════════════════════════════════════════════════════
  # PAINEL 1 — VISÃO GERAL
  # ══════════════════════════════════════════════════════
  
  output$pm_banner_orc <- renderUI({
    df   <- pm_data()
    prev <- sum(df$orc_previsto,  na.rm=TRUE)
    real <- sum(df$orc_realizado, na.rm=TRUE)
    pct  <- if (prev > 0) round(real/prev*100, 1) else 0
    div(class="pm-orcamento-total",
        div(div(class="pot-lbl","PORTFÓLIO 2026 — ORÇAMENTO TOTAL"),
            div(class="pot-val", pm_fmt_r(prev))),
        div(div(class="pot-lbl","REALIZADO"),
            div(class="pot-val", if(real>0) pm_fmt_r(real) else "—")),
        div(div(class="pot-lbl","EXECUÇÃO"),
            div(class="pot-val", if(real>0) paste0(pct,"% do orçamento") else "—")),
        div(div(class="pot-lbl","PROJETOS ATIVOS"),
            div(class="pot-val", nrow(df[df$ativo==1,]))),
        div(div(class="pot-lbl","FATURAMENTO ALVO"),
            div(class="pot-val","R$ 12.000.000"))
    )
  })
  
  output$pm_kpi_cards <- renderUI({
    df   <- pm_df_p1()
    tot  <- nrow(df)
    ok   <- sum(df$status=="No prazo",   na.rm=TRUE)
    risk <- sum(df$status=="Em risco",   na.rm=TRUE)
    late <- sum(df$status=="Atrasado",   na.rm=TRUE)
    nd   <- sum(df$status=="Aguardando", na.rm=TRUE)
    div(class="pm-kpi-row",
        div(class="pm-kcard pk-total",
            div(class="pk-lbl","Projetos"),
            div(class="pk-val",tot),
            div(class="pk-sub","no filtro atual")),
        div(class="pm-kcard pk-ok",
            div(class="pk-lbl","No Prazo"),
            div(class="pk-val",if(ok>0)ok else"—"),
            div(class="pk-sub",if(ok>0)paste0(round(ok/tot*100),"%")else"—")),
        div(class="pm-kcard pk-risk",
            div(class="pk-lbl","Em Risco"),
            div(class="pk-val",if(risk>0)risk else"—"),
            div(class="pk-sub",if(risk>0)paste0(round(risk/tot*100),"%")else"—")),
        div(class="pm-kcard pk-late",
            div(class="pk-lbl","Aguardando"),
            div(class="pk-val",style="color:#A0A6B8",nd),
            div(class="pk-sub","preencher status"))
    )
  })
  
  output$pm_tabela <- DT::renderDT({
    df <- pm_df_p1()
    if (nrow(df)==0) return(DT::datatable(
      data.frame(Mensagem="Sem projetos para o filtro."),
      rownames=FALSE,options=list(dom="t")))
    
    df_out <- data.frame(
      `#`    = df$codigo,
      Projeto= df$nome,
      Área   = df$area,
      Dono   = df$gestor,
      Prazo  = df$prazo,
      Status = df$status,
      `% Físico`     = paste0(ifelse(is.na(df$pct_fisico),"—",df$pct_fisico),"%"),
      `Orç. Previsto` = sapply(df$orc_previsto,  pm_fmt_r),
      `Orç. Realizado`= sapply(df$orc_realizado, pm_fmt_r),
      Acompanhamento  = ifelse(is.na(df$acompanhamento)|df$acompanhamento=="","—",df$acompanhamento),
      check.names=FALSE, stringsAsFactors=FALSE
    )
    DT::datatable(df_out, rownames=FALSE, selection="single",
                  options=list(pageLength=20,scrollX=TRUE,dom="frtip",
                               language=list(search="Buscar:",
                                             info="Mostrando _START_ a _END_ de _TOTAL_ projetos",
                                             paginate=list(previous="Anterior",`next`="Próximo"))),
                  class="compact stripe hover"
    ) %>%
      DT::formatStyle("#", fontWeight="800", color=PM_BLUE, fontSize="11px") %>%
      DT::formatStyle("Status",
                      backgroundColor=DT::styleEqual(STATUS_PMO,
                                                     c("#F5F6FA","#f0fdf4","#fff7ed","#fff1f0","#eff6ff")),
                      color=DT::styleEqual(STATUS_PMO,
                                           c("#A0A6B8",PM_GREEN,PM_YELLOW,PM_RED,"#3271FE")),
                      fontWeight="700")
  }, server=FALSE)
  
  # ── Clique na linha abre modal de edição ─────────────
  observeEvent(input$pm_tabela_rows_selected, {
    df  <- pm_df_p1()
    idx <- input$pm_tabela_rows_selected
    if (!length(idx)) return()
    proj <- df[idx,]
    rv$pm_edit_id <- proj$id_projeto[1]
    showModal(pm_modal_projeto(proj))
  })
  
  # ── Botão novo projeto ────────────────────────────────
  observeEvent(input$pm_btn_novo, {
    rv$pm_edit_id <- NULL
    showModal(pm_modal_projeto(NULL))
  })
  
  # ── Modal de criação/edição ───────────────────────────
  pm_modal_projeto <- function(proj=NULL) {
    is_edit <- !is.null(proj)
    titulo  <- if(is_edit) paste0("Editar Projeto — ",proj$codigo[1]) else "Novo Projeto"
    v <- function(col, def="") if(is_edit && !is.na(proj[[col]][1])) as.character(proj[[col]][1]) else def
    
    modalDialog(
      title=titulo, size="l", easyClose=TRUE,
      div(class="pm-modal-grid",
          # Linha 1
          div(class="form-group",
              tags$label("Código *"),
              textInput("pm_cod","",v("codigo"),placeholder="ex: 1.1, 7.1")),
          div(class="form-group",
              tags$label("Área *"),
              selectInput("pm_area","",c(AREAS_PMO,"Outro"),v("area"))),
          # Linha 2
          div(class="pm-modal-full form-group",
              tags$label("Nome do Projeto *"),
              textInput("pm_nome","",v("nome"),width="100%")),
          # Linha 3
          div(class="form-group",
              tags$label("Dono / Gestor"),
              textInput("pm_gestor","",v("gestor"))),
          div(class="form-group",
              tags$label("Prazo"),
              textInput("pm_prazo","",v("prazo"),placeholder="ex: Q1–Q3")),
          # Linha 4
          div(class="form-group",
              tags$label("Status"),
              selectInput("pm_status","",STATUS_PMO,v("status","Aguardando"))),
          div(class="form-group",
              tags$label("% Físico Concluído"),
              numericInput("pm_pct_fisico","",
                           as.numeric(v("pct_fisico","0")),0,100,step=1)),
          div(class="form-group",
              tags$label("% Físico Planejado"),
              numericInput("pm_pct_plan","",
                           as.numeric(v("pct_plan","0")),0,100,step=1)),
          # Linha 5
          div(class="form-group",
              tags$label("Orçamento Previsto (R$)"),
              numericInput("pm_orc_prev","",
                           suppressWarnings(as.numeric(v("orc_previsto",NA))),
                           min=0,step=1000)),
          div(class="form-group",
              tags$label("Data Início"),
              textInput("pm_dt_ini","",v("data_inicio"),placeholder="YYYY-MM-DD")),
          div(class="form-group",
              tags$label("Data Término Prevista"),
              textInput("pm_dt_fim","",v("data_fim_prevista"),placeholder="YYYY-MM-DD")),
          # Linha 6
          div(class="pm-modal-full form-group",
              tags$label("Acompanhamento / Notas (campo livre — atualizado mensalmente)"),
              textAreaInput("pm_acomp","",v("acompanhamento"),
                            width="100%",rows=3,
                            placeholder="Descreva o status atual, bloqueios, próximos passos..."))
      ),
      footer=tagList(
        if(is_edit) actionButton("pm_btn_arquivar","Arquivar",
                                 class="btn btn-default pull-left",
                                 style="color:#FF3B4E;border-color:#FF3B4E"),
        modalButton("Cancelar"),
        actionButton("pm_btn_salvar",
                     if(is_edit)"Salvar Alterações" else "Criar Projeto",
                     class="btn",
                     style="background:#3271FE;color:#fff;border:none;font-weight:700")
      )
    )
  }
  
  # ── Salvar projeto (criar ou editar) ─────────────────
  observeEvent(input$pm_btn_salvar, {
    cod  <- trimws(input$pm_cod  %||% "")
    nome <- trimws(input$pm_nome %||% "")
    area <- input$pm_area %||% ""
    if (!nzchar(cod) || !nzchar(nome) || !nzchar(area)) {
      showNotification("Código, Nome e Área são obrigatórios.", type="error"); return()
    }
    tryCatch({
      pm_upsert_projeto(
        codigo        = cod,
        nome          = nome,
        area          = area,
        gestor        = input$pm_gestor    %||% "",
        prazo         = input$pm_prazo     %||% "",
        status        = input$pm_status    %||% "Aguardando",
        pct_fisico    = input$pm_pct_fisico,
        pct_plan      = input$pm_pct_plan,
        orc_previsto  = input$pm_orc_prev,
        data_inicio   = input$pm_dt_ini   %||% "",
        data_fim_prevista = input$pm_dt_fim %||% "",
        acompanhamento= input$pm_acomp    %||% "",
        id_projeto    = rv$pm_edit_id
      )
      pm_trigger(pm_trigger() + 1)
      removeModal()
      showNotification(
        if(is.null(rv$pm_edit_id)) "Projeto criado!" else "Projeto atualizado!",
        type="message", duration=3)
    }, error=function(e) showNotification(paste("Erro:", e$message), type="error"))
  })
  
  # ── Arquivar projeto ──────────────────────────────────
  observeEvent(input$pm_btn_arquivar, {
    req(rv$pm_edit_id)
    pm_arquivar_projeto(rv$pm_edit_id)
    pm_trigger(pm_trigger() + 1)
    removeModal()
    showNotification("Projeto arquivado.", type="warning", duration=3)
  })
  
  # ══════════════════════════════════════════════════════
  # PAINEL 2 — FÍSICO-FINANCEIRO + LANÇAMENTOS
  # ══════════════════════════════════════════════════════
  
  output$pm_alertas_desvio <- renderUI({
    df      <- pm_df_p2()
    df_fis  <- df[!is.na(df$pct_fisico) & !is.na(df$pct_plan), ]
    dev_fis <- if(nrow(df_fis)>0) df_fis[abs(df_fis$pct_fisico-df_fis$pct_plan)>15,]
    else data.frame()
    df_orc  <- df[!is.na(df$orc_previsto) & df$orc_previsto>0 & df$orc_realizado>0,]
    dev_orc <- if(nrow(df_orc)>0)
      df_orc[abs(df_orc$orc_realizado-df_orc$orc_previsto)/df_orc$orc_previsto>0.20,]
    else data.frame()
    
    if(nrow(dev_fis)==0 && nrow(dev_orc)==0)
      return(div(style="background:#F5F6FA;border:1px solid #E8EBF5;border-radius:9px;
                        padding:10px 14px;margin-bottom:14px;font-size:12px;
                        font-weight:600;color:#6B7080",
                 "Nenhum desvio crítico detectado. ",
                 tags$span(style="font-weight:400","Atualize status e % físico nos projetos para ativar alertas automáticos.")))
    
    tagList(
      if(nrow(dev_fis)>0)
        div(style="background:rgba(245,166,35,.06);border:1px solid #F5A623;
                   border-radius:9px;padding:10px 14px;margin-bottom:8px;",
            div(style="font-size:10px;font-weight:800;color:#F5A623;
                       text-transform:uppercase;letter-spacing:.08em;margin-bottom:6px",
                "[!] Desvio Físico > 15pp"),
            lapply(seq_len(nrow(dev_fis)),function(i){
              r<-dev_fis[i,]; dev<-r$pct_fisico-r$pct_plan
              div(style="font-size:12px;padding:3px 0",
                  tags$span(class="pm-alerta-chip pm-alerta-fis","[!]"),
                  tags$span(class="pm-id-badge",r$codigo),
                  tags$strong(r$nome),
                  tags$span(style="color:#6B7080",
                            sprintf(" — Real: %d%% | Plan: %d%% | Δ: %+d pp",
                                    as.integer(r$pct_fisico),as.integer(r$pct_plan),as.integer(dev))))
            })),
      if(nrow(dev_orc)>0)
        div(style="background:rgba(255,59,78,.05);border:1px solid #FF3B4E;
                   border-radius:9px;padding:10px 14px;margin-bottom:14px;",
            div(style="font-size:10px;font-weight:800;color:#FF3B4E;
                       text-transform:uppercase;letter-spacing:.08em;margin-bottom:6px",
                "[X] Desvio Orçamentário > 20%"),
            lapply(seq_len(nrow(dev_orc)),function(i){
              r<-dev_orc[i,]
              pct<-round((r$orc_realizado-r$orc_previsto)/r$orc_previsto*100,1)
              div(style="font-size:12px;padding:3px 0",
                  tags$span(class="pm-alerta-chip pm-alerta-orc","[X]"),
                  tags$span(class="pm-id-badge",r$codigo),
                  tags$strong(r$nome),
                  tags$span(style="color:#6B7080",sprintf(" — Δ: %+.1f%%",pct)))
            }))
    )
  })
  
  output$pm_chart_orcamento <- renderPlotly({
    df <- pm_df_p2(); df <- df[!is.na(df$orc_previsto) & df$orc_previsto>0,]
    if(nrow(df)==0)
      return(plotly_empty()%>%layout(paper_bgcolor="transparent",plot_bgcolor="transparent",
                                     annotations=list(list(text="Sem orçamentos lançados neste filtro.",
                                                           x=.5,y=.5,xref="paper",yref="paper",showarrow=FALSE,
                                                           font=list(size=12,color="#A0A6B8")))))
    df <- df[order(df$orc_previsto),]
    area_cols <- c(GTM="#3271FE",OPS="#34C3D0",Branding="#663B8E",
                   HT="#FF9E62",`Tech & Data`="#18B884",`Corp Ops`="#FF5460")
    cols <- sapply(df$area,function(a) area_cols[a]%||%"#A0A6B8")
    plot_ly(df,y=~nome,orientation="h") %>%
      add_bars(x=~orc_previsto,name="Previsto",
               marker=list(color=paste0(cols,"33"),line=list(color=cols,width=1.5)),
               hovertemplate="<b>%{y}</b><br>Previsto: %{text}<extra></extra>",
               text=sapply(df$orc_previsto,pm_fmt_r)) %>%
      add_bars(x=~orc_realizado,name="Realizado",
               marker=list(color=cols,line=list(color="#fff",width=1)),
               hovertemplate="<b>%{y}</b><br>Realizado: %{text}<extra></extra>",
               text=sapply(df$orc_realizado,pm_fmt_r)) %>%
      layout(paper_bgcolor="transparent",plot_bgcolor="transparent",barmode="group",
             font=list(family="Manrope,sans-serif",size=10,color="#A0A6B8"),
             xaxis=list(title="R$",showgrid=TRUE,gridcolor="rgba(0,0,0,.04)",
                        zeroline=FALSE,showline=FALSE),
             yaxis=list(title="",showgrid=FALSE,showline=FALSE,automargin=TRUE,
                        tickfont=list(size=9,color="#1B1B1C")),
             legend=list(orientation="h",x=0,y=1.06,font=list(size=10)),
             margin=list(l=10,r=20,t=20,b=30),hovermode="y unified")%>%
      config(displayModeBar=FALSE)
  })
  
  output$pm_chart_fisico <- renderPlotly({
    df <- pm_df_p2(); df <- df[!is.na(df$pct_fisico),]
    if(nrow(df)==0)
      return(plotly_empty()%>%layout(paper_bgcolor="transparent",plot_bgcolor="transparent",
                                     annotations=list(list(text="% físico não preenchido. Edite os projetos para atualizar.",
                                                           x=.5,y=.5,xref="paper",yref="paper",showarrow=FALSE,
                                                           font=list(size=12,color="#A0A6B8")))))
    df <- df[order(df$pct_fisico),]
    plot_ly(df,y=~nome) %>%
      add_bars(x=~pct_plan,name="Planejado",orientation="h",
               marker=list(color="rgba(50,113,254,.15)",line=list(color=PM_BLUE,width=1.2)),
               hovertemplate="<b>%{y}</b><br>Planejado: %{x}%<extra></extra>") %>%
      add_bars(x=~pct_fisico,name="Realizado",orientation="h",
               marker=list(color=sapply(df$status,pm_st_cor),
                           line=list(color="#fff",width=1)),
               hovertemplate="<b>%{y}</b><br>Realizado: %{x}%<extra></extra>") %>%
      layout(paper_bgcolor="transparent",plot_bgcolor="transparent",barmode="overlay",
             font=list(family="Manrope,sans-serif",size=10,color="#A0A6B8"),
             xaxis=list(title="% Concluído",range=c(0,110),showgrid=TRUE,
                        gridcolor="rgba(0,0,0,.04)",ticksuffix="%",zeroline=FALSE,showline=FALSE),
             yaxis=list(title="",showgrid=FALSE,showline=FALSE,automargin=TRUE,
                        tickfont=list(size=9,color="#1B1B1C")),
             legend=list(orientation="h",x=0,y=1.08,font=list(size=10)),
             margin=list(l=10,r=20,t=10,b=30),hovermode="y unified")%>%
      config(displayModeBar=FALSE)
  })
  
  output$pm_total_consolidado <- renderUI({
    df   <- pm_df_p2()
    prev <- sum(df$orc_previsto,  na.rm=TRUE)
    real <- sum(df$orc_realizado, na.rm=TRUE)
    pct  <- if(prev>0 && real>0) round((real-prev)/prev*100,1) else NA
    div(class="pm-total-row",
        tags$span(class="pt-lbl","TOTAL DO FILTRO:"),
        div(div(style="font-size:10px;color:#A0A6B8;font-weight:600","Projetos"),
            div(style="font-size:16px;font-weight:800;color:#1B1B1C",nrow(df))),
        div(div(style="font-size:10px;color:#A0A6B8;font-weight:600","Orç. Previsto"),
            div(style="font-size:16px;font-weight:800;color:#3271FE",
                if(prev>0)pm_fmt_r(prev) else"—")),
        div(div(style="font-size:10px;color:#A0A6B8;font-weight:600","Orç. Realizado"),
            div(style="font-size:16px;font-weight:800;color:#18B884",
                if(real>0)pm_fmt_r(real) else"Sem lançamentos")),
        div(div(style="font-size:10px;color:#A0A6B8;font-weight:600","Desvio"),
            div(style=paste0("font-size:14px;font-weight:800;color:",
                             if(!is.na(pct)&&abs(pct)>20)PM_RED else PM_GREEN),
                if(!is.na(pct))paste0(sprintf("%+.1f",pct),"%") else"—"))
    )
  })
  
  # ── Modal de lançamento de orçamento ─────────────────
  observeEvent(input$pm_btn_lancamento, {
    df <- pm_data()
    proj_ch <- setNames(df$id_projeto, paste0("[",df$codigo,"] ",df$nome))
    showModal(modalDialog(
      title="Lançar Custo / Orçamento Realizado", size="m", easyClose=TRUE,
      selectInput("pm_lanc_proj","Projeto *",proj_ch),
      div(style="display:grid;grid-template-columns:1fr 1fr;gap:12px",
          div(selectInput("pm_lanc_comp","Mês (competência) *",
                          setNames(sprintf("2026-%02d",1:12),
                                   c("Jan","Fev","Mar","Abr","Mai","Jun",
                                     "Jul","Ago","Set","Out","Nov","Dez")))),
          div(numericInput("pm_lanc_valor","Valor (R$) *",NA,min=0,step=100))
      ),
      textInput("pm_lanc_desc","Descrição / Fornecedor","",width="100%"),
      textInput("pm_lanc_resp","Responsável pelo lançamento","",width="100%"),
      footer=tagList(
        modalButton("Cancelar"),
        actionButton("pm_btn_lanc_salvar","Lançar",
                     class="btn",
                     style="background:#18B884;color:#fff;border:none;font-weight:700")
      )
    ))
  })
  
  observeEvent(input$pm_btn_lanc_salvar, {
    req(input$pm_lanc_proj, input$pm_lanc_valor)
    if(is.na(input$pm_lanc_valor)||input$pm_lanc_valor<=0){
      showNotification("Informe um valor válido.", type="error"); return()
    }
    tryCatch({
      pm_add_lancamento(
        id_projeto  = as.integer(input$pm_lanc_proj),
        competencia = input$pm_lanc_comp,
        valor       = input$pm_lanc_valor,
        descricao   = input$pm_lanc_desc  %||% "",
        responsavel = input$pm_lanc_resp  %||% ""
      )
      pm_trigger(pm_trigger() + 1)
      removeModal()
      showNotification("Lançamento registrado!", type="message", duration=3)
    }, error=function(e) showNotification(paste("Erro:", e$message), type="error"))
  })
  
  # ── Tabela de lançamentos ─────────────────────────────
  output$pm_tbl_lancamentos <- DT::renderDT({
    pm_trigger()
    lanc <- pm_get_lancamentos()
    if(nrow(lanc)==0) return(DT::datatable(
      data.frame(Mensagem="Nenhum lançamento registrado."),
      rownames=FALSE,options=list(dom="t")))
    
    df_out <- data.frame(
      `#`       = lanc$codigo,
      Projeto   = lanc$nome_projeto,
      Mês       = format(as.Date(paste0(lanc$competencia,"-01")),"%b/%Y"),
      `Valor`   = sapply(lanc$valor, pm_fmt_r),
      Descrição = ifelse(is.na(lanc$descricao)|lanc$descricao=="","—",lanc$descricao),
      Responsável=ifelse(is.na(lanc$responsavel)|lanc$responsavel=="","—",lanc$responsavel),
      `Lançado em`=substr(lanc$timestamp_lancamento,1,10),
      ID        = lanc$id_lancamento,
      check.names=FALSE
    )
    DT::datatable(df_out,rownames=FALSE,selection="single",
                  options=list(pageLength=15,scrollX=TRUE,dom="frtip",
                               language=list(search="Buscar:",
                                             paginate=list(previous="Anterior",`next`="Próximo"))),
                  class="compact stripe hover"
    )%>%DT::formatStyle("#",fontWeight="800",color=PM_BLUE,fontSize="11px")
  },server=FALSE)
  
  # Excluir lançamento selecionado
  observeEvent(input$pm_btn_del_lancamento, {
    idx <- input$pm_tbl_lancamentos_rows_selected
    if(!length(idx)){showNotification("Selecione um lançamento.",type="warning");return()}
    lanc <- pm_get_lancamentos()
    id_l <- lanc$id_lancamento[idx]
    pm_delete_lancamento(id_l)
    pm_trigger(pm_trigger()+1)
    showNotification("Lançamento excluído.",type="warning",duration=3)
  })
  
  # ══════════════════════════════════════════════════════
  # PAINEL 3 — ALINHAMENTO ESTRATÉGICO
  # ══════════════════════════════════════════════════════
  
  output$pm_heatmap <- renderPlotly({
    df      <- pm_data()
    mat     <- pm_make_score_matrix(df)
    obj_sel <- input$pm_fil_obj_heat %||% "todos"
    mat_d   <- mat
    if(obj_sel!="todos"){
      oi <- match(obj_sel, OBJS_MIRAI)
      if(!is.na(oi)) mat_d[which(mat[,oi]<3),] <- 0L
    }
    y_labs <- paste0(df$codigo," ",substr(df$nome,1,32),
                     ifelse(nchar(df$nome)>32,"…",""))
    colorscale <- list(list(0,"#F5F6FA"),list(.25,"#c7d8fd"),
                       list(.5,"#91b5fc"),list(.75,"#5a91fb"),list(1,"#3271FE"))
    plot_ly(x=colnames(mat_d),y=y_labs,z=mat_d,type="heatmap",
            colorscale=colorscale,zmin=0,zmax=4,
            hovertemplate="<b>%{y}</b><br>%{x}<br>Score: <b>%{z}</b><extra></extra>",
            colorbar=list(title="Score",tickvals=0:4,
                          ticktext=c("–","Baixo","Médio","Alto","Primário"),len=.5,thickness=14))%>%
      layout(paper_bgcolor="transparent",plot_bgcolor="transparent",
             font=list(family="Manrope,sans-serif",size=9,color="#1B1B1C"),
             xaxis=list(title="",tickangle=-25,showgrid=FALSE,showline=FALSE,side="top",
                        tickfont=list(size=10,color="#3271FE",family="Manrope,sans-serif")),
             yaxis=list(title="",showgrid=FALSE,showline=FALSE,automargin=TRUE,
                        autorange="reversed",tickfont=list(size=9,color="#1B1B1C")),
             margin=list(l=10,r=20,t=90,b=10))%>%config(displayModeBar=FALSE)
  })
  
  output$pm_top_proj <- DT::renderDT({
    df      <- pm_data()
    obj_sel <- input$pm_fil_obj_heat %||% "todos"
    mat     <- pm_make_score_matrix(df)
    if(obj_sel=="todos"){
      ms  <- apply(mat,1,max)
      bo  <- apply(mat,1,function(r){i<-which.max(r);if(length(i))OBJS_MIRAI[i]else"—"})
      top <- data.frame(`#`=df$codigo,Projeto=df$nome,Área=df$area,Prazo=df$prazo,
                        `Melhor Objetivo`=bo,`Score Máx.`=ms,
                        `Orç. Prev.`=sapply(df$orc_previsto,pm_fmt_r),
                        check.names=FALSE,stringsAsFactors=FALSE)
      top <- top[order(-top$`Score Máx.`),]
    } else {
      oi <- match(obj_sel,OBJS_MIRAI); if(is.na(oi))return(DT::datatable(data.frame(),rownames=FALSE))
      sc <- mat[,oi]; el <- which(sc>=1)
      top <- data.frame(`#`=df$codigo[el],Projeto=df$nome[el],Área=df$area[el],
                        Prazo=df$prazo[el],Score=sc[el],
                        `Orç. Prev.`=sapply(df$orc_previsto[el],pm_fmt_r),
                        check.names=FALSE,stringsAsFactors=FALSE)
      top <- top[order(-top$Score),]
    }
    DT::datatable(top,rownames=FALSE,
                  options=list(pageLength=15,dom="frtip",scrollX=TRUE,
                               language=list(search="Buscar:",
                                             info="Mostrando _START_ a _END_ de _TOTAL_ projetos",
                                             paginate=list(previous="Anterior",`next`="Próximo"))),
                  class="compact stripe hover"
    )%>%DT::formatStyle("#",fontWeight="800",color=PM_BLUE,fontSize="11px")
  },server=FALSE)
  
  # ── render_portfolio — UI completa ───────────────────
  render_portfolio <- function() {
    tagList(
      # Barra de ações
      div(style="display:flex;gap:10px;margin-bottom:14px;align-items:center",
          actionButton("pm_btn_novo","+ Novo Projeto",
                       style="background:#3271FE;color:#fff;border:none;font-weight:700;
                   border-radius:7px;padding:7px 16px;font-size:12px"),
          actionButton("pm_btn_lancamento","💰 Lançar Custo",
                       style="background:#18B884;color:#fff;border:none;font-weight:700;
                   border-radius:7px;padding:7px 16px;font-size:12px"),
          tags$span(style="font-size:11px;color:#A0A6B8;margin-left:6px",
                    "Fonte: banco de dados SQLite — clique em qualquer projeto para editar")
      ),
      
      uiOutput("pm_banner_orc"),
      
      div(class="pm-panel-tabs",
          tabsetPanel(id="pm_tabs",
                      
                      # ── PAINEL 1 ──────────────────────────────
                      tabPanel("Visão Geral do Portfólio",
                               div(class="pm-fbar",
                                   div(div(class="pm-fbar-lbl","Área"),
                                       selectInput("pm_fil_area",NULL,choices=c("Todas"="todas"),width="160px")),
                                   div(div(class="pm-fbar-lbl","Objetivo Estratégico"),
                                       selectInput("pm_fil_obj",NULL,choices=c("Todos"="todos"),width="280px")),
                                   div(div(class="pm-fbar-lbl","Status"),
                                       selectInput("pm_fil_status",NULL,choices=c("Todos"="todos"),width="160px"))
                               ),
                               uiOutput("pm_kpi_cards"),
                               div(class="sec","PROJETOS DO PORTFÓLIO — clique para editar"),
                               div(class="card",DT::DTOutput("pm_tabela"))
                      ),
                      
                      # ── PAINEL 2 ──────────────────────────────
                      tabPanel("Físico-Financeiro & Lançamentos",
                               div(class="pm-fbar",
                                   div(div(class="pm-fbar-lbl","Filtrar por Área"),
                                       selectInput("pm_fil_area2",NULL,choices=c("Todas"="todas"),width="160px"))
                               ),
                               uiOutput("pm_alertas_desvio"),
                               div(class="cgrid-eq",
                                   div(class="card",
                                       div(class="card-hdr",
                                           div(class="card-ttl","Execução Física"),
                                           tags$span(class="badge badge-blue","% concluído")),
                                       plotlyOutput("pm_chart_fisico",height="480px")),
                                   div(class="card",
                                       div(class="card-hdr",
                                           div(class="card-ttl","Orçamento: Previsto vs. Realizado"),
                                           tags$span(class="badge","R$")),
                                       plotlyOutput("pm_chart_orcamento",height="480px"))
                               ),
                               uiOutput("pm_total_consolidado"),
                               div(class="sec","HISTÓRICO DE LANÇAMENTOS"),
                               div(class="card",
                                   div(style="display:flex;justify-content:flex-end;margin-bottom:10px",
                                       actionButton("pm_btn_del_lancamento","Excluir selecionado",
                                                    style="font-size:11px;color:#FF3B4E;border:1px solid #FF3B4E;
                               background:#fff;border-radius:5px;padding:4px 12px;
                               font-weight:700")),
                                   DT::DTOutput("pm_tbl_lancamentos"))
                      ),
                      
                      # ── PAINEL 3 ──────────────────────────────
                      tabPanel("Alinhamento Estratégico",
                               div(class="pm-fbar",
                                   div(div(class="pm-fbar-lbl","Destacar Objetivo"),
                                       selectInput("pm_fil_obj_heat",NULL,
                                                   choices=c("Nenhum (mostrar todos)"="todos"),
                                                   width="320px"))
                               ),
                               div(class="sec","MATRIZ DE CONTRIBUIÇÃO — 57 PROJETOS × 5 OBJETIVOS MIRAI"),
                               div(class="card",
                                   div(style="font-size:11px;color:#6B7080;margin-bottom:12px;line-height:1.5",
                                       "Score: ",tags$strong("1=baixo")," | ",tags$strong("2=médio")," | ",
                                       tags$strong("3=alto")," | ",tags$strong("4=primário"),
                                       ". Selecione um objetivo para destacar projetos com score ≥ 3."),
                                   div(class="pm-heat-wrap",plotlyOutput("pm_heatmap",height="860px"))
                               ),
                               div(class="sec","TOP PROJETOS POR OBJETIVO"),
                               div(class="card",DT::DTOutput("pm_top_proj"))
                      )
          )
      )
    )
  }
  
  
}
app <- shinyApp(ui, server)