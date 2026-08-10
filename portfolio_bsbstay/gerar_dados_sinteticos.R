# ============================================================
# gerar_dados_sinteticos.R — Gera base fictícia para o portfólio
#
# NENHUM dado real de cliente é usado aqui. Nomes, CPF/CNPJ, imóveis,
# reservas e valores são inteiramente inventados. Roda uma única vez
# para produzir portfolio_demo/data/cache/demo.sqlite, que é o arquivo
# efetivamente publicado no shinyapps.io.
# ============================================================

suppressPackageStartupMessages({
  library(DBI); library(RSQLite); library(dplyr)
})

set.seed(20260806)  # reprodutibilidade

`%||%` <- function(x, y) if (is.null(x) || is.na(x)) y else x
# Nome "bsbstay.sqlite" (não "demo.sqlite") é proposital: sqlite_connect()
# em R/gdrive_public.R monta o caminho como $APP_CACHE_DIR/bsbstay.sqlite —
# usando esse nome, basta apontar APP_CACHE_DIR para esta pasta em
# portfolio_demo/app.R, sem precisar sobrescrever nenhuma função.
out_path <- normalizePath(file.path("portfolio_demo", "data", "cache", "bsbstay.sqlite"),
                           winslash = "/", mustWork = FALSE)

# ── Pools de nomes fictícios (recombinação aleatória — não identifica ninguém) ──
NOMES <- c("Ana","Bruno","Carla","Diego","Elisa","Fábio","Gabriela","Hugo",
           "Isabela","João","Karina","Lucas","Marina","Nicolas","Olívia",
           "Pedro","Quezia","Rafael","Sofia","Tiago","Úrsula","Vitor")
SOBRENOMES <- c("Almeida","Barbosa","Cardoso","Duarte","Esteves","Ferraz",
                "Gonçalves","Henriques","Ibrahim","Junqueira","Kowalski",
                "Lacerda","Machado","Nunes","Oliveira","Pimentel","Queiroz",
                "Ramalho","Siqueira","Teixeira")

nome_fantasia <- function(n) {
  paste(sample(NOMES, n, replace = TRUE), sample(SOBRENOMES, n, replace = TRUE))
}

EMPREENDIMENTOS <- c("Aurora","Bela Vista","Costa Azul","Delta Park",
                     "Espaço Verde","Flor de Lis","Girassol","Horizonte",
                     "Ipê Dourado","Jardim das Palmeiras")

gerar_cpf_fake <- function() {
  d <- sample(0:9, 9, replace = TRUE)
  sprintf("%d%d%d.%d%d%d.%d%d%d-%02d", d[1],d[2],d[3],d[4],d[5],d[6],d[7],d[8],d[9],
          sample(10:99,1))
}
gerar_cnpj_fake <- function() {
  d <- sample(0:9, 8, replace = TRUE)
  sprintf("%d%d.%d%d%d.%d%d%d/0001-%02d", d[1],d[2],d[3],d[4],d[5],d[6],d[7],d[8],
          sample(10:99,1))
}

# ── 1) Proprietários (18) ────────────────────────────────────
n_prop <- 18
nomes_prop <- nome_fantasia(n_prop)
tipo_doc   <- sample(c("PF","PF","PF","PJ"), n_prop, replace = TRUE)  # maioria PF
dim_proprietario <- data.frame(
  owner_id = sprintf("DEMO-OWN-%02d", seq_len(n_prop)),
  cpf_cnpj = ifelse(tipo_doc == "PF",
                     sapply(seq_len(n_prop), function(i) gerar_cpf_fake()),
                     sapply(seq_len(n_prop), function(i) gerar_cnpj_fake())),
  nome_proprietario = ifelse(tipo_doc == "PJ", paste0(nomes_prop, " Empreendimentos LTDA"), nomes_prop),
  email = NA_character_,
  telefone = NA_character_,
  stringsAsFactors = FALSE
)

# ── 2) Imóveis (22) — 18 dono único + 3 imóveis 2-donos + 1 imóvel 3-donos ──
# (demonstra o rateio do resultado entre coproprietários)
imoveis_unicos <- lapply(1:18, function(i) {
  emp <- sample(EMPREENDIMENTOS, 1)
  data.frame(nome_canonico = paste(emp, sample(101:1520, 1)),
             empreendimento = emp, owner_idx = i)
})
imoveis_unicos <- bind_rows(imoveis_unicos)

imoveis_compartilhados <- bind_rows(
  data.frame(nome_canonico = "Aurora 707", empreendimento = "Aurora", owner_idx = c(1,2)),
  data.frame(nome_canonico = "Costa Azul 1203", empreendimento = "Costa Azul", owner_idx = c(3,4)),
  data.frame(nome_canonico = "Horizonte 305", empreendimento = "Horizonte", owner_idx = c(5,6)),
  data.frame(nome_canonico = "Delta Park 909", empreendimento = "Delta Park", owner_idx = c(7,8,9))
)

# grupo = mesmo nome_canonico compartilha o mesmo grupo (para gerar 1 property_id por dono)
todos_imoveis <- bind_rows(
  imoveis_unicos %>% mutate(grupo = nome_canonico),
  imoveis_compartilhados %>% mutate(grupo = nome_canonico)
)

dim_imovel <- todos_imoveis %>%
  rowwise() %>%
  mutate(
    unidade = as.character(sub(".*\\s", "", nome_canonico)),
    owner_id = dim_proprietario$owner_id[owner_idx],
    property_id = paste0(gsub("[^A-Za-z0-9]", "_", owner_id), "__",
                         toupper(gsub("[^A-Za-z0-9]", "_", nome_canonico))),
    status = "ATIVO",
    comissao_pct_mes = sample(c(0.10, 0.15, 0.20), 1)
  ) %>%
  ungroup() %>%
  select(property_id, owner_id, nome_canonico, empreendimento, unidade, status, comissao_pct_mes)

# ── 3) Competências (6 meses fictícios) ──────────────────────
COMPETENCIAS <- sprintf("2025-%02d", 1:6)

# ── 4) fact_reservas ──────────────────────────────────────────
HOSPEDES <- nome_fantasia(60)
CANAIS <- c("Airbnb","BookingCom","Direta")

gerar_reservas_imovel_mes <- function(property_id, competencia) {
  dias_mes <- as.integer(difftime(seq(as.Date(paste0(competencia,"-01")), by="1 month", length.out=2)[2],
                                   as.Date(paste0(competencia,"-01"))))
  # Avança um cursor de dia dentro do mês para NUNCA sobrepor reservas
  # (evita ocupação > 100%, mesmo artefato que foi corrigido no app real).
  linhas <- list(); dia_cursor <- 1L; i <- 0L
  while (dia_cursor < dias_mes - 1L) {
    if (runif(1) < 0.25) { dia_cursor <- dia_cursor + sample(1:3, 1); next }  # vaga ocasional
    noites <- sample(1:6, 1)
    if (dia_cursor + noites > dias_mes + 1L) noites <- max(1L, dias_mes + 1L - dia_cursor)
    checkin  <- as.Date(paste0(competencia,"-01")) + dia_cursor - 1
    checkout <- checkin + noites
    diaria <- round(runif(1, 90, 420), 2)
    i <- i + 1L
    linhas[[i]] <- data.frame(
      competencia = competencia, source = "reservas",
      reserva_key = paste0("DEMO|", property_id, "|", competencia, "|", i),
      apto_original = property_id, apto_normalizado = property_id, property_id = property_id,
      checkin = as.character(checkin), checkout = as.character(checkout),
      noites_total = noites, noites_no_mes = noites,
      origem_raw = sample(CANAIS,1), origem_norm = sample(CANAIS,1),
      diaria_liquida = diaria, receita_liquida_mes = round(diaria * noites, 2),
      adultos = sample(1:4,1), criancas = sample(0:2,1),
      valor_total_reserva = round(diaria * noites * 1.1, 2),
      taxa_limpeza = round(runif(1,50,150),2),
      comissao_canal = round(diaria*noites*0.03,2),
      hospede = sample(HOSPEDES, 1),
      stringsAsFactors = FALSE
    )
    dia_cursor <- dia_cursor + noites
  }
  if (length(linhas) == 0) return(data.frame())
  bind_rows(linhas)
}

fact_reservas <- bind_rows(lapply(dim_imovel$property_id, function(pid) {
  bind_rows(lapply(COMPETENCIAS, function(c) gerar_reservas_imovel_mes(pid, c)))
}))

# ── 5) fact_manutencao ────────────────────────────────────────
PRODUTOS_MAN <- c("Pequenos reparos (Geral)","Troca de lâmpada","Reparo hidráulico",
                  "Limpeza de ar-condicionado","Pintura de parede","Conserto de fechadura")
fact_manutencao <- bind_rows(lapply(dim_imovel$property_id, function(pid) {
  bind_rows(lapply(COMPETENCIAS, function(c) {
    if (runif(1) > 0.6) return(NULL)
    n <- sample(1:3,1)
    bind_rows(lapply(seq_len(n), function(i) {
      val <- round(runif(1,20,300),2)
      data.frame(competencia=c, source="manutencao",
                manut_key=paste0("DEMO-MAN|",pid,"|",c,"|",i),
                apto_original=pid, apto_normalizado=pid, property_id=pid,
                os_id=paste0("DEMO",sample(100000:999999,1)),
                produto_servico=sample(PRODUTOS_MAN,1), valor_total=val,
                adm_sub="ADM", obs="", data=paste0(c,"-15"), stringsAsFactors = FALSE)
    }))
  }))
}))

# ── 6) fact_reposicao ─────────────────────────────────────────
ITENS_REP <- c("Toalha de banho","Jogo de lençol","Copo","Cabides","Panela",
              "Controle remoto","Travesseiro","Saboneteira")
fact_reposicao <- bind_rows(lapply(dim_imovel$property_id, function(pid) {
  bind_rows(lapply(COMPETENCIAS, function(c) {
    if (runif(1) > 0.5) return(NULL)
    n <- sample(1:2,1)
    bind_rows(lapply(seq_len(n), function(i) {
      qtd <- sample(1:5,1); val <- round(runif(1,10,80),2)
      item <- sample(ITENS_REP,1)
      data.frame(competencia=c, source="reposicao",
                rep_key=paste0("DEMO-REP|",pid,"|",c,"|",i),
                apto_original=pid, apto_normalizado=pid, property_id=pid,
                item_raw=paste0(item," (",qtd,")"), item_limpo=item, quantidade=qtd,
                valor_unitario_ou_total=val, adm_sub="ADM", obs="", stringsAsFactors = FALSE)
    }))
  }))
}))

# ── 7) fact_despesas ──────────────────────────────────────────
CATEGORIAS_DES <- c("Internet/TV","Condomínio","Energia","Gás")
fact_despesas <- bind_rows(lapply(dim_imovel$property_id, function(pid) {
  bind_rows(lapply(COMPETENCIAS, function(c) {
    bind_rows(lapply(CATEGORIAS_DES, function(cat) {
      if (runif(1) > 0.7) return(NULL)
      data.frame(competencia=c, source="pagamentos",
                desp_key=paste0("DEMO-DES|",pid,"|",c,"|",cat),
                apto_original=pid, apto_normalizado=pid, property_id=pid,
                categoria=cat, descricao=cat, valor=round(runif(1,40,320),2),
                data=paste0(c,"-05"), obs="", stringsAsFactors = FALSE)
    }))
  }))
}))

# ── 8) agg_prestacao_contas (calculado, mesma fórmula do ETL real) ──
agg_base <- fact_reservas %>%
  group_by(competencia, property_id) %>%
  summarise(reservas = n(), noites_no_mes = sum(noites_no_mes),
            receita_liquida = sum(receita_liquida_mes), .groups = "drop")

man_sum <- fact_manutencao %>% group_by(competencia, property_id) %>%
  summarise(manutencao_total = sum(valor_total), .groups="drop")
rep_sum <- fact_reposicao %>% group_by(competencia, property_id) %>%
  summarise(reposicao_total = sum(valor_unitario_ou_total), itens_reposicao = n(),
            qtd_itens = sum(quantidade), .groups="drop")
des_sum <- fact_despesas %>% group_by(competencia, property_id) %>%
  summarise(despesas_total = sum(valor), .groups="drop")

agg_prestacao_contas <- expand.grid(competencia = COMPETENCIAS,
                                    property_id = dim_imovel$property_id,
                                    stringsAsFactors = FALSE) %>%
  left_join(agg_base, by = c("competencia","property_id")) %>%
  left_join(man_sum,  by = c("competencia","property_id")) %>%
  left_join(rep_sum,  by = c("competencia","property_id")) %>%
  left_join(des_sum,  by = c("competencia","property_id")) %>%
  left_join(dim_imovel, by = "property_id") %>%
  left_join(dim_proprietario, by = "owner_id") %>%
  mutate(
    across(c(reservas, noites_no_mes, receita_liquida, manutencao_total, reposicao_total,
             itens_reposicao, qtd_itens, despesas_total), ~coalesce(as.numeric(.x), 0)),
    dias_no_mes = as.integer(difftime(
      seq(as.Date(paste0(min(competencia),"-01")), by="1 month", length.out=2)[2],
      as.Date(paste0(competencia,"-01")))),
    dias_no_mes = sapply(competencia, function(c) {
      d1 <- as.Date(paste0(c,"-01")); as.integer(difftime(seq(d1,by="1 month",length.out=2)[2], d1))
    }),
    taxa_ocupacao = round(noites_no_mes / dias_no_mes, 4),
    diaria_media = ifelse(noites_no_mes > 0, round(receita_liquida / noites_no_mes, 2), 0),
    comissao_pct = comissao_pct_mes,
    tx_adm = round(receita_liquida * comissao_pct, 2),
    custos_total = round(manutencao_total + reposicao_total + despesas_total, 2),
    devolucao_limpeza = 0,
    resultado = round(receita_liquida - custos_total - tx_adm + devolucao_limpeza, 2)
  ) %>%
  select(competencia, cpf_cnpj, nome_proprietario, owner_id, property_id, nome_canonico,
         empreendimento, unidade, noites_no_mes, dias_no_mes, taxa_ocupacao, reservas,
         receita_liquida, diaria_media, comissao_pct, tx_adm, manutencao_total,
         reposicao_total, despesas_total, custos_total, resultado, itens_reposicao,
         qtd_itens, devolucao_limpeza)

# ── 9) auth_senhas: vazio (fluxo "Primeiro acesso" funciona com qualquer CPF fictício acima) ──
auth_senhas <- data.frame(cpf_cnpj = character(), senha_hash = character(),
                          criado_em = character(), alterado_em = character(),
                          stringsAsFactors = FALSE)

# ── 10) meta ───────────────────────────────────────────────────
meta <- data.frame(key = "last_drive_sync", value = format(Sys.time()), stringsAsFactors = FALSE)

# ── Grava tudo no SQLite ────────────────────────────────────────
dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
if (file.exists(out_path)) file.remove(out_path)
con <- dbConnect(SQLite(), out_path)
dbWriteTable(con, "dim_proprietario", dim_proprietario, overwrite = TRUE)
dbWriteTable(con, "dim_imovel", dim_imovel, overwrite = TRUE)
dbWriteTable(con, "fact_reservas", fact_reservas, overwrite = TRUE)
dbWriteTable(con, "fact_manutencao", fact_manutencao, overwrite = TRUE)
dbWriteTable(con, "fact_reposicao", fact_reposicao, overwrite = TRUE)
dbWriteTable(con, "fact_despesas", fact_despesas, overwrite = TRUE)
dbWriteTable(con, "agg_prestacao_contas", agg_prestacao_contas, overwrite = TRUE)
dbWriteTable(con, "auth_senhas", auth_senhas, overwrite = TRUE)
dbWriteTable(con, "meta", meta, overwrite = TRUE)
dbDisconnect(con)

cat("Base sintética gerada em:", out_path, "\n")
cat("Proprietários:", nrow(dim_proprietario), " | Imóveis:", nrow(dim_imovel),
    " | Reservas:", nrow(fact_reservas), "\n")
