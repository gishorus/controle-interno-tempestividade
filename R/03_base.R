# Base municipal
# Entrada: Siconfi, MUNIC 2024 e Finbra (dados/brutos/); TSE e CNM (dados/fontes/)
# Saída  : dados/base_municipios.csv

suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
})
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))

B <- "dados/brutos"

# --- Siconfi: homologação no prazo ----------------------------------------
le_siconfi <- function(arq) {
  x <- fread(file.path(B, "Siconfi", arq), skip = 7, sep = ";", encoding = "Latin-1",
             colClasses = "character", header = TRUE)
  setnames(x, c("ibge7", "ente", "uf_nome", "inst", "data_hom", "prazo"))
  x[, data_hom := as.Date(data_hom, format = "%d/%m/%Y")]
  x[]
}
siconfi <- list(
  r24 = list(arq = "arquivo_qtde_declaracoes_entes_2024_1792332403258.csv", prazo = "2025-01-30"),
  r25 = list(arq = "arquivo_qtde_declaracoes_entes_2025_1792332394088.csv", prazo = "2026-01-30"),
  g24 = list(arq = "arquivo_qtde_declaracoes_entes_2024_1792332867995.csv", prazo = "2025-01-30"),
  g25 = list(arq = "arquivo_qtde_declaracoes_entes_2025_1792333666851.csv", prazo = "2026-01-30")
)

# --- MUNIC 2024: estrutura de controle interno ----------------------------
g <- as.data.table(read_excel(file.path(B, "Base_MUNIC_2024_20251107.xlsx"),
                              sheet = "Governanca", col_types = "text"))
m <- g[, .(ibge7 = sprintf("%07d", as.integer(`Cod Munic`)), uf = Uf, regiao = Regiao,
           pop = as.numeric(Populacao), faixa = Faixa_populacao)]
invalido <- g$Mgov09 %in% c("Não informou", "Recusa")
m[, ci_lei := as.numeric(g$Mgov09 == "Sim, instituída por instrumento legal")]
m[, ci_existe := as.numeric(startsWith(g$Mgov09, "Sim"))]
m[, ci_autonomia := as.numeric(g$Mgov10 %in% c("Setor subordinado diretamente à chefia do Executivo",
                                               "Secretaria municipal exclusiva"))]
m[, ci_pessoal := as.numeric(g$Mgov13 == "Sim")]
m[, ci_resp_efetivo := as.numeric(g$Mgov15 %in% c("Servidor com cargo efetivo municipal",
                                                  "Servidor com cargo efetivo municipal, concursado para a área"))]
m[, ci_resp_concursado_area := as.numeric(g$Mgov15 == "Servidor com cargo efetivo municipal, concursado para a área")]
m[, ci_formacao := as.numeric(g$Mgov16 %in% c("Ciências Contábeis", "Direito", "Administração", "Economia"))]
m[, ci_carreira := as.numeric(g$Mgov17 == "Sim")]
m[, ci_internet := as.numeric(g$Mgov23 == "Sim")]
ci_cols <- grep("^ci_", names(m), value = TRUE)
for (v in ci_cols) set(m, which(invalido | is.na(m[[v]])), v, NA_real_)
itens <- c("ci_lei", "ci_autonomia", "ci_pessoal", "ci_resp_efetivo",
           "ci_formacao", "ci_carreira", "ci_internet")
m[, ici := rowSums(.SD), .SDcols = itens]                                  # 0 a 7
# Subíndices: institucionalização formal e profissionalização, quatro itens cada
m[, icf := rowSums(.SD), .SDcols = c("ci_lei", "ci_autonomia", "ci_pessoal", "ci_internet")]
m[, ict := rowSums(.SD), .SDcols = c("ci_resp_efetivo", "ci_resp_concursado_area",
                                     "ci_formacao", "ci_carreira")]

# --- CNM: participação em consórcios ativos --------------------------------
con <- fread("dados/fontes/cnm_consorcios.csv", encoding = "UTF-8", na.strings = "",
             colClasses = c(data_constituicao = "character"))
mem <- fread("dados/fontes/cnm_consorcios_municipios.csv", encoding = "UTF-8",
             colClasses = c(codigo_ibge6 = "character"))
# Áreas de apoio à gestão: canal plausível de transferência de capacidade administrativa
ar <- strsplit(fifelse(is.na(con$areas), "", con$areas), " | ", fixed = TRUE)
con[, saude := vapply(ar, function(a) any(grepl("saúde", a, ignore.case = TRUE)), NA) |
               grepl("saúde", tolower(nome), fixed = TRUE)]
con[, gestao := vapply(ar, function(a) any(a %in% c("Licitação Compartilhada",
  "Elaboração de Projetos e Captação de Recursos", "Tecnologia (Soluções Informatizadas)",
  "Escola de Governo")), NA)]
vinc <- merge(mem[, .(cid = consorcio_id, ibge6 = codigo_ibge6)],
              con[, .(cid = id, status, dt = data_constituicao, saude, gestao,
                      multi = area_atuacao %in% "Multifinalitário")], by = "cid", sort = FALSE)
vinc[, dt := as.Date(substr(dt, 1, 10))]
ativos <- vinc[status == "Ativo" & (is.na(dt) | dt <= as.Date("2024-12-31"))]
agg <- ativos[, .(n_cons = uniqueN(cid), n_cons_saude = sum(saude), n_cons_gestao = sum(gestao),
                  n_cons_multi = sum(multi)), by = ibge6]
m[, ibge6 := substr(ibge7, 1, 6)]
m <- merge(m, agg, by = "ibge6", all.x = TRUE)
m[is.na(n_cons), `:=`(n_cons = 0, n_cons_saude = 0, n_cons_gestao = 0, n_cons_multi = 0)]
m[, consorcio := as.integer(n_cons > 0)]
m[, cons_saude := as.integer(n_cons_saude > 0)]
m[, cons_gestao := as.integer(n_cons_gestao > 0)]
m[, cons_multi := as.integer(n_cons_multi > 0)]

# --- Finbra: receitas (2025 obrigatório; 2024 se disponível) -------------
# Transferências voluntárias = convênios da União e dos estados, correntes e de capital
contas <- c(rec_total = "siconfi-cor_ReceitasExcetoIntraOrcamentarias",
            rec_corr = "siconfi-cor_RO1.0.0.0.00.0.0",
            rec_trib = "siconfi-cor_RO1.1.0.0.00.0.0",
            rec_transf_corr = "siconfi-cor_RO1.7.0.0.00.0.0",
            cv_uniao_corr = "siconfi-cor_RO1.7.1.7.00.0.0",
            cv_estado_corr = "siconfi-cor_RO1.7.2.4.00.0.0",
            cv_uniao_cap = "siconfi-cor_RO2.4.1.4.00.0.0",
            cv_estado_cap = "siconfi-cor_RO2.4.2.2.00.0.0")
le_finbra <- function(arq, sufixo) {
  fb <- fread(arq, skip = 3, sep = ";", encoding = "Latin-1", colClasses = "character",
              header = TRUE, quote = "")
  setnames(fb, c("inst", "ibge7", "uf_fb", "pop_fb", "coluna", "conta", "id_conta", "valor"))
  fb[, coluna := gsub('"', "", coluna)]
  fb[, id_conta := gsub('"', "", id_conta)]
  fb <- fb[coluna == "Receitas Brutas Realizadas" & id_conta %in% contas]
  fb[, valor := as.numeric(sub(",", ".", valor, fixed = TRUE))]
  fb[, var := names(contas)[match(id_conta, contas)]]
  fb <- dcast(fb, ibge7 ~ var, value.var = "valor", fun.aggregate = function(z) z[1])
  for (v in setdiff(names(contas), names(fb))) fb[, (v) := NA_real_]
  cv <- grep("^cv_", names(fb), value = TRUE)
  fb[, transf_vol := rowSums(.SD, na.rm = TRUE), .SDcols = cv]
  fb[, ibge7 := sprintf("%07d", as.integer(ibge7))]
  fb <- fb[, .(ibge7, rec_total, rec_corr, rec_trib, rec_transf_corr, transf_vol)]
  if (sufixo != "") setnames(fb, -1, paste0(names(fb)[-1], sufixo))
  fb
}
m <- merge(m, le_finbra(file.path(B, "finbra.csv"), ""), by = "ibge7", all.x = TRUE)
m[, rec_pc := rec_corr / pop]
m[, autonomia_fiscal := rec_trib / rec_corr]
m[, dep_transf_vol := transf_vol / rec_total]
arq24 <- file.path(B, "finbra2024.csv")
if (file.exists(arq24)) {
  m <- merge(m, le_finbra(arq24, "_24"), by = "ibge7", all.x = TRUE)
  m[, rec_pc_24 := rec_corr_24 / pop]
  m[, autonomia_fiscal_24 := rec_trib_24 / rec_corr_24]
  m[, dep_transf_vol_24 := transf_vol_24 / rec_total_24]
} else message("Aviso: dados/brutos/finbra2024.csv ausente; o modelo de 2024 usará controles de 2025.")

# --- Variáveis dependentes -------------------------------------------------
for (nm in names(siconfi)) {
  s <- le_siconfi(siconfi[[nm]]$arq)
  s[, (nm) := as.integer(prazo == "Sim")]
  s[, (paste0(nm, "_atraso")) := pmax(as.numeric(data_hom - as.Date(siconfi[[nm]]$prazo)), 0)]
  s[, ibge7 := sprintf("%07d", as.integer(ibge7))]
  m <- merge(m, s[, c("ibge7", nm, paste0(nm, "_atraso")), with = FALSE], by = "ibge7", all.x = TRUE)
}
# RREO não homologado conta como fora do prazo; RGF fica restrito a quem o envia
for (nm in c("r24", "r25")) {
  m[, (paste0(nm, "_hom")) := as.integer(!is.na(get(nm)))]
  m[is.na(get(nm)), (nm) := 0L]
}

# --- TSE: continuidade do prefeito entre os mandatos 2021-2024 e 2025-2028 --
# Continuidade = o prefeito eleito em 2024 é o prefeito eleito em 2020 (mesmo título
# de eleitor) ou o vice eleito em 2020 que exercia o cargo de prefeito.
el <- fread("dados/fontes/tse_eleitos.csv", colClasses = "character", encoding = "UTF-8")
{
  c20 <- el[ano == "2020"]; c24 <- el[ano == "2024" & cargo == "PREFEITO"]
  p20 <- c20[cargo == "PREFEITO", .(SG_UE = codigo_tse, tit = id_pessoa, p20 = 1L)]
  v20 <- c20[cargo == "VICE-PREFEITO", .(SG_UE = codigo_tse, tit = id_pessoa, v20 = 1L)]
  c24 <- c24[, .(SG_UE = codigo_tse, tit = id_pessoa,
                 ocup_prefeito = as.integer(grepl("^PREFEIT", ocupacao)))]
  c24 <- merge(c24, unique(p20), by = c("SG_UE", "tit"), all.x = TRUE)
  c24 <- merge(c24, unique(v20), by = c("SG_UE", "tit"), all.x = TRUE)
  c24[, continuidade := as.integer(!is.na(p20) | (!is.na(v20) & ocup_prefeito == 1))]
  c24 <- c24[, .(continuidade = max(continuidade), ocup_prefeito = max(ocup_prefeito)), by = SG_UE]
  cw <- fread("dados/correspondencia_tse_ibge.csv", colClasses = "character")
  cw[, SG_UE := sprintf("%05d", as.integer(codigo_tse))]
  c24[, SG_UE := sprintf("%05d", as.integer(SG_UE))]
  c24 <- merge(c24, cw[, .(SG_UE, ibge7 = sprintf("%07d", as.integer(codigo_ibge)))], by = "SG_UE")
  m <- merge(m, c24[, .(ibge7, continuidade, ocup_prefeito)], by = "ibge7", all.x = TRUE)
  m[, troca_prefeito := 1L - continuidade]
  cat("TSE: continuidade em", sum(m$continuidade, na.rm = TRUE), "municípios; troca em",
      sum(m$troca_prefeito, na.rm = TRUE), "\n")
}

dir.create("dados", showWarnings = FALSE)
fwrite(m, "dados/base_municipios.csv")
cat("Base:", nrow(m), "municípios;", sum(m$consorcio), "em consórcio;",
    sum(!is.na(m$ici)), "com ICI válido\n")
