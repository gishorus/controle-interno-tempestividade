# Troca de prefeito em três transições de mandato (posses de 2017, 2021 e 2025) (Tabela 8 e Figura 2)
# Entrada: Siconfi, RREO do 1.º, 5.º e 6.º bimestres de 2015 a 2025; TSE, eleições de 2012 a 2024
#
# Equação (modelo de probabilidade linear em painel, estudo de evento):
#   y[i,c,t] = a[i,c] + g[uf,c,t] + soma_k b_k * troca[i,c] * 1(t = k) + e
# i = município, c = ciclo eleitoral, t = relatório (9 por ciclo: 1.º, 5.º e 6.º
# bimestres do ano anterior à eleição, do ano da eleição e do ano seguinte).
# a[i,c]: efeito fixo de município em cada ciclo (absorve diferenças permanentes
# entre municípios que trocam e que mantêm o prefeito). g[uf,c,t]: efeito fixo de
# estado por relatório (absorve calendário e sistema de cada Tribunal de Contas).
# Referência: 1.º bimestre do ano da eleição (vence em março, antes da campanha).
# Erros-padrão agrupados por UF. Efeitos fixos removidos por projeções alternadas.
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({library(data.table); library(sandwich)})
dir_s <- "dados/brutos/Siconfi"
if (!dir.exists(dir_s)) { message("Falta ", dir_s, "."); quit(save = "no") }

# --- Siconfi: catálogo dos arquivos por exercício e bimestre ----------------------
le_cab <- function(f) {
  cab <- iconv(readLines(f, n = 7, warn = FALSE), "latin1", "UTF-8")
  if (!any(grepl("Resumido de Execu", cab))) return(NULL)
  la <- grep("Exerc", cab, value = TRUE, useBytes = TRUE); lb <- grep("Bimestre", cab, value = TRUE, useBytes = TRUE)
  if (!length(la) || !length(lb)) return(NULL)
  ano <- as.integer(sub("^[^0-9]*([0-9]{4}).*$", "\\1", la[1]))
  bim <- as.integer(sub("^[^0-9]*([0-9]).*Bimestre.*$", "\\1", lb[1]))
  if (!length(ano) || !length(bim) || is.na(bim)) return(NULL)
  data.table(arq = f, ano = ano, bim = bim)
}
cat_s <- rbindlist(lapply(list.files(dir_s, pattern = "^arquivo_qtde_declaracoes_entes_.*\\.csv$", full.names = TRUE), le_cab))
# Há duas extrações do 6.º bimestre de 2024 e de 2025 (out. e dez. 2026); vale a mais recente
setorder(cat_s, -arq)
cat_s <- unique(cat_s, by = c("ano", "bim"))
le_s <- function(f) {
  s <- fread(f, skip = 7, sep = ";", encoding = "Latin-1", colClasses = "character", header = TRUE)
  setnames(s, c("ibge7", "ente", "uf_nome", "inst", "data_hom", "prazo"))
  s[, .(y = max(as.numeric(prazo == "Sim"))), by = ibge7]   # retificação: no prazo se alguma foi
}

# --- TSE: troca de prefeito em cada eleição ---------------------------------------
cw <- fread("dados/correspondencia_tse_ibge.csv", colClasses = "character")
cw <- cw[, .(SG_UE = sprintf("%05d", as.integer(codigo_tse)), ibge7 = sprintf("%07d", as.integer(codigo_ibge)), uf)]
el <- fread("dados/fontes/tse_eleitos.csv", colClasses = "character", encoding = "UTF-8")
le_t <- function(a) unique(el[ano == a, .(SG_UE = codigo_tse, DS_CARGO = cargo, TITULO = id_pessoa, DS_OCUPACAO = ocupacao)])
troca <- function(a) {
  ant <- le_t(a - 4); nov <- le_t(a)[DS_CARGO == "PREFEITO"]
  p <- ant[DS_CARGO == "PREFEITO", .(SG_UE, TITULO, p = 1L)]; v <- ant[DS_CARGO == "VICE-PREFEITO", .(SG_UE, TITULO, v = 1L)]
  nov <- merge(merge(nov, unique(p), by = c("SG_UE", "TITULO"), all.x = TRUE), unique(v), by = c("SG_UE", "TITULO"), all.x = TRUE)
  nov[, cont := as.integer(!is.na(p) | (!is.na(v) & grepl("^PREFEIT", DS_OCUPACAO)))]
  nov <- nov[, .(cont = max(cont)), by = SG_UE]
  merge(nov, cw, by = "SG_UE")[, .(ibge7, uf, ciclo = a, troca = 1L - cont)]
}
tr <- rbindlist(lapply(c(2016, 2020, 2024), troca))
print(tr[, .(municipios = .N, troca = sum(troca), continuidade = sum(1 - troca)), by = ciclo])

# --- Painel por ciclo e relatório ---------------------------------------------------
rel <- CJ(d = -1:1, bim = c(1L, 5L, 6L))
rel[, k := sprintf("%s_b%d", c("ant", "ele", "pos")[d + 2], bim)]
pan <- rbindlist(lapply(c(2016, 2020, 2024), function(E) {
  rbindlist(lapply(seq_len(nrow(rel)), function(j) {
    a <- E + rel$d[j]; f <- cat_s[ano == a & bim == rel$bim[j], arq]
    if (!length(f)) return(NULL)
    s <- le_s(f); b <- tr[ciclo == E]
    b <- merge(b, s, by = "ibge7")                          # ausente no arquivo: fora da amostra
    b[, `:=`(k = rel$k[j], ano = a)]
  }))
}))
pan[, `:=`(id = paste(ibge7, ciclo), fe2 = paste(uf, ciclo, k))]
ks <- setdiff(unique(rel$k), "ele_b1")
for (kk in ks) pan[, (paste0("tk_", kk)) := troca * as.numeric(k == kk)]
X <- paste0("tk_", ks)

# Projeções alternadas para os dois conjuntos de efeitos fixos
dm <- function(v, g1, g2, tol = 1e-10) {
  for (it in 1:500) { v0 <- v; v <- v - ave(v, g1); v <- v - ave(v, g2); if (max(abs(v - v0)) < tol) break }
  v }
est <- function(dt) {
  cols <- c("y", X[X %in% names(dt)])
  W <- dt[, lapply(.SD, dm, g1 = id, g2 = fe2), .SDcols = cols]
  ok <- vapply(W[, -1], function(z) sum(abs(z)) > 1e-8, logical(1)); xs <- names(ok)[ok]
  m <- lm(as.formula(paste("y ~ 0 +", paste(xs, collapse = " + "))), data = W)
  G <- uniqueN(dt$uf); N <- nrow(dt); K <- length(xs) + uniqueN(dt$id) + uniqueN(dt$fe2)
  V <- vcovCL(m, cluster = dt$uf, type = "HC0") * (G / (G - 1)) * ((N - 1) / (N - K))
  b <- coef(m); se <- sqrt(diag(V))
  pre <- intersect(paste0("tk_", c("ant_b1", "ant_b5", "ant_b6")), xs)
  W8 <- drop(t(b[pre]) %*% solve(V[pre, pre]) %*% b[pre]) / length(pre)
  attr_p <- pf(W8, length(pre), G - 1, lower.tail = FALSE)
  data.table(p_pre = attr_p, k = sub("tk_", "", xs), est = 100 * b, se = 100 * se, p = 2 * pt(-abs(b / se), G - 1), n = N, G = G)
}
res <- list(todos = est(pan))
for (E in c(2016, 2020, 2024)) res[[as.character(E)]] <- est(pan[ciclo == E])
for (n in names(res)) { cat("\n==", n, "\n"); print(res[[n]][, .(k, est = round(est, 1), se = round(se, 1), p = round(p, 3))]) }
cat("\nObservações por ciclo e relatório:\n"); print(dcast(pan[, .N, by = .(ciclo, k)], k ~ ciclo, value.var = "N"))
est_ic <- rbindlist(res, idcol = "eleicao")[, .(eleicao, relatorio = k, estimativa = est, ep = se,
  ic_inf = est - qt(0.975, G - 1) * se, ic_sup = est + qt(0.975, G - 1) * se, p, n, p_pre)]
num_cols <- c("estimativa", "ep", "ic_inf", "ic_sup", "p", "p_pre")
est_ic[, (num_cols) := lapply(.SD, round, 6), .SDcols = num_cols]
fwrite(est_ic, "resultados/transicoes.csv")

# --- Codificação alternativa: ausente do arquivo conta como fora do prazo ---------
# (regra do corte transversal; só nos ciclos de 2020 e 2024, quando todos os
# municípios já usavam o Siconfi)
pan0 <- rbindlist(lapply(c(2020, 2024), function(E) {
  rbindlist(lapply(seq_len(nrow(rel)), function(j) {
    a <- E + rel$d[j]; f <- cat_s[ano == a & bim == rel$bim[j], arq]
    if (!length(f)) return(NULL)
    b <- merge(tr[ciclo == E], le_s(f), by = "ibge7", all.x = TRUE)
    b[is.na(y), y := 0]
    b[, `:=`(k = rel$k[j], ano = a)]
  }))
}))
pan0[, `:=`(id = paste(ibge7, ciclo), fe2 = paste(uf, ciclo, k))]
for (kk in ks) pan0[, (paste0("tk_", kk)) := troca * as.numeric(k == kk)]
res0 <- list(); for (E in c("2020", "2024")) res0[[E]] <- est(pan0[ciclo == as.integer(E)])
cat("\nAusente = fora do prazo:\n"); for (E in names(res0)) print(res0[[E]][, .(k, est = round(est, 1), p = round(p, 3), n)])

# --- Números do texto ----------------------------------------------------
f1 <- function(x, k = 1) formatC(x, format = "f", digits = k, decimal.mark = ",", big.mark = ".")
L <- function(id, af, v, k = 1) list(id, "B", af, as.character(v), f1(v, k))
g <- function(n, kk, col) res[[n]][k == kk][[col]]
regs <- list(
  L("trc.n", "município-relatórios no painel das três transições", nrow(pan), 0),
  L("trc.mun", "municípios-ciclo no painel", uniqueN(pan$id), 0),
  L("trc.t16", "municípios com troca de prefeito na eleição de 2016", tr[ciclo == 2016, sum(troca)], 0),
  L("trc.t20", "municípios com troca de prefeito na eleição de 2020", tr[ciclo == 2020, sum(troca)], 0),
  L("trc.ppre", "p do teste conjunto dos relatórios do ano anterior à eleição", res$todos$p_pre[1], 2))
for (kk in res$todos$k) {
  regs[[length(regs) + 1]] <- L(paste0("trc.", kk), paste("troca x relatório", kk, ", três transições (p.p.)"), g("todos", kk, "est"))
  regs[[length(regs) + 1]] <- L(paste0("trc.", kk, ".p"), paste("p de", kk, ", três transições"), g("todos", kk, "p"), ifelse(g("todos", kk, "p") < 0.1, 3, 2))
}
for (E in c("2016", "2020", "2024")) {
  regs[[length(regs) + 1]] <- L(paste0("trc.", E, ".ppre"), paste("p do teste conjunto pré-eleição,", E), res[[E]]$p_pre[1], 3)
  regs[[length(regs) + 1]] <- L(paste0("trc.", E, ".n"), paste("município-relatórios no painel,", E), res[[E]]$n[1], 0)
  for (kk in res[[E]]$k) {
    regs[[length(regs) + 1]] <- L(paste0("trc.", E, ".", kk), paste("troca x", kk, ",", E, "(p.p.)"), g(E, kk, "est"))
    regs[[length(regs) + 1]] <- L(paste0("trc.", E, ".", kk, ".p"), paste("p de", kk, ",", E), g(E, kk, "p"), ifelse(g(E, kk, "p") < 0.1, 3, 2))
  }
  regs[[length(regs) + 1]] <- L(paste0("trc.", E, ".b6"), paste("troca no 6.º bimestre do ano da eleição,", E, "(p.p.)"), g(E, "ele_b6", "est"))
  regs[[length(regs) + 1]] <- L(paste0("trc.", E, ".b6p"), paste("p do 6.º bimestre,", E), g(E, "ele_b6", "p"), 3)
}
for (E in c("2020", "2024")) {
  r0 <- res0[[E]][k == "ele_b6"]
  regs[[length(regs) + 1]] <- L(paste0("trc.z", E, ".b6"), paste("6.º bim. do ano da eleição, ausente = fora do prazo,", E, "(p.p.)"), r0$est)
  regs[[length(regs) + 1]] <- L(paste0("trc.z", E, ".b6p"), paste("p, ausente = fora do prazo,", E), r0$p, 3)
}
regs <- rbindlist(regs); setnames(regs, c("id", "secao", "afirmacao", "valor", "formatado"))
regs[, `:=`(unidade = "", codigo = "R/09_transicoes.R")]
reg <- fread("resultados/numeros_do_texto.csv", colClasses = "character")
reg[, codigo := gsub("\"\"", "\"", codigo, fixed = TRUE)]
reg <- reg[!startsWith(id, "trc.")]
fwrite(rbind(reg, regs[, names(reg), with = FALSE]), "resultados/numeros_do_texto.csv")
print(regs[, .(id, formatado)])

# --- Tabela 8 ----------------------------------------------------
num <- function(x) { s <- f1(x); sub("^-", "$-$", s) }
est_cel <- function(n, kk) {
  r <- res[[n]][k == kk]
  st <- if (r$p < 0.01) "$^{***}$" else if (r$p < 0.05) "$^{**}$" else if (r$p < 0.1) "$^{*}$" else ""
  c(paste0(num(r$est), st), paste0("(", f1(r$se), ")"))
}
rot <- c(ant_b1 = "1.º bim., ano anterior à eleição",
         ant_b5 = "5.º bim., ano anterior à eleição",
         ant_b6 = "6.º bim., ano anterior à eleição",
         ele_b1 = "1.º bim., ano da eleição",
         ele_b5 = "5.º bim., ano da eleição",
         ele_b6 = "6.º bim., ano da eleição",
         pos_b1 = "1.º bim., 1.º ano do mandato",
         pos_b5 = "5.º bim., 1.º ano do mandato",
         pos_b6 = "6.º bim., 1.º ano do mandato")
cols <- c("todos", "2016", "2020", "2024")
lin <- c("\\begin{tabular}{@{}lcccc@{}}", "\\hline",
         "Relatório & Três posses & Posse 2017 & Posse 2021 & Posse 2025 \\\\", "\\hline")
for (kk in names(rot)) {
  if (kk == "ele_b1") { lin <- c(lin, paste0(rot[kk], " & \\multicolumn{4}{c}{referência} \\\\")); next }
  cc <- lapply(cols, function(n) est_cel(n, kk))
  lin <- c(lin, paste0(rot[kk], " & ", paste(vapply(cc, function(z) paste(z[1], z[2]), ""), collapse = " & "), " \\\\"))
}
pp <- vapply(cols, function(n) f1(res[[n]]$p_pre[1], 2), "")
nn <- vapply(cols, function(n) f1(res[[n]]$n[1], 0), "")
mc <- c(todos = uniqueN(pan$id), vapply(c("2016", "2020", "2024"), function(E) uniqueN(pan[ciclo == E]$id), 0L))
lin <- c(lin, "\\hline",
         paste0("$p$ conjunto, ano anterior à eleição & ", paste(pp, collapse = " & "), " \\\\"),
         paste0("Município-relatórios & ", paste(nn, collapse = " & "), " \\\\"),
         paste0("Municípios por ciclo & ", paste(f1(mc, 0), collapse = " & "), " \\\\"),
         "\\hline", "\\end{tabular}")
writeLines(lin, "resultados/tab_transicoes.tex", useBytes = TRUE)
cat(lin, sep = "\n")
