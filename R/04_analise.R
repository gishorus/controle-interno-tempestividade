# Estatísticas descritivas e modelos (Tabelas 1 a 6, 8 e 10)
# Entrada: dados/base_municipios.csv
# Logit com efeitos fixos de UF, erros-padrão agrupados por UF e efeitos marginais médios
# Testes e intervalos: distribuição t com G - 1 graus de liberdade (G = unidades da federação)

suppressPackageStartupMessages({
  library(data.table)
  library(sandwich)
  library(marginaleffects)
  library(ggplot2)
})
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))

set.seed(20261204)
dir.create("resultados", showWarnings = FALSE)
sink_file <- file("resultados/analise.txt", open = "wt", encoding = "UTF-8")
out <- function(...) { txt <- paste0(...); cat(txt, "\n"); cat(txt, "\n", file = sink_file) }
tab_out <- function(x) out(paste(capture.output(print(x)), collapse = "\n"))

# --- Amostra e variáveis por exercício ------------------------------------------
m <- fread("dados/base_municipios.csv", colClasses = list(character = "ibge7"))
m[, lpop := log(pop)]
tem24 <- "rec_pc_24" %in% names(m)
# Valores declarados ao Finbra com erro evidente (ex.: receita per capita de poucos reais)
# são contidos por winsorização nos percentis 1 e 99, sem excluir municípios
winsor <- function(x, a = 0.01) {
  q <- quantile(x, c(a, 1 - a), na.rm = TRUE); pmin(pmax(x, q[1]), q[2]) }
for (v in intersect(c("rec_pc", "autonomia_fiscal", "dep_transf_vol",
                      "rec_pc_24", "autonomia_fiscal_24", "dep_transf_vol_24"), names(m)))
  set(m, j = v, value = winsor(m[[v]]))
# Controles fiscais do mesmo exercício do relatório: Finbra 2024 para o RREO 2024
# (quando disponível) e Finbra 2025 para o RREO 2025
m[, `:=`(lrec_25 = log(rec_pc), aut_25 = autonomia_fiscal, dtv_25 = dep_transf_vol)]
if (tem24) {
  m[, `:=`(lrec_24 = log(rec_pc_24), aut_24 = autonomia_fiscal_24, dtv_24 = dep_transf_vol_24)]
} else {
  m[, `:=`(lrec_24 = lrec_25, aut_24 = aut_25, dtv_24 = dtv_25)]
  out("ATENÇÃO: Finbra 2024 ausente; o modelo de 2024 usa controles de 2025.")
}
ok <- function(v) !is.na(v) & is.finite(v)
d <- m[!is.na(ici) & ok(lpop) & ok(lrec_25) & ok(aut_25) & ok(dtv_25)]
d[, uf := factor(uf)]
amostra <- function(y) if (y %in% c("r24", "g24")) d[ok(lrec_24) & ok(aut_24) & ok(dtv_24)] else d
out("N analisado (2025): ", nrow(d), " de ", nrow(m), "; N com controles de 2024: ", nrow(amostra("r24")))
out("Homologação no prazo: 2024 = ", round(100 * mean(d$r24), 1), "%; 2025 = ", round(100 * mean(d$r25), 1), "%")
out("Atraso nos dois anos: ", round(100 * mean(d$r24 == 0 & d$r25 == 0), 1),
    "%; no prazo nos dois: ", round(100 * mean(d$r24 == 1 & d$r25 == 1), 1), "%")

itens <- c("ci_lei", "ci_autonomia", "ci_pessoal", "ci_resp_efetivo",
           "ci_formacao", "ci_carreira", "ci_internet")          # índice somado (0 a 7)
# Itens desagregados: inclui o responsável concursado para a área, subcategoria de MGOV15
itens8 <- c("ci_lei", "ci_autonomia", "ci_pessoal", "ci_internet",
            "ci_resp_efetivo", "ci_resp_concursado_area", "ci_formacao", "ci_carreira")
# Subíndices: institucionalização formal (0 a 4) e profissionalização (0 a 4)
d_formal <- c("ci_lei", "ci_autonomia", "ci_pessoal", "ci_internet")
d_prof <- c("ci_resp_efetivo", "ci_resp_concursado_area", "ci_formacao", "ci_carreira")
d[, ic_formal := rowSums(.SD), .SDcols = d_formal]
d[, ic_prof := rowSums(.SD), .SDcols = d_prof]
ano <- function(y) sub("^[rg]", "", y)
CT <- function(y) { a <- ano(y); sprintf("lpop + lrec_%s + aut_%s + dtv_%s", a, a, a) }
ctrl_vars <- function(y) { a <- ano(y); c("lpop", paste0(c("lrec_", "aut_", "dtv_"), a)) }

# --- Funções ------------------------------------------------------------------
ajusta <- function(f, dados, tipo = "logit") {
  mod <- if (tipo == "logit") glm(as.formula(f), family = binomial("logit"), data = dados)
         else lm(as.formula(f), data = dados)
  V <- vcovCL(mod, cluster = ~uf, type = "HC1")
  list(mod = mod, V = V, dados = dados, tipo = tipo, gl = uniqueN(dados$uf) - 1)
}
ame <- function(a, vars) {
  if (a$tipo == "lm") {
    b <- coef(a$mod)[vars]; se <- sqrt(diag(a$V))[vars]
    return(data.table(term = vars, est = b, se = se, p = 2 * pt(-abs(b / se), a$gl)))
  }
  s <- avg_slopes(a$mod, variables = vars, vcov = a$V, df = a$gl)
  data.table(term = s$term, est = s$estimate, se = s$std.error, p = s$p.value,
             lo = s$conf.low, hi = s$conf.high)
}
pseudo_r2 <- function(a) 1 - a$mod$deviance / a$mod$null.deviance  # McFadden (y binário)
fmt <- function(x, dig = 1) formatC(x, format = "f", digits = dig, decimal.mark = ",", big.mark = ".")
fmtn <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
estrelas <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", "")))
padroniza <- function(v) sub("^(lrec|aut|dtv)_[0-9]{2}$", "\\1", v)

# Wild cluster bootstrap restrito (WCR), pesos de Webb, estatística t com CR1
wcb <- function(f, dados, var, B = 9999) {
  # Semente fixada a cada chamada
  set.seed(20261204)
  X <- model.matrix(as.formula(f), dados); y <- model.response(model.frame(as.formula(f), dados))
  g <- as.integer(factor(dados$uf)); G <- max(g); n <- nrow(X); k <- ncol(X)
  j <- which(colnames(X) == var)
  XtXi <- solve(crossprod(X)); a <- (XtXi %*% t(X))[j, ]
  adj <- G / (G - 1) * (n - 1) / (n - k)
  tstat <- function(yy) {
    b <- drop(XtXi %*% crossprod(X, yy)); u <- yy - drop(X %*% b)
    s <- rowsum(a * u, g); c(b[j], b[j] / sqrt(adj * sum(s^2)))
  }
  t0 <- tstat(y)
  Xr <- X[, -j, drop = FALSE]; br <- qr.coef(qr(Xr), y)
  yr <- drop(Xr %*% br); ur <- y - yr
  webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
  tb <- vapply(seq_len(B), function(i) {
    w <- sample(webb, G, replace = TRUE); tstat(yr + ur * w[g])[2] }, numeric(1))
  c(coef = unname(t0[1]), t = unname(t0[2]), p_wcb = mean(abs(tb) >= abs(t0[2])))
}

# --- Tabela 3: por região -----------------------------------------------------
ordem <- c("1 - Norte", "2 - Nordeste", "3 - Sudeste", "4 - Sul", "5 - Centro-Oeste")
t1 <- d[, .(n = .N, cons = 100 * mean(consorcio), ici = mean(ici),
            r24 = 100 * mean(r24), r25 = 100 * mean(r25)), by = regiao]
t1 <- t1[match(ordem, regiao)]
t1[, regiao := sub("^[0-9] - ", "", regiao)]
t1 <- rbind(t1, d[, .(regiao = "Brasil", n = .N, cons = 100 * mean(consorcio), ici = mean(ici),
                      r24 = 100 * mean(r24), r25 = 100 * mean(r25))])
linhas <- sprintf("%s & %s & %s & %s & %s & %s \\\\", t1$regiao, fmtn(t1$n), fmt(t1$cons),
                  fmt(t1$ici, 2), fmt(t1$r24), fmt(t1$r25))
writeLines(c(
  "\\begin{tabular}{lrrrrr}", "\\hline",
  "\\textbf{Região} & \\textbf{Municípios} & \\textbf{Consorciados} & \\textbf{ICI} & \\textbf{No prazo} & \\textbf{No prazo} \\\\",
  " &  & \\textbf{(\\%)} & \\textbf{médio} & \\textbf{2024 (\\%)} & \\textbf{2025 (\\%)} \\\\",
  "\\hline", head(linhas, -1), "\\hline", tail(linhas, 1), "\\hline", "\\end{tabular}"),
  "resultados/tab_regiao.tex")

# --- Tabelas 2 e 4: descritivas e correlações ------------------------------------------
desc_vars <- list(
  r24 = "RREO 2024 no prazo (0/1)", r25 = "RREO 2025 no prazo (0/1)",
  ici = "Índice de controle interno (0--7)",
  ci_lei = "\\quad Instituição legal", ci_autonomia = "\\quad Posição hierárquica",
  ci_pessoal = "\\quad Pessoal próprio", ci_resp_efetivo = "\\quad Responsável efetivo",
  ci_formacao = "\\quad Formação do responsável", ci_carreira = "\\quad Carreira específica",
  ci_internet = "\\quad Informação na internet",
  ci_resp_concursado_area = "\\quad Responsável concursado na área$^{a}$",
  ic_formal = "Subíndice formal (0--4)", ic_prof = "Subíndice profissional (0--4)",
  consorcio = "Participação em consórcio (0/1)",
  cons_gestao = "\\quad Em consórcio de apoio à gestão (0/1)", cons_final = "\\quad Só em consórcio finalístico (0/1)",
  n_cons = "Número de consórcios",
  pop_mil = "População (mil hab.)", rec_pc_mil = "Receita corrente per capita 2025 (R\\$ mil)",
  aut_25 = "Autonomia fiscal 2025", dtv_25 = "Dependência de transf. voluntárias 2025")
if (tem24) desc_vars <- c(desc_vars, list(rec_pc_24_mil = "Receita corrente per capita 2024 (R\\$ mil)",
                                          aut_24 = "Autonomia fiscal 2024",
                                          dtv_24 = "Dependência de transf. voluntárias 2024"))
if ("troca_prefeito" %in% names(d)) desc_vars <- c(desc_vars, list(troca_prefeito = "Troca de prefeito em 2025 (0/1)"))
d[, pop_mil := pop / 1000]; d[, rec_pc_mil := rec_pc / 1000]
d[, cons_final := as.integer(consorcio == 1 & cons_gestao == 0)]
if (tem24) d[, rec_pc_24_mil := rec_pc_24 / 1000]
dl <- rbindlist(lapply(names(desc_vars), function(v) {
  x <- d[[v]]; data.table(var = desc_vars[[v]], n = sum(!is.na(x)), media = mean(x, na.rm = TRUE),
                          dp = sd(x, na.rm = TRUE), mediana = median(x, na.rm = TRUE), min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE))
}))
dig <- function(v) ifelse(abs(v) >= 100, 0, ifelse(abs(v) >= 10, 1, 2))
lin <- dl[, sprintf("%s & %s & %s & %s & %s & %s & %s \\\\", var, fmtn(n),
                    mapply(fmt, media, 2), mapply(fmt, dp, 2), mapply(fmt, mediana, 2),
                    mapply(function(z) fmt(z, dig(z)), min), mapply(function(z) fmt(z, dig(z)), max))]
writeLines(c("\\begin{tabular}{lrrrrrr}", "\\hline",
             "\\textbf{Variável} & \\textbf{N} & \\textbf{Média} & \\textbf{DP} & \\textbf{Mediana} & \\textbf{Mín.} & \\textbf{Máx.} \\\\",
             "\\hline", lin, "\\hline", "\\end{tabular}"), "resultados/tab_descritiva.tex")
cv <- intersect(c("r24", "r25", "ici", "consorcio", "lpop", "lrec_25", "aut_25", "dtv_25",
                  "lrec_24", "aut_24", "dtv_24", "troca_prefeito"), names(d))
fwrite(as.data.table(round(cor(d[, ..cv], use = "pairwise.complete.obs"), 3), keep.rownames = "var"),
       "resultados/correlacoes.csv")
cvt <- c(r24 = "RREO 2024 no prazo", r25 = "RREO 2025 no prazo", ic_formal = "Subíndice formal",
         ic_prof = "Subíndice profissional", consorcio = "Consórcio", lpop = "Log população",
         lrec_25 = "Log receita per capita", aut_25 = "Autonomia fiscal", dtv_25 = "Transf. voluntárias",
         troca_prefeito = "Troca de prefeito")
cvt <- cvt[names(cvt) %in% names(d)]
cm <- cor(d[, names(cvt), with = FALSE], use = "pairwise.complete.obs")
lc <- sapply(seq_along(cvt), function(i) {
  v <- sapply(seq_along(cvt), function(j) if (j < i) fmt(ifelse(abs(cm[i, j]) < 0.005, 0, cm[i, j]), 2) else if (j == i) "1" else "")
  paste0("(", i, ") ", cvt[i], " & ", paste(v, collapse = " & "), " \\\\") })
writeLines(c(paste0("\\begin{tabular}{l", strrep("r", length(cvt)), "}"), "\\hline",
             paste0("\\textbf{Variável} & ", paste(sprintf("(%d)", seq_along(cvt)), collapse = " & "), " \\\\"),
             "\\hline", lc, "\\hline", "\\end{tabular}"), "resultados/tab_correlacoes.tex")

# --- Descritivas citadas no texto ---------------------------------------------
out("ICI: média ", round(mean(d$ici), 2), "; DP ", round(sd(d$ici), 2))
out("Itens (%): ", paste(sprintf("%s=%.1f", c(itens, "ci_resp_concursado_area"),
    100 * colMeans(d[, c(itens, "ci_resp_concursado_area"), with = FALSE], na.rm = TRUE)), collapse = "; "))
# Estrutura dos itens: correlações tetracóricas (itens binários) em vez de alfa
tc <- psych::tetrachoric(as.data.frame(d[, ..itens8]))$rho
dimnames(tc) <- list(itens8, itens8)
med <- function(a, b) { x <- tc[a, b]; mean(if (identical(a, b)) x[upper.tri(x)] else x) }
out(sprintf("Tetracóricas médias: dentro do formal = %.2f; dentro do profissional = %.2f; entre dimensões = %.2f",
            med(d_formal, d_formal), med(d_prof, d_prof), med(d_formal, d_prof)))
rot_t <- c(ci_lei = "Instituição legal", ci_autonomia = "Posição hierárquica", ci_pessoal = "Pessoal próprio",
           ci_internet = "Informação na internet", ci_resp_efetivo = "Responsável efetivo",
           ci_resp_concursado_area = "Responsável concursado na área", ci_formacao = "Formação do responsável",
           ci_carreira = "Carreira específica")
lt <- sapply(seq_along(itens8), function(i) {
  v <- sapply(seq_along(itens8), function(j) if (j < i) fmt(tc[i, j], 2) else if (j == i) "1" else "")
  paste0("(", i, ") ", rot_t[itens8[i]], " & ", paste(v, collapse = " & "), " \\\\")
})
writeLines(c(paste0("\\begin{tabular}{l", strrep("r", length(itens8)), "}"), "\\hline",
             paste0("\\textbf{Item} & ", paste(sprintf("(%d)", seq_along(itens8)), collapse = " & "), " \\\\"),
             "\\hline", lt[1:4], "\\hline", lt[5:8], "\\hline", "\\end{tabular}"), "resultados/tab_tetracorica.tex")
out("Consorciados: ", round(100 * mean(d$consorcio), 1), "%; saúde: ", round(100 * mean(d$cons_saude), 1), "%")
tab_out(d[, .(n = .N, r24 = 100 * mean(r24), r25 = 100 * mean(r25), ici = mean(ici),
              autonomia = 100 * mean(aut_25), dtv = 100 * mean(dtv_25)), by = consorcio])
out("Porte >500 mil, no prazo 2024: ", round(100 * d[pop > 500000, mean(r24)], 1),
    "%; até 5 mil: ", round(100 * d[pop <= 5000, mean(r24)], 1), "%")

# --- Grupo ICI = 0 ------------------------------------------------------------
z <- d[ici == 0]
out("ICI = 0: n = ", nrow(z), "; sem nenhuma estrutura declarada (MGOV09 = Não): ", z[ci_existe == 0, .N],
    "; no prazo 2024 = ", round(100 * mean(z$r24), 1), "%; 2025 = ", round(100 * mean(z$r25), 1), "%")
tab_out(z[, .N, by = uf][order(-N)][1:6])
uf_media <- d[, .(m24 = mean(r24), m25 = mean(r25)), by = uf]
zz <- merge(z, uf_media, by = "uf")
out("ICI = 0, taxa esperada pela média do próprio estado: 2024 = ", round(100 * mean(zz$m24), 1),
    "%; 2025 = ", round(100 * mean(zz$m25), 1), "%")
pb <- d[uf == "PB"]
out("Paraíba: ", nrow(pb), " municípios, ", pb[ici == 0, .N], " com ICI = 0 (",
    round(100 * pb[ici == 0, .N] / nrow(pb), 1), "%); no prazo 2025 na PB = ", round(100 * mean(pb$r25), 1), "%")
out("ICI = 0 vs demais: população mediana ", median(z$pop), " vs ", median(d[ici > 0, pop]),
    "; autonomia ", round(100 * mean(z$aut_25), 1), "% vs ", round(100 * mean(d[ici > 0, aut_25]), 1), "%")

# --- Identificação do consórcio sob efeitos fixos de UF -----------------------
var_uf <- d[, .(n = .N, p = mean(consorcio)), by = uf]
ident <- var_uf[p > 0 & p < 1]
out("UFs com variação interna no consórcio: ", nrow(ident), " de ", nrow(var_uf), " (",
    sum(ident$n), " municípios); não consorciados nessas UFs: ",
    d[uf %in% ident$uf & consorcio == 0, .N], " de ", d[consorcio == 0, .N])
tab_out(var_uf[order(p)])

# --- Tabela 5: modelos --------------------------------------------------------
rot <- c(consorcio = "Consórcio", ici = "ICI (por item)", lpop = "Log população",
         lrec = "Log receita per capita", aut = "Autonomia fiscal ($\\times$10 p.p.)",
         dtv = "Transf. voluntárias ($\\times$10 p.p.)")
res <- list(); r2 <- list(); nn <- list()
for (y in c("r24", "r25")) {
  dy <- amostra(y)
  specs <- list(bruto = paste(y, "~ consorcio"),
                uf = paste(y, "~ consorcio + uf"),
                completo = paste(y, "~ consorcio + ici +", CT(y), "+ uf"))
  for (s in names(specs)) {
    a <- ajusta(specs[[s]], dy)
    v <- intersect(c("consorcio", "ici", ctrl_vars(y)), all.vars(as.formula(specs[[s]])))
    e <- ame(a, v); e[, term := padroniza(term)]
    key <- paste(y, s); res[[key]] <- e; r2[[key]] <- pseudo_r2(a); nn[[key]] <- nobs(a$mod)
    out(sprintf("%s %-8s N = %d pseudo-R2 = %.3f", y, s, nobs(a$mod), r2[[key]]))
    tab_out(e[, .(term, est = round(100 * est, 2), se = round(100 * se, 2), p = round(p, 3))])
  }
}
cel <- function(key, termo) {
  r <- res[[key]][term == termo]
  if (nrow(r) == 0) return(c("", ""))
  esc <- if (termo %in% c("aut", "dtv")) 10 else 100
  c(paste0(fmt(esc * r$est), "$^{", estrelas(r$p), "}$"), paste0("(", fmt(esc * r$se), ")"))
}
colunas <- c("r24 bruto", "r24 uf", "r24 completo", "r25 bruto", "r25 uf", "r25 completo")
corpo <- character()
for (v in names(rot)) {
  cc <- sapply(colunas, cel, termo = v)
  corpo <- c(corpo, paste0(rot[v], " & ", paste(cc[1, ], collapse = " & "), " \\\\"),
             paste0(" & ", paste(cc[2, ], collapse = " & "), " \\\\"))
}
corpo <- gsub("$^{}$", "", corpo, fixed = TRUE)
writeLines(c(
  "\\begin{tabular}{lrrrrrr}", "\\hline",
  " & \\multicolumn{3}{c}{\\textbf{RREO 2024}} & \\multicolumn{3}{c}{\\textbf{RREO 2025}} \\\\",
  "\\textbf{Variável} & \\textbf{(1) Bruto} & \\textbf{(2) UF} & \\textbf{(3) Completo} & \\textbf{(1) Bruto} & \\textbf{(2) UF} & \\textbf{(3) Completo} \\\\",
  "\\hline", corpo, "\\hline",
  "Efeitos fixos de UF & Não & Sim & Sim & Não & Sim & Sim \\\\",
  paste0("Pseudo-$R^2$ & ", paste(fmt(unlist(r2[colunas]), 3), collapse = " & "), " \\\\"),
  paste0("Municípios & ", paste(fmtn(unlist(nn[colunas])), collapse = " & "), " \\\\"),
  "\\hline", "\\end{tabular}"), "resultados/tab_modelos.tex")

# --- Tabela 6: subíndices e itens -----------------------------------------------
t4 <- list(); n4 <- list(); r4 <- list(); wald4 <- list()
f_it8 <- function(y) paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf")
f_sub <- function(y) paste(y, "~ ic_formal + ic_prof + consorcio +", CT(y), "+ uf")
for (y in c("r24", "r25")) {
  a <- ajusta(f_it8(y), amostra(y))
  e <- ame(a, c(itens8, "consorcio")); e[, ano := paste0("20", ano(y))]
  t4[[paste(y, "itens")]] <- e; n4[[paste(y, "itens")]] <- nobs(a$mod)
  r4[[paste(y, "itens")]] <- pseudo_r2(a)
  bw <- coef(a$mod)[itens8]; Ww <- drop(t(bw) %*% solve(a$V[itens8, itens8]) %*% bw)
  wald4[[paste(y, "itens")]] <- pf(Ww / 8, 8, 25, lower.tail = FALSE)
  out(sprintf("Wald conjunto dos oito itens %s: chi2(8) = %.1f, p = %.3g; F(8, 25) = %.2f, p = %.3g", y, Ww,
              pchisq(Ww, 8, lower.tail = FALSE), Ww / 8, wald4[[paste(y, "itens")]]))
  hl <- e[term %in% itens8][, .(term, p, p_holm = p.adjust(p, "holm"))]
  out("Holm (oito itens, ", y, "): ", paste(sprintf("%s=%.3f", hl$term, hl$p_holm), collapse = "; "))
  out("Itens ", y, ":"); tab_out(e[, .(term, est = round(100 * est, 2), se = round(100 * se, 2), p = round(p, 3))])
  out("VIF (MPL com os oito itens) ", y, ": ",
      paste(sprintf("%s=%.2f", itens8, car::vif(lm(as.formula(sub("\\+ uf$", "", f_it8(y))), data = amostra(y)))[itens8]),
            collapse = "; "))
  b <- ajusta(f_sub(y), amostra(y))
  e2 <- ame(b, c("ic_formal", "ic_prof", "consorcio"))
  t4[[paste(y, "sub")]] <- e2; n4[[paste(y, "sub")]] <- nobs(b$mod); r4[[paste(y, "sub")]] <- pseudo_r2(b)
  out("Subíndices ", y, ":"); tab_out(e2[, .(term, est = round(100 * est, 2), se = round(100 * se, 2), p = round(p, 3))])
}
rot4 <- c(ic_formal = "Subíndice formal (por item)", ic_prof = "Subíndice profissional (por item)",
          ci_lei = "\\quad Instituição legal", ci_autonomia = "\\quad Posição hierárquica",
          ci_pessoal = "\\quad Pessoal próprio", ci_internet = "\\quad Informação na internet",
          ci_resp_efetivo = "\\quad Responsável efetivo", ci_resp_concursado_area = "\\quad Responsável concursado na área",
          ci_formacao = "\\quad Formação do responsável", ci_carreira = "\\quad Carreira específica",
          consorcio = "Consórcio")
col4 <- c("r24 sub", "r24 itens", "r25 sub", "r25 itens")
cel4 <- function(key, termo) {
  r <- t4[[key]][term == termo]
  if (nrow(r) == 0) return(c("", ""))
  c(paste0(fmt(100 * r$est), "$^{", estrelas(r$p), "}$"), paste0("(", fmt(100 * r$se), ")"))
}
corpo4 <- character()
for (v in names(rot4)) {
  cc <- sapply(col4, cel4, termo = v)
  corpo4 <- c(corpo4, paste0(rot4[v], " & ", paste(cc[1, ], collapse = " & "), " \\\\"),
              paste0(" & ", paste(cc[2, ], collapse = " & "), " \\\\"))
  if (v == "ic_prof") corpo4 <- c(corpo4, "\\hline")
}
corpo4 <- gsub("$^{}$", "", corpo4, fixed = TRUE)
writeLines(c("\\begin{tabular}{lrrrr}", "\\hline",
  " & \\multicolumn{2}{c}{\\textbf{RREO 2024}} & \\multicolumn{2}{c}{\\textbf{RREO 2025}} \\\\",
  "\\textbf{Variável} & \\textbf{(1) Subíndices} & \\textbf{(2) Itens} & \\textbf{(3) Subíndices} & \\textbf{(4) Itens} \\\\",
  "\\hline", corpo4, "\\hline",
  "Controles e efeitos fixos de UF & Sim & Sim & Sim & Sim \\\\",
  paste0("Wald conjunto dos oito itens ($p$) &  & ", fmt(wald4[["r24 itens"]], 3), " &  & ",
         ifelse(wald4[["r25 itens"]] < 0.001, "$<$0,001", fmt(wald4[["r25 itens"]], 3)), " \\\\"),
  paste0("Pseudo-$R^2$ & ", paste(fmt(unlist(r4[col4]), 3), collapse = " & "), " \\\\"),
  paste0("Municípios & ", paste(fmtn(unlist(n4[col4])), collapse = " & "), " \\\\"),
  "\\hline", "\\end{tabular}"), "resultados/tab_atributos.tex")
# --- Figura 1: tempestividade por nível do ICI --------------------------------
# Painel A: proporção observada, com intervalo de Wilson
wilson <- function(x, n, z = 1.96) {
  ph <- x / n; den <- 1 + z^2 / n
  c((ph + z^2 / (2 * n) - z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2))) / den,
    (ph + z^2 / (2 * n) + z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2))) / den)
}
f2 <- rbindlist(lapply(c("r24", "r25"), function(y) {
  d[, {ci <- wilson(sum(get(y)), .N); .(p = mean(get(y)), lo = ci[1], hi = ci[2], n = .N)},
    by = ici][, ano := paste("RREO", paste0("20", ano(y)))]
}))
setorder(f2, ano, ici)
out("Figura 1A (proporção no prazo por ICI):"); tab_out(f2[, .(ano, ici, n, p = round(100 * p, 1))])
# Painel B: probabilidade prevista por nível do ICI, com controles e efeitos fixos de UF
f2b <- rbindlist(lapply(c("r24", "r25"), function(y) {
  dy <- amostra(y); dy[, ici_f := factor(ici)]
  a <- ajusta(paste(y, "~ ici_f + consorcio +", CT(y), "+ uf"), dy)
  pr <- avg_predictions(a$mod, variables = list(ici_f = levels(dy$ici_f)), by = "ici_f",
                        vcov = a$V, df = a$gl, type = "response")
  data.table(ici = as.integer(as.character(pr$ici_f)), p = pr$estimate, lo = pr$conf.low,
             hi = pr$conf.high, ano = paste("RREO", paste0("20", ano(y))), n = NA_integer_)
}))
out("Figura 1B (probabilidade ajustada por ICI):"); tab_out(f2b[, .(ano, ici, p = round(100 * p, 1))])
f2[, painel := "A. Proporção observada"]; f2b[, painel := "B. Ajustada por controles e UF"]
f2all <- rbind(f2[, .(ici, p, lo, hi, n, ano, painel)], f2b[, .(ici, p, lo, hi, n, ano, painel)])
f2all[, media := ifelse(ano == "RREO 2024", mean(d$r24), mean(d$r25))]
fwrite(f2all, "resultados/figura1_dados.csv")

# --- Robustez -----------------------------------------------------------------
rob <- function(rotulo, f, dados, vars, tipo = "logit") {
  a <- ajusta(f, dados, tipo); e <- ame(a, vars)
  out(sprintf("%-34s N=%5d  %s", rotulo, nrow(dados),
              paste(sprintf("%s: %.2f (p=%.3f)", e$term, 100 * e$est, e$p), collapse = "; ")))
}
for (y in c("r24", "r25")) {
  dy <- amostra(y)
  rob(paste("LPM", y), paste(y, "~ ici + consorcio +", CT(y), "+ uf"), dy, c("ici", "consorcio"), "lm")
  rob(paste("<50 mil", y), paste(y, "~ consorcio + ici +", CT(y), "+ uf"), dy[pop < 50000], c("ici", "consorcio"))
  rob(paste("Sem ICI = 0", y), paste(y, "~ consorcio + ici +", CT(y), "+ uf"), dy[ici > 0], c("ici", "consorcio"))
  rob(paste("Itens sem ICI = 0", y), paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf"),
      dy[ici > 0], c("ci_lei", "ci_carreira"))
  rob(paste("Sem controle de transf. vol.", y), paste(y, "~ consorcio + ici + lpop + lrec_", ano(y), " + aut_", ano(y), " + uf", sep = ""),
      dy, c("ici", "consorcio"))
  rob(paste("Consórcio de saúde", y), paste(y, "~ cons_saude + ici +", CT(y), "+ uf"), dy, c("cons_saude", "ici"))
  rob(paste("Nº de consórcios (log1p)", y), paste(y, "~ ici + log1p(n_cons) +", CT(y), "+ uf"), dy, c("ici", "n_cons"))
  # Especificidade funcional: consórcio com área de apoio à gestão vs. só finalístico
  dy[, cons_tipo := factor(ifelse(consorcio == 0, "nenhum", ifelse(cons_gestao == 1, "gestao", "finalistico")),
                           levels = c("nenhum", "finalistico", "gestao"))]
  a <- ajusta(paste(y, "~ cons_tipo + ici +", CT(y), "+ uf"), dy)
  ct <- avg_comparisons(a$mod, variables = list(cons_tipo = "reference"), vcov = a$V, df = a$gl)
  out(sprintf("Consórcio por tipo %s: %s", y, paste(sprintf("%s: %.2f (p=%.3f)", ct$contrast, 100 * ct$estimate,
      ct$p.value), collapse = "; ")))
  rob(paste("Consórcio multifinalitário", y), paste(y, "~ cons_multi + ici +", CT(y), "+ uf"), dy, c("cons_multi", "ici"))
  for (g in 0:1) rob(paste("ICI entre consórcio =", g, y), paste(y, "~ ici +", CT(y), "+ uf"),
                     dy[consorcio == g], "ici")
}
out("Municípios em consórcio de apoio à gestão: ", d[cons_gestao == 1, .N], "; só finalístico: ",
    d[consorcio == 1 & cons_gestao == 0, .N])
# Tabela 10: sensibilidade a variável omitida (Cinelli; Hazlett, 2020), no MPL.
# RV_q (anular a estimativa) depende só da estimativa pontual e usa o t clássico.
# Para a significância, a fronteira usa o erro agrupado por UF e t com G - 1 = 25 g.l.
rv_f <- function(f) 0.5 * (sqrt(f^4 + 4 * f^2) - f^2)
pr2 <- function(t, df) t^2 / (t^2 + df)
sens <- function(f, dados, var, bench = c("aut", "lpop"), k = 1:3) {
  mod <- lm(as.formula(f), data = dados); cf <- coef(summary(mod)); df <- mod$df.residual
  est <- cf[var, 1]; se <- cf[var, 2]; t <- cf[var, 3]
  se_cl <- sqrt(diag(vcovCL(mod, cluster = ~uf, type = "HC1")))[var]
  G <- length(unique(dados$uf)); tcrit <- qt(0.975, G - 1)
  fq <- abs(t) / sqrt(df); fc <- tcrit * (se_cl / se) / sqrt(df - 1)
  res <- list(est = est, se = se, se_cl = se_cl, r2_parcial = pr2(t, df), rv = rv_f(fq),
              rv_a = if (fq > fc) rv_f(fq - fc) else 0,
              rv_a_classico = { fc0 <- qt(0.975, df - 1) / sqrt(df - 1); if (fq > fc0) rv_f(fq - fc0) else 0 },
              rv_25gl = rv_f(abs(est / se_cl) / sqrt(G - 1)))
  # Benchmarks: força do confundidor = k vezes a da covariável observada
  rhs <- attr(terms(mod), "term.labels")
  tab <- rbindlist(lapply(bench, function(b) {
    xb <- grep(paste0("^", b), rhs, value = TRUE)[1]
    r2yx <- pr2(cf[xb, 3], df)
    md <- lm(reformulate(setdiff(rhs, var), response = var), data = dados)
    r2dx <- pr2(coef(summary(md))[xb, 3], md$df.residual)
    rbindlist(lapply(k, function(kd) {
      r2dz <- kd * r2dx / (1 - r2dx)
      r2zx <- kd * r2dx^2 / ((1 - kd * r2dx) * (1 - r2dx))
      r2yz <- min(1, ((sqrt(kd) + sqrt(r2zx)) / sqrt(1 - r2zx))^2 * (r2yx / (1 - r2yx)))
      vies <- sqrt(r2yz * r2dz / (1 - r2dz)) * se * sqrt(df)
      aj <- sign(est) * (abs(est) - vies)
      se_aj_cl <- se_cl * sqrt((1 - r2yz) / (1 - r2dz)) * sqrt(df / (df - 1))
      data.table(bench = xb, k = kd, r2dz = r2dz, r2yz = r2yz, est_aj = aj, t_aj_cl = aj / se_aj_cl)
    }))
  }))
  list(res = res, tab = tab)
}
lin_s <- character()
rot_s <- c(ci_carreira = "Carreira específica, 2025", ci_lei = "Instituição legal, 2024")
rot_b <- c(aut = "Autonomia fiscal", lpop = "Log população")
for (vv in list(c("r25", "ci_carreira"), c("r24", "ci_lei"))) {
  s <- sens(f_it8(vv[1]), amostra(vv[1]), vv[2])
  lin_s <- c(lin_s, if (length(lin_s)) "\\hline",
             sprintf("\\textit{%s} & sem fator omitido & & & %s & %s \\\\", rot_s[vv[2]], fmt(100 * s$res$est),
                     fmt(s$res$est / s$res$se_cl, 2)),
             s$tab[, sprintf("\\quad %s & %d$\\times$ & %s & %s & %s & %s \\\\", rot_b[sub("_[0-9]+$", "", bench)], k,
                             fmt(100 * r2dz, 2), fmt(100 * r2yz, 2), fmt(100 * est_aj), fmt(t_aj_cl, 2))],
             sprintf("\\quad Valor de robustez & \\multicolumn{5}{l}{anular: %s\\%%; perder significância a 5\\%%: %s\\%%} \\\\",
                     fmt(100 * s$res$rv), fmt(100 * s$res$rv_a)))
  r <- s$res
  out(sprintf(paste("Sensibilidade %s %s: est = %.2f p.p.; EP clássico %.2f, agrupado %.2f; R2 parcial = %.4f;",
                    "RV = %.3f; RV(5%%, EP agrupado, t25) = %.3f; RV(5%%, clássico) = %.3f; RV com t agrupado e 25 g.l. = %.3f"),
              vv[1], vv[2], 100 * r$est, 100 * r$se, 100 * r$se_cl, r$r2_parcial, r$rv, r$rv_a, r$rv_a_classico, r$rv_25gl))
  tab_out(s$tab[, .(bench, k, r2dz = round(r2dz, 4), r2yz = round(r2yz, 4),
                    est_aj = round(100 * est_aj, 2), t_aj_cl = round(t_aj_cl, 2))])
}
writeLines(c("\\begin{tabular}{llrrrr}", "\\hline",
             "\\textbf{Atributo e referência} & \\textbf{Força} & \\textbf{$R^2_{D}$ (\\%)} & \\textbf{$R^2_{Y}$ (\\%)} & \\textbf{Estimativa (p.p.)} & \\textbf{$t$} \\\\",
             "\\hline", lin_s, "\\hline", "\\end{tabular}"), "resultados/tab_sensibilidade.tex")
for (y in c("g24", "g25")) {
  dd <- amostra(y)[!is.na(get(y))]
  rob(paste("RGF", y), paste(y, "~ ici + consorcio +", CT(y), "+ uf"), dd, c("ici", "consorcio"))
}

# --- Inferência com 26 clusters: wild cluster bootstrap (modelos lineares) ------
out("Wild cluster bootstrap (WCR, Webb, B = 9.999), modelos de probabilidade linear:")
for (y in c("r24", "r25")) {
  dy <- amostra(y)
  f_ici <- paste(y, "~ ici + consorcio +", CT(y), "+ uf")
  f_it <- paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf")
  for (vv in list(c(f_ici, "ici"), c(f_ici, "consorcio"), c(f_it, "ci_lei"), c(f_it, "ci_carreira"))) {
    r <- wcb(vv[1], dy, vv[2])
    out(sprintf("  %s %-12s coef = %.2f p.p.; p(WCB) = %.3f", y, vv[2], 100 * r["coef"], r["p_wcb"]))
  }
}

# --- Tabela 8: troca de prefeito ---------------------------------------------------
if ("troca_prefeito" %in% names(d)) {
  out("Troca de prefeito:")
  t5 <- list(r24 = list(), r25 = list()); n5 <- list()
  for (y in c("r24", "r25")) {
    dy <- amostra(y)[!is.na(troca_prefeito)]
    tab_out(dy[, .(n = .N, no_prazo = round(100 * mean(get(y)), 1)), by = troca_prefeito])
    rob(paste("Troca de prefeito", y), paste(y, "~ troca_prefeito + ici + consorcio +", CT(y), "+ uf"),
        dy, c("troca_prefeito", "ici"))
    for (tr in 0:1) rob(paste("ICI com troca =", tr, y), paste(y, "~ ici + consorcio +", CT(y), "+ uf"),
                        dy[troca_prefeito == tr], "ici")
    r <- wcb(paste(y, "~ troca_prefeito + ici + consorcio +", CT(y), "+ uf"), dy, "troca_prefeito")
    out(sprintf("  MPL troca de prefeito (%s): %.2f p.p.; p(WCB) = %.3f", y, 100 * r["coef"], r["p_wcb"]))
    # Interações estimadas no próprio logit: efeito marginal médio em cada grupo e
    # segunda diferença (troca menos continuidade), com erros agrupados por UF
    a0 <- ajusta(paste(y, "~ troca_prefeito + ici + consorcio +", CT(y), "+ uf"), dy)
    t5[[y]][["troca"]] <- ame(a0, "troca_prefeito")
    specs5 <- list(ici = paste(y, "~ troca_prefeito * ici + consorcio +", CT(y), "+ uf"),
                   ci_lei = paste(y, "~ troca_prefeito * (", paste(itens8, collapse = " + "), ") + consorcio +", CT(y), "+ uf"),
                   ci_carreira = NA)
    specs5$ci_carreira <- specs5$ci_lei
    for (v in names(specs5)) {
      a <- ajusta(specs5[[v]], dy)
      g <- avg_slopes(a$mod, variables = v, by = "troca_prefeito", vcov = a$V, df = a$gl)
      h <- avg_slopes(a$mod, variables = v, by = "troca_prefeito", vcov = a$V, df = a$gl, hypothesis = "b2 = b1")
      t5[[y]][[v]] <- data.table(grupo = c("cont", "troca", "dif"), est = c(g$estimate, h$estimate),
                                 se = c(g$std.error, h$std.error), p = c(g$p.value, h$p.value))
      out(sprintf("  Logit %s (%s): continuidade %.2f (p=%.3f); troca %.2f (p=%.3f); diferença %.2f (p=%.3f)",
                  v, y, 100 * g$estimate[1], g$p.value[1], 100 * g$estimate[2], g$p.value[2],
                  100 * h$estimate, h$p.value))
    }
    n5[[y]] <- nrow(dy)
  }
  cel5 <- function(x) c(paste0(fmt(100 * x$est), "$^{", estrelas(x$p), "}$"), paste0("(", fmt(100 * x$se), ")"))
  lin5 <- function(rot, xs) c(paste0(rot, " & ", paste(sapply(xs, function(x) cel5(x)[1]), collapse = " & "), " \\\\"),
                              paste0(" & ", paste(sapply(xs, function(x) cel5(x)[2]), collapse = " & "), " \\\\"))
  corpo5 <- lin5("Troca de prefeito", list(t5$r24$troca, t5$r25$troca))
  rot5 <- c(ici = "ICI (por item)", ci_lei = "Instituição legal", ci_carreira = "Carreira específica")
  for (v in names(rot5)) {
    corpo5 <- c(corpo5, "\\hline", paste0("\\textit{", rot5[v], "} & & \\\\"))
    gr <- c(cont = "\\quad com continuidade", troca = "\\quad com troca", dif = "\\quad diferença (troca $-$ continuidade)")
    for (k in names(gr)) corpo5 <- c(corpo5, lin5(gr[k], list(t5$r24[[v]][grupo == k], t5$r25[[v]][grupo == k])))
  }
  corpo5 <- gsub("$^{}$", "", corpo5, fixed = TRUE)
  writeLines(c("\\begin{tabular}{lrr}", "\\hline",
               "\\textbf{Variável} & \\textbf{RREO 2024} & \\textbf{RREO 2025} \\\\", "\\hline", corpo5, "\\hline",
               paste0("Municípios & ", fmtn(n5$r24), " & ", fmtn(n5$r25), " \\\\"), "\\hline", "\\end{tabular}"),
             "resultados/tab_troca.tex")
}
close(sink_file)
writeLines(capture.output(sessionInfo()), "resultados/sessionInfo.txt")
