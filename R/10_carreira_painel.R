# Trajetória da carreira de controle interno, 2017 a 2025 (Tabela 9)
# Carreira declarada na MUNIC 2019 (MGOV17) e na MUNIC 2024 (ci_carreira) define quatro
# trajetórias: nunca teve (referência), manteve, criou entre 2019 e 2024, perdeu.
# Desfecho: RREO do 6.º bimestre homologado no prazo (Siconfi), exercícios 2017 a 2025,
# exceto 2020 e 2024, cujo prazo cai no primeiro mês de um novo mandato.
# Equação (modelo de probabilidade linear em painel):
#   y[i,t] = a[i] + g[uf,t] + soma_{t != 2019} soma_j b[j,t] * traj_j[i] * 1(ano = t) + e
# a[i]: efeito fixo de município; g[uf,t]: efeito fixo de estado por exercício.
# Referência: exercício de 2019, quando a carreira é observada pela primeira vez.
# b[criou,2017]: tendência anterior (deve ser ~0); b[criou,2025]: mudança após a criação.
# Erros-padrão agrupados por UF.
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({library(data.table); library(sandwich); library(readxl)})
src <- readLines("R/04_analise.R", encoding = "UTF-8")
src <- src[seq_len(grep("^# --- Tabela", src)[1] - 1)]
src <- sub("resultados/analise.txt", "resultados/log.txt", src, fixed = TRUE)
eval(parse(text = src, encoding = "UTF-8"))
f19 <- "dados/brutos/Base_MUNIC_2019_20210817.xlsx"
if (!file.exists(f19)) { message("MUNIC 2019 ausente."); quit(save = "no") }
g19 <- as.data.table(read_excel(f19, sheet = grep("Governan", excel_sheets(f19), value = TRUE)[1]))
g19 <- g19[MGOV17 %in% c("Sim", "Não"), .(ibge6 = substr(as.character(CodMun), 1, 6), carr19 = as.numeric(MGOV17 == "Sim"))]
b <- d[, .(ibge7 = as.character(ibge7), uf = as.character(uf), carr24 = ci_carreira)][, ibge6 := substr(ibge7, 1, 6)]
b <- merge(b, g19, by = "ibge6")
b[, traj := fifelse(carr19 == 1 & carr24 == 1, "manteve", fifelse(carr19 == 1, "perdeu", fifelse(carr24 == 1, "criou", "nunca")))]
print(b[, .N, traj])

# Siconfi
dir_s <- "dados/brutos/Siconfi"
le_cab <- function(f) {
  cab <- iconv(readLines(f, n = 7, warn = FALSE), "latin1", "UTF-8")
  if (!any(grepl("Resumido de Execu", cab))) return(NULL)
  la <- grep("Exerc", cab, value = TRUE, useBytes = TRUE); lb <- grep("Bimestre", cab, value = TRUE, useBytes = TRUE)
  if (!length(la) || !length(lb)) return(NULL)
  ano <- as.integer(sub("^[^0-9]*([0-9]{4}).*$", "\\1", la[1])); bim <- as.integer(sub("^[^0-9]*([0-9]).*Bimestre.*$", "\\1", lb[1]))
  if (!length(ano) || !length(bim) || is.na(bim)) return(NULL)
  data.table(arq = f, ano = ano, bim = bim)
}
# Há duas extrações do 6.º bimestre de 2024 e de 2025 (out. e dez. 2026); vale a mais recente
cat_s <- unique(rbindlist(lapply(rev(list.files(dir_s, pattern = "^arquivo_qtde_declaracoes_entes_.*\\.csv$", full.names = TRUE)), le_cab)), by = c("ano", "bim"))
le_s <- function(f) {
  s <- fread(f, skip = 7, sep = ";", encoding = "Latin-1", colClasses = "character", header = TRUE)
  setnames(s, c("ibge7", "ente", "uf_nome", "inst", "data_hom", "prazo"))
  s[, .(y = max(as.numeric(prazo == "Sim"))), by = ibge7]
}
anos <- c(2017, 2018, 2019, 2021, 2022, 2023, 2025)
stopifnot(all(anos %in% cat_s[bim == 6, ano]))
pan <- rbindlist(lapply(anos, function(a) merge(b, le_s(cat_s[ano == a & bim == 6, arq]), by = "ibge7")[, ano := a]))
print(dcast(pan[, .N, .(traj, ano)], traj ~ ano, value.var = "N"))
print(dcast(pan[, .(pct = round(100 * mean(y), 1)), .(traj, ano)], traj ~ ano, value.var = "pct"))

dm <- function(v, g1, g2, tol = 1e-10) { for (it in 1:500) { v0 <- v; v <- v - ave(v, g1); v <- v - ave(v, g2); if (max(abs(v - v0)) < tol) break }; v }
gr <- c("criou", "manteve", "perdeu"); ts <- setdiff(anos, 2019)
for (g in gr) for (a in ts) pan[, (paste0(g, "_", a)) := as.numeric(traj == g & ano == a)]
X <- as.vector(outer(gr, ts, paste, sep = "_"))
pan[, fe2 := paste(uf, ano)]
W <- pan[, lapply(.SD, dm, g1 = ibge7, g2 = fe2), .SDcols = c("y", X)]
m <- lm(as.formula(paste("y ~ 0 +", paste(X, collapse = " + "))), data = W)
G <- uniqueN(pan$uf); N <- nrow(pan); K <- length(X) + uniqueN(pan$ibge7) + uniqueN(pan$fe2)
V <- vcovCL(m, cluster = pan$uf, type = "HC0") * (G / (G - 1)) * ((N - 1) / (N - K))
bb <- coef(m); se <- sqrt(diag(V))
res <- data.table(term = X, est = 100 * bb, se = 100 * se, p = 2 * pt(-abs(bb / se), G - 1))
res[, c("traj", "ano") := tstrsplit(term, "_")]
print(res[, .(traj, ano, est = round(est, 1), se = round(se, 1), p = round(p, 3))])
# diferença média depois (2021-2025) contra antes (2017), para quem criou
cc <- setNames(rep(0, length(bb)), names(bb)); cc[paste0("criou_", c(2021, 2022, 2023, 2025))] <- 1 / 4
pos <- sum(cc * bb); pos_se <- sqrt(drop(t(cc) %*% V %*% cc)); pos_p <- 2 * pt(-abs(pos / pos_se), G - 1)
cat("criou, média 2021-2025 (inclui 2022):", round(100 * pos, 1), "se", round(100 * pos_se, 1), "p", round(pos_p, 3), "\n")
cd <- setNames(rep(0, length(bb)), names(bb)); cd["criou_2025"] <- 1; cd["manteve_2025"] <- -1
dif <- sum(cd * bb); dif_se <- sqrt(drop(t(cd) %*% V %*% cd)); dif_p <- 2 * pt(-abs(dif / dif_se), G - 1)
cat("criou - manteve, 2025:", round(100 * dif, 1), "se", round(100 * dif_se, 1), "p", round(dif_p, 3), "\n")
# mudança de 2017 a 2025 em cada grupo (contra o grupo que nunca teve carreira) e
# diferença dessa mudança entre quem criou e quem manteve
lc <- function(w) { cc <- setNames(rep(0, length(bb)), names(bb)); cc[names(w)] <- w
  e <- sum(cc * bb); s <- sqrt(drop(t(cc) %*% V %*% cc)); c(est = 100 * e, se = 100 * s, p = 2 * pt(-abs(e / s), G - 1)) }
mud <- list(criou = lc(c(criou_2025 = 1, criou_2017 = -1)), manteve = lc(c(manteve_2025 = 1, manteve_2017 = -1)),
            perdeu = lc(c(perdeu_2025 = 1, perdeu_2017 = -1)),
            dd = lc(c(criou_2025 = 1, criou_2017 = -1, manteve_2025 = -1, manteve_2017 = 1)))
for (n in names(mud)) cat("mudança 2017-2025", n, ":", round(mud[[n]], 3), "\n")
saveRDS(list(res = res, n = N, mun = uniqueN(pan$ibge7), tab = pan[, .N, traj], media = c(pos, pos_se, pos_p)), "resultados/carreira_painel.rds")

f1 <- function(x, k = 1) formatC(x, format = "f", digits = k, decimal.mark = ",", big.mark = ".")
L <- function(id, af, v, k = 1) list(id, "B", af, as.character(v), f1(v, k))
regs <- list(L("cp.n", "município-exercícios no painel da carreira", N, 0),
             L("cp.mun", "municípios no painel da carreira", uniqueN(pan$ibge7), 0),
             L("cp.criou_n", "municípios que criaram carreira entre 2019 e 2024", b[traj == "criou", .N], 0),
             L("cp.media", "criou carreira, média 2021-2025 (inclui 2022) contra 2019 (p.p.)", 100 * pos),
             L("cp.media_p", "p da média 2021-2025 (inclui 2022), criou", pos_p, 2),
             L("cp.mud_criou", "criou: 2025 menos 2017 (p.p.)", mud$criou["est"]),
             L("cp.mud_criou_p", "p, criou 2025 menos 2017", mud$criou["p"], 2),
             L("cp.mud_manteve", "manteve: 2025 menos 2017 (p.p.)", mud$manteve["est"]),
             L("cp.mud_manteve_p", "p, manteve 2025 menos 2017", mud$manteve["p"], 2),
             L("cp.dd", "criou menos manteve, mudança 2017-2025 (p.p.)", mud$dd["est"]),
             L("cp.dd_p", "p, criou menos manteve, mudança 2017-2025", mud$dd["p"], 2),
             L("cp.dif25", "criou menos manteve, 2025 (p.p.)", 100 * dif),
             L("cp.dif25_p", "p de criou menos manteve, 2025", dif_p, 2))
for (i in seq_len(nrow(res))) {
  regs[[length(regs) + 1]] <- L(paste0("cp.", res$term[i]), paste("trajetória", res$traj[i], "exercício", res$ano[i], "(p.p.)"), res$est[i])
  regs[[length(regs) + 1]] <- L(paste0("cp.", res$term[i], ".p"), paste("p,", res$traj[i], res$ano[i]), res$p[i], ifelse(res$p[i] < 0.1, 3, 2))
}
regs <- rbindlist(regs); setnames(regs, c("id", "secao", "afirmacao", "valor", "formatado"))
regs[, `:=`(unidade = "", codigo = "R/10_carreira_painel.R")]
reg <- fread("resultados/numeros_do_texto.csv", colClasses = "character")
reg[, codigo := gsub("\"\"", "\"", codigo, fixed = TRUE)]
reg <- reg[!startsWith(id, "cp.")]
fwrite(rbind(reg, regs[, names(reg), with = FALSE]), "resultados/numeros_do_texto.csv")
print(regs[, .(id, formatado)])

# --- Tabela 9 ------------------------------------------------------------
num <- function(x) sub("^-", "$-$", f1(x))
cel <- function(g, a) { if (a == 2019) return("ref.")
  r <- res[term == paste0(g, "_", a)]
  st <- if (r$p < 0.01) "$^{***}$" else if (r$p < 0.05) "$^{**}$" else if (r$p < 0.1) "$^{*}$" else ""
  paste0(num(r$est), st, " (", f1(r$se), ")") }
nomes <- c(criou = "Criou entre 2019 e 2024", manteve = "Tinha em 2019 e em 2024", perdeu = "Tinha em 2019, não em 2024")
lin <- c("\\begin{tabular}{@{}l@{\\hspace{4pt}}ccccccc@{}}", "\\hline",
         paste0("Trajetória da carreira (municípios) & ", paste(anos, collapse = " & "), " \\\\"), "\\hline")
for (g in names(nomes)) lin <- c(lin, paste0(nomes[g], " (", f1(b[traj == g, .N], 0), ") & ",
                                              paste(vapply(anos, function(a) cel(g, a), ""), collapse = " & "), " \\\\"))
lin <- c(lin, paste0("Nunca teve (", f1(b[traj == "nunca", .N], 0), ") & \\multicolumn{7}{c}{grupo de comparação} \\\\"),
         "\\hline", "\\end{tabular}")
writeLines(lin, "resultados/tab_carreira_painel.tex", useBytes = TRUE); cat(lin, sep = "\n")
