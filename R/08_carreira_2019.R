# Carreira na MUNIC 2019 (MGOV17) e pontualidade do RREO de 2024 e 2025 (Apêndice B)
suppressPackageStartupMessages({library(data.table); library(sandwich); library(marginaleffects); library(readxl)})
src <- readLines("R/04_analise.R", encoding = "UTF-8")
src <- src[seq_len(grep("^# --- Tabela", src)[1] - 1)]
src <- sub("resultados/analise.txt", "resultados/log.txt", src, fixed = TRUE)
eval(parse(text = src, encoding = "UTF-8"))
f19 <- "dados/brutos/Base_MUNIC_2019_20210817.xlsx"
if (!file.exists(f19)) { message("MUNIC 2019 ausente em dados/brutos."); quit(save = "no") }
sh <- grep("Governan", excel_sheets(f19), value = TRUE)[1]
g19 <- as.data.table(read_excel(f19, sheet = sh))
g19 <- g19[, .(ibge6 = substr(as.character(CodMun), 1, 6), m17 = MGOV17)]
cat("MGOV17 2019:\n"); print(g19[, .N, m17])
g19 <- g19[m17 %in% c("Sim", "Não")][, carr19 := as.numeric(m17 == "Sim")]
d[, ibge6c := substr(as.character(ibge7), 1, 6)]
d <- merge(d, g19[, .(ibge6c = ibge6, carr19)], by = "ibge6c", all.x = TRUE)
res <- list()
tb <- d[!is.na(carr19), .N, .(carr19, carr24 = ci_carreira)]
print(tb)
res$n19 <- d[!is.na(carr19), .N]
res$pct19 <- 100 * d[!is.na(carr19), mean(carr19)]
res$persist <- 100 * d[carr19 == 1, mean(ci_carreira)]
res$novas <- 100 * d[carr19 == 0, mean(ci_carreira)]
for (y in c("r24", "r25")) {
  dd <- amostra(y)[!is.na(carr19)]
  oth <- setdiff(itens8, "ci_carreira")
  a1 <- ajusta(paste(y, "~ carr19 +", paste(c(oth, "consorcio"), collapse = " + "), "+", CT(y), "+ uf"), dd)
  e1 <- ame(a1, "carr19")
  # trajetória: só em 2019 / só em 2024 / nas duas (referência: nenhuma)
  dd[, traj := factor(fifelse(carr19 == 1 & ci_carreira == 1, "ambas", fifelse(carr19 == 1, "so2019", fifelse(ci_carreira == 1, "so2024", "nenhuma"))), levels = c("nenhuma", "so2019", "so2024", "ambas"))]
  a2 <- ajusta(paste(y, "~ traj +", paste(c(oth, "consorcio"), collapse = " + "), "+", CT(y), "+ uf"), dd)
  s2 <- avg_slopes(a2$mod, variables = "traj", vcov = a2$V, df = a2$gl)
  res[[paste0("c19_", y)]] <- c(est = 100 * e1$est, se = 100 * e1$se, p = e1$p, n = nrow(dd))
  for (i in seq_len(nrow(s2))) res[[paste0("traj_", y, "_", gsub("[^a-z0-9]", "", s2$contrast[i]))]] <- c(est = 100 * s2$estimate[i], se = 100 * s2$std.error[i], p = s2$p.value[i])
}
for (n in names(res)) cat(n, ":", paste(names(res[[n]]), round(res[[n]], 4), sep = "=", collapse = "  "), "\n")
saveRDS(res, "resultados/carreira_2019.rds")

f1 <- function(x, k = 1) formatC(x, format = "f", digits = k, decimal.mark = ",", big.mark = ".")
L <- function(id, af, v, k = 1) list(id, "B", af, as.character(v), f1(v, k))
regs <- rbindlist(list(
  L("c19.n", "municípios da base com resposta ao quesito 17 da MUNIC 2019", res$n19, 0),
  L("c19.pct", "% com carreira específica em 2019", res$pct19),
  L("c19.persist", "% dos que tinham carreira em 2019 e a mantinham em 2024", res$persist),
  L("c19.novas", "% dos sem carreira em 2019 que a tinham em 2024", res$novas),
  L("c19.r25", "carreira de 2019, RREO 2025 (p.p.)", res$c19_r25["est"]),
  L("c19.r25p", "p da carreira de 2019, RREO 2025", res$c19_r25["p"], 2),
  L("c19.r24", "carreira de 2019, RREO 2024 (p.p.)", res$c19_r24["est"]),
  L("c19.r24p", "p da carreira de 2019, RREO 2024", res$c19_r24["p"], 2),
  L("c19.ambas25", "carreira em 2019 e 2024 contra nenhuma, RREO 2025 (p.p.)", res$traj_r25_ambasnenhuma["est"]),
  L("c19.so24_25", "carreira só em 2024 contra nenhuma, RREO 2025 (p.p.)", res$traj_r25_so2024nenhuma["est"]),
  L("c19.so24_25p", "p da carreira só em 2024, RREO 2025", res$traj_r25_so2024nenhuma["p"], 3),
  L("c19.so19_25", "carreira só em 2019 contra nenhuma, RREO 2025 (p.p.)", res$traj_r25_so2019nenhuma["est"]),
  L("c19.so19_25p", "p da carreira só em 2019, RREO 2025", res$traj_r25_so2019nenhuma["p"], 2)
))
setnames(regs, c("id", "secao", "afirmacao", "valor", "formatado"))
regs[, `:=`(unidade = "", codigo = "R/08_carreira_2019.R")]
reg <- fread("resultados/numeros_do_texto.csv", colClasses = "character")
reg[, codigo := gsub("\"\"", "\"", codigo, fixed = TRUE)]
reg <- reg[!startsWith(id, "c19.")]
fwrite(rbind(reg, regs[, names(reg), with = FALSE]), "resultados/numeros_do_texto.csv")
print(regs[, .(id, formatado)])
