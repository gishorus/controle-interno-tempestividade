# Carreira contra itens formais, efeito mínimo detectável do consórcio e AUC (Apêndice B)
suppressPackageStartupMessages({library(data.table); library(sandwich); library(marginaleffects)})
src <- readLines("R/04_analise.R", encoding = "UTF-8")
src <- src[seq_len(grep("^# --- Tabela", src)[1] - 1)]
src <- sub("resultados/analise.txt", "resultados/log.txt", src, fixed = TRUE)
eval(parse(text = src, encoding = "UTF-8"))
res <- list()
for (y in c("r24", "r25")) {
  dd <- amostra(y)
  a <- ajusta(paste(y, "~ ic_formal + ic_prof + consorcio +", CT(y), "+ uf"), dd)
  h <- avg_slopes(a$mod, variables = c("ic_formal", "ic_prof"), vcov = a$V, df = a$gl, hypothesis = "b2 = b1")
  res[[paste0("sub_", y)]] <- c(est = 100 * h$estimate, se = 100 * h$std.error, p = h$p.value)
  a8 <- ajusta(paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf"), dd)
  s8 <- avg_slopes(a8$mod, variables = c(itens8), vcov = a8$V, df = a8$gl)
  # carreira contra a média dos quatro itens formais
  ord <- s8$term; w <- ifelse(ord == "ci_carreira", 1, ifelse(ord %in% d_formal, -1/4, 0))
  h2 <- avg_slopes(a8$mod, variables = itens8, vcov = a8$V, df = a8$gl, hypothesis = matrix(w, ncol = 1))
  res[[paste0("carr_formal_", y)]] <- c(est = 100 * h2$estimate, se = 100 * h2$std.error, p = h2$p.value)
  c1 <- ame(a, "consorcio")
  se <- 100 * c1$se; b <- 100 * c1$est
  res[[paste0("cons_", y)]] <- c(est = b, se = se, mde80 = (qt(0.975, a$gl) + qt(0.80, a$gl)) * se,
     ci90_lo = b - qt(0.95, a$gl) * se, ci90_hi = b + qt(0.95, a$gl) * se,
     tost3_p = max(pt((b - 3) / se, a$gl), 1 - pt((b + 3) / se, a$gl)))
}
# AUC por validação cruzada (10 partes, semente fixa), risco = atraso
auc <- function(p, yv) { r <- rank(p); n1 <- sum(yv); n0 <- length(yv) - n1; (sum(r[yv == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
set.seed(20261212)
for (y in c("r24", "r25")) {
  dd <- amostra(y)[!is.na(troca_prefeito)]; dd[, atraso := 1 - get(y)]
  dd[, fold := sample(rep(1:10, length.out = .N))]
  fs <- list(base = paste("atraso ~ consorcio + ci_existe +", CT(y), "+ uf"),
             mais = paste("atraso ~ consorcio + ci_existe + ci_carreira + troca_prefeito +", CT(y), "+ uf"))
  for (k in names(fs)) {
    p <- numeric(nrow(dd))
    for (f in 1:10) { mo <- glm(as.formula(fs[[k]]), binomial(), data = dd[fold != f]); p[dd$fold == f] <- predict(mo, dd[fold == f], type = "response") }
    top <- p >= quantile(p, 0.8)
    res[[paste0("auc_", k, "_", y)]] <- c(auc = auc(p, dd$atraso), atraso_top20 = 100 * mean(dd$atraso[top]), atraso_geral = 100 * mean(dd$atraso), n = nrow(dd))
  }
}
for (n in names(res)) cat(n, ":", paste(names(res[[n]]), round(res[[n]], 4), sep = "=", collapse = "  "), "\n")

# Acrescenta as linhas "par." aos números do texto
f1 <- function(x, k = 1) formatC(x, format = "f", digits = k, decimal.mark = ",")
regs <- rbindlist(list(
  list("par.carr_formal_25", "B", "carreira menos média dos itens formais, 2025 (p.p.)", res$carr_formal_r25["est"], f1(res$carr_formal_r25["est"])),
  list("par.carr_formal_24", "B", "carreira menos média dos itens formais, 2024 (p.p.)", res$carr_formal_r24["est"], f1(res$carr_formal_r24["est"])),
  list("par.carr_formal_24p", "B", "p da diferença carreira x formais, 2024", res$carr_formal_r24["p"], f1(res$carr_formal_r24["p"], 2)),
  list("par.sub_25", "B", "subíndice profissional menos formal, 2025 (p.p.)", res$sub_r25["est"], f1(res$sub_r25["est"])),
  list("par.sub_25p", "B", "p da diferença entre subíndices, 2025", res$sub_r25["p"], f1(res$sub_r25["p"], 2)),
  list("par.mde_24", "B", "efeito mínimo detectável do consórcio, 2024 (80%, 5%)", res$cons_r24["mde80"], f1(res$cons_r24["mde80"])),
  list("par.mde_25", "B", "efeito mínimo detectável do consórcio, 2025 (80%, 5%)", res$cons_r25["mde80"], f1(res$cons_r25["mde80"])),
  list("par.tost_24", "B", "p do TOST do consórcio contra ±3 p.p., 2024", res$cons_r24["tost3_p"], f1(res$cons_r24["tost3_p"], 2)),
  list("par.tost_25", "B", "p do TOST do consórcio contra ±3 p.p., 2025", res$cons_r25["tost3_p"], f1(res$cons_r25["tost3_p"], 2)),
  list("par.auc_b24", "B", "AUC do modelo de risco base, 2024", res$auc_base_r24["auc"], f1(res$auc_base_r24["auc"], 3)),
  list("par.auc_m24", "B", "AUC com carreira e troca, 2024", res$auc_mais_r24["auc"], f1(res$auc_mais_r24["auc"], 3)),
  list("par.auc_b25", "B", "AUC do modelo de risco base, 2025", res$auc_base_r25["auc"], f1(res$auc_base_r25["auc"], 3)),
  list("par.auc_m25", "B", "AUC com carreira e troca, 2025", res$auc_mais_r25["auc"], f1(res$auc_mais_r25["auc"], 3)),
  list("par.top20_b25", "B", "% em atraso entre os 20% de maior risco previsto, modelo base, 2025", res$auc_base_r25["atraso_top20"], f1(res$auc_base_r25["atraso_top20"])),
  list("par.top20_m25", "B", "% em atraso entre os 20% de maior risco previsto, com carreira e troca, 2025", res$auc_mais_r25["atraso_top20"], f1(res$auc_mais_r25["atraso_top20"])),
  list("par.atraso_25", "B", "% em atraso em 2025 na amostra com dado eleitoral", res$auc_base_r25["atraso_geral"], f1(res$auc_base_r25["atraso_geral"]))
))
setnames(regs, c("id", "secao", "afirmacao", "valor", "formatado"))
regs[, `:=`(unidade = "", codigo = "R/07_testes_complementares.R")]
reg <- fread("resultados/numeros_do_texto.csv", colClasses = "character")
reg[, codigo := gsub("\"\"", "\"", codigo, fixed = TRUE)]
reg <- reg[!startsWith(id, "par.")]
regs[, valor := as.character(valor)]
fwrite(rbind(reg, regs[, names(reg), with = FALSE]), "resultados/numeros_do_texto.csv")
print(regs[, .(id, formatado)])
