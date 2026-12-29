# Verificações de robustez
# Entrada: dados/base_municipios.csv
# Saída  : resultados/robustez.txt

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
src <- readLines("R/04_analise.R", encoding = "UTF-8")
fim <- grep("^# --- Tabela", src)[1] - 1
src <- sub('resultados/analise.txt', 'resultados/robustez.txt', src[1:fim], fixed = TRUE)
eval(parse(text = src, encoding = "UTF-8"))
f_it8 <- function(y) paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf")
out("Verificações de robustez")

# --- Fluxo de exclusões ------------------------------------------------------
m0 <- fread("dados/base_municipios.csv", colClasses = list(character = "ibge7"))
sem_munic <- is.na(m0$ici)
sem_fin <- !sem_munic & !(ok(log(m0$rec_pc)))
sem_ctrl <- !sem_munic & !sem_fin & !(ok(m0$autonomia_fiscal) & ok(m0$dep_transf_vol))
out("\n1. Exclusões: total ", nrow(m0), "; sem bloco de controle interno na MUNIC ", sum(sem_munic),
    "; com MUNIC mas sem receita de 2025 no Finbra ", sum(sem_fin),
    " (DF entre eles: ", m0[sem_fin, any(uf == "DF")], "); receita declarada sem autonomia calculável ",
    sum(sem_ctrl), "; restam ", nrow(m0) - sum(sem_munic | sem_fin | sem_ctrl))
for (g in list(list("sem MUNIC", sem_munic), list("sem Finbra 2025", sem_fin),
               list("sem controle", sem_ctrl), list("analisados", !(sem_munic | sem_fin | sem_ctrl))))
  out(sprintf("  %-16s N = %4d; no prazo 2024 = %5.1f%%; 2025 = %5.1f%%", g[[1]], sum(g[[2]]),
              100 * mean(m0$r24[g[[2]]]), 100 * mean(m0$r25[g[[2]]])))
# Robustez à seleção: modelos sem controles fiscais, que mantêm os municípios sem Finbra
mm <- m0[!is.na(ici)]; mm[, `:=`(lpop = log(pop), uf = factor(uf))]
mm[, analisado := as.integer(ibge7 %in% d$ibge7)]
for (y in c("r24", "r25")) for (base in c("analisados", "todos com MUNIC")) {
  dd <- if (base == "analisados") mm[analisado == 1] else mm
  dd <- dd[!is.na(get(y))]
  a <- ajusta(paste(y, "~ consorcio + ici + lpop + uf"), dd)
  e <- ame(a, c("consorcio", "ici")); e <- e[match(c("consorcio", "ici"), term)]
  b <- ajusta(paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+ lpop + uf"), dd)
  e2 <- ame(b, c("ci_lei", "ci_carreira")); e2 <- e2[match(c("ci_lei", "ci_carreira"), term)]
  out(sprintf("  %s %-16s N = %d: consórcio %.1f (p=%.3f); ICI %.1f (p=%.3f); lei %.1f (p=%.3f); carreira %.1f (p=%.3f)",
              y, base, nobs(a$mod), 100 * e$est[1], e$p[1], 100 * e$est[2], e$p[2],
              100 * e2$est[1], e2$p[1], 100 * e2$est[2], e2$p[2]))
}

# --- Modelo empilhado: o efeito muda entre 2024 e 2025? -----------------------
base_emp <- amostra("r24")
long <- rbind(
  base_emp[, c(.(ibge7 = ibge7, uf = uf, ano = "2024", y = r24, lrec = lrec_24, aut = aut_24, dtv = dtv_24,
                 lpop = lpop, consorcio = consorcio, ici = ici), .SD), .SDcols = itens8],
  base_emp[, c(.(ibge7 = ibge7, uf = uf, ano = "2025", y = r25, lrec = lrec_25, aut = aut_25, dtv = dtv_25,
                 lpop = lpop, consorcio = consorcio, ici = ici), .SD), .SDcols = itens8])
long[, ano := factor(ano)]
rhs8 <- paste(c(itens8, "consorcio", "lpop", "lrec", "aut", "dtv"), collapse = " + ")
f_emp <- paste("y ~ ano * (", rhs8, "+ uf )")
out("\n2. Modelo empilhado (", nrow(long), " município-anos; ", uniqueN(long$ibge7),
    " municípios), todas as variáveis interagidas com o ano; erro agrupado por UF")
# Logit: diferença de efeitos marginais médios entre os anos
lg <- glm(as.formula(f_emp), family = binomial("logit"), data = long)
Vl <- vcovCL(lg, cluster = ~uf, type = "HC1"); gl <- uniqueN(long$uf) - 1
for (v in c("ci_lei", "ci_carreira", "ci_resp_efetivo", "consorcio")) {
  s <- avg_slopes(lg, variables = v, by = "ano", vcov = Vl, df = gl)
  h <- avg_slopes(lg, variables = v, by = "ano", vcov = Vl, df = gl, hypothesis = "b2 = b1")
  out(sprintf("  Logit %-16s 2024 = %.1f; 2025 = %.1f; diferença = %.1f p.p. (EP %.1f; p = %.3f)",
              v, 100 * s$estimate[1], 100 * s$estimate[2], 100 * h$estimate, 100 * h$std.error, h$p.value))
}
# MPL: coeficiente da interação e p de wild cluster bootstrap
lp_f <- paste("y ~ ano * (", rhs8, "+ uf )")
for (v in c("ci_lei", "ci_carreira")) {
  termo <- paste0("ano2025:", v)
  r <- wcb(lp_f, long, termo)
  lm1 <- lm(as.formula(lp_f), data = long)
  se <- sqrt(vcovCL(lm1, cluster = ~uf, type = "HC1")[termo, termo])
  out(sprintf("  MPL  %-16s interação ano 2025 × item = %.1f p.p. (EP agrupado %.1f; p WCB = %.3f)",
              v, 100 * r["coef"], 100 * se, r["p_wcb"]))
}
# Teste conjunto: algum dos oito itens muda entre os anos?
ji <- paste0("ano2025:", itens8)
bj <- coef(lg)[ji]; Vj <- Vl[ji, ji]
W <- drop(t(bj) %*% solve(Vj) %*% bj)
out(sprintf("  Wald conjunto (logit), oito interações item × ano: chi2(8) = %.2f, p = %.3f; F(8, 25) = %.2f, p = %.3f",
            W, pchisq(W, 8, lower.tail = FALSE), W / 8, pf(W / 8, 8, 25, lower.tail = FALSE)))

# --- Wald conjunto dos oito itens e Holm --------------------------------------
out("\n3. Teste conjunto dos oito itens e correção de Holm (logit, erro agrupado por UF)")
for (y in c("r24", "r25")) {
  a <- ajusta(f_it8(y), amostra(y))
  b <- coef(a$mod)[itens8]; W <- drop(t(b) %*% solve(a$V[itens8, itens8]) %*% b)
  m_r <- glm(as.formula(paste(y, "~ consorcio +", CT(y), "+ uf")), family = binomial, data = amostra(y))
  LR <- m_r$deviance - a$mod$deviance
  e <- ame(a, itens8); e[, holm := p.adjust(p, "holm")]; e[, bonf := p.adjust(p, "bonferroni")]
  out(sprintf("  %s: Wald chi2(8) = %.1f, p = %.2g; F(8, 25) = %.2f, p = %.2g; razão de verossimilhança chi2(8) = %.1f, p = %.2g",
              y, W, pchisq(W, 8, lower.tail = FALSE), W / 8, pf(W / 8, 8, 25, lower.tail = FALSE),
              LR, pchisq(LR, 8, lower.tail = FALSE)))
  tab_out(e[, .(term, ame = round(100 * est, 2), p = round(p, 4), p_holm = round(holm, 4), p_bonf = round(bonf, 4))])
}
e16 <- rbindlist(lapply(c("r24", "r25"), function(y) ame(ajusta(f_it8(y), amostra(y)), itens8)[, ano := y]))
e16[, holm16 := p.adjust(p, "holm")]
out("  Holm sobre os 16 testes (8 itens × 2 anos):")
tab_out(e16[order(p)][1:4, .(ano, term, p = round(p, 4), p_holm16 = round(holm16, 4))])

# --- Erro clássico, HC3 e agrupado --------------------------------------------
out("\n4. Erros-padrão: clássico, HC1, HC3 e agrupado por UF")
for (cs in list(c("r24", "ci_lei"), c("r25", "ci_carreira"), c("r24", "ci_carreira"), c("r25", "ci_lei"))) {
  y <- cs[1]; v <- cs[2]; dy <- amostra(y)
  l <- lm(as.formula(f_it8(y)), data = dy); b <- coef(l)[v]
  ses <- c(classico = sqrt(vcov(l)[v, v]), HC1 = sqrt(vcovHC(l, type = "HC1")[v, v]),
           HC3 = sqrt(vcovHC(l, type = "HC3")[v, v]), cluster = sqrt(vcovCL(l, cluster = ~uf, type = "HC1")[v, v]))
  out(sprintf("  MPL   %s %-12s coef %.2f | EP %s | t %s", y, v, 100 * b,
              paste(sprintf("%s %.2f", names(ses), 100 * ses), collapse = ", "),
              paste(sprintf("%.2f", b / ses), collapse = " / ")))
  g <- glm(as.formula(f_it8(y)), family = binomial, data = dy)
  for (tp in c("HC3", "cluster")) {
    V <- if (tp == "HC3") vcovHC(g, type = "HC3") else vcovCL(g, cluster = ~uf, type = "HC1")
    s <- avg_slopes(g, variables = v, vcov = V, df = if (tp == "cluster") uniqueN(dy$uf) - 1 else Inf)
    out(sprintf("  Logit %s %-12s AME %.2f, EP %s = %.2f, p = %.3f", y, v, 100 * s$estimate, tp, 100 * s$std.error, s$p.value))
  }
}
# Correlação intraclasse dos resíduos e do item dentro da UF (explica EP agrupado < clássico)
l <- lm(as.formula(f_it8("r24")), data = amostra("r24"))
dy <- amostra("r24"); dy[, u := resid(l)]
xr <- resid(lm(as.formula(sub("ci_lei \\+ ", "", sub("^r24", "ci_lei", f_it8("r24")))), data = dy))
dy[, xr := xr]; sc <- dy[, .(s = sum(xr * u), s2 = sum((xr * u)^2)), by = uf]
out(sprintf("  r24 ci_lei: soma dos quadrados dos escores por UF / soma dos escores individuais ao quadrado = %.2f (< 1 indica correlação intra-UF negativa dos escores)",
            sum(sc$s^2) / sum(sc$s2)))

# --- Winsorização ------------------------------------------------------------
out("\n5. Sensibilidade à winsorização (logit completo; Tabelas 5 e 6)")
wl <- function(x, a = 0.01) { q <- quantile(x, a, na.rm = TRUE); pmax(x, q) }
for (regra in c("inferior", "nenhuma")) {
  mw <- fread("dados/base_municipios.csv", colClasses = list(character = "ibge7"))
  mw <- mw[ibge7 %in% d$ibge7]
  for (v in c("rec_pc", "autonomia_fiscal", "dep_transf_vol", "rec_pc_24", "autonomia_fiscal_24", "dep_transf_vol_24"))
    if (regra == "inferior") set(mw, j = v, value = wl(mw[[v]]))
  mw[, `:=`(lpop = log(pop), uf = factor(uf), lrec_25 = log(rec_pc), aut_25 = autonomia_fiscal, dtv_25 = dep_transf_vol,
            lrec_24 = log(rec_pc_24), aut_24 = autonomia_fiscal_24, dtv_24 = dep_transf_vol_24)]
  for (y in c("r24", "r25")) {
    dy <- if (y == "r24") mw[ok(lrec_24) & ok(aut_24) & ok(dtv_24)] else mw[ok(lrec_25) & ok(aut_25) & ok(dtv_25)]
    a <- ajusta(paste(y, "~ consorcio + ici +", CT(y), "+ uf"), dy); e <- ame(a, c("consorcio", "ici")); e <- e[match(c("consorcio", "ici"), term)]
    b <- ajusta(f_it8(y), dy); e2 <- ame(b, c("ci_lei", "ci_carreira")); e2 <- e2[match(c("ci_lei", "ci_carreira"), term)]
    out(sprintf("  %-9s %s N = %d: consórcio %.1f (p=%.3f); ICI %.2f (p=%.3f); lei %.1f (p=%.3f); carreira %.1f (p=%.3f)",
                regra, y, nobs(a$mod), 100 * e$est[1], e$p[1], 100 * e$est[2], e$p[2],
                100 * e2$est[1], e2$p[1], 100 * e2$est[2], e2$p[2]))
  }
}
out("  Municípios alterados pela winsorização (por cauda, rec_pc 2025): ",
    sum(m0$rec_pc[!is.na(m0$rec_pc)] < quantile(m0$rec_pc, .01, na.rm = TRUE)), " abaixo; ",
    sum(m0$rec_pc[!is.na(m0$rec_pc)] > quantile(m0$rec_pc, .99, na.rm = TRUE)), " acima")

# --- VIF completo e MPL em [0, 1] ---------------------------------------------
out("\n6. Diagnósticos do modelo completo")
for (y in c("r24", "r25")) {
  dy <- amostra(y)
  vf <- car::vif(lm(as.formula(f_it8(y)), data = dy))
  gv <- if (is.matrix(vf)) vf[, "GVIF^(1/(2*Df))"]^2 else vf
  out("  ", y, " VIF (com UF como GVIF ajustado): ", paste(sprintf("%s=%.2f", names(gv), gv), collapse = "; "))
  p <- fitted(lm(as.formula(f_it8(y)), data = dy))
  out(sprintf("  %s MPL: %.1f%% das previsões em [0, 1] (%d abaixo de 0, %d acima de 1)",
              y, 100 * mean(p >= 0 & p <= 1), sum(p < 0), sum(p > 1)))
}
out("\nMedianas e intervalo interquartil (base analisada):")
for (v in c("pop", "rec_pc", "autonomia_fiscal", "dep_transf_vol", "n_cons"))
  out(sprintf("  %-18s média %.2f; mediana %.2f; Q1 %.2f; Q3 %.2f", v, mean(d[[v]]), median(d[[v]]),
              quantile(d[[v]], .25), quantile(d[[v]], .75)))

# --- Troca de prefeito: diferença entre 2024 e 2025 --------------
# Interação troca x ano
if ("troca_prefeito" %in% names(d)) {
  bt <- amostra("r24")[!is.na(troca_prefeito)]
  lt <- rbind(
    bt[, .(ibge7, uf, ano = "2024", y = r24, troca = troca_prefeito, ici, consorcio,
           lpop, lrec = lrec_24, aut = aut_24, dtv = dtv_24)],
    bt[, .(ibge7, uf, ano = "2025", y = r25, troca = troca_prefeito, ici, consorcio,
           lpop, lrec = lrec_25, aut = aut_25, dtv = dtv_25)])
  lt <- lt[!is.na(y)]
  lt[, ano := factor(ano)]
  f_tr <- "y ~ ano * (troca + ici + consorcio + lpop + lrec + aut + dtv + uf)"
  out("\n7. Troca de prefeito no modelo empilhado (", nrow(lt), " município-anos; ",
      uniqueN(lt$ibge7), " municípios)")
  lg_tr <- glm(as.formula(f_tr), family = binomial("logit"), data = lt)
  V_tr <- vcovCL(lg_tr, cluster = ~uf, type = "HC1"); gl_tr <- uniqueN(lt$uf) - 1
  s_tr <- avg_slopes(lg_tr, variables = "troca", by = "ano", vcov = V_tr, df = gl_tr)
  h_tr <- avg_slopes(lg_tr, variables = "troca", by = "ano", vcov = V_tr, df = gl_tr, hypothesis = "b2 = b1")
  out(sprintf("  Logit troca: 2024 = %.1f (p = %.3f); 2025 = %.1f (p = %.3f)",
              100 * s_tr$estimate[1], s_tr$p.value[1], 100 * s_tr$estimate[2], s_tr$p.value[2]))
  out(sprintf("  Diferença (2025 - 2024) = %.1f p.p. (EP %.1f; IC95%% [%.1f; %.1f]; p = %.3f)",
              100 * h_tr$estimate, 100 * h_tr$std.error,
              100 * h_tr$conf.low, 100 * h_tr$conf.high, h_tr$p.value))
  r_tr <- wcb(f_tr, lt, "ano2025:troca")
  lm_tr <- lm(as.formula(f_tr), data = lt)
  se_tr <- sqrt(vcovCL(lm_tr, cluster = ~uf, type = "HC1")["ano2025:troca", "ano2025:troca"])
  out(sprintf("  MPL ano2025:troca = %.1f p.p. (EP agrupado %.1f; p WCB = %.3f)",
              100 * r_tr["coef"], 100 * se_tr, r_tr["p_wcb"]))
}

close(sink_file)
