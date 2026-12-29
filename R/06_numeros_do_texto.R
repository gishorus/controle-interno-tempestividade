# Números citados no texto, cada um com a expressão que o calcula
# Entrada: dados/base_municipios.csv, dados/fontes/ e dados/brutos/
# Saída  : resultados/numeros_do_texto.csv

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
src <- readLines("R/04_analise.R", encoding = "UTF-8")
fim <- grep("^# --- Tabela", src)[1] - 1
src <- sub('resultados/analise.txt', 'resultados/log.txt', src[1:fim], fixed = TRUE)
eval(parse(text = src, encoding = "UTF-8"))

reg <- list()
# A(): grava o valor e a expressão que o calcula
A <- function(id, secao, afirmacao, expr, dig = 1, unid = "") {
  codigo <- paste(deparse(substitute(expr)), collapse = " ")
  valor <- eval.parent(substitute(expr))
  reg[[length(reg) + 1]] <<- data.table(
    id = id, secao = secao, afirmacao = afirmacao,
    valor = round(as.numeric(valor), dig), unidade = unid,
    formatado = formatC(as.numeric(valor), format = "f", digits = dig,
                        decimal.mark = ",", big.mark = "."),
    codigo = codigo)
  invisible(valor)
}
pp  <- function(x) 100 * x                      # proporção para pontos percentuais
m0  <- fread("dados/base_municipios.csv", colClasses = list(character = "ibge7"))
d24 <- amostra("r24")

# --- Universo, exclusões e base final ---------------------------------------
A("univ.total", "3.1", "universo de municípios brasileiros", nrow(m0), 0)
A("univ.sem_munic", "3.3", "sem o bloco de controle interno na MUNIC 2024",
  sum(is.na(m0$ici)), 0)
A("univ.sem_finbra", "3.3", "com MUNIC mas sem receita de 2025 no Finbra",
  sum(!is.na(m0$ici) & !ok(log(m0$rec_pc))), 0)
A("univ.sem_autonomia", "3.3", "receita declarada sem autonomia fiscal calculável",
  sum(!is.na(m0$ici) & ok(log(m0$rec_pc)) & !(ok(m0$autonomia_fiscal) & ok(m0$dep_transf_vol))), 0)
A("base.n", "3.3", "base final", nrow(d), 0)
A("base.pct_universo", "3.3", "base final como proporção do universo", pp(nrow(d) / nrow(m0)))
A("base.n24", "3.3", "municípios no modelo de 2024", nrow(d24), 0)
A("base.n24_perdidos", "3.3", "saem do modelo de 2024 por falta de receita de 2024",
  nrow(d) - nrow(d24), 0)
A("base.n_empilhado", "3.3", "município-anos no modelo empilhado", 2 * nrow(d24), 0)
A("base.n24_rec", "3.3", "da base com receita corrente declarada em 2024",
  sum(ok(d$lrec_24)), 0)
A("base.n24_sem_rec", "3.3", "da base sem receita corrente declarada em 2024",
  sum(!ok(d$lrec_24)), 0)
A("base.n24_sem_aut", "3.3", "com receita de 2024 mas sem autonomia fiscal calculável",
  sum(ok(d$lrec_24) & !(ok(d$aut_24) & ok(d$dtv_24))), 0)

# --- Tempestividade: descritivas --------------------------------------------
A("tempo.prazo24", "1, 4.1", "homologaram o RREO de 2024 no prazo", pp(mean(d$r24)))
A("tempo.prazo25", "1, 4.1", "homologaram o RREO de 2025 no prazo", pp(mean(d$r25)))
A("tempo.atraso_2anos", "4.1", "atrasaram nos dois exercícios", pp(mean(d$r24 == 0 & d$r25 == 0)))
A("tempo.prazo_2anos", "4.1", "no prazo nas duas vezes", pp(mean(d$r24 == 1 & d$r25 == 1)))
A("tempo.grandes24", "4.1", "no prazo em 2024 entre os de mais de 500 mil habitantes",
  pp(mean(d[pop > 5e5, r24])))
A("tempo.pequenos24", "4.1", "no prazo em 2024 entre os de até cinco mil habitantes",
  pp(mean(d[pop <= 5e3, r24])))

# --- Índice de controle interno e itens --------------------------------------
A("sub.n_formal", "3.2", "itens do subíndice formal", length(d_formal), 0)
A("sub.n_prof", "3.2", "itens do subíndice profissional", length(d_prof), 0)
A("ici.media", "4.1", "média do índice de controle interno", mean(d$ici), 2)
A("ici.dp", "4.1", "desvio-padrão do índice", sd(d$ici), 2)
A("item.lei", "4.1, 6", "instituíram o controle interno por lei", pp(mean(d$ci_lei)))
A("item.hierarquia", "4.1", "posicionam o controle como secretaria exclusiva ou ligada ao prefeito",
  pp(mean(d$ci_autonomia)))
A("item.pessoal", "5", "têm pessoal próprio no controle interno", pp(mean(d$ci_pessoal)))
A("item.efetivo", "4.1", "responsável com vínculo efetivo", pp(mean(d$ci_resp_efetivo)))
A("item.concursado_area", "3.2, 4.1, 5", "responsável concursado para a área",
  pp(mean(d$ci_resp_concursado_area)))
A("item.carreira", "4.1", "existe carreira específica de auditor ou controlador",
  pp(mean(d$ci_carreira)))
A("item.formais_min", "5", "menor difusão entre os três itens formais mais declarados",
  pp(min(c(mean(d$ci_lei), mean(d$ci_autonomia), mean(d$ci_pessoal)))), 0)
A("item.formais_max", "5", "maior difusão entre os três itens formais mais declarados",
  pp(max(c(mean(d$ci_lei), mean(d$ci_autonomia), mean(d$ci_pessoal)))), 0)

# --- Consórcios: descritivas -------------------------------------------------
A("cons.pct", "4.1", "municípios em pelo menos um consórcio ativo", pp(mean(d$consorcio)))
A("cons.prazo24_sim", "4.1", "no prazo em 2024 entre consorciados", pp(mean(d[consorcio == 1, r24])))
A("cons.prazo24_nao", "4.1", "no prazo em 2024 entre não consorciados", pp(mean(d[consorcio == 0, r24])))
A("cons.prazo25_sim", "4.1", "no prazo em 2025 entre consorciados", pp(mean(d[consorcio == 1, r25])))
A("cons.prazo25_nao", "4.1", "no prazo em 2025 entre não consorciados", pp(mean(d[consorcio == 0, r25])))
A("cons.ici_sim", "4.1", "índice médio entre consorciados", mean(d[consorcio == 1, ici]), 2)
A("cons.ici_nao", "4.1", "índice médio entre não consorciados", mean(d[consorcio == 0, ici]), 2)
A("cons.aut_sim", "4.1", "autonomia fiscal média entre consorciados",
  pp(mean(d[consorcio == 1, autonomia_fiscal])))
A("cons.aut_nao", "4.1", "autonomia fiscal média entre não consorciados",
  pp(mean(d[consorcio == 0, autonomia_fiscal])))
A("cons.n_consorciados", "4.3", "municípios consorciados na base", sum(d$consorcio), 0)
A("cons.n_nao", "4.3", "municípios não consorciados na base", sum(d$consorcio == 0), 0)
A("cons.gestao", "4.3", "consorciados com ao menos um consórcio de apoio à gestão",
  sum(d$cons_gestao == 1), 0)
A("cons.so_finalistico", "4.3", "consorciados apenas em consórcios finalísticos",
  sum(d$consorcio == 1 & d$cons_gestao == 0), 0)

# --- Identificação dentro dos estados ----------------------------------------
uf_mistas <- d[, .(v = uniqueN(consorcio)), by = uf][v == 2, uf]
A("id.ufs_mistas", "4.3", "unidades da federação com consorciados e não consorciados",
  length(uf_mistas), 0)
A("id.mun_ufs_mistas", "4.3", "municípios nessas unidades da federação",
  nrow(d[as.character(uf) %chin% as.character(uf_mistas)]), 0)
A("id.nao_cons_mistas", "4.3", "não consorciados nessas unidades da federação",
  nrow(d[as.character(uf) %chin% as.character(uf_mistas) & consorcio == 0]), 0)
A("id.nao_cons_nn", "4.3", "deles no Norte e no Nordeste",
  pp(mean(grepl("Norte|Nordeste", d[as.character(uf) %chin% as.character(uf_mistas) & consorcio == 0, regiao]))), 0)

# --- Municípios sem nenhum item ----------------------------------------------
z <- d[ici == 0]
A("zero.n", "4.2", "municípios com índice igual a zero", nrow(z), 0)
A("zero.sem_ci", "4.2", "deles sem nenhuma estrutura de controle declarada", sum(z$ci_existe == 0), 0)
A("zero.prazo24", "4.2", "no prazo em 2024 nesse grupo", pp(mean(z$r24)))
A("zero.prazo25", "4.2", "no prazo em 2025 nesse grupo", pp(mean(z$r25)))
A("zero.pb", "4.2", "desses municípios estão na Paraíba", sum(z$uf == "PB"), 0)
A("zero.pb_taxa25", "4.2", "no prazo em 2025 entre os municípios da Paraíba",
  pp(mean(d[uf == "PB", r25])))
A("zero.esperado24", "4.2", "taxa esperada do grupo em 2024 pela média do próprio estado",
  pp(mean(d[, mean(r24), by = uf][match(z$uf, uf), V1])))
A("zero.esperado25", "4.2", "taxa esperada do grupo em 2025 pela média do próprio estado",
  pp(mean(d[, mean(r25), by = uf][match(z$uf, uf), V1])))


# --- Modelos: índice somado e consórcio --------------------------------------
f_ici <- function(y) paste(y, "~ ici + consorcio +", CT(y), "+ uf")
a24 <- ajusta(f_ici("r24"), d24); a25 <- ajusta(f_ici("r25"), d)
e24 <- ame(a24, c("ici", "consorcio")); e25 <- ame(a25, c("ici", "consorcio"))
g <- function(e, v, col) e[term == v][[col]]
A("ici.ame24", "4.2", "efeito marginal do índice por item em 2024", pp(g(e24, "ici", "est")))
A("ici.p24", "4.2", "p-valor do índice em 2024", g(e24, "ici", "p"), 2)
A("ici.ame25", "4.2", "efeito marginal do índice por item em 2025", pp(g(e25, "ici", "est")))
A("ici.p25", "4.2", "p-valor do índice em 2025", g(e25, "ici", "p"), 2)
A("ici.sete_itens25", "4.2", "diferença entre zero e sete itens em 2025",
  7 * pp(g(e25, "ici", "est")), 0)
A("ici.wcb25", "4.2", "p-valor do índice em 2025 por wild cluster bootstrap",
  wcb(f_ici("r25"), d, "ici")["p_wcb"], 2)
A("cons.ame24_completo", "4.3", "efeito do consórcio no modelo completo de 2024",
  pp(g(e24, "consorcio", "est")))
A("cons.ame25_completo", "4.3", "efeito do consórcio no modelo completo de 2025",
  pp(g(e25, "consorcio", "est")))
A("cons.p25_completo", "4.3", "p-valor do consórcio no modelo completo de 2025",
  g(e25, "consorcio", "p"), 2)
A("cons.ic24_lo", "4.3", "limite inferior do IC de 95% do consórcio em 2024",
  pp(g(e24, "consorcio", "lo")))
A("cons.ic24_hi", "4.3", "limite superior do IC de 95% do consórcio em 2024",
  pp(g(e24, "consorcio", "hi")))
A("cons.ic25_lo", "4.3", "limite inferior do IC de 95% do consórcio em 2025",
  pp(g(e25, "consorcio", "lo")))
A("cons.ic25_hi", "4.3", "limite superior do IC de 95% do consórcio em 2025",
  pp(g(e25, "consorcio", "hi")))
for (y in c("r24", "r25")) {
  dy <- amostra(y); an <- ano(y)
  b <- ajusta(paste(y, "~ consorcio"), dy)
  u <- ajusta(paste(y, "~ consorcio + uf"), dy)
  A(paste0("cons.bruto", an), "4.3", paste("diferença bruta do consórcio em 20", an),
    pp(ame(b, "consorcio")$est))
  A(paste0("cons.dentro_uf", an), "4.3", paste("efeito do consórcio só com efeitos fixos de UF em 20", an),
    pp(ame(u, "consorcio")$est))
  A(paste0("cons.wcb", an), "4.3", paste("p-valor do consórcio por bootstrap em 20", an),
    wcb(f_ici(y), dy, "consorcio")["p_wcb"], 2)
  A(paste0("r2.sem_uf", an), "4.3", paste("pseudo-R2 sem efeitos fixos de UF em 20", an),
    pseudo_r2(b), 3)
  A(paste0("r2.com_uf", an), "4.3", paste("pseudo-R2 com efeitos fixos de UF em 20", an),
    pseudo_r2(u), 3)
}

# --- Subíndices e itens -------------------------------------------------------
for (y in c("r24", "r25")) {
  dy <- amostra(y); an <- ano(y)
  s <- ame(ajusta(paste(y, "~ ic_formal + ic_prof + consorcio +", CT(y), "+ uf"), dy),
           c("ic_formal", "ic_prof"))
  A(paste0("sub.formal", an), "4.2", paste("subíndice formal por item em 20", an),
    pp(s[term == "ic_formal", est]))
  A(paste0("sub.formal_p", an), "4.2", paste("p-valor do subíndice formal em 20", an),
    s[term == "ic_formal", p], 2)
  A(paste0("sub.prof", an), "4.2", paste("subíndice profissional por item em 20", an),
    pp(s[term == "ic_prof", est]))
  A(paste0("sub.prof_p", an), "4.2", paste("p-valor do subíndice profissional em 20", an),
    s[term == "ic_prof", p], 2)
  it <- ame(ajusta(paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf"), dy),
            itens8)
  it <- it[match(itens8, term)]
  it[, holm := p.adjust(p, "holm")]
  for (v in c("ci_lei", "ci_carreira", "ci_resp_concursado_area")) {
    A(paste0("item.ame_", sub("ci_", "", v), an), "4.2",
      paste("efeito marginal de", v, "em 20", an), pp(it[term == v, est]))
    A(paste0("item.p_", sub("ci_", "", v), an), "4.2",
      paste("p-valor de", v, "em 20", an), it[term == v, p], 3)
    A(paste0("item.holm_", sub("ci_", "", v), an), "4.2",
      paste("p de Holm de", v, "em 20", an), it[term == v, holm], 3)
  }
  aa <- ajusta(paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf"), dy)
  bb <- coef(aa$mod)[itens8]; W <- drop(t(bb) %*% solve(aa$V[itens8, itens8]) %*% bb)
  A(paste0("item.wald", an), "4.2", paste("p do teste de Wald conjunto dos oito itens em 20", an),
    pf(W / 8, 8, 25, lower.tail = FALSE), 3)
}
A("item.lei_boot24", "4.2", "p da instituição legal em 2024 por bootstrap",
  wcb(paste("r24 ~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT("r24"), "+ uf"),
      d24, "ci_lei")["p_wcb"], 3)
A("item.carreira_boot25", "4.2", "p da carreira em 2025 por bootstrap",
  wcb(paste("r25 ~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT("r25"), "+ uf"),
      d, "ci_carreira")["p_wcb"], 3)

# --- Controles e robustez -----------------------------------------------------
for (y in c("r24", "r25")) {
  dy <- amostra(y); an <- ano(y)
  a <- ajusta(f_ici(y), dy)
  e <- ame(a, ctrl_vars(y))
  A(paste0("ctrl.aut", an), "4.4", paste("autonomia fiscal, efeito por 10 p.p. em 20", an),
    pp(0.10 * e[term == paste0("aut_", an), est]))
  A(paste0("ctrl.aut_p", an), "4.4", paste("p-valor da autonomia fiscal em 20", an),
    e[term == paste0("aut_", an), p], 2)
  A(paste0("ctrl.rec_p", an), "4.4", paste("p-valor da receita per capita em 20", an),
    e[term == paste0("lrec_", an), p], 2)
  A(paste0("ctrl.dtv", an), "4.4", paste("transferências voluntárias por 10 p.p. em 20", an),
    pp(0.10 * e[term == paste0("dtv_", an), est]))
  l <- ame(ajusta(f_ici(y), dy, "lm"), c("ici", "consorcio"))
  A(paste0("mpl.ici", an), "4.4", paste("coeficiente do índice no modelo linear em 20", an),
    pp(l[term == "ici", est]))
  A(paste0("mpl.ici_p", an), "4.4", paste("p-valor do índice no modelo linear em 20", an),
    l[term == "ici", p], 2)
  f8 <- paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "), "+", CT(y), "+ uf")
  pr <- fitted(lm(as.formula(f8), data = dy))
  A(paste0("mpl.dentro01_", an), "4.4", paste("previsões do modelo linear entre 0 e 1 em 20", an),
    pp(mean(pr >= 0 & pr <= 1)))
  # subamostra de menos de 50 mil habitantes
  p50 <- ame(ajusta(f_ici(y), dy[pop < 5e4]), "ici")
  A(paste0("sub50.ici", an), "4.4", paste("índice na subamostra de menos de 50 mil em 20", an),
    pp(p50$est))
  A(paste0("sub50.p", an), "4.4", paste("p-valor nessa subamostra em 20", an), p50$p, 3)
  # sem o controle de transferências voluntárias
  sd_ <- ame(ajusta(paste(y, "~ ici + consorcio + lpop +", paste0("lrec_", an), "+",
                          paste0("aut_", an), "+ uf"), dy), "consorcio")
  A(paste0("semdtv.cons", an), "4.4", paste("consórcio sem o controle de transferências em 20", an),
    pp(sd_$est))
  # consórcios de apoio à gestão x apenas finalísticos
  dy[, cons_tipo := factor(ifelse(consorcio == 0, "nenhum",
                                  ifelse(cons_gestao == 1, "gestao", "finalistico")),
                           levels = c("nenhum", "finalistico", "gestao"))]
  at <- ajusta(paste(y, "~ cons_tipo + ici +", CT(y), "+ uf"), dy)
  ct <- avg_comparisons(at$mod, variables = list(cons_tipo = "reference"), vcov = at$V, df = at$gl)
  A(paste0("apoio.gestao", an), "4.3", paste("consórcio de apoio à gestão em 20", an),
    pp(ct$estimate[grep("gestao", ct$contrast)]))
  A(paste0("apoio.gestao_p", an), "4.3", paste("p-valor do apoio à gestão em 20", an),
    ct$p.value[grep("gestao", ct$contrast)], 2)
  A(paste0("apoio.fim", an), "4.3", paste("consórcio só finalístico em 20", an),
    pp(ct$estimate[grep("finalistico", ct$contrast)]))
  A(paste0("apoio.fim_p", an), "4.3", paste("p-valor do só finalístico em 20", an),
    ct$p.value[grep("finalistico", ct$contrast)], 2)
}
A("sub50.n", "4.4", "municípios com menos de 50 mil habitantes na base", nrow(d[pop < 5e4]), 0)
A("zero.fora_ici25", "4.2", "índice em 2025 excluindo os municípios sem nenhum item",
  pp(ame(ajusta(f_ici("r25"), d[ici > 0]), "ici")$est))
A("zero.fora_p25", "4.2", "p-valor do índice sem esse grupo",
  ame(ajusta(f_ici("r25"), d[ici > 0]), "ici")$p, 3)

# --- Atrito e seleção ----------------------------------------------------------
fora <- m0[!is.na(ici) & !ok(log(rec_pc))]
A("atrito.n", "4.4", "municípios com MUNIC e sem receita no Finbra", nrow(fora), 0)
A("atrito.prazo24", "4.4", "no prazo em 2024 entre os excluídos por falta de Finbra",
  pp(mean(fora$r24)))
A("atrito.prazo25", "4.4", "no prazo em 2025 entre os excluídos por falta de Finbra",
  pp(mean(fora$r25)))
A("atrito.n_com_munic", "4.4", "municípios que responderam ao bloco da MUNIC",
  sum(!is.na(m0$ici)), 0)

# --- Troca de prefeito ----------------------------------------------------------
if ("troca_prefeito" %in% names(d)) {
  dt24 <- d24[!is.na(troca_prefeito)]; dt25 <- d[!is.na(troca_prefeito)]
  A("troca.pct", "4.5", "municípios em que o prefeito eleito em 2024 não era o de 2020",
    pp(mean(dt25$troca_prefeito)), 0)
  A("troca.prazo24_troca", "4.5", "no prazo em 2024 onde houve troca",
    pp(mean(dt24[troca_prefeito == 1, r24])))
  A("troca.prazo24_cont", "4.5", "no prazo em 2024 onde o prefeito permaneceu",
    pp(mean(dt24[troca_prefeito == 0, r24])))
  for (y in c("r24", "r25")) {
    dy <- if (y == "r24") dt24 else dt25; an <- ano(y)
    tt <- ame(ajusta(paste(y, "~ troca_prefeito + ici + consorcio +", CT(y), "+ uf"), dy),
              "troca_prefeito")
    A(paste0("troca.ame", an), "4.5", paste("efeito da troca de prefeito em 20", an), pp(tt$est))
    A(paste0("troca.p", an), "4.5", paste("p-valor da troca em 20", an), tt$p, 3)
    A(paste0("troca.wcb", an), "4.5", paste("p da troca por bootstrap em 20", an),
      wcb(paste(y, "~ troca_prefeito + ici + consorcio +", CT(y), "+ uf"), dy,
          "troca_prefeito")["p_wcb"], 3)
  }
  # grupos: instituição legal e carreira por continuidade
  for (cfg in list(list("r24", "ci_lei", "lei24"), list("r25", "ci_carreira", "carreira25"))) {
    y <- cfg[[1]]; v <- cfg[[2]]; tag <- cfg[[3]]
    dy <- (if (y == "r24") dt24 else dt25)
    a <- ajusta(paste(y, "~ troca_prefeito * (", paste(itens8, collapse = " + "),
                      ") + consorcio +", CT(y), "+ uf"), dy)
    gg <- avg_slopes(a$mod, variables = v, by = "troca_prefeito", vcov = a$V, df = a$gl)
    hh <- avg_slopes(a$mod, variables = v, by = "troca_prefeito", vcov = a$V, df = a$gl, hypothesis = "b2 = b1")
    A(paste0("grupo.", tag, "_cont"), "4.5", paste(v, "onde o prefeito permaneceu"),
      pp(gg$estimate[1]))
    A(paste0("grupo.", tag, "_cont_p"), "4.5", paste("p de", v, "com continuidade"), gg$p.value[1], 3)
    A(paste0("grupo.", tag, "_troca"), "4.5", paste(v, "onde o prefeito mudou"), pp(gg$estimate[2]))
    A(paste0("grupo.", tag, "_dif"), "4.5", paste("diferença entre os grupos para", v),
      pp(hh$estimate))
    A(paste0("grupo.", tag, "_dif_p"), "4.5", paste("p da diferença entre os grupos para", v),
      hh$p.value, 2)
  }
  # modelo empilhado: troca x ano
  bt <- d24[!is.na(troca_prefeito)]
  lt <- rbind(
    bt[, .(ibge7, uf, ano = "2024", y = r24, troca = troca_prefeito, ici, consorcio,
           lpop, lrec = lrec_24, aut = aut_24, dtv = dtv_24)],
    bt[, .(ibge7, uf, ano = "2025", y = r25, troca = troca_prefeito, ici, consorcio,
           lpop, lrec = lrec_25, aut = aut_25, dtv = dtv_25)])
  lt <- lt[!is.na(y)]; lt[, ano := factor(ano)]
  f_tr <- "y ~ ano * (troca + ici + consorcio + lpop + lrec + aut + dtv + uf)"
  A("emp.municipios", "4.5", "municípios no modelo empilhado da troca", uniqueN(lt$ibge7), 0)
  A("emp.obs", "4.5", "município-anos no modelo empilhado da troca", nrow(lt), 0)
  lg <- glm(as.formula(f_tr), family = binomial("logit"), data = lt)
  Vt <- vcovCL(lg, cluster = ~uf, type = "HC1")
  h <- avg_slopes(lg, variables = "troca", by = "ano", vcov = Vt, df = uniqueN(lt$uf) - 1, hypothesis = "b2 = b1")
  A("emp.dif", "4.5", "diferença do efeito da troca entre 2025 e 2024", pp(h$estimate))
  A("emp.dif_lo", "4.5", "limite inferior do IC de 95% dessa diferença", pp(h$conf.low))
  A("emp.dif_hi", "4.5", "limite superior do IC de 95% dessa diferença", pp(h$conf.high))
  A("emp.dif_p", "4.5", "p-valor dessa diferença", h$p.value, 3)
  A("emp.dif_wcb", "4.5", "p dessa diferença por bootstrap",
    wcb(f_tr, lt, "ano2025:troca")["p_wcb"], 3)
}

# --- Sensibilidade a fator omitido (Cinelli e Hazlett, 2020) ------------------
f_it8 <- function(y) paste(y, "~", paste(c(itens8, "consorcio"), collapse = " + "),
                           "+", CT(y), "+ uf")
rv_f <- function(f) 0.5 * (sqrt(f^4 + 4 * f^2) - f^2)
pr2  <- function(t, df) t^2 / (t^2 + df)
sens_aud <- function(y, var) {
  dy <- amostra(y); mod <- lm(as.formula(f_it8(y)), data = dy)
  cf <- coef(summary(mod)); df <- mod$df.residual
  est <- cf[var, 1]; se <- cf[var, 2]; t <- cf[var, 3]
  V <- vcovCL(mod, cluster = ~uf, type = "HC1"); se_cl <- unname(sqrt(diag(V))[var])
  se_hc3 <- unname(sqrt(diag(vcovHC(mod, type = "HC3")))[var])
  G <- uniqueN(dy$uf); tcrit <- qt(0.975, G - 1)
  fq <- abs(t) / sqrt(df); fc <- tcrit * (se_cl / se) / sqrt(df - 1)
  rhs <- attr(terms(mod), "term.labels")
  bench <- function(b, kd) {
    xb <- grep(paste0("^", b), rhs, value = TRUE)[1]
    r2yx <- pr2(cf[xb, 3], df)
    md <- lm(reformulate(setdiff(rhs, var), response = var), data = dy)
    r2dx <- pr2(coef(summary(md))[xb, 3], md$df.residual)
    r2dz <- kd * r2dx / (1 - r2dx)
    r2zx <- kd * r2dx^2 / ((1 - kd * r2dx) * (1 - r2dx))
    r2yz <- min(1, ((sqrt(kd) + sqrt(r2zx)) / sqrt(1 - r2zx))^2 * (r2yx / (1 - r2yx)))
    vies <- sqrt(r2yz * r2dz / (1 - r2dz)) * se * sqrt(df)
    aj <- sign(est) * (abs(est) - vies)
    se_aj <- se_cl * sqrt((1 - r2yz) / (1 - r2dz)) * sqrt(df / (df - 1))
    c(est = aj, t = aj / se_aj)
  }
  list(est = est, se = se, se_cl = se_cl, se_hc3 = se_hc3, tcrit = tcrit,
       rv = rv_f(fq), rv_a = if (fq > fc) rv_f(fq - fc) else 0,
       p_hc3 = 2 * pnorm(-abs(est / se_hc3)), b = bench)
}
sc <- sens_aud("r25", "ci_carreira"); sl <- sens_aud("r24", "ci_lei")
A("sens.carreira_est", "4.4", "carreira em 2025 no modelo linear, sem fator omitido", pp(sc$est))
A("sens.carreira_rv", "4.4", "variância residual que um fator omitido precisaria explicar para anular a carreira",
  pp(sc$rv))
A("sens.carreira_rva", "4.4", "variância residual para tirar a significância da carreira a 5%", pp(sc$rv_a))
A("sens.carreira_lpop3", "4.4", "carreira ajustada por fator três vezes a população", pp(sc$b("lpop", 3)["est"]))
A("sens.carreira_lpop3_t", "4.4", "estatística t da carreira nesse cenário", sc$b("lpop", 3)["t"])
A("sens.carreira_aut3", "4.4", "carreira ajustada por fator três vezes a autonomia fiscal",
  pp(sc$b("aut", 3)["est"]))
A("sens.lei_est", "4.4", "instituição legal em 2024 no modelo linear, sem fator omitido", pp(sl$est))
A("sens.lei_rv", "4.4", "variância residual para anular a instituição legal", pp(sl$rv))
A("sens.lei_rva", "4.4", "variância residual para tirar a sua significância a 5%", pp(sl$rv_a))
A("sens.lei_lpop3", "4.4", "instituição legal ajustada por fator três vezes a população",
  pp(sl$b("lpop", 3)["est"]))
A("sens.lei_lpop3_t", "4.4", "estatística t da instituição legal nesse cenário", sl$b("lpop", 3)["t"])
A("sens.tcrit", "4.4", "valor crítico de t com 25 graus de liberdade", sl$tcrit, 2)
A("sens.lei_se_cl", "4.4", "erro-padrão agrupado por UF da instituição legal em 2024", pp(sl$se_cl))
A("sens.lei_se_classico", "4.4", "erro-padrão clássico da instituição legal em 2024", pp(sl$se))
A("sens.lei_se_hc3", "4.4", "erro-padrão HC3 da instituição legal em 2024", pp(sl$se_hc3))
A("sens.lei_p_hc3", "4.4", "p-valor da instituição legal com HC3", sl$p_hc3, 2)
A("sens.carreira_p_hc3", "4.4", "p-valor da carreira em 2025 com HC3", sc$p_hc3, 4)

# --- Diagnósticos ---------------------------------------------------------------
for (y in c("r24", "r25")) {
  an <- ano(y); dy <- amostra(y)
  vf <- car::vif(lm(as.formula(f_it8(y)), data = dy))
  gv <- if (is.matrix(vf)) vf[, "GVIF^(1/(2*Df))"]^2 else vf
  A(paste0("vif.lpop", an), "4.4", paste("fator de inflação da variância do log da população em 20", an),
    gv["lpop"])
  A(paste0("vif.itens_min", an), "4.4", paste("menor VIF entre os oito itens em 20", an),
    min(gv[itens8]))
  A(paste0("vif.itens_max", an), "4.4", paste("maior VIF entre os oito itens em 20", an),
    max(gv[itens8]))
}
ct <- suppressWarnings(psych::tetrachoric(as.matrix(d[, ..itens8]), smooth = TRUE)$rho)
dentro <- c(ct[d_formal, d_formal][upper.tri(diag(length(d_formal)))],
            ct[d_prof, d_prof][upper.tri(diag(length(d_prof)))])
A("tetra.dentro", "3.2", "correlação tetracórica média dentro de cada subíndice", mean(dentro), 2)
A("tetra.entre", "3.2", "correlação tetracórica média entre os subíndices",
  mean(ct[d_formal, d_prof]), 2)
vif8 <- car::vif(lm(as.formula(paste("r25 ~", paste(itens8, collapse = " + "))), data = d))
A("vif8.min", "3.2", "menor VIF dos oito itens estimados juntos", min(vif8))
A("vif8.max", "3.2", "maior VIF dos oito itens estimados juntos", max(vif8))
cm <- cor(d[, .(lpop, lrec_25, aut_25)])
A("cor.pop_rec", "4.1", "correlação entre log da população e receita per capita", cm["lpop", "lrec_25"], 2)
A("cor.pop_aut", "4.1", "correlação entre log da população e autonomia fiscal", cm["lpop", "aut_25"], 2)

# --- Outras quantidades -----------------------------------
A("boot.B", "3.3", "replicações do wild cluster bootstrap", 9999, 0)
A("inf.gl", "3.3, 4.4", "graus de liberdade do erro agrupado (estados menos um)",
  uniqueN(d$uf) - 1, 0)
A("univ.obrigados", "1", "municípios obrigados ao RREO (os 5.570 entes menos Brasília e Fernando de Noronha)",
  nrow(m0[!ibge7 %in% c("5300108", "2605459")]), 0)
A("univ.r24", "1", "municípios obrigados que homologaram no prazo o RREO de 2024",
  m0[!ibge7 %in% c("5300108", "2605459"), sum(r24 == 1, na.rm = TRUE)], 0)
A("univ.r24_pct", "1", "proporção dos municípios obrigados que homologou no prazo o RREO de 2024",
  m0[!ibge7 %in% c("5300108", "2605459"), pp(sum(r24 == 1, na.rm = TRUE) / .N)], 1, "%")

# Probabilidade prevista por nível do índice (Figura 1, painel B)
dy <- copy(d); dy[, ici_f := factor(ici)]
a2b <- ajusta(paste("r25 ~ ici_f + consorcio +", CT("r25"), "+ uf"), dy)
pr <- avg_predictions(a2b$mod, variables = list(ici_f = levels(dy$ici_f)), by = "ici_f",
                      vcov = a2b$V, df = a2b$gl, type = "response")
setDT(pr); pr[, k := as.integer(as.character(ici_f))]
A("prev.ici0_25", "4.2", "probabilidade prevista em 2025 do grupo sem nenhum item",
  pp(pr[k == 0, estimate]))
A("prev.ici1_25", "4.2", "probabilidade prevista em 2025 com um item", pp(pr[k == 1, estimate]))
A("prev.ici7_25", "4.2", "probabilidade prevista em 2025 com os sete itens", pp(pr[k == 7, estimate]))

# Modelo empilhado: a associação de cada item muda entre 2024 e 2025?
be <- amostra("r24")
mk <- function(an, y, lr, au, dt) be[, c(.(ibge7 = ibge7, uf = uf, ano = an, y = get(y),
  lrec = get(lr), aut = get(au), dtv = get(dt), lpop = lpop, consorcio = consorcio,
  ici = ici), .SD), .SDcols = itens8]
lg8 <- rbind(mk("2024", "r24", "lrec_24", "aut_24", "dtv_24"),
             mk("2025", "r25", "lrec_25", "aut_25", "dtv_25"))
lg8[, ano := factor(ano)]
f_e8 <- paste("y ~ ano * (", paste(c(itens8, "consorcio", "lpop", "lrec", "aut", "dtv"),
                                   collapse = " + "), "+ uf )")
me8 <- glm(as.formula(f_e8), family = binomial("logit"), data = lg8)
Ve8 <- vcovCL(me8, cluster = ~uf, type = "HC1")
dif_item <- function(v) {
  h <- avg_slopes(me8, variables = v, by = "ano", vcov = Ve8, df = uniqueN(lg8$uf) - 1, hypothesis = "b2 = b1")
  c(est = 100 * h$estimate, p = h$p.value)
}
dc <- dif_item("ci_carreira"); dl <- dif_item("ci_lei")
A("emp.carreira_dif", "4.4", "crescimento da associação da carreira de 2024 para 2025", dc["est"])
A("emp.carreira_dif_p", "4.4", "p-valor desse crescimento", dc["p"], 2)
A("emp.carreira_dif_wcb", "4.4", "p desse crescimento por bootstrap",
  wcb(f_e8, lg8, "ano2025:ci_carreira")["p_wcb"], 2)
A("emp.lei_dif", "4.4", "variação da associação da instituição legal entre os anos", dl["est"])
A("emp.lei_dif_p", "4.4", "p-valor dessa variação", dl["p"], 2)
ji <- paste0("ano2025:", itens8)
bj <- coef(me8)[ji]; Wj <- drop(t(bj) %*% solve(Ve8[ji, ji]) %*% bj)
A("emp.wald8_dif", "4.4", "p do teste conjunto das oito diferenças entre os anos, F com 25 g.l.",
  pf(Wj / 8, 8, uniqueN(d$uf) - 1, lower.tail = FALSE), 2)
A("emp.wald8_dif_chi2", "4.4", "p do mesmo teste na aproximação chi-quadrado",
  pchisq(Wj, 8, lower.tail = FALSE), 2)

# RGF do 3.º quadrimestre como variável dependente
for (y in c("g24", "g25")) {
  an <- ano(y); dg <- amostra(y)[!is.na(get(y))]
  ag <- ajusta(paste(y, "~ ici + consorcio +", CT(y), "+ uf"), dg)
  eg <- ame(ag, c("ici", "consorcio"))
  A(paste0("rgf.n", an), "4.4", paste("municípios com RGF quadrimestral em 20", an), nrow(dg), 0)
  A(paste0("rgf.ici", an), "4.4", paste("associação do índice com o RGF em 20", an),
    pp(eg[term == "ici", est]))
  A(paste0("rgf.ici_p", an), "4.4", paste("p-valor dessa associação em 20", an),
    eg[term == "ici", p], 3)
}

# Dependência de transferências voluntárias medida no ano seguinte
dcz <- amostra("r24")
acz <- ajusta(paste("r24 ~ ici + consorcio + lpop + lrec_25 + aut_25 + dtv_25 + uf"), dcz)
ecz <- ame(acz, "dtv_25")
A("ctrl.dtv24_cruzado", "4.4", "efeito das transferências de 2025 sobre a pontualidade de 2024, por 10 p.p.",
  pp(0.10 * ecz$est))
A("ctrl.dtv24_cruzado_p", "4.4", "p-valor desse efeito", ecz$p, 3)

# --- Números lidos diretamente dos arquivos brutos -----------------------------
B <- "dados/brutos"
if (dir.exists(B)) {

  # Siconfi: RREO do 6.º bimestre, exercícios de 2024 e 2025
  le_sic <- function(arq) {
    x <- fread(file.path(B, "Siconfi", arq), skip = 7, sep = ";", encoding = "Latin-1",
               colClasses = "character", header = TRUE)
    setnames(x, c("ibge7", "ente", "uf_nome", "inst", "data_hom", "prazo"))
    x[, data_hom := as.Date(data_hom, format = "%d/%m/%Y")]
    x[, ibge7 := sprintf("%07d", as.integer(ibge7))][]
  }
  s24 <- le_sic("arquivo_qtde_declaracoes_entes_2024_1792332403258.csv")
  s25 <- le_sic("arquivo_qtde_declaracoes_entes_2025_1792332394088.csv")
  v24 <- as.Date("2025-01-30"); v25 <- as.Date("2026-01-30")
  A("sic.linhas24", "3.1", "entes municipais no arquivo do RREO de 2024", nrow(s24), 0)
  A("sic.linhas25", "3.1", "entes municipais no arquivo do RREO de 2025", nrow(s25), 0)
  A("sic.retif24", "3.1", "relatórios de 2024 no prazo com data de homologação posterior ao vencimento",
    s24[prazo == "Sim" & data_hom > v24, .N], 0)
  A("sic.retif25", "3.1", "relatórios de 2025 no prazo com data de homologação posterior ao vencimento",
    s25[prazo == "Sim" & data_hom > v25, .N], 0)
  A("sic.fora_com_data_no_prazo24", "3.1", "relatórios de 2024 fora do prazo com data até o vencimento",
    s24[prazo != "Sim" & data_hom <= v24, .N], 0)
  A("sic.fora_com_data_no_prazo25", "3.1", "relatórios de 2025 fora do prazo com data até o vencimento",
    s25[prazo != "Sim" & data_hom <= v25, .N], 0)
  A("sic.sem_rreo24_universo", "3.1", "dos 5.570 municípios sem RREO de 2024 no arquivo",
    sum(!m0$ibge7 %chin% s24$ibge7), 0)
  A("sic.sem_rreo25_universo", "3.1", "dos 5.570 municípios sem RREO de 2025 no arquivo",
    sum(!m0$ibge7 %chin% s25$ibge7), 0)
  A("sic.com_rreo25_universo", "3.1", "dos 5.570 municípios com RREO de 2025 registrado",
    sum(m0$ibge7 %chin% s25$ibge7), 0)
  A("sic.sem_rreo24_base", "3.1", "da base analisada sem RREO de 2024 homologado",
    sum(!d$ibge7 %chin% s24$ibge7), 0)
  A("sic.sem_rreo25_base", "3.1", "da base analisada sem RREO de 2025 homologado",
    sum(!d$ibge7 %chin% s25$ibge7), 0)

  # CNM: fichas de consórcios
  con <- fread("dados/fontes/cnm_consorcios.csv", encoding = "UTF-8", na.strings = "",
               colClasses = c(data_constituicao = "character"))
  st <- con$status; nmu <- con$municipios_na_lista; dtc <- as.Date(con$data_constituicao)
  at <- which(st == "Ativo" & (is.na(dtc) | dtc <= as.Date("2024-12-31")))
  A("cnm.fichas", "3.2", "fichas de consórcios no arquivo da CNM", nrow(con), 0)
  A("cnm.ativos", "3.2", "consórcios com situação ativa constituídos até 2024", length(at), 0)
  A("cnm.com_lista", "3.2", "consórcios ativos com lista de municípios membros", sum(nmu[at] > 0), 0)
  A("cnm.vinculos", "3.2", "vínculos município-consórcio nessas listas", sum(nmu[at]), 0)
  A("cnm.sem_lista", "5", "consórcios ativos sem lista de membros publicada", sum(nmu[at] == 0), 0)

  # TSE: correspondência e troca de prefeito
  if (file.exists("dados/correspondencia_tse_ibge.csv")) {
    cw <- fread("dados/correspondencia_tse_ibge.csv", colClasses = "character")
    A("tse.cw_entes", "3.2", "entes na tabela de correspondência TSE-IBGE", uniqueN(cw$codigo_ibge), 0)
    A("tse.definida", "3.2", "municípios com a troca de prefeito definida",
      sum(!is.na(m0$troca_prefeito)), 0)
    A("tse.sem_registro", "3.2", "municípios sem registro de prefeito eleito em 2024",
      sum(is.na(m0$troca_prefeito)), 0)
    A("tse.sem_registro_mun", "3.2", "municípios, fora o Distrito Federal, sem registro de prefeito eleito",
      sum(is.na(m0$troca_prefeito)) - 1, 0)
    A("tse.continuidade", "3.2", "municípios em que o prefeito permaneceu",
      sum(m0$troca_prefeito == 0, na.rm = TRUE), 0)
    A("tse.troca", "3.2", "municípios em que o prefeito mudou",
      sum(m0$troca_prefeito == 1, na.rm = TRUE), 0)
  }

  # MUNIC 2024: linhas do bloco de governança
  if (requireNamespace("readxl", quietly = TRUE)) {
    gv <- readxl::read_excel(file.path(B, "Base_MUNIC_2024_20251107.xlsx"),
                             sheet = "Governanca", col_types = "text")
    A("munic.linhas", "3.1", "municípios no bloco de governança da MUNIC 2024", nrow(gv), 0)
    A("munic.invalidos", "3.3", "não informaram ou recusaram a questão de controle interno",
      sum(gv$Mgov09 %in% c("Não informou", "Recusa")), 0)
  }
}

r <- rbindlist(reg)
fwrite(r, "resultados/numeros_do_texto.csv")
cat(nrow(r), "quantidades registradas\n")
print(r[, .(id, formatado)], nrows = 300)
