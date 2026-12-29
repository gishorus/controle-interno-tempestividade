# Extrai os dados do TSE e da CNM usados no estudo
# Entrada: dados/brutos/TSE/*.zip e dados/brutos/consorcios_fichas_*.json
# Saída  : dados/fontes/
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({library(data.table); library(jsonlite)})
B <- "dados/brutos"; S <- "dados/fontes"; dir.create(S, showWarnings = FALSE)
`%||%` <- function(a, b) if (is.null(a)) b else a

# --- TSE ----------------------------------------------------------------------
anos <- c(2012, 2016, 2020, 2024)
zips <- file.path(B, "TSE", sprintf("consulta_cand_%d.zip", anos))
if (all(file.exists(zips))) {
  x <- rbindlist(lapply(seq_along(anos), function(i) {
    fread(cmd = sprintf("unzip -p '%s' 'consulta_cand_%d_BRASIL.csv'", zips[i], anos[i]),
          sep = ";", encoding = "Latin-1", colClasses = "character",
          select = c("SG_UF", "SG_UE", "NM_UE", "DS_CARGO", "SQ_CANDIDATO", "NM_CANDIDATO", "SG_PARTIDO",
                     "NR_TITULO_ELEITORAL_CANDIDATO", "DS_OCUPACAO", "DS_SIT_TOT_TURNO", "NR_TURNO"))[
      DS_CARGO %chin% c("PREFEITO", "VICE-PREFEITO")][, ano := anos[i]]
  }))
  txt <- names(x)[vapply(x, is.character, NA)]
  x[, (txt) := lapply(.SD, enc2utf8), .SDcols = txt]
  x[, SG_UE := sprintf("%05d", as.integer(SG_UE))]
  mun <- unique(x[DS_CARGO == "PREFEITO", .(ano, uf = SG_UF, codigo_tse = SG_UE, municipio = NM_UE)])
  setorder(mun, ano, uf, codigo_tse, municipio)
  e <- x[startsWith(DS_SIT_TOT_TURNO, "ELEITO")]
  setorder(e, ano, SG_UF, SG_UE, DS_CARGO, NR_TURNO, SQ_CANDIDATO)
  # Título não divulgado (-4): identificação pelo nome completo no mesmo município
  e[, `:=`(chave = NR_TITULO_ELEITORAL_CANDIDATO,
           nk = paste(SG_UE, gsub("[^A-Z]", "", toupper(iconv(NM_CANDIDATO, "UTF-8", "ASCII//TRANSLIT")))))]
  com <- unique(e[chave != "-4", .(nk, chave)], by = "nk")
  e[chave == "-4", chave := { k <- com$chave[match(nk, com$nk)]; fifelse(is.na(k), nk, k) }]
  e[, id_pessoa := match(chave, unique(chave))]
  fwrite(e[, .(ano, uf = SG_UF, codigo_tse = SG_UE, municipio = NM_UE, cargo = DS_CARGO,
               sq_candidato = SQ_CANDIDATO, nome = NM_CANDIDATO, partido = SG_PARTIDO, id_pessoa,
               ocupacao = DS_OCUPACAO, situacao = DS_SIT_TOT_TURNO, turno = NR_TURNO)],
         file.path(S, "tse_eleitos.csv"))
  fwrite(mun, file.path(S, "tse_municipios.csv"))
  cat("TSE:", nrow(e), "eleitos;", nrow(mun), "nomes de município por eleição\n")
} else message("Originais do TSE ausentes; mantidos os arquivos de dados/fontes/.")

# --- CNM ----------------------------------------------------------------------
f <- file.path(B, "consorcios_fichas_2026-10-12-14-58-30.json")
if (file.exists(f)) {
  fic <- fromJSON(f, simplifyVector = FALSE)$fichas
  v <- function(x) { x <- as.character(x %||% ""); if (!length(x)) "" else x }
  con <- rbindlist(lapply(fic, function(z) { c <- z$consorcio
    data.table(id = c$id, uuid = v(c$uuid), nome = v(c$nome), sigla = v(c$sigla), cnpj = v(c$cnpj),
               situacao_cnpj = v(c$situacao_cnpj), status = v(c$status), data_constituicao = substr(v(c$data_constituicao), 1, 10),
               area_atuacao = v(c$area_atuacao),
               areas = paste(vapply(c$areas %||% list(), function(a) a$nome %||% "", ""), collapse = " | "),
               municipios_na_lista = length(c$municipios %||% list()),
               link = paste0("https://consorcios.cnm.org.br/api/v1/consorcios-dados-publico/", v(c$uuid))) }))
  mem <- rbindlist(lapply(fic, function(z) { c <- z$consorcio
    if (!length(c$municipios)) return(NULL)
    data.table(consorcio_id = c$id, codigo_ibge6 = vapply(c$municipios, function(k) sprintf("%06d", as.integer(k$ibge)), ""),
               municipio = vapply(c$municipios, function(k) v(k$nome), ""), uf = vapply(c$municipios, function(k) v(k$uf), "")) }))
  fwrite(con, file.path(S, "cnm_consorcios.csv")); fwrite(mem, file.path(S, "cnm_consorcios_municipios.csv"))
  cat("CNM:", nrow(con), "consórcios;", nrow(mem), "vínculos\n")
} else message("Fichas originais da CNM ausentes; mantidos os arquivos de dados/fontes/.")
