# Correspondência entre os códigos de município do TSE e do IBGE
# Entrada: dados/fontes/tse_municipios.csv e MUNIC 2024
# Saída  : dados/correspondencia_tse_ibge.csv
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({library(data.table); library(readxl)})
f24 <- "dados/brutos/Base_MUNIC_2024_20251107.xlsx"
if (!file.exists(f24)) {
  message("Falta a MUNIC 2024; mantida a correspondência de dados/.")
  quit(save = "no")
}
chave <- function(x) gsub("[^A-Z]", "", toupper(iconv(x, "UTF-8", "ASCII//TRANSLIT")))

tse <- fread("dados/fontes/tse_municipios.csv", colClasses = "character", encoding = "UTF-8")
tse <- tse[, .(ano = as.integer(ano), uf, nome = municipio, codigo_tse)][, k := chave(nome)]
g <- as.data.table(read_excel(f24, sheet = "Governanca", col_types = "text"))
g <- g[, .(uf = Uf, codigo_ibge = `Cod Munic`, nome_ibge = `Desc Mun`)][, k := chave(nome_ibge)]

# Grafias diferentes no TSE e no IBGE (código do TSE -> código do IBGE)
grafias <- fread("codigo_tse,codigo_ibge
00256,1100098
00337,1100346
04120,1502954
05290,1506500
16039,2400208
17035,2405306
31011,2800100
31518,2802601
44571,3122900
53031,3165206
71013,3550001", colClasses = "character")
# Sem eleição para prefeito: Fernando de Noronha (distrito estadual) e Brasília
sem_eleicao <- fread("codigo_tse,codigo_ibge
30015,2605459
97012,5300108", colClasses = "character")

m <- unique(merge(tse[, .(uf, k, codigo_tse)], g[, .(uf, k, codigo_ibge)], by = c("uf", "k"))[, .(codigo_tse, codigo_ibge)])
cat("Casados pelo nome:", nrow(m), "\n")
m <- unique(rbind(m, grafias, sem_eleicao))
m <- merge(m, g[, .(codigo_ibge, uf, nome_ibge)], by = "codigo_ibge", all.x = TRUE)
ult <- tse[order(-ano)][!duplicated(codigo_tse), .(codigo_tse, nome_tse = nome)]
m <- merge(m, ult, by = "codigo_tse", all.x = TRUE)
stopifnot(!anyDuplicated(m$codigo_tse), !anyDuplicated(m$codigo_ibge),
          setequal(m$codigo_ibge, g$codigo_ibge))
cat("Sem par na MUNIC 2024:", paste(ult[!codigo_tse %in% m$codigo_tse, nome_tse], collapse = "; "), "\n")
setorder(m, codigo_ibge)
fwrite(m[, .(codigo_tse, codigo_ibge, uf, nome_tse, nome_ibge)], "dados/correspondencia_tse_ibge.csv")
cat("Correspondência:", nrow(m), "entes\n")
