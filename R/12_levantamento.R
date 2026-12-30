# Contagens do levantamento bibliográfico: registros únicos, por base e citados.
suppressMessages(library(data.table))
t <- fread("dados/levantamento_bibliografico.csv", encoding = "UTF-8")
bases <- c("WoS", "Scopus", "SPELL", "CAPES", "SciELO")
em <- function(d, b) sum(vapply(strsplit(d$bases, "+", fixed = TRUE), function(x) b %in% x, NA))
contagens <- data.table(base = c("Registros únicos", bases),
  registros = c(nrow(t), vapply(bases, em, 0L, d = t)),
  citados = c(sum(t$citado == "sim"), vapply(bases, em, 0L, d = t[citado == "sim"])))
fwrite(contagens, "resultados/levantamento.csv")
print(contagens)
