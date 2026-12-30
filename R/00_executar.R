# Uso, na raiz do repositório: Rscript R/00_executar.R
# Com os arquivos de dados/brutos/, executa todas as etapas; sem eles, 04, 05, 11, 12 e 13.
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
pacotes <- c("data.table", "psych", "car", "readxl", "jsonlite", "sandwich",
             "marginaleffects", "ggplot2", "patchwork", "systemfonts")
faltam <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltam)) install.packages(faltam, repos = "https://cloud.r-project.org")

etapas <- sort(list.files("R", "^[0-9]{2}_.*[.]R$"))[-1]
if (!length(etapas)) stop("Execute na raiz do repositório.")
dir.create("resultados", showWarnings = FALSE)
brutos <- file.path("dados/brutos", c("Base_MUNIC_2024_20251107.xlsx", "Base_MUNIC_2019_20210817.xlsx",
                                      "finbra.csv", "finbra2024.csv", "Siconfi"))
if (!all(file.exists(brutos))) etapas <- etapas[substr(etapas, 1, 2) %in% c("04", "05", "11", "12", "13")]
for (e in etapas) {
  message("==> ", e)
  if (system2(file.path(R.home("bin"), "Rscript"), file.path("R", e)) != 0) stop("Erro em ", e)
}
