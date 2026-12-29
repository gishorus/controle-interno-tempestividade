# Figura 1: homologação no prazo por número de itens de controle interno
# Entrada: resultados/figura1_dados.csv
# Saída  : resultados/figura1.pdf

suppressPackageStartupMessages({
  library(systemfonts)
  library(data.table); library(ggplot2); library(patchwork)
})
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))

FAM <- if ("FreeSerif" %in% systemfonts::system_fonts()$family) "FreeSerif" else "serif"
PT  <- ggplot2::.pt                              # converte pt em mm para geom_text
LARG <- 16                                      # cm

cores  <- c("RREO 2024" = "grey50", "RREO 2025" = "black")
formas <- c("RREO 2024" = 24, "RREO 2025" = 21)
preenc <- c("RREO 2024" = "white", "RREO 2025" = unname(cores["RREO 2025"]))
linhas <- c("RREO 2024" = "22", "RREO 2025" = "solid")

tema <- theme_minimal(base_size = 9, base_family = FAM) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey88"),
        axis.line = element_line(linewidth = 0.35, colour = "black"),
        axis.ticks = element_line(linewidth = 0.35, colour = "black"),
        axis.ticks.length = unit(1.5, "pt"),
        axis.text = element_text(colour = "black", size = 8.5),
        axis.title = element_text(colour = "black", size = 9),
        axis.title.y = element_text(margin = margin(r = 4)),
        axis.title.x = element_text(margin = margin(t = 4)),
        plot.title = element_text(size = 9.5, face = "bold", hjust = 0, margin = margin(b = 1)),
        plot.subtitle = element_text(size = 8.5, colour = "grey20", margin = margin(b = 4)),
        plot.title.position = "plot",
        plot.margin = margin(4, 6, 2, 2),
        legend.position = "none")
f2 <- fread("resultados/figura1_dados.csv")
f2[, ano := factor(ano, levels = c("RREO 2024", "RREO 2025"))]
DODGE <- position_dodge(width = 0.32)
YMAX <- 75
stopifnot(max(100 * f2$hi) <= YMAX, min(100 * f2$lo) >= 0)
painel <- function(dados, titulo, subtitulo, com_n) {
  ult <- dados[ici == max(ici)]                  # rótulo direto no fim de cada série
  g <- ggplot(dados, aes(x = ici, y = 100 * p, colour = ano, shape = ano,
                         fill = ano, linetype = ano)) +
    # média nacional do ano, só sob a área dos dados (não corre sob os rótulos)
    geom_segment(data = unique(dados[, .(ano, media)]),
                 aes(x = -0.45, xend = 7.3, y = 100 * media, yend = 100 * media, colour = ano),
                 inherit.aes = FALSE, linetype = "dotted", linewidth = 0.4,
                 show.legend = FALSE) +
    geom_errorbar(aes(ymin = 100 * lo, ymax = 100 * hi), width = 0, linewidth = 0.45,
                  linetype = "solid", position = DODGE) +
    geom_line(linewidth = 0.5, position = DODGE) +
    geom_point(size = 1.7, stroke = 0.6, position = DODGE) +
    geom_text(data = ult, aes(x = ici + 0.42, label = sub("RREO ", "", ano)),
              hjust = 0, size = 8.5 / PT, family = FAM, show.legend = FALSE) +
    scale_colour_manual(values = cores) + scale_shape_manual(values = formas) +
    scale_fill_manual(values = preenc) + scale_linetype_manual(values = linhas) +
    scale_x_continuous(breaks = 0:7, limits = c(-0.45, 8.1),
                       expand = expansion(add = 0)) +
    scale_y_continuous(limits = c(0, YMAX), breaks = seq(0, YMAX, 25),
                       expand = expansion(add = c(0, 1))) +
    coord_cartesian(clip = "off") +
    labs(title = titulo, subtitle = subtitulo, x = "Itens de controle interno presentes",
         y = "Homologação no prazo (%)") + tema
  if (com_n) {
    nl <- dados[!is.na(n), .(n = max(n)), by = ici]
    g <- g + geom_text(data = nl, aes(x = ici, y = 2.5, label = format(n, big.mark = ".", decimal.mark = ",")),
                       inherit.aes = FALSE, size = 7 / PT, family = FAM, colour = "grey25")
  }
  g
}
pa <- painel(f2[painel %like% "^A"], "A. Proporção observada",
             "Intervalos de confiança de Wilson", TRUE)
pb <- painel(f2[painel %like% "^B"], "B. Probabilidade prevista",
             "Logit com controles e efeitos fixos de UF", FALSE) +
  labs(y = NULL)
p2 <- pa + pb + plot_layout(ncol = 2, widths = c(1, 1))
ggsave("resultados/figura1.pdf", p2, width = LARG, height = 7.6, units = "cm", device = cairo_pdf)
