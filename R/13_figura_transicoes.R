# Figura 2: troca de prefeito e homologação do RREO no prazo nas três últimas transições
# Entrada: resultados/transicoes.csv (09_transicoes.R)
# Saída  : resultados/figura2.pdf

suppressPackageStartupMessages({
  library(systemfonts); library(data.table); library(ggplot2)
})
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))

FAM  <- if ("FreeSerif" %in% systemfonts::system_fonts()$family) "FreeSerif" else "serif"
PT   <- ggplot2::.pt
LARG <- 16                                       # cm

d <- fread("resultados/transicoes.csv", colClasses = list(character = "eleicao"))
ordem <- c("ant_b1", "ant_b5", "ant_b6", "ele_b1", "ele_b5", "ele_b6", "pos_b1", "pos_b5", "pos_b6")
d <- rbind(d, data.table(eleicao = unique(d$eleicao), relatorio = "ele_b1", estimativa = 0),
           fill = TRUE)                          # relatório de referência
stopifnot(setequal(d$eleicao, c("todos", "2016", "2020", "2024")),
          setequal(d$relatorio, ordem), all(d[, .N, by = eleicao]$N == 9))
d[, i := match(relatorio, ordem)]
d[, x := i + 0.6 * (i > 3) + 0.6 * (i > 6) - 0.12 * (eleicao == "todos")]

conj <- d[eleicao == "todos"]
ciclos <- d[eleicao != "todos"]
ciclos[, `:=`(xc = x + c("2016" = 0.12, "2020" = 0.26, "2024" = 0.40)[eleicao],
              posse = factor(paste("Posse de", as.integer(eleicao) + 1),
                             levels = paste("Posse de", c(2017, 2021, 2025))))]

xs <- conj[order(i), x] + 0.14
blocos <- data.table(lab = c("Ano anterior à eleição", "Ano da eleição", "1.º ano do mandato"),
                     x = c(mean(xs[1:3]), mean(xs[4:6]), mean(xs[7:9])))
YMIN <- -11; YMAX <- 6
stopifnot(min(conj$ic_inf, na.rm = TRUE) >= YMIN, max(conj$ic_sup, na.rm = TRUE) <= YMAX,
          min(ciclos$estimativa) >= YMIN, max(ciclos$estimativa) <= YMAX)

tema <- theme_minimal(base_size = 9, base_family = FAM) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey88"),
        axis.line.y = element_line(linewidth = 0.35, colour = "black"),
        axis.ticks = element_line(linewidth = 0.35, colour = "black"),
        axis.ticks.length = unit(1.5, "pt"),
        axis.text = element_text(colour = "black", size = 8.5),
        axis.title.y = element_text(colour = "black", size = 9, margin = margin(r = 4)),
        legend.position = "bottom", legend.text = element_text(size = 8.5),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(2, "pt"),
        plot.margin = margin(4, 6, 2, 2))

g <- ggplot() +
  geom_hline(yintercept = 0, linewidth = 0.35, colour = "black") +
  geom_vline(xintercept = c(mean(xs[3:4]), mean(xs[6:7])), linewidth = 0.3,
             colour = "grey70", linetype = "dashed") +
  geom_point(data = ciclos, aes(x = xc, y = estimativa, shape = posse), size = 1.4,
             stroke = 0.45, colour = "grey40", fill = "white") +
  geom_errorbar(data = conj[!is.na(ic_inf)], aes(x = x, ymin = ic_inf, ymax = ic_sup),
                width = 0, linewidth = 0.55, colour = "black") +
  geom_point(data = conj, aes(x = x, y = estimativa), size = 2.1, colour = "black") +
  annotate("text", x = conj[relatorio == "ele_b1", x], y = 1, label = "referência",
           family = FAM, size = 7.5 / PT) +
  geom_text(data = blocos, aes(x = x, y = YMAX, label = lab), family = FAM,
            size = 8.5 / PT, vjust = 1) +
  scale_shape_manual(values = c(24, 22, 25), name = NULL) +
  scale_x_continuous(breaks = xs, labels = paste(rep(c("1.º", "5.º", "6.º"), 3), "bim."),
                     expand = expansion(add = 0.5)) +
  scale_y_continuous(limits = c(YMIN, YMAX), breaks = seq(-10, 5, 5),
                     labels = function(v) sub("-", "\u2212", v)) +
  labs(x = NULL, y = "Diferença (pontos percentuais)") + tema
ggsave("resultados/figura2.pdf", g, width = LARG, height = 8.2, units = "cm", device = cairo_pdf)
