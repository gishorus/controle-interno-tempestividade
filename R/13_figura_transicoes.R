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
GL   <- 25                                       # graus de liberdade: 26 UFs menos um

d <- fread("resultados/transicoes.csv", colClasses = list(character = "eleicao"))
ordem <- c("ant_b1", "ant_b5", "ant_b6", "ele_b1", "ele_b5", "ele_b6", "pos_b1", "pos_b5", "pos_b6")
paineis <- c("todos", "2016", "2020", "2024")
stopifnot(setequal(d$eleicao, paineis), setequal(d$relatorio, setdiff(ordem, "ele_b1")),
          all(d[, .N, by = eleicao]$N == 8),
          isTRUE(all.equal(d$ic_sup, d$estimativa + qt(0.975, GL) * d$ep, tolerance = 1e-5)))

d[, `:=`(i90 = estimativa - qt(0.95, GL) * ep, s90 = estimativa + qt(0.95, GL) * ep)]
pre <- unique(d[, .(eleicao, p_pre, n)])
d <- rbind(d, data.table(eleicao = paineis, relatorio = "ele_b1", estimativa = 0), fill = TRUE)
d[, x := match(relatorio, ordem) + 0.5 * (match(relatorio, ordem) > 3) +
         0.5 * (match(relatorio, ordem) > 6)]

f1 <- function(v, k) formatC(v, format = "f", digits = k, decimal.mark = ",", big.mark = ".")
pre[, nome := "Três posses"]
pre[eleicao != "todos", nome := paste("Posse de", as.integer(eleicao) + 1)]
pre[, rotulo := paste0(nome, "  (p pré-eleição = ", f1(p_pre, 2), "; n = ", f1(n, 0), ")")]
d <- merge(d, pre[, .(eleicao, rotulo)], by = "eleicao")
d[, rotulo := factor(rotulo, levels = pre[match(paineis, eleicao), rotulo])]

YMIN <- -12; YMAX <- 8
stopifnot(min(d$ic_inf, na.rm = TRUE) >= YMIN, max(d$ic_sup, na.rm = TRUE) <= YMAX)

xs <- sort(unique(d$x))
rot_x <- c("1.º", "5.º\nAno anterior", "6.º", "1.º", "5.º\nAno da eleição", "6.º",
           "1.º", "5.º\n1.º ano do mandato", "6.º")
x_ele <- mean(xs[4:5]); x_pos <- mean(xs[5:6])
marcas <- data.table(rotulo = factor(levels(d$rotulo)[1], levels = levels(d$rotulo)),
                     x = c(x_ele, x_pos), lab = c("eleição", "posse"))

g <- ggplot(d, aes(x = x)) +
  annotate("rect", xmin = mean(xs[3:4]), xmax = mean(xs[6:7]), ymin = -Inf, ymax = Inf,
           fill = "grey94") +
  geom_hline(yintercept = 0, linewidth = 0.35, colour = "black") +
  geom_vline(xintercept = c(x_ele, x_pos), linewidth = 0.3, colour = "grey45",
             linetype = "dashed") +
  geom_text(data = marcas, aes(x = x, y = YMAX, label = lab), family = FAM,
            size = 7.5 / PT, vjust = 1, hjust = 1.08, colour = "grey25") +
  geom_linerange(aes(ymin = ic_inf, ymax = ic_sup), linewidth = 0.4, na.rm = TRUE) +
  geom_linerange(aes(ymin = i90, ymax = s90), linewidth = 1.3, na.rm = TRUE) +
  geom_point(data = d[relatorio != "ele_b1"], aes(y = estimativa), size = 1.5) +
  geom_point(data = d[relatorio == "ele_b1"], aes(y = estimativa), size = 1.5, shape = 21,
             fill = "white", stroke = 0.5) +
  facet_wrap(~ rotulo, ncol = 2) +
  scale_x_continuous(breaks = xs, labels = rot_x, expand = expansion(add = 0.45)) +
  scale_y_continuous(limits = c(YMIN, YMAX), breaks = seq(-10, 5, 5),
                     labels = function(v) sub("-", "\u2212", v)) +
  labs(x = NULL, y = "Diferença (pontos percentuais)") +
  theme_minimal(base_size = 9, base_family = FAM) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey88"),
        axis.line.y = element_line(linewidth = 0.35, colour = "black"),
        axis.ticks = element_line(linewidth = 0.35, colour = "black"),
        axis.ticks.length = unit(1.5, "pt"),
        axis.text = element_text(colour = "black", size = 7.5, lineheight = 0.9),
        axis.title.y = element_text(colour = "black", size = 9, margin = margin(r = 4)),
        strip.text = element_text(size = 8.5, hjust = 0, face = "bold"),
        panel.spacing.x = unit(10, "pt"), panel.spacing.y = unit(8, "pt"),
        plot.margin = margin(4, 6, 2, 2))
ggsave("resultados/figura2.pdf", g, width = LARG, height = 12, units = "cm", device = cairo_pdf)
