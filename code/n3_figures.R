# Figure 4: dynamic response of housing starts, (a) average response and (b) total effect in the high-cost regime
args <- commandArgs(trailingOnly = FALSE); f <- sub("--file=", "", args[grep("--file=", args)]); if (length(f)) setwd(dirname(normalizePath(f)))
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(tidyr)})
main <- read.csv("out/est_main.csv"); bands <- read.csv("out/bands_supt.csv")

# palette: two categorical colours
BLUE <- "#2a78d6"; ORANGE <- "#eb6834"; BAND95 <- "#cde2fb"; BAND90 <- "#9ec5f4"; SUPT <- "#1c5cab"
INK <- "#0b0b0b"; INK2 <- "#52514e"; GRID <- "#e6e5e1"; GREY <- "#8a8986"; GREYBAND <- "#e7e6e2"
dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
# figures/<name>.pdf: vector PDF with embedded fonts (the paper's figure); figures/<name>.png: preview for the notebook.
# Written to a temp file and copied, which avoids problems with non-ASCII paths.
save_fig <- function(name, plot, width, height) {
  for (ext in c("pdf", "png")) {
    tmp <- tempfile(fileext = paste0(".", ext))
    if (ext == "pdf") ggsave(tmp, plot, width = width, height = height, device = grDevices::cairo_pdf, bg = "white")
    else ggsave(tmp, plot, width = width, height = height, dpi = 200, device = dev, bg = "white")
    stopifnot(file.copy(tmp, file.path("figures", paste0(name, ".", ext)), overwrite = TRUE))
  }
}

theme_irf <- function() theme_minimal(base_size = 12) + theme(
  plot.title = element_text(face = "bold", size = 13, colour = INK, hjust = 0, margin = margin(b = 6)),
  axis.title = element_text(colour = INK2, size = 11), axis.text = element_text(colour = INK2, size = 10),
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
  panel.grid.major.y = element_line(colour = GRID, linewidth = 0.4),
  legend.position = "none", plot.margin = margin(10, 14, 8, 8))
xh <- scale_x_continuous(breaks = seq(0, 24, 6), expand = expansion(mult = c(0.02, 0.04)))
ylab <- "Cumulative response of log housing starts"

irf_panel <- function(b, se, band, title) {
  d <- data.frame(h = 0:24, b = b, lo95 = b - 1.96 * se, hi95 = b + 1.96 * se, lo90 = b - 1.645 * se, hi90 = b + 1.645 * se,
                  slo = band$sup_lo, shi = band$sup_hi)
  ggplot(d, aes(h)) +
    geom_hline(yintercept = 0, colour = INK2, linewidth = 0.45) +
    geom_ribbon(aes(ymin = lo95, ymax = hi95), fill = BAND95) +
    geom_ribbon(aes(ymin = lo90, ymax = hi90), fill = BAND90) +
    geom_line(aes(y = slo), colour = SUPT, linewidth = 0.55, linetype = "22") +
    geom_line(aes(y = shi), colour = SUPT, linewidth = 0.55, linetype = "22") +
    geom_line(aes(y = b), colour = BLUE, linewidth = 1) +
    geom_point(aes(y = b), colour = BLUE, fill = BLUE, size = 1.9, shape = 21, stroke = 0.5) +
    xh + labs(title = title, x = "Horizon (months)", y = ylab) + theme_irf()
}
ba <- bands[bands$model == "avg", ]; br <- bands[bands$model == "reg", ]
g3a <- irf_panel(main$avg_b, main$avg_se, ba, "(a) Average response")
g3b <- irf_panel(main$reg_b, main$reg_se, br, "(b) Total effect in the high-cost regime")
save_fig("Figure_4a", g3a, width = 5.4, height = 3.6)
save_fig("Figure_4b", g3b, width = 5.4, height = 3.6)
cat("Figure 4 written\n")

