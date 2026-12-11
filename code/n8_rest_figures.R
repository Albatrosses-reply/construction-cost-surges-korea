# Figures 6 and 7: regional maps of the housing-start response (h = 6, 12, 18, 24, and h = 18 with a capital-region inset).
# Both maps are drawn over the area of the eight sample regions.
args <- commandArgs(trailingOnly = FALSE); f <- sub("--file=", "", args[grep("--file=", args)]); if (length(f)) setwd(dirname(normalizePath(f)))
suppressMessages({library(sf); library(ggplot2); library(dplyr); library(scales); library(ggrepel); library(patchwork)})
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
INK <- "#0b0b0b"; INK2 <- "#52514e"; GRID <- "#e6e5e1"; BLUE <- "#2a78d6"; BAND95 <- "#cde2fb"
NEG <- "#B2182B"; POS <- "#2166AC"; MID <- "#f0efec"; OUTSIDE <- "#d4d2cc"

# province boundaries: Statistics Korea 2018, via the public southkorea-maps repository
# a local copy in data/ is used when present; otherwise the file is downloaded
gj <- "../data/skorea-provinces-2018-geo.json"
if (!file.exists(gj)) { gj <- tempfile(fileext = ".geojson"); download.file("https://raw.githubusercontent.com/southkorea/southkorea-maps/master/kostat/2018/json/skorea-provinces-2018-geo.json", gj, quiet = TRUE, mode = "wb") }
kor <- st_read(gj, quiet = TRUE) |> st_make_valid() |> st_transform(5179)
map_eng <- c(Seoul = "seoul", Busan = "busan", Daegu = "daegu", Incheon = "incheon", Gwangju = "gwangju", Daejeon = "daejeon", Ulsan = "ulsan", "Gyeonggi-do" = "gyeonggi")
kor$slug <- unname(map_eng[kor$name_eng]); kor$disp <- sub("-do$", "", kor$name_eng)
# map extent: the eight sample regions plus a 3% margin
sb <- st_bbox(kor[!is.na(kor$slug), ]); mx <- 0.03 * (sb[["xmax"]] - sb[["xmin"]]); my <- 0.03 * (sb[["ymax"]] - sb[["ymin"]])
SBX <- c(sb[["xmin"]] - mx, sb[["xmax"]] + mx); SBY <- c(sb[["ymin"]] - my, sb[["ymax"]] + my)

reg <- read.csv("out/est_region.csv")
st_s <- function(p) ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", "")))
get_h <- function(h) reg[reg$h == h, ] |> transmute(slug = region, est = b, lab_sig = paste0(st_s(p), ifelse(p_holm < 0.10, "†", "")))
pct <- function(v) sprintf("%+.1f%%", v * 100)
LIM <- 0.40
fillscale <- scale_fill_gradient2(low = NEG, mid = MID, high = POS, midpoint = 0, limits = c(-LIM, LIM), oob = squish, na.value = OUTSIDE,
  name = "Cumulative response of log housing starts to a 1 pp cost-growth innovation (in %)",
  labels = function(x) sprintf("%+.0f%%", x * 100), breaks = seq(-0.4, 0.4, 0.1),
  guide = guide_colourbar(title.position = "top", title.hjust = 0.5))
make_layer <- function(h) { d <- left_join(kor, get_h(h), by = "slug"); d$lab <- ifelse(is.na(d$slug), NA, paste0(d$disp, "\n", pct(d$est), d$lab_sig)); d }
cent <- function(d) { xy <- st_coordinates(st_centroid(st_geometry(d))); cbind(as.data.frame(d)[, c("disp", "slug", "est", "lab")], x = xy[, 1], y = xy[, 2]) }
theme_map <- function() theme_void(base_size = 11) + theme(
  plot.title = element_text(face = "bold", size = 13, hjust = 0, colour = INK), plot.subtitle = element_text(size = 10, colour = INK2, hjust = 0),
  legend.position = "bottom", legend.title = element_text(size = 9.5, colour = INK2), legend.text = element_text(colour = INK2),
  legend.key.width = unit(1.7, "cm"), legend.key.height = unit(0.3, "cm"))

# ---------------- Figure 7: h = 18 with capital-region inset
H <- 18; d <- make_layer(H); lab <- cent(d) |> filter(!is.na(slug))
hero <- ggplot(d) +
  geom_sf(aes(fill = est), colour = "white", linewidth = 0.25) +
  geom_sf(data = filter(d, !is.na(slug)), fill = NA, colour = "grey20", linewidth = 0.45) + fillscale +
  geom_text_repel(data = lab, aes(x, y, label = lab), size = 3.0, lineheight = 0.9, fontface = "bold", seed = 1, min.segment.length = 0,
                  segment.size = 0.3, box.padding = 0.5, point.padding = 0.3, colour = "grey10", bg.color = "white", bg.r = 0.12) +
  coord_sf(xlim = SBX, ylim = SBY, expand = FALSE, datum = NA) + theme_map()
cap <- d |> filter(slug %in% c("seoul", "incheon", "gyeonggi")); bb <- st_bbox(cap)
padx <- (bb["xmax"] - bb["xmin"]) * 0.08; pady <- (bb["ymax"] - bb["ymin"]) * 0.08
labc <- cent(d) |> filter(slug %in% c("seoul", "incheon", "gyeonggi"))
inset <- ggplot(d) +
  geom_sf(aes(fill = est), colour = "white", linewidth = 0.3) +
  geom_sf(data = filter(d, !is.na(slug)), fill = NA, colour = "grey20", linewidth = 0.5) + fillscale +
  geom_text_repel(data = labc, aes(x, y, label = lab), size = 3.1, fontface = "bold", lineheight = 0.9, seed = 2, min.segment.length = 0,
                  segment.size = 0.3, box.padding = 0.6, colour = "grey10", bg.color = "white", bg.r = 0.12) +
  coord_sf(xlim = c(bb["xmin"] - padx, bb["xmax"] + padx), ylim = c(bb["ymin"] - pady, bb["ymax"] + pady), datum = NA) +
  labs(title = "Capital region") + theme_void(base_size = 10) +
  theme(legend.position = "none", plot.title = element_text(size = 10, face = "bold", hjust = 0.5),
        panel.border = element_rect(colour = "grey40", fill = NA, linewidth = 0.6), plot.background = element_rect(fill = "white", colour = NA))
save_fig("Figure_7", hero + inset_element(inset, left = 0.64, bottom = 0.62, right = 1.0, top = 1.0), width = 6.6, height = 6.4)

# ---------------- Figure 6: small multiples h = 6, 12, 18, 24
panels <- lapply(c(6, 12, 18, 24), function(h) { d <- make_layer(h)
  ggplot(d) + geom_sf(aes(fill = est), colour = "white", linewidth = 0.2) +
    geom_sf(data = filter(d, !is.na(slug)), fill = NA, colour = "grey25", linewidth = 0.35) + fillscale + coord_sf(xlim = SBX, ylim = SBY, expand = FALSE, datum = NA) +
    labs(title = paste0("h = ", h, " months")) + theme_void(base_size = 10) +
    theme(plot.title = element_text(size = 11, face = "bold", hjust = 0.5, colour = INK), legend.position = "none") })
leg <- cowplot::get_legend(panels[[1]] + fillscale + theme(legend.position = "bottom", legend.title = element_text(size = 9.5, colour = INK2),
                                                           legend.key.width = unit(1.6, "cm"), legend.key.height = unit(0.3, "cm")))
sm <- ((panels[[1]] | panels[[2]] | panels[[3]] | panels[[4]]) / cowplot::ggdraw(leg)) + plot_layout(heights = c(1, 0.12)) +
  plot_annotation()
save_fig("Figure_6", sm, width = 7.6, height = 2.9)
cat("Figures 6 and 7 written\n")

