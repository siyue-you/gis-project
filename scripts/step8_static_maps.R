# =========================================================
# Step 8: Beijing point maps for the manuscript
#   fig6  (six core districts)           -> figures/fig6_map_core6_v2.png
#   fig9a (core six + four near suburbs) -> figures/fig9a_window10_map.png
#   fig9b (zoom on Yizhuang)             -> figures/fig9b_yizhuang_zoom.png
#   (plus a combined version, figures/fig9_map_window10_v2.png)
#
# Run: source("scripts/step8_static_maps.R") from the project folder (reads saved
#      results only; installs ggspatial and patchwork if missing)
# =========================================================

pkgs <- c("sf", "ggplot2", "ggspatial", "patchwork")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressPackageStartupMessages({
  library(sf); library(ggplot2); library(ggspatial); library(patchwork)
})
dir.create("figures", showWarnings = FALSE)

# ---------- Style ----------
UTM <- 32650
COL <- c(firm = "#2a78d6", univ = "#eb6834", park = "#1baf7a")  # blue / orange / aqua
INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#8a8984"
LAND <- "#efeee9"; EDGE <- "#77766f"; DLAB <- "#a9a8a1"

title_theme <- theme(
  plot.title = element_text(face = "bold", size = 13, colour = INK),
  plot.subtitle = element_text(size = 9.5, colour = INK2, margin = margin(b = 6)),
  plot.caption = element_text(size = 7, colour = MUTED, hjust = 0, lineheight = 1.1),
  plot.title.position = "plot", plot.caption.position = "plot",
  plot.margin = margin(10, 10, 10, 10))

legend_inside <- if (packageVersion("ggplot2") >= "3.5.0") {
  theme(legend.position = "inside", legend.position.inside = c(0.01, 0.01))
} else {
  theme(legend.position = c(0.01, 0.01))
}

# ---------- Data ----------
firms <- read.csv("data/beijing_units_final.csv", fileEncoding = "UTF-8-BOM")
firms <- firms[!is.na(firms$lng_wgs84), ]
univ  <- read.csv("data/beijing_universities_wgs84.csv", fileEncoding = "UTF-8-BOM")
parks <- read.csv("data/beijing_parks_wgs84.csv", fileEncoding = "UTF-8-BOM")
park_tab <- read.csv("results/results_step6_parks_table.csv", fileEncoding = "UTF-8")
dists <- st_read("data/beijing_districts_wgs84.geojson", quiet = TRUE) |>
  st_transform(UTM) |> st_make_valid()

to_utm <- function(df) st_transform(st_as_sf(df, coords = c("lng_wgs84", "lat_wgs84"), crs = 4326), UTM)
firms_sf <- to_utm(firms); univ_sf <- to_utm(univ); parks_sf <- to_utm(parks)

en <- c("东城区" = "Dongcheng", "西城区" = "Xicheng", "朝阳区" = "Chaoyang",
        "海淀区" = "Haidian", "丰台区" = "Fengtai", "石景山区" = "Shijingshan",
        "通州区" = "Tongzhou", "大兴区" = "Daxing", "昌平区" = "Changping", "顺义区" = "Shunyi")

# Study window = union of the selected districts (same buffer trick as step 4/6)
make_window <- function(sel) dists[sel, ] |> st_union() |> st_buffer(50) |> st_buffer(-50)
inside <- function(pts, win) pts[lengths(st_intersects(pts, win)) > 0, ]

# One label per district, placed on its largest piece (skips exclaves)
label_points <- function(d, skip = character(0)) {
  d <- d[!d$name %in% skip, "name"]
  polys <- suppressWarnings(st_cast(st_cast(d, "MULTIPOLYGON"), "POLYGON"))
  polys$area <- as.numeric(st_area(polys))
  polys <- polys[order(-polys$area), ]
  polys <- polys[!duplicated(polys$name), ]
  pts <- suppressWarnings(st_point_on_surface(polys))
  data.frame(label = toupper(en[pts$name]), st_coordinates(pts))
}

xy_utm <- function(lon, lat) {
  st_coordinates(st_transform(st_sfc(st_point(c(lon, lat)), crs = 4326), UTM))[1, ]
}
# Place-name label with a short leader line; dx, dy in km
# (ggplot2 4.0 renamed the label border argument from label.size to linewidth)
no_border <- if (packageVersion("ggplot2") >= "4.0.0") list(linewidth = 0) else list(label.size = 0)
callout <- function(lon, lat, label, dx, dy, hjust) {
  p <- xy_utm(lon, lat); q <- p + c(dx, dy) * 1000
  list(
    annotate("segment", x = p[[1]], y = p[[2]], xend = q[[1]], yend = q[[2]],
             colour = INK2, linewidth = 0.3),
    do.call(annotate, c(list("label", x = q[[1]], y = q[[2]], label = label, hjust = hjust,
                             size = 2.8, colour = INK, fill = alpha("white", 0.85),
                             label.padding = unit(1.5, "pt")), no_border)))
}

# Base map: districts, window outline, district names, three point layers, legend,
# scale bar and north arrow
base_map <- function(win, d_sel, skip = character(0), firm_size = 1.6) {
  f <- inside(firms_sf, win); u <- inside(univ_sf, win); p <- inside(parks_sf, win)
  labs <- c(sprintf("Generative AI filers (n = %d)", nrow(f)),
            sprintf("Universities & CAS institutes (n = %d)", nrow(u)),
            sprintf("Tech parks (n = %d)", nrow(p)))
  f$lab <- labs[1]; u$lab <- labs[2]; p$lab <- labs[3]
  key <- list(alpha = c(0.75, 1, 1), size = c(2, 2.4, 2.4), stroke = c(0, 0.9, 0.9))

  ggplot() +
    geom_sf(data = d_sel, fill = LAND, colour = "white", linewidth = 0.4) +
    geom_sf(data = win, fill = NA, colour = EDGE, linewidth = 0.5) +
    geom_text(data = label_points(d_sel, skip), aes(X, Y, label = label),
              colour = DLAB, size = 2.3, fontface = "bold") +
    geom_sf(data = f, aes(colour = lab, shape = lab), size = firm_size,
            alpha = 0.55, stroke = 0, show.legend = "point") +
    geom_sf(data = u, aes(colour = lab, shape = lab), size = 2.2, stroke = 0.8,
            show.legend = FALSE) +
    geom_sf(data = p, aes(colour = lab, shape = lab), size = 2.3, stroke = 0.9,
            show.legend = FALSE) +
    scale_colour_manual(name = NULL, values = setNames(unname(COL), labs), limits = labs, breaks = labs) +
    scale_shape_manual(name = NULL, values = setNames(c(16, 2, 0), labs), limits = labs, breaks = labs) +
    guides(colour = guide_legend(override.aes = key)) +
    annotation_scale(location = "br", style = "bar", width_hint = 0.25,
                     bar_cols = c(INK, "white"), line_width = 0.5, text_cex = 0.7) +
    annotation_north_arrow(location = "tr", style = north_arrow_orienteering(text_size = 7),
                           height = unit(0.9, "cm"), width = unit(0.9, "cm")) +
    coord_sf(datum = NA) +
    theme_void(base_size = 10) +
    legend_inside +
    theme(legend.justification = c(0, 0),
          legend.background = element_rect(fill = alpha("white", 0.9), colour = NA),
          legend.margin = margin(4, 6, 4, 6),
          legend.text = element_text(size = 8, colour = INK),
          legend.key.size = unit(10, "pt"))
}

# =========================================================
# fig6: six core districts
# =========================================================
win6 <- make_window(dists$core6)
d6   <- dists[dists$core6, ]

p6 <- base_map(win6, d6, firm_size = 1.6) +
  callout(116.316, 39.983, "Zhongguancun", -6, -1.5, 1) +
  callout(116.300, 40.043, "Shangdi–Xi'erqi", -5, 2.5, 1) +
  callout(116.470, 40.000, "Wangjing", 4, 3, 0) +
  labs(title = "AI filers cluster near universities and tech parks",
       subtitle = "Beijing's six core districts",
       caption = paste0("Points are registered locations of units with CAC generative AI filings. ",
                        "Universities: 34 Double First-Class universities\nand 8 AI-related CAS institutes. ",
                        "Coordinates converted from GCJ-02 to WGS-84.")) +
  title_theme
ggsave("figures/fig6_map_core6_v2.png", p6, width = 8, height = 7.2, dpi = 300, bg = "white")
message("Saved figures/fig6_map_core6_v2.png")

# =========================================================
# fig9: core six + four inner suburbs, with a zoom on Yizhuang
# =========================================================
win10 <- make_window(dists$core6_plus_near)
d10   <- dists[dists$core6_plus_near, ]

modu <- parks_sf[grepl("模数世界", parks_sf$name), ]
mxy  <- st_coordinates(modu)[1, ]
R    <- 1400   # half-width of the zoom window, metres
box  <- st_as_sfc(st_bbox(c(xmin = mxy[[1]] - R, ymin = mxy[[2]] - R,
                            xmax = mxy[[1]] + R, ymax = mxy[[2]] + R), crs = st_crs(UTM)))
circle1 <- st_buffer(modu, 1000)
n_in <- sum(lengths(st_intersects(firms_sf, circle1)) > 0)
exp2 <- park_tab$exp_model2[grepl("模数世界", park_tab$park)][1]

p9_main <- base_map(win10, d10, skip = c("东城区", "西城区"), firm_size = 1.2) +
  geom_sf(data = win6, fill = NA, colour = EDGE, linewidth = 0.35, linetype = "22") +
  geom_sf(data = box, fill = NA, colour = INK, linewidth = 0.5) +
  callout(116.574, 39.786, "Yizhuang", 5, -5, 0)

# Zoom: merge filers registered within 50 m of each other into one bubble
near <- firms_sf[lengths(st_intersects(firms_sf, st_buffer(box, 1000))) > 0, ]
xy   <- st_coordinates(near)
grp  <- if (nrow(xy) > 1) cutree(hclust(dist(xy), method = "single"), h = 50) else 1
bub  <- data.frame(X = as.vector(tapply(xy[, 1], grp, mean)),
                   Y = as.vector(tapply(xy[, 2], grp, mean)),
                   n = as.vector(table(grp)))

p9_zoom <- ggplot() +
  geom_sf(data = d10, fill = LAND, colour = "white", linewidth = 0.4) +
  geom_sf(data = circle1, fill = NA, colour = INK2, linewidth = 0.4, linetype = "32") +
  geom_point(data = bub, aes(X, Y, size = n), shape = 21, fill = COL[["firm"]],
             colour = "white", stroke = 0.6, alpha = 0.8) +
  geom_text(data = bub[bub$n >= 2, ], aes(X, Y, label = n),
            colour = "white", fontface = "bold", size = 3) +
  geom_sf(data = modu, shape = 0, colour = COL[["park"]], size = 4, stroke = 1.1) +
  annotate("segment", x = mxy[[1]], y = mxy[[2]], xend = mxy[[1]] + 300, yend = mxy[[2]] + 450,
           colour = INK2, linewidth = 0.3) +
  annotate("text", x = mxy[[1]] + 320, y = mxy[[2]] + 470, label = "Moshu World",
           hjust = 0, vjust = 0, size = 2.9, colour = INK) +
  annotate("text", x = mxy[[1]], y = mxy[[2]] + 1060, label = "1 km",
           vjust = 0, size = 2.6, colour = INK2) +
  scale_size_area(max_size = 12, guide = "none") +
  coord_sf(xlim = c(mxy[[1]] - R, mxy[[1]] + R), ylim = c(mxy[[2]] - R, mxy[[2]] + R),
           datum = NA, expand = FALSE) +
  labs(title = sprintf("Yizhuang: %d filers within 1 km of Moshu World,\nvs. %.1f predicted by universities + parks",
                       n_in, exp2),
       caption = "Numbers = filers registered in the same building complex\n(Kegu 1st Street No. 8 and No. 10)") +
  theme_void(base_size = 9) +
  theme(panel.border = element_rect(fill = NA, colour = INK, linewidth = 0.6),
        plot.title = element_text(size = 8.5, colour = INK, lineheight = 1.1),
        plot.caption = element_text(size = 7, colour = INK2, hjust = 0, lineheight = 1.1))

# free() (patchwork >= 1.2) keeps the zoom panel's title and note right next to it
zoom_cell <- if (exists("free", envir = asNamespace("patchwork"))) patchwork::free(p9_zoom) else p9_zoom
p9 <- (p9_main | zoom_cell) + plot_layout(widths = c(1.7, 1)) +
  plot_annotation(
    title = "A cluster that universities and parks do not explain",
    subtitle = "Six core districts (dashed line) plus four inner suburbs: Tongzhou, Daxing, Changping, Shunyi",
    caption = paste0("Darker dots mean several filers share a location. Predicted count from the ",
                     "point-process model with distance to universities and tech parks (model 2)."),
    theme = title_theme)
ggsave("figures/fig9_map_window10_v2.png", p9, width = 11, height = 7.2, dpi = 300, bg = "white")
message("Saved figures/fig9_map_window10_v2.png")

# ---------- 12/11: the two panels as separate figures for the manuscript ----------
# Robustness section: the larger window only (no Yizhuang detail yet)
p9a <- p9_main +
  labs(title = "The larger window: six core districts plus four near suburbs",
       subtitle = "Tongzhou, Daxing, Changping, Shunyi added; dashed line = six core districts; box = Yizhuang",
       caption = "Darker dots mean several filers share a location.") +
  title_theme
ggsave("figures/fig9a_window10_map.png", p9a, width = 8, height = 7.6, dpi = 300, bg = "white")
message("Saved figures/fig9a_window10_map.png")

# Yizhuang section: the zoom on its own
p9b <- p9_zoom +
  theme(plot.title = element_text(size = 11, face = "bold", colour = INK, lineheight = 1.1),
        plot.caption = element_text(size = 8, colour = INK2, hjust = 0, lineheight = 1.1),
        plot.margin = margin(10, 10, 10, 10))
ggsave("figures/fig9b_yizhuang_zoom.png", p9b, width = 5.6, height = 6.2, dpi = 300, bg = "white")
message("Saved figures/fig9b_yizhuang_zoom.png")
