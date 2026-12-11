# =========================================================
# Step 8b: Redraw the kernel intensity map (fig2) in the same style as fig6
#   -> figures/fig2_kernel_intensity_v2.png
#
# Same estimate as step 4: Gaussian kernel, sigma = 1 km, on the filers used
# in the analysis (results/step4_objects.rds). Only the drawing changes:
# yellow-to-red scale (square root) for filers per km2, district borders, universities (triangles)
# and tech parks (squares) with a legend, scale bar and north arrow.
#
# Run: Rscript scripts/step8b_kernel_map.R from the project folder (reads saved results only)
# =========================================================

pkgs <- c("sf", "spatstat", "ggplot2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressPackageStartupMessages({ library(sf); library(spatstat); library(ggplot2) })
has_ggspatial <- requireNamespace("ggspatial", quietly = TRUE)
dir.create("figures", showWarnings = FALSE)

# ---------- Style (same as step 8) ----------
UTM <- 32650
# Markers in near-black (same shapes as fig6) so they stay visible on the orange scale
COL <- if (exists("COL_OVERRIDE")) COL_OVERRIDE else c(univ = "#1f1f1d", park = "#1f1f1d")
INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#8a8984"; EDGE <- "#77766f"
HEAT <- if (exists("HEAT_OVERRIDE")) HEAT_OVERRIDE else
  c("#f4f3ee", "#fee391", "#fdb04b", "#f0702a", "#c2360f", "#7a1a04")  # yellow-orange-red, low -> high

# ---------- Data ----------
o4 <- readRDS("results/step4_objects.rds")       # X = filers (km), W = window (km)
dens <- density(unmark(o4$X), sigma = 1, dimyx = 400)   # filers per km2
grid <- as.data.frame(dens)
grid <- grid[!is.na(grid$value), ]
grid$value <- pmax(grid$value, 0)                      # FFT can give tiny negatives
grid$x <- grid$x * 1000; grid$y <- grid$y * 1000      # km -> metres, to match sf layers
message(sprintf("Peak intensity: %.1f filers per km2", max(grid$value)))

dists <- st_read("data/beijing_districts_wgs84.geojson", quiet = TRUE) |>
  st_transform(UTM) |> st_make_valid()
d6  <- dists[dists$core6, ]
win <- d6 |> st_union() |> st_buffer(50) |> st_buffer(-50)

to_utm <- function(f) {
  df <- read.csv(f, fileEncoding = "UTF-8-BOM")
  st_transform(st_as_sf(df, coords = c("lng_wgs84", "lat_wgs84"), crs = 4326), UTM)
}
univ  <- st_filter(to_utm("data/beijing_universities_wgs84.csv"), win)
parks <- st_filter(to_utm("data/beijing_parks_wgs84.csv"), win)
labs <- c(sprintf("Universities & CAS institutes (n = %d)", nrow(univ)),
          sprintf("Tech parks (n = %d)", nrow(parks)))
univ$lab <- labs[1]; parks$lab <- labs[2]

# Place-name label with a short leader line; dx, dy in km
no_border <- if (packageVersion("ggplot2") >= "4.0.0") list(linewidth = 0) else list(label.size = 0)
callout <- function(lon, lat, label, dx, dy, hjust) {
  p <- st_coordinates(st_transform(st_sfc(st_point(c(lon, lat)), crs = 4326), UTM))[1, ]
  q <- p + c(dx, dy) * 1000
  list(
    annotate("segment", x = p[[1]], y = p[[2]], xend = q[[1]], yend = q[[2]],
             colour = INK2, linewidth = 0.3),
    do.call(annotate, c(list("label", x = q[[1]], y = q[[2]], label = label, hjust = hjust,
                             size = 2.8, colour = INK, fill = alpha("white", 0.85),
                             label.padding = unit(1.5, "pt")), no_border)))
}

# ---------- Map ----------
p <- ggplot() +
  geom_raster(data = grid, aes(x, y, fill = value), interpolate = TRUE) +
  geom_sf(data = d6, fill = NA, colour = "white", linewidth = 0.35) +
  geom_sf(data = win, fill = NA, colour = EDGE, linewidth = 0.5) +
  geom_sf(data = univ,  aes(colour = lab, shape = lab), size = 1.9, stroke = 0.7) +
  geom_sf(data = parks, aes(colour = lab, shape = lab), size = 2.1, stroke = 0.8) +
  # square-root scale: the Zhongguancun peak (about 4 per km2) would otherwise wash out
  # the smaller clusters at Shangdi-Xi'erqi and Wangjing
  scale_fill_gradientn(name = "Filers per km²", colours = HEAT, trans = "sqrt",
                       breaks = c(0, 0.25, 1, 2, 4), labels = c("0", "0.25", "1", "2", "4"),
                       guide = guide_colourbar(barwidth = unit(6, "pt"), barheight = unit(90, "pt"),
                                               title.position = "top", order = 1)) +
  scale_colour_manual(name = NULL, values = setNames(unname(COL), labs), breaks = labs) +
  scale_shape_manual(name = NULL, values = setNames(c(2, 0), labs), breaks = labs) +
  guides(colour = guide_legend(order = 2, override.aes = list(size = 2.4, stroke = 0.9)),
         shape = guide_legend(order = 2)) +
  callout(116.316, 39.983, "Zhongguancun", -6, -1.5, 1) +
  callout(116.300, 40.043, "Shangdi–Xi'erqi", -5, 2.5, 1) +
  callout(116.470, 40.000, "Wangjing", 4, 3, 0) +
  coord_sf(datum = NA) +
  labs(title = "Filers are densest around Zhongguancun",
       subtitle = "Kernel estimate of generative AI filers per km², Beijing's six core districts",
       caption = paste0("Each filer is smoothed with a Gaussian kernel (bandwidth 1 km); darker colors mean more filers nearby.\n",
                        "Universities: 34 Double First-Class universities and 8 AI-related CAS institutes.")) +
  theme_void(base_size = 10) +
  theme(plot.title = element_text(face = "bold", size = 13, colour = INK),
        plot.subtitle = element_text(size = 9.5, colour = INK2, margin = margin(b = 6)),
        plot.caption = element_text(size = 7, colour = MUTED, hjust = 0, lineheight = 1.1),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = margin(10, 10, 10, 10),
        legend.position = "right", legend.box.just = "left",
        legend.title = element_text(size = 8, colour = INK),
        legend.text = element_text(size = 8, colour = INK),
        legend.key.size = unit(10, "pt"),
        legend.spacing.y = unit(14, "pt"))

if (has_ggspatial) {
  p <- p +
    ggspatial::annotation_scale(location = "bl", style = "bar", width_hint = 0.25,
                                bar_cols = c(INK, "white"), line_width = 0.5, text_cex = 0.7) +
    ggspatial::annotation_north_arrow(location = "tr",
                                      style = ggspatial::north_arrow_orienteering(text_size = 7),
                                      height = unit(0.9, "cm"), width = unit(0.9, "cm"))
}

OUT <- if (exists("OUT_OVERRIDE")) OUT_OVERRIDE else "figures/fig2_kernel_intensity_v2.png"
ggsave(OUT, p, width = 8.6, height = 6.6, dpi = 300, bg = "white")
message("Saved ", OUT)
