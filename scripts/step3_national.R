# =========================================================
# Step 3: National picture (31 mainland provinces)
#
# Hypothesis: generative-AI filings are more concentrated than economic
# activity itself.
#   1. Shares and location quotients (LQ): a province's share of filings
#      divided by its share of GDP. LQ = 1 means "in proportion to the economy".
#   2. Concentration curves (Lorenz-type) of filings against GDP and against
#      population, with a concentration index (0 = exactly proportional).
#      Monte Carlo test, 999 simulations: if each filing landed in a province
#      with probability proportional to its GDP (or population), how often
#      would the index be as high as observed?
#   3. Maps: filings by province (fig14); filings relative to GDP (fig15).
#   4. Global Moran's I (999 permutations): do provinces with high AI
#      intensity sit next to each other?
#   Robustness: filings + registrations.
#
# Run:    source("scripts/step3_national.R") from the project folder
# Input:  data/province_counts.csv, data/province_gdp_pop_2025.csv
# Output: results/results_step3_national.txt, results/results_step3_province_table.csv,
#         figures/fig14-fig16; boundaries cached in data/china_provinces_datav.geojson
# Data:   CAC filings and registrations through 2026-08-31; 2025 provincial GDP
#         (preliminary, 100 million yuan) and year-end 2025 resident population
#         (10,000 people). The 16 filings submitted through SASAC belong to no
#         province and are dropped.
# =========================================================

NSIM <- 999
set.seed(6805)
for (p in c("sf", "spdep", "ggplot2")) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressPackageStartupMessages({ library(sf); library(spdep); library(ggplot2) })
sf_use_s2(FALSE)
dir.create("figures", showWarnings = FALSE)
OUT <- "results/results_step3_national.txt"
rec <- function(...) cat(..., file = OUT, sep = "\n", append = TRUE)
cat("Step 3: national picture (31 mainland provinces)\n\n", file = OUT)

# ---------- 1. Data ----------
cnt <- read.csv("data/province_counts.csv", fileEncoding = "UTF-8-BOM", check.names = FALSE)
cnt <- setNames(cnt[, 1:3], c("province", "filings", "registrations"))
cnt <- cnt[cnt$province != "国资委", ]
eco <- read.csv("data/province_gdp_pop_2025.csv", fileEncoding = "UTF-8-BOM")
d <- merge(eco, cnt, by = "province", all.x = TRUE)
stopifnot(nrow(d) == 31, !anyNA(d$filings))
d$fr <- d$filings + d$registrations

d$share_filings <- d$filings / sum(d$filings)
d$share_gdp     <- d$gdp_2025_yi / sum(d$gdp_2025_yi)
d$share_pop     <- d$pop_2025_wan / sum(d$pop_2025_wan)
d$lq_gdp        <- d$share_filings / d$share_gdp
d$lq_pop        <- d$share_filings / d$share_pop
d$expected_gdp  <- sum(d$filings) * d$share_gdp   # filings expected if proportional to GDP
d <- d[order(-d$filings), ]

rec(sprintf("Filings in 31 provinces: %d (16 filed via SASAC excluded); registrations: %d",
            sum(d$filings), sum(d$registrations)),
    "Counts are model filings: one firm can file several models.", "")

topk <- function(k) {
  o <- order(-d$filings)[1:k]
  sprintf("Top %d by filings (%s): %.1f%% of filings vs %.1f%% of GDP and %.1f%% of population",
          k, paste(d$province_en[o], collapse = ", "),
          100 * sum(d$share_filings[o]), 100 * sum(d$share_gdp[o]), 100 * sum(d$share_pop[o]))
}
rec("--- Shares ---", topk(1), topk(3), topk(5),
    sprintf("Provinces with LQ > 1 (more filings than their GDP share): %s",
            paste(d$province_en[d$lq_gdp > 1], collapse = ", ")), "")

tab <- d[order(-d$lq_gdp), c("province_en", "filings", "share_filings", "share_gdp", "lq_gdp", "lq_pop")]
rec("--- Location quotients (sorted by LQ vs GDP) ---",
    sprintf("%-15s %8s %10s %8s %10s %10s", "province", "filings", "filings %", "GDP %", "LQ (GDP)", "LQ (pop)"),
    sprintf("%-15s %8d %9.1f%% %7.1f%% %10.2f %10.2f", tab$province_en, tab$filings,
            100 * tab$share_filings, 100 * tab$share_gdp, tab$lq_gdp, tab$lq_pop), "")
write.csv(d[, c("province", "province_en", "filings", "registrations", "gdp_2025_yi", "pop_2025_wan",
                "share_filings", "share_gdp", "share_pop", "lq_gdp", "lq_pop")],
          "results/results_step3_province_table.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 2. Concentration curves + Monte Carlo ----------
# y = variable of interest, x = benchmark. Provinces sorted by y/x (lowest first).
conc <- function(y, x) {
  o  <- order(y / x)
  cx <- c(0, cumsum(x[o]) / sum(x))
  cy <- c(0, cumsum(y[o]) / sum(y))
  list(cx = cx, cy = cy, index = 1 - sum(diff(cx) * (head(cy, -1) + cy[-1])))
}
mc_conc <- function(y, x, label) {
  obs  <- conc(y, x)$index
  sims <- apply(rmultinom(NSIM, sum(y), x / sum(x)), 2, function(s) conc(s, x)$index)
  sprintf("%-40s observed %.3f; if proportional: median %.3f (95%%: up to %.3f); p = %.3f",
          label, obs, median(sims), quantile(sims, 0.975), (1 + sum(sims >= obs)) / (NSIM + 1))
}
c_fg <- conc(d$filings, d$gdp_2025_yi)
c_fp <- conc(d$filings, d$pop_2025_wan)
c_gp <- conc(d$gdp_2025_yi, d$pop_2025_wan)
rec("--- Concentration index (0 = exactly proportional to the benchmark) ---",
    mc_conc(d$filings, d$gdp_2025_yi,  "Filings vs GDP:"),
    mc_conc(d$filings, d$pop_2025_wan, "Filings vs population:"),
    sprintf("%-40s %.3f (benchmark: how uneven the economy is per person)", "GDP vs population:", c_gp$index),
    mc_conc(d$fr, d$gdp_2025_yi, "Robustness - filings + registrations vs GDP:"),
    "Note: the null treats filings as independent draws; firms filing several models",
    "make the real data lumpier, so the p-values are optimistic. The gap is large either way.", "")

labs3 <- c(sprintf("AI filings vs GDP (index %.2f)", c_fg$index),
           sprintf("AI filings vs population (index %.2f)", c_fp$index),
           sprintf("GDP vs population (index %.2f)", c_gp$index))
cc <- rbind(data.frame(s = labs3[1], x = c_fg$cx, y = c_fg$cy),
            data.frame(s = labs3[2], x = c_fp$cx, y = c_fp$cy),
            data.frame(s = labs3[3], x = c_gp$cx, y = c_gp$cy))
cc$s <- factor(cc$s, levels = labs3)
p16 <- ggplot(cc, aes(x, y, colour = s)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c("#2a78d6", "#eb6834", "#1baf7a"), name = NULL) +
  scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
  coord_equal() +
  labs(x = "Cumulative share of the benchmark (GDP or population)",
       y = "Cumulative share of the variable",
       title = "AI filings are far more concentrated than the economy",
       subtitle = "Provinces sorted from lowest to highest ratio. Dashed line = exactly proportional;\nthe further below it, the more concentrated.") +
  theme_minimal() +
  theme(legend.position = "bottom", legend.direction = "vertical", plot.title = element_text(face = "bold"))
ggsave("figures/fig16_concentration_curves.png", p16, width = 7, height = 7.5, dpi = 200, bg = "white")

# ---------- 3. Boundaries ----------
GEO <- "data/china_provinces_datav.geojson"
if (!file.exists(GEO)) {
  message("Downloading province boundaries from DataV (only needed once)...")
  ok <- tryCatch({
    download.file("https://geo.datav.aliyun.com/areas_v3/bound/100000_full.json",
                  GEO, mode = "wb", quiet = TRUE)
    file.size(GEO) > 1e5
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) { unlink(GEO); stop("Province boundary download failed.") }
}
cn <- st_make_valid(st_read(GEO, quiet = TRUE))
cn$name[is.na(cn$name)] <- ""
dash <- cn[cn$name == "", ]                    # South China Sea dashed line
prov <- cn[cn$name != "", "name"]
map  <- merge(prov, d, by.x = "name", by.y = "province", all.x = TRUE)
if (sum(!is.na(map$filings)) != 31) stop("Province names did not all match: ",
  paste(setdiff(d$province, map$name[!is.na(map$filings)]), collapse = ", "))
map$log2_lq <- log2((map$filings + 0.5) / map$expected_gdp)   # +0.5 keeps 0 filings finite

AEA <- "+proj=aea +lat_0=0 +lon_0=105 +lat_1=25 +lat_2=47 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"
main_box <- st_bbox(c(xmin = 73, ymin = 17.5, xmax = 136, ymax = 54), crs = st_crs(4326))
scs_box  <- st_bbox(c(xmin = 105, ymin = 2.5, xmax = 123, ymax = 24), crs = st_crs(4326))
lim <- st_bbox(st_transform(suppressWarnings(st_crop(st_geometry(prov), main_box)), AEA))
tw  <- prov[prov$name == "台湾省", ]
tw_x <- if (nrow(tw) > 0) st_bbox(st_transform(tw, AEA))[["xmax"]] else lim[["xmax"]]
iw <- 0.85e6; ih <- iw * 1.22                  # inset box (South China Sea), right of Taiwan
ix <- c(tw_x + 1.5e5, tw_x + 1.5e5 + iw)
iy <- c(lim[["ymin"]], lim[["ymin"]] + ih)
xl <- c(lim[["xmin"]], max(lim[["xmax"]], ix[2] + 5e4))
yl <- c(lim[["ymin"]], lim[["ymax"]])

map_aea  <- st_transform(map, AEA)
dash_aea <- st_transform(dash, AEA)
map_scs  <- suppressWarnings(st_crop(map, scs_box))
dash_scs <- suppressWarnings(st_crop(dash, scs_box))

china_map <- function(var, make_scale, title, subtitle, file) {
  layers <- function(dat, dsh) list(
    geom_sf(data = dat, aes(fill = .data[[var]]), colour = "white", linewidth = 0.15),
    geom_sf(data = dsh, fill = "grey40", colour = "grey40", linewidth = 0.2),
    make_scale())
  inset <- ggplot() + layers(map_scs, dash_scs) +
    coord_sf(expand = FALSE, datum = NA) + theme_void() +
    theme(legend.position = "none",
          plot.background = element_rect(fill = "white", colour = "grey55", linewidth = 0.4))
  p <- ggplot() + layers(map_aea, dash_aea) +
    coord_sf(xlim = xl, ylim = yl, expand = FALSE, datum = NA) +
    annotation_custom(ggplotGrob(inset), xmin = ix[1], xmax = ix[2], ymin = iy[1], ymax = iy[2]) +
    labs(title = title, subtitle = subtitle, fill = NULL,
         caption = "Dark grey: Taiwan, Hong Kong, Macau (not covered by the CAC filing system). Inset: South China Sea islands.") +
    theme_void() +
    theme(plot.title = element_text(face = "bold"), legend.position = "right",
          plot.margin = margin(10, 10, 10, 10))
  ggsave(file, p, width = 9, height = 6.5, dpi = 200, bg = "white")
}

china_map("filings",
  function() scale_fill_gradient(low = "#cde2fb", high = "#0d366b", trans = "log1p",
    limits = c(0, 300), breaks = c(0, 5, 20, 100, 300), na.value = "grey70", name = "Filings"),
  "Generative AI filings by province",
  sprintf("%d filings with the Cyberspace Administration of China, as of Aug 31, 2026 (log scale)", sum(d$filings)),
  "figures/fig14_province_filings.png")

china_map("log2_lq",
  function() scale_fill_gradient2(low = "#256abf", mid = "#f0efec", high = "#e34948", midpoint = 0,
    limits = c(-3, 3), oob = scales::squish, breaks = -3:3,
    labels = c("1/8", "1/4", "1/2", "1", "2", "4", "8"), na.value = "grey70",
    name = "Filing share /\nGDP share"),
  "AI filings relative to the size of the economy",
  "Red: more filings than the province's share of 2025 GDP; blue: fewer (capped at 1/8 and 8)",
  "figures/fig15_province_lq_gdp.png")

# ---------- 4. Moran's I ----------
mp <- st_transform(map[!is.na(map$filings), ], AEA)
# poly2nb warns that Hainan has no neighbours (it is an island) and that the graph
# has 2 pieces; the next lines link Hainan to Guangdong, which fixes both.
nb <- suppressWarnings(poly2nb(mp, queen = TRUE, snap = 1000))
h <- which(mp$name == "海南省"); g <- which(mp$name == "广东省")
nb[[h]] <- sort(unique(c(setdiff(nb[[h]], 0L), g)))     # Hainan is an island: link to Guangdong
nb[[g]] <- sort(unique(c(setdiff(nb[[g]], 0L), h)))
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)
mor <- function(v, label) {
  m <- moran.mc(v, lw, nsim = NSIM, alternative = "greater", zero.policy = TRUE)
  sprintf("%-48s I = %6.3f, p = %.3f", label, m$statistic, m$p.value)
}
rec("--- Global Moran's I (queen contiguity, Hainan linked to Guangdong; 999 permutations) ---",
    sprintf("Neighbours per province: mean %.1f, min %d (%s)", mean(card(nb)), min(card(nb)),
            paste(mp$province_en[card(nb) == min(card(nb))], collapse = ", ")),
    sprintf("Expected I under no spatial pattern: %.3f", -1 / (nrow(mp) - 1)),
    mor(log((mp$filings + 0.5) / mp$expected_gdp), "log(filings / expected from GDP):"),
    mor(log((mp$fr + 0.5) / (sum(mp$fr) * mp$share_gdp)), "Robustness - filings + registrations:"),
    mor(log(mp$filings + 0.5), "Reference - log filings (not adjusted for GDP):"), "")

message("Done! Results in ", OUT, "; maps fig14-fig15 and curves fig16 in figures/")
