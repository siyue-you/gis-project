# =========================================================
# Step 8c: Redraw the Hypothesis Testing figures in one consistent style
#   fig3_rhohat_univ_v2.png    filers per km2 vs. distance to universities (H1a)
#   fig7_rhohat_parks_v2.png   filers per km2 vs. distance to tech parks (H1b)
#   fig8_pcf_model2_v2.png     pair correlation under model 2 (H2)
#
# Same estimates as steps 4 and 5. The PCF envelope is read from the saved
# objects. The CSR range for the two intensity curves was not saved, so it is
# simulated again here (999 patterns, same settings as steps 4 and 5).
#
# Run: Rscript scripts/step8c_test_figures.R from the project folder (reads saved results only)
# =========================================================

NSIM  <- 999
RH_BW <- 0.5      # rhohat bandwidth (km), as in steps 4 and 5
set.seed(6805)

pkgs <- c("spatstat", "ggplot2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressPackageStartupMessages({ library(spatstat); library(ggplot2) })
dir.create("figures", showWarnings = FALSE)

# ---------- Style (same colours as the maps) ----------
COL <- c(univ = "#eb6834", park = "#1baf7a", excess = "#c2185b")
INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#8a8984"; BAND <- "#dddbd4"

theme_fig <- theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold", size = 13, colour = INK),
        plot.subtitle = element_text(size = 9.5, colour = INK2, margin = margin(b = 8)),
        plot.caption = element_text(size = 7.5, colour = MUTED, hjust = 0, lineheight = 1.15),
        plot.title.position = "plot", plot.caption.position = "plot",
        axis.title = element_text(size = 9, colour = INK2),
        axis.text = element_text(size = 8.5, colour = INK2),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#ecebe6", linewidth = 0.4),
        strip.text = element_text(face = "bold", size = 10, colour = INK, hjust = 0),
        plot.margin = margin(10, 14, 10, 10))

o4 <- readRDS("results/step4_objects.rds")
o5 <- readRDS("results/step5_objects.rds")
X <- unmark(o4$X); W <- o4$W
lambda_bar <- intensity(X)

# =========================================================
# 1. Filers per km2 vs. distance (H1a, H1b)
# =========================================================
rho_curve <- function(D) {
  D_max <- max(max(as.im(D, W = W)), max(D(X))) + 1
  rh  <- rhohat(X, D, bw = RH_BW, from = 0, to = D_max, jitter = FALSE)
  sim <- replicate(NSIM, as.numeric(
    rhohat(runifpoint(npoints(X), W), D, bw = RH_BW, from = 0, to = D_max,
           jitter = FALSE, do.CI = FALSE)$rho))
  data.frame(d = rh[[1]], obs = rh$rho,
             lo = apply(sim, 1, quantile, 0.025, na.rm = TRUE),
             hi = apply(sim, 1, quantile, 0.975, na.rm = TRUE))
}

# Distances (km) where the observed curve is above the CSR range, for the text
above_ranges <- function(d, x, y, hi) {
  a <- d[[y]] > d[[hi]]; r <- rle(a); e <- cumsum(r$lengths); s <- e - r$lengths + 1
  k <- which(r$values)
  if (!length(k)) return("nowhere")
  paste(sprintf("%.1f-%.1f km", d[[x]][s[k]], d[[x]][e[k]]), collapse = ", ")
}

plot_rho <- function(df, colour, xlab, title, subtitle, file, xmax = 10) {
  df <- df[df$d <= xmax, ]
  pk <- df[which.max(df$obs), ]
  lab_x <- 0.72 * xmax
  p <- ggplot(df, aes(d)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = BAND) +
    geom_ribbon(aes(ymin = hi, ymax = pmax(obs, hi)), fill = colour, alpha = 0.22) +
    geom_hline(yintercept = lambda_bar, linetype = "22", colour = INK2, linewidth = 0.4) +
    geom_line(aes(y = obs), colour = colour, linewidth = 1.1) +
    annotate("text", x = pk$d + 0.25, y = pk$obs, label = "Filers (observed)",
             hjust = 0, vjust = 0.5, size = 3.2, colour = colour, fontface = "bold") +
    annotate("text", x = lab_x, y = df$hi[which.min(abs(df$d - lab_x))],
             label = "Range under CSR (95%)", hjust = 0.5, vjust = -0.6, size = 3, colour = INK2) +
    scale_x_continuous(breaks = seq(0, xmax, 2), expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(x = xlab, y = "Filers per km²", title = title, subtitle = subtitle,
         caption = paste0("Grey band: middle 95% of ", NSIM, " patterns simulated under complete spatial randomness (CSR). ",
                          "Shaded: where filers exceed that range.\nDashed line: average for the whole area (", sprintf("%.2f", lambda_bar), " per km²). Kernel-smoothed estimate (bandwidth 0.5 km). Six core districts.")) +
    theme_fig
  ggsave(file, p, width = 8, height = 4.6, dpi = 300, bg = "white")
  message("Saved ", file)
}

message("Simulating the CSR range for distance to universities (", NSIM, " patterns, a few minutes)...")
ru <- rho_curve(distfun(o4$U_all))
message("  universities: filers above the CSR range at ", above_ranges(ru, "d", "obs", "hi"))
plot_rho(ru, COL[["univ"]], "Distance to the nearest university or CAS institute (km)",
         "Filers are densest close to universities",
         "Generative AI filers per km² at each distance from the nearest university or CAS institute",
         "figures/fig3_rhohat_univ_v2.png")

message("Simulating the CSR range for distance to tech parks (", NSIM, " patterns, a few minutes)...")
rp <- rho_curve(distfun(o5$P_all))
message("  tech parks: filers above the CSR range at ", above_ranges(rp, "d", "obs", "hi"))
plot_rho(rp, COL[["park"]], "Distance to the nearest tech park (km)",
         "Filers are densest right next to tech parks",
         "Generative AI filers per km² at each distance from the nearest tech park",
         "figures/fig7_rhohat_parks_v2.png")

# =========================================================
# 2. Pair correlation under model 2 (H2)
# =========================================================
fmt_p <- function(p) if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)
e <- as.data.frame(o5$env2)
pc <- data.frame(r = e$r, obs = e$obs, lo = e$lo, hi = e$hi)
pc <- pc[pc$r >= 0.1 & pc$r <= 3 & is.finite(pc$obs) & is.finite(pc$hi), ]
message("  model 2: observed above the simulated range at ", above_ranges(pc, "r", "obs", "hi"))
message(sprintf("  model 2: smallest pair correlation between 0.1 and 2 km = %.2f",
                min(pc$obs[pc$r <= 2])))
gap <- pc[pc$r <= 2, ]

p_pcf <- ggplot(pc, aes(r)) +
  geom_ribbon(aes(ymin = pmax(lo, 0.1), ymax = hi), fill = BAND) +
  geom_ribbon(data = gap, aes(ymin = 1, ymax = pmax(obs, 1)), fill = COL[["excess"]], alpha = 0.28) +
  geom_hline(yintercept = 1, linetype = "22", colour = INK2, linewidth = 0.4) +
  geom_line(aes(y = obs), colour = INK, linewidth = 0.9) +
  annotate("text", x = 0.3, y = 33, label = "Shaded: gap the DCLF test adds up (0.1-2 km)",
           hjust = 0, vjust = 1, size = 3, colour = COL[["excess"]], fontface = "bold") +
  annotate("text", x = 3, y = 0.6, label = "1 = as many neighbors\nas the model predicts",
           hjust = 1, vjust = 0.5, size = 2.9, colour = INK2, lineheight = 0.95) +
  annotate("text", x = 2.95, y = 0.13, label = "Grey: middle 95% of 999 simulations",
           hjust = 1, size = 2.9, colour = INK2) +
  annotate("text", x = 3, y = 33, label = sprintf("DCLF test: %s", fmt_p(o5$dclf2$p.value)),
           hjust = 1, vjust = 1, size = 3.3, colour = INK, fontface = "bold") +
  scale_y_log10(breaks = c(0.1, 0.3, 1, 3, 10, 30), labels = c("0.1", "0.3", "1", "3", "10", "30")) +
  scale_x_continuous(breaks = 0:3) +
  coord_cartesian(ylim = c(0.1, 40)) +
  labs(x = "Distance between filers (km)", y = "Pair correlation (log scale)",
       title = "Filers have more neighbors than universities and parks predict",
       subtitle = "Pair correlation of filers compared with 999 patterns simulated from model 2 (universities + parks)",
       caption = paste0("Black line: observed pair correlation. Grey band: middle 95% of 999 patterns simulated from model 2. ",
                        "Shaded: gap between the observed curve and 1\nover the 0.1-2 km range of the DCLF test. Six core districts.")) +
  theme_fig
ggsave("figures/fig8_pcf_model2_v2.png", p_pcf, width = 8, height = 4.6, dpi = 300, bg = "white")
message("Saved figures/fig8_pcf_model2_v2.png")
