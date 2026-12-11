# =========================================================
# Step 5: Add tech parks as a second covariate
#
# Question: does proximity to tech parks explain the extra clustering
# (H2) that distance to universities could not?
#   fit1: log intensity ~ log distance to universities         (from step 4)
#   fit2: log intensity ~ log dist. to universities + log dist. to parks
# If fit2 fits better AND the inhomogeneous PCF under fit2 falls back inside
# the envelope, parks account for the residual clustering.
#
# Run:    source("scripts/step5_parks_analysis.R") after step 4
# Input:  results/step4_objects.rds, data/beijing_parks_wgs84.csv
# =========================================================

NSIM <- 999
RMAX <- 5
set.seed(6805)

suppressPackageStartupMessages({ library(sf); library(spatstat); library(ggplot2) })
dir.create("figures", showWarnings = FALSE)

# ---------- 1. Load step-4 objects and parks ----------
o <- readRDS("results/step4_objects.rds")
X <- unmark(o$X); W <- o$W; U_all <- o$U_all
D_all <- distfun(U_all)
D_im  <- as.im(D_all, W = W)

parks <- read.csv("data/beijing_parks_wgs84.csv", fileEncoding = "UTF-8-BOM")
pxy <- st_coordinates(st_transform(
  st_as_sf(parks, coords = c("lng_wgs84", "lat_wgs84"), crs = 4326), 32650)) / 1000
P_win <- owin(range(pxy[, 1]) + c(-1, 1), range(pxy[, 2]) + c(-1, 1), unitname = "km")
P_all <- ppp(pxy[, 1], pxy[, 2], window = P_win)
Dp    <- distfun(P_all)
Dp_im <- as.im(Dp, W = W)
message("Parks: ", npoints(P_all), " (", sum(inside.owin(P_all$x, P_all$y, W)), " inside the core-six window)")

# How much do the two covariates overlap?
cc <- cor(log(as.vector(D_im$v) + 0.1), log(as.vector(Dp_im$v) + 0.1), use = "complete.obs")
message(sprintf("Correlation between log distance to universities and to parks (over the window): %.2f", cc))

# ---------- 2. Map ----------
png("figures/fig6_points_universities_parks.png", width = 1600, height = 1400, res = 200)
plot(W, main = "AI filers (dots), universities (triangles), tech parks (squares)")
points(X, pch = 16, cex = 0.5, col = "#3B6EA8")
points(U_all[inside.owin(U_all$x, U_all$y, W)], pch = 17, cex = 0.9, col = "#C0392B")
points(P_all[inside.owin(P_all$x, P_all$y, W)], pch = 15, cex = 1.0, col = "#E67E22")
dev.off()

# ---------- 3. Intensity vs. distance to parks (with CSR envelope) ----------
Dp_max <- max(max(Dp_im), max(Dp(X))) + 1
rh_p <- rhohat(X, Dp, bw = 0.5, from = 0, to = Dp_max, jitter = FALSE)
message("Simulating ", NSIM, " CSR patterns for the parks rhohat envelope...")
sim_p <- replicate(NSIM, as.numeric(
  rhohat(runifpoint(npoints(X), W), Dp, bw = 0.5, from = 0, to = Dp_max,
         jitter = FALSE, do.CI = FALSE)$rho))
rhp_df <- data.frame(d = rh_p[[1]], obs = rh_p$rho,
                     lo = apply(sim_p, 1, quantile, 0.025, na.rm = TRUE),
                     hi = apply(sim_p, 1, quantile, 0.975, na.rm = TRUE))
p1 <- ggplot(rhp_df, aes(d)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") +
  geom_hline(yintercept = intensity(X), linetype = "dashed") +
  geom_line(aes(y = obs), colour = "#E67E22", linewidth = 1) +
  labs(x = "Distance to nearest tech park (km)", y = "Estimated intensity (filers per km2)",
       title = "Intensity of AI filers vs. distance to tech parks",
       subtitle = sprintf("Orange = observed; grey = 95%% pointwise envelope from %d CSR simulations; dashed = average", NSIM)) +
  theme_minimal()
ggsave("figures/fig7_rhohat_parks.png", p1, width = 8, height = 5, dpi = 200)

# ---------- 4. Compare first-order models ----------
fit1 <- ppm(X ~ log(D_im + 0.1))
fit2 <- ppm(X ~ log(D_im + 0.1) + log(Dp_im + 0.1))
message("\n--- Model 1: universities only ---"); print(summary(fit1)$coefs.SE.CI)
message("\n--- Model 2: universities + parks ---"); print(summary(fit2)$coefs.SE.CI)
lrt <- anova(fit1, fit2, test = "LRT")
message("\n--- Likelihood ratio test (does adding parks improve fit?) ---"); print(lrt)
message(sprintf("AIC: model 1 = %.1f, model 2 = %.1f", AIC(fit1), AIC(fit2)))

# ---------- 5. Residual clustering under model 2 ----------
message("\nInhomogeneous PCF envelope under model 2 (slow)...")
env2 <- envelope(fit2, pcfinhom, lambda = fit2, nsim = NSIM,
                 r = seq(0, RMAX, length.out = 256), verbose = FALSE)
message("Global DCLF test under model 2 over 0.1-2 km (slow)...")
dclf2 <- dclf.test(fit2, pcfinhom, lambda = fit2, nsim = NSIM,
                   rinterval = c(0.1, 2), verbose = FALSE)
print(dclf2)

e2 <- as.data.frame(env2)
e2 <- e2[e2$r >= 0.1 & is.finite(e2$obs) & is.finite(e2$hi), ]
ref <- if ("theo" %in% names(e2)) e2$theo else e2$mmean
p2 <- ggplot(e2, aes(r)) +
  geom_ribbon(aes(ymin = pmax(lo, 0.1), ymax = hi), fill = "grey80") +
  geom_line(aes(y = ref), linetype = "dashed", colour = "#C0392B") +
  geom_line(aes(y = obs), colour = "black", linewidth = 0.9) +
  scale_y_log10() +
  labs(x = "r (km)", y = "g(r), log scale",
       title = "Inhomogeneous PCF vs. universities + parks Poisson null",
       subtitle = sprintf("Black = observed; grey = 95%% pointwise envelope (%d simulations); red dashed = expected under the null", NSIM)) +
  theme_minimal()
ggsave("figures/fig8_pcfinhom_parks_zoom.png", p2, width = 8, height = 5, dpi = 200)

# ---------- 6. Save ----------
writeLines(c(
  sprintf("Correlation of log distances (universities vs parks): %.2f", cc), "",
  "--- Model 1 ---", capture.output(print(summary(fit1)$coefs.SE.CI)), "",
  "--- Model 2 ---", capture.output(print(summary(fit2)$coefs.SE.CI)), "",
  "--- LRT ---", capture.output(print(lrt)),
  sprintf("AIC: model 1 = %.1f, model 2 = %.1f", AIC(fit1), AIC(fit2)), "",
  "--- DCLF under model 2 ---", capture.output(print(dclf2))),
  "results/results_step5_parks.txt")
saveRDS(list(P_all = P_all, fit1 = fit1, fit2 = fit2, lrt = lrt, rh_p = rh_p,
             env2 = env2, dclf2 = dclf2), "results/step5_objects.rds")
message("\nDone! Results in results/results_step5_parks.txt; figures fig6-fig8 in figures/")
