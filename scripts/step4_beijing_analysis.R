# =========================================================
# Step 4: Formal assessment of the hypotheses (Beijing)
#
# H1 (first-order):  The intensity of generative-AI filers decreases with
#                    distance to universities / CAS institutes.
# H2 (second-order): After accounting for H1, filers still cluster with each
#                    other (agglomeration beyond proximity to universities).
#
# Window: Beijing's six core districts. Units: km (UTM zone 50N).
# Run:    source("scripts/step4_beijing_analysis.R") from the project folder
# Output: figures/ and results/
# =========================================================

NSIM  <- 999      # Monte Carlo simulations
RH_BW <- 0.5      # bandwidth (km) for rhohat
RMAX  <- 5        # max distance (km) for the PCF
set.seed(6805)

# ---------- 0. Packages ----------
pkgs <- c("sf", "spatstat", "ggplot2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressPackageStartupMessages({
  library(sf); library(spatstat); library(ggplot2)
})
dir.create("figures", showWarnings = FALSE)

# ---------- 1. Data ----------
firms <- read.csv("data/beijing_units_final.csv", fileEncoding = "UTF-8-BOM")
firms <- firms[!is.na(firms$lng_wgs84), ]
univ  <- read.csv("data/beijing_universities_wgs84.csv", fileEncoding = "UTF-8-BOM")
dists <- st_read("data/beijing_districts_wgs84.geojson", quiet = TRUE)

UTM <- 32650  # WGS 84 / UTM zone 50N, metres
firms_sf <- st_transform(st_as_sf(firms, coords = c("lng_wgs84", "lat_wgs84"), crs = 4326), UTM)
univ_sf  <- st_transform(st_as_sf(univ,  coords = c("lng_wgs84", "lat_wgs84"), crs = 4326), UTM)

# Window = union of the six core districts. The buffer out/in closes tiny
# slivers between district boundaries; simplify keeps spatstat fast.
core6 <- dists[dists$core6, ] |> st_transform(UTM) |> st_make_valid() |>
  st_union() |> st_buffer(50) |> st_buffer(-50) |> st_simplify(dTolerance = 50)
firms_core <- st_filter(firms_sf, core6)
message("Firms inside the six core districts: ", nrow(firms_core), " / ", nrow(firms_sf))

# ---------- 2. spatstat objects (km) ----------
W <- as.owin(core6)
unitname(W) <- c("metre", "metres")
W <- rescale(W, 1000, "km")

xy <- st_coordinates(firms_core) / 1000
X <- ppp(xy[, 1], xy[, 2], window = W, marks = factor(firms_core$type))
X_raw <- X
if (any(duplicated(X))) {
  message("Jittering ", sum(duplicated(X)), " duplicated locations by up to 20 m")
  X <- rjitter(X, radius = 0.02, retry = TRUE)
}

uxy <- st_coordinates(univ_sf) / 1000
U_win <- owin(range(uxy[, 1]) + c(-1, 1), range(uxy[, 2]) + c(-1, 1), unitname = "km")
U_all <- ppp(uxy[, 1], uxy[, 2], window = U_win)                      # broad: 42
U_nar <- U_all[univ$narrow == "是"]                                   # narrow: PKU + Tsinghua
D_all <- distfun(U_all)
D_nar <- distfun(U_nar)

lambda_bar <- intensity(unmark(X))
message(sprintf("n = %d, area = %.0f km2, average intensity = %.3f per km2",
                npoints(X), area(W), lambda_bar))

# ---------- 3. Initial evidence: point map + kernel intensity ----------
png("figures/fig1_points_universities.png", width = 1600, height = 1400, res = 200)
plot(W, main = "Generative-AI filers (dots) and universities/CAS institutes (triangles)")
points(unmark(X), pch = 16, cex = 0.6, col = "#3B6EA8")
points(U_all[inside.owin(U_all$x, U_all$y, W)], pch = 17, cex = 0.9, col = "#C0392B")
dev.off()

dens <- density(unmark(X), sigma = 1)   # 1 km Gaussian kernel
png("figures/fig2_kernel_intensity.png", width = 1600, height = 1400, res = 200)
plot(dens, main = "Kernel intensity of filers (sigma = 1 km, per km2)")
points(U_all[inside.owin(U_all$x, U_all$y, W)], pch = 17, cex = 0.7, col = "white")
dev.off()

# ---------- 4a. H1: intensity as a function of distance to universities ----------
# fixed grid so all curves line up; +1 km margin so every point falls inside
D_max  <- max(max(as.im(D_all, W = W)), max(D_all(X))) + 1
rh_obs <- rhohat(unmark(X), D_all, bw = RH_BW, from = 0, to = D_max, jitter = FALSE)
grid_d <- rh_obs[[1]]
message("Simulating ", NSIM, " CSR patterns for the rhohat envelope (a few minutes)...")
sim_rho <- replicate(NSIM, as.numeric(
  rhohat(runifpoint(npoints(X), W), D_all, bw = RH_BW, from = 0, to = D_max,
         jitter = FALSE, do.CI = FALSE)$rho))
rh_df <- data.frame(d = grid_d, obs = rh_obs$rho,
                    lo = apply(sim_rho, 1, quantile, 0.025, na.rm = TRUE),
                    hi = apply(sim_rho, 1, quantile, 0.975, na.rm = TRUE))
p_rho <- ggplot(rh_df, aes(d)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") +
  geom_hline(yintercept = lambda_bar, linetype = "dashed") +
  geom_line(aes(y = obs), colour = "#3B6EA8", linewidth = 1) +
  labs(x = "Distance to nearest university / CAS institute (km)",
       y = "Estimated intensity (filers per km2)",
       title = "H1: intensity of AI filers vs. distance to universities",
       subtitle = sprintf("Blue = observed; grey = 95%% pointwise envelope from %d CSR simulations; dashed = average intensity", NSIM)) +
  theme_minimal()
ggsave("figures/fig3_rhohat_envelope.png", p_rho, width = 8, height = 5, dpi = 200)

# Global Monte Carlo test: median distance to nearest university
mc_test <- function(Ux, label) {
  obs <- median(nncross(X, Ux)$dist)
  sim <- replicate(NSIM, median(nncross(runifpoint(npoints(X), W), Ux)$dist))
  p <- (1 + sum(sim <= obs)) / (NSIM + 1)
  message(sprintf("[%s] median distance: observed %.2f km; CSR median %.2f km (95%%: %.2f-%.2f); one-sided p = %.3f",
                  label, obs, median(sim), quantile(sim, 0.025), quantile(sim, 0.975), p))
  invisible(data.frame(version = label, observed_km = obs, csr_median_km = median(sim), p = p))
}
h1 <- rbind(mc_test(U_all, "broad (42)"), mc_test(U_nar, "narrow (PKU + Tsinghua)"))

# ---------- 4b. H2: clustering beyond proximity to universities ----------
# (i) Homogeneous benchmark: PCF vs. CSR
message("PCF envelope under CSR...")
env_csr <- envelope(unmark(X), pcf, nsim = NSIM, r = seq(0, RMAX, length.out = 256),
                    verbose = FALSE)
png("figures/fig4_pcf_csr.png", width = 1600, height = 1200, res = 200)
plot(env_csr, main = "PCF vs. CSR (homogeneous null)", legend = FALSE)
dev.off()

# (ii) Inhomogeneous null: Poisson process whose intensity depends on distance
#      to universities. If filers still exceed this envelope at short range,
#      they cluster beyond what proximity to universities explains.
D_im <- as.im(D_all, W = W)
fit <- ppm(unmark(X) ~ log(D_im + 0.1))
print(summary(fit)$coefs.SE.CI)
message("Inhomogeneous PCF envelope (this is the slowest step)...")
env_inh <- envelope(fit, pcfinhom, lambda = fit, nsim = NSIM,
                    r = seq(0, RMAX, length.out = 256), verbose = FALSE)
png("figures/fig5_pcfinhom.png", width = 1600, height = 1200, res = 200)
plot(env_inh, main = "Inhomogeneous PCF vs. distance-to-university Poisson null", legend = FALSE)
dev.off()

# (iii) Global test over 0.1-2 km (pointwise envelopes alone over-reject)
message("Global DCLF test over 0.1-2 km...")
dclf_inh <- dclf.test(fit, pcfinhom, lambda = fit, nsim = NSIM,
                      rinterval = c(0.1, 2), verbose = FALSE)
print(dclf_inh)

# (iv) Sensitivity: keep one point per exact location (subsidiaries assigned
#      to a parent's HQ share coordinates) and redo the global test
X_u <- unique(unmark(X_raw))
fit_u <- ppm(X_u ~ log(D_im + 0.1))
dclf_u <- dclf.test(fit_u, pcfinhom, lambda = fit_u, nsim = NSIM,
                    rinterval = c(0.1, 2), verbose = FALSE)
message("Sensitivity (unique locations, n = ", npoints(X_u), "):")
print(dclf_u)
writeLines(c(capture.output(print(dclf_inh)), "", "--- unique locations ---",
             capture.output(print(dclf_u))), "results/results_h2_dclf_test.txt")

# ---------- 5. Save results ----------
write.csv(h1, "results/results_h1_mc_test.csv", row.names = FALSE)
saveRDS(list(X = X, W = W, U_all = U_all, U_nar = U_nar, rh_obs = rh_obs,
             env_csr = env_csr, fit = fit, env_inh = env_inh,
             dclf_inh = dclf_inh, dclf_u = dclf_u),
        "results/step4_objects.rds")
message("\nDone! Figures are in the figures/ folder; results in results/results_h1_mc_test.csv, results/results_h2_dclf_test.txt and results/step4_objects.rds")
