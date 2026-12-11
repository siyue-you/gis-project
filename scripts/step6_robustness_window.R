# =========================================================
# Step 6: Robustness check with a larger window
#
# Window: six core districts + four near-suburban districts
#         (Dongcheng, Xicheng, Chaoyang, Haidian, Fengtai, Shijingshan
#          + Tongzhou, Daxing, Changping, Shunyi)
# Redoes the main tests from steps 4 and 5 in this window:
#   H1  median distance to nearest university vs. CSR (broad + narrow)
#       rhohat vs. distance to universities and to parks
#   M   model 1 (universities) vs. model 2 (universities + parks): LRT, AIC
#   H2  DCLF test of residual clustering under model 1 and model 2
#       (+ unique-location sensitivity under model 2)
#   Park table: observed vs. expected filers within 1 km of each park
#       (shows where the model under-predicts, e.g. the Yizhuang cluster)
#
# Run:    source("scripts/step6_robustness_window.R") after steps 4 and 5
# Output: results/results_step6_robustness.txt (written as the script runs), figures/
# =========================================================

NSIM  <- 999
RH_BW <- 0.5
RMAX  <- 5
set.seed(6805)
OUT <- "results/results_step6_robustness.txt"

suppressPackageStartupMessages({ library(sf); library(spatstat); library(ggplot2) })
dir.create("figures", showWarnings = FALSE)
cat("Step 6 robustness check: six core + four near-suburban districts\n\n", file = OUT)
say <- function(...) message(format(Sys.time(), "[%H:%M] "), ...)
rec <- function(...) cat(..., file = OUT, sep = "\n", append = TRUE)

# ---------- 1. Data ----------
firms <- read.csv("data/beijing_units_final.csv", fileEncoding = "UTF-8-BOM")
firms <- firms[!is.na(firms$lng_wgs84), ]
univ  <- read.csv("data/beijing_universities_wgs84.csv", fileEncoding = "UTF-8-BOM")
parks <- read.csv("data/beijing_parks_wgs84.csv", fileEncoding = "UTF-8-BOM")
dists <- st_read("data/beijing_districts_wgs84.geojson", quiet = TRUE)

UTM <- 32650
to_utm <- function(df) st_transform(st_as_sf(df, coords = c("lng_wgs84", "lat_wgs84"), crs = 4326), UTM)
firms_sf <- to_utm(firms); univ_sf <- to_utm(univ); parks_sf <- to_utm(parks)

win10 <- dists[dists$core6_plus_near, ] |> st_transform(UTM) |> st_make_valid() |>
  st_union() |> st_buffer(50) |> st_buffer(-50) |>
  st_simplify(preserveTopology = TRUE, dTolerance = 100)
firms_in <- st_filter(firms_sf, win10)

# ---------- 2. spatstat objects (km) ----------
W <- as.owin(win10)
unitname(W) <- c("metre", "metres")
W <- rescale(W, 1000, "km")

xy <- st_coordinates(firms_in) / 1000
X_raw <- ppp(xy[, 1], xy[, 2], window = W)
X <- X_raw
n_dup <- sum(duplicated(X))
if (n_dup > 0) {
  say("Jittering ", n_dup, " duplicated locations by up to 20 m")
  X <- rjitter(X, radius = 0.02, retry = TRUE)
}

bbox_win <- function(m) owin(range(m[, 1]) + c(-1, 1), range(m[, 2]) + c(-1, 1), unitname = "km")
uxy <- st_coordinates(univ_sf) / 1000
pxy <- st_coordinates(parks_sf) / 1000
U_all <- ppp(uxy[, 1], uxy[, 2], window = bbox_win(uxy))
U_nar <- U_all[univ$narrow == "是"]
P_all <- ppp(pxy[, 1], pxy[, 2], window = bbox_win(pxy))
D_all <- distfun(U_all); D_nar <- distfun(U_nar); Dp <- distfun(P_all)
# 256 x 256 pixels keeps the pixel size close to step 4's (about 0.3 km)
D_im  <- as.im(D_all, W = W, dimyx = 256)
Dp_im <- as.im(Dp,    W = W, dimyx = 256)

lambda_bar <- intensity(X)
say(sprintf("n = %d filers, area = %.0f km2, average intensity = %.3f per km2",
            npoints(X), area(W), lambda_bar))
rec(sprintf("n = %d filers (of %d in Beijing); %d duplicated locations jittered",
            npoints(X), nrow(firms_sf), n_dup),
    sprintf("area = %.0f km2; average intensity = %.3f per km2", area(W), lambda_bar), "")

# ---------- 3. Maps ----------
in_W <- function(P) P[inside.owin(P$x, P$y, W)]
png("figures/fig9_window10_map.png", width = 1800, height = 1600, res = 200)
plot(W, main = "Core six + near suburbs: filers (dots), universities (triangles), parks (squares)")
points(X, pch = 16, cex = 0.5, col = "#3B6EA8")
points(in_W(U_all), pch = 17, cex = 0.9, col = "#C0392B")
points(in_W(P_all), pch = 15, cex = 1.0, col = "#E67E22")
dev.off()

png("figures/fig10_window10_kernel.png", width = 1800, height = 1600, res = 200)
plot(density(X, sigma = 1), main = "Kernel intensity of filers, core six + near suburbs (sigma = 1 km)")
points(in_W(P_all), pch = 15, cex = 0.8, col = "white")
dev.off()

# ---------- 4. H1: global Monte Carlo test (median distance) ----------
mc_test <- function(Ux, label) {
  obs <- median(nncross(X, Ux)$dist)
  sim <- replicate(NSIM, median(nncross(runifpoint(npoints(X), W), Ux)$dist))
  p <- (1 + sum(sim <= obs)) / (NSIM + 1)
  sprintf("[%s] median distance to nearest university: observed %.2f km; CSR median %.2f km (95%%: %.2f-%.2f); one-sided p = %.3f",
          label, obs, median(sim), quantile(sim, 0.025), quantile(sim, 0.975), p)
}
say("H1 Monte Carlo tests...")
rec("--- H1: median distance test ---",
    mc_test(U_all, "broad (42)"), mc_test(U_nar, "narrow (PKU + Tsinghua)"), "")

# ---------- 5. rhohat with CSR envelopes ----------
rhohat_env <- function(Dfun, Dimg, xlab, colour, file) {
  dmax <- max(max(Dimg), max(Dfun(X))) + 2
  obs  <- rhohat(X, Dfun, bw = RH_BW, from = 0, to = dmax, jitter = FALSE)
  sims <- replicate(NSIM, as.numeric(
    rhohat(runifpoint(npoints(X), W), Dfun, bw = RH_BW, from = 0, to = dmax,
           jitter = FALSE, do.CI = FALSE)$rho))
  df <- data.frame(d = obs[[1]], obs = obs$rho,
                   lo = apply(sims, 1, quantile, 0.025, na.rm = TRUE),
                   hi = apply(sims, 1, quantile, 0.975, na.rm = TRUE))
  p <- ggplot(df, aes(d)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") +
    geom_hline(yintercept = lambda_bar, linetype = "dashed") +
    geom_line(aes(y = obs), colour = colour, linewidth = 1) +
    labs(x = xlab, y = "Estimated intensity (filers per km2)",
         title = "Core six + near suburbs: intensity of AI filers vs. distance",
         subtitle = sprintf("Line = observed; grey = 95%% pointwise envelope from %d CSR simulations; dashed = average", NSIM)) +
    theme_minimal()
  ggsave(file, p, width = 8, height = 5, dpi = 200)
  invisible(obs)
}
say("rhohat envelope: universities...")
rh_u <- rhohat_env(D_all, D_im, "Distance to nearest university / CAS institute (km)",
                   "#3B6EA8", "figures/fig11_window10_rhohat_univ.png")
say("rhohat envelope: parks...")
rh_p <- rhohat_env(Dp, Dp_im, "Distance to nearest tech park (km)",
                   "#E67E22", "figures/fig12_window10_rhohat_parks.png")

# ---------- 6. First-order models ----------
cc <- cor(log(as.vector(D_im$v) + 0.1), log(as.vector(Dp_im$v) + 0.1), use = "complete.obs")
fit1 <- ppm(X ~ log(D_im + 0.1))
fit2 <- ppm(X ~ log(D_im + 0.1) + log(Dp_im + 0.1))
lrt  <- anova(fit1, fit2, test = "LRT")
rec(sprintf("Correlation of log distances (universities vs parks): %.2f", cc), "",
    "--- Model 1: universities ---", capture.output(print(summary(fit1)$coefs.SE.CI)), "",
    "--- Model 2: universities + parks ---", capture.output(print(summary(fit2)$coefs.SE.CI)), "",
    "--- LRT ---", capture.output(print(lrt)),
    sprintf("AIC: model 1 = %.1f, model 2 = %.1f", AIC(fit1), AIC(fit2)), "")
say("Models fitted. AIC: model 1 = ", round(AIC(fit1), 1), ", model 2 = ", round(AIC(fit2), 1))

# ---------- 7. Which parks have more filers than the model predicts? ----------
lam1 <- predict(fit1, ngrid = 256)
lam2 <- predict(fit2, ngrid = 256)
X_u  <- unique(X_raw)
park_tab <- do.call(rbind, lapply(seq_len(npoints(P_all)), function(i) {
  if (!inside.owin(P_all$x[i], P_all$y[i], W)) return(NULL)
  Dk <- intersect.owin(disc(1, c(P_all$x[i], P_all$y[i])), W)
  data.frame(park = parks$name[i], scope = parks$scope[i],
             n_obs = npoints(X[Dk]), n_unique_loc = npoints(X_u[Dk]),
             exp_model1 = round(integral(lam1, domain = Dk), 2),
             exp_model2 = round(integral(lam2, domain = Dk), 2))
}))
park_tab$obs_over_exp2 <- round(park_tab$n_obs / park_tab$exp_model2, 2)
park_tab <- park_tab[order(-park_tab$obs_over_exp2), ]
write.csv(park_tab, "results/results_step6_parks_table.csv", row.names = FALSE, fileEncoding = "UTF-8")
rec("--- Filers within 1 km of each park: observed vs. expected ---",
    capture.output(print(park_tab, row.names = FALSE)), "")

# ---------- 8. H2: residual clustering (slowest part) ----------
say("DCLF under model 1 (slow)...")
dclf1 <- dclf.test(fit1, pcfinhom, lambda = fit1, nsim = NSIM,
                   rinterval = c(0.1, 2), verbose = FALSE)
rec("--- DCLF under model 1 (universities) ---", capture.output(print(dclf1)))

say("DCLF under model 2 (slow)...")
dclf2 <- dclf.test(fit2, pcfinhom, lambda = fit2, nsim = NSIM,
                   rinterval = c(0.1, 2), verbose = FALSE)
rec("--- DCLF under model 2 (universities + parks) ---", capture.output(print(dclf2)))

say("DCLF under model 2, unique locations only (slow)...")
fit2_u  <- ppm(X_u ~ log(D_im + 0.1) + log(Dp_im + 0.1))
dclf2_u <- dclf.test(fit2_u, pcfinhom, lambda = fit2_u, nsim = NSIM,
                     rinterval = c(0.1, 2), verbose = FALSE)
rec(sprintf("--- DCLF under model 2, unique locations (n = %d) ---", npoints(X_u)),
    capture.output(print(dclf2_u)))

say("Inhomogeneous PCF envelope under model 2 for the figure (slow)...")
env2 <- envelope(fit2, pcfinhom, lambda = fit2, nsim = NSIM,
                 r = seq(0, RMAX, length.out = 256), verbose = FALSE)
e2 <- as.data.frame(env2)
e2 <- e2[e2$r >= 0.1 & is.finite(e2$obs) & is.finite(e2$hi), ]
e2$ref <- if ("theo" %in% names(e2)) e2$theo else e2$mmean
p2 <- ggplot(e2, aes(r)) +
  geom_ribbon(aes(ymin = pmax(lo, 0.1), ymax = hi), fill = "grey80") +
  geom_line(aes(y = ref), linetype = "dashed", colour = "#C0392B") +
  geom_line(aes(y = obs), colour = "black", linewidth = 0.9) +
  scale_y_log10() +
  labs(x = "r (km)", y = "g(r), log scale",
       title = "Core six + near suburbs: inhomogeneous PCF vs. universities + parks null",
       subtitle = sprintf("Black = observed; grey = 95%% pointwise envelope (%d simulations); red dashed = expected under the null", NSIM)) +
  theme_minimal()
ggsave("figures/fig13_window10_pcfinhom.png", p2, width = 8, height = 5, dpi = 200)

# ---------- 9. Save ----------
saveRDS(list(X = X, X_raw = X_raw, W = W, U_all = U_all, P_all = P_all,
             rh_u = rh_u, rh_p = rh_p, fit1 = fit1, fit2 = fit2, lrt = lrt,
             park_tab = park_tab, dclf1 = dclf1, dclf2 = dclf2, dclf2_u = dclf2_u,
             env2 = env2), "results/step6_objects.rds")
say("Done! Results in results/results_step6_robustness.txt and results/results_step6_parks_table.csv; figures fig9-fig13")
