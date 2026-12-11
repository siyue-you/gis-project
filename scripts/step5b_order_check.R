# =========================================================
# Step 5b: Does the order of covariates matter?
#
# Step 5 added parks AFTER universities. That order can make universities
# look "primary" and parks look "extra". Here we fit four models in both
# windows and compare them symmetrically:
#   null : ~ 1                         (CSR)
#   univ : ~ log dist. to universities (= model 1)
#   parks: ~ log dist. to parks        (new)
#   both : ~ univ + parks              (= model 2)
# The total improvement in fit (null -> both) is split into the part unique
# to universities, the part unique to parks, and the part they share.
# No simulations, so it runs in under a minute.
#
# Run:    source("scripts/step5b_order_check.R") after steps 4 and 6
# Input:  results/step4_objects.rds, results/step6_objects.rds
# Output: results/results_step5b_order.txt
# =========================================================

suppressPackageStartupMessages(library(spatstat))
OUT <- "results/results_step5b_order.txt"
cat("Step 5b: universities vs. parks, fitted in both orders\n\n", file = OUT)

report <- function(label, X, W, U_all, P_all, dimyx = NULL) {
  D_im  <- as.im(distfun(U_all), W = W, dimyx = dimyx)
  Dp_im <- as.im(distfun(P_all), W = W, dimyx = dimyx)
  cv <- list(D_im = D_im, Dp_im = Dp_im)
  f <- list(null  = ppm(X ~ 1, data = cv),
            univ  = ppm(X ~ log(D_im + 0.1), data = cv),
            parks = ppm(X ~ log(Dp_im + 0.1), data = cv),
            both  = ppm(X ~ log(D_im + 0.1) + log(Dp_im + 0.1), data = cv))

  ll <- sapply(f, function(m) as.numeric(logLik(m)))
  ai <- sapply(f, AIC)
  dv <- 2 * (ll - ll[["null"]])               # improvement over CSR
  uniq_u <- dv[["both"]] - dv[["parks"]]      # = LRT for adding universities to parks
  uniq_p <- dv[["both"]] - dv[["univ"]]       # = LRT for adding parks to universities
  shared <- dv[["univ"]] + dv[["parks"]] - dv[["both"]]
  pct <- function(x) 100 * x / dv[["both"]]
  tu <- "log(D_im + 0.1)"; tp <- "log(Dp_im + 0.1)"

  lines <- c(
    sprintf("=== %s: n = %d filers, area = %.0f km2 ===", label, npoints(X), area(W)), "",
    sprintf("%-22s %8s %22s", "Model", "AIC", "Deviance drop vs CSR"),
    sprintf("%-22s %8.1f %22.1f",
            c("CSR (null)", "universities only", "parks only", "universities + parks"), ai, dv),
    "",
    "Coefficients on log distance (doubling the distance multiplies intensity by 2^b):",
    sprintf("  universities only:     universities %.2f", coef(f$univ)[[tu]]),
    sprintf("  parks only:            parks %.2f", coef(f$parks)[[tp]]),
    sprintf("  universities + parks:  universities %.2f, parks %.2f",
            coef(f$both)[[tu]], coef(f$both)[[tp]]),
    "",
    sprintf("Adding parks to a universities-only model: deviance drop %.1f (step 5/6 LRT)", uniq_p),
    sprintf("Adding universities to a parks-only model: deviance drop %.1f", uniq_u),
    "",
    sprintf("Split of the total improvement over CSR (%.1f):", dv[["both"]]),
    sprintf("  unique to universities: %6.1f (%4.1f%%)", uniq_u, pct(uniq_u)),
    sprintf("  unique to parks:        %6.1f (%4.1f%%)", uniq_p, pct(uniq_p)),
    sprintf("  shared:                 %6.1f (%4.1f%%)", shared, pct(shared)),
    "", "")
  cat(lines, sep = "\n", file = OUT, append = TRUE)
  cat(lines, sep = "\n")
}

o4 <- readRDS("results/step4_objects.rds")
o6 <- readRDS("results/step6_objects.rds")

# Core six: same pixel grid as step 5 (default), so AIC should match 872.0 / 657.4
report("Core six districts (main analysis)", unmark(o4$X), o4$W, o4$U_all, o6$P_all)
# Core six + near suburbs: same 256 x 256 grid as step 6
report("Core six + near suburbs (robustness)", o6$X, o6$W, o6$U_all, o6$P_all, dimyx = 256)

message("Done! Results in ", OUT)
