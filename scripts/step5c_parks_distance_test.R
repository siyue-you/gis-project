# =========================================================
# Step 5c: global Monte Carlo test for tech parks (H1b), the same test step 4 runs for universities:
# median distance from filers to the nearest tech park, observed vs 999 CSR patterns (core six districts).
# Reads the saved step 4 and step 5 objects.
#
# Run:    Rscript scripts/step5c_parks_distance_test.R from the project folder
# Output: results/results_h1b_mc_test.csv
# =========================================================
suppressPackageStartupMessages(library(spatstat))
set.seed(6805)
NSIM <- 999

o4 <- readRDS("results/step4_objects.rds")   # X = filers, W = core six districts window
o5 <- readRDS("results/step5_objects.rds")   # P_all = tech parks
X <- o4$X; W <- o4$W; P <- o5$P_all

obs <- median(nncross(X, P)$dist)
sim <- replicate(NSIM, median(nncross(runifpoint(npoints(X), W), P)$dist))
p   <- (1 + sum(sim <= obs)) / (NSIM + 1)

res <- data.frame(version = sprintf("tech parks (%d)", npoints(P)),
                  observed_km = obs, csr_median_km = median(sim), p = p)
print(res)
write.csv(res, "results/results_h1b_mc_test.csv", row.names = FALSE)
message("Saved results/results_h1b_mc_test.csv")
