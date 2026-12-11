# =========================================================
# Covariates: locations of 42 universities / CAS institutes, and boundaries of
# Beijing and its 16 districts
# Run:    source("scripts/geocoding/get_covariates.R") from the project folder
# Input:  data/intermediate/covariate_queries.csv, amap_key.txt (not in the repository)
# Output: data/intermediate/covariates_univ.csv, data/intermediate/covariates_boundary.csv
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!file.exists("amap_key.txt")) stop("amap_key.txt not found")
if (!file.exists("data/intermediate/covariate_queries.csv")) stop("data/intermediate/covariate_queries.csv not found")

KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
qs <- read.csv("data/intermediate/covariate_queries.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

s <- function(v) if (is.null(v) || length(v) == 0 || is.list(v)) "" else as.character(v)
enc <- function(x) utils::URLencode(enc2utf8(x), reserved = TRUE)

fetch <- function(u) {
  con <- url(u, encoding = "UTF-8")
  txt <- tryCatch(readLines(con, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
  try(close(con), silent = TRUE)
  if (is.null(txt)) return(NULL)
  tryCatch(jsonlite::fromJSON(paste(txt, collapse = ""), simplifyVector = FALSE),
           error = function(e) NULL)
}
call_amap <- function(u) {
  for (i in 1:4) {
    j <- fetch(u)
    if (is.null(j)) { Sys.sleep(2); next }
    if (identical(s(j$status), "1")) return(j)
    code <- s(j$infocode)
    if (code == "10001") stop("Invalid key: check amap_key.txt")
    if (code %in% c("10003", "10044")) stop("Daily quota reached; re-run tomorrow")
    if (code %in% c("10014", "10019", "10020", "10021")) { Sys.sleep(2); next }
    return(j)
  }
  NULL
}
save_csv <- function(df, path) {
  con <- file(path, "w", encoding = "UTF-8")
  cat("﻿", file = con)
  write.csv(df, con, row.names = FALSE)
  close(con)
}

# ---------- 1. Universities and research institutes ----------
univ <- list()
for (i in seq_len(nrow(qs))) {
  u <- paste0("https://restapi.amap.com/v3/place/text?key=", KEY,
              "&keywords=", enc(qs$kw[i]), "&city=", enc("北京"),
              "&citylimit=true&offset=10&page=1&extensions=base")
  j <- call_amap(u)
  pois <- if (!is.null(j)) j$pois else list()
  pick <- NULL
  for (p in pois) if (grepl("高等院校|科研机构", s(p$type))) { pick <- p; break }
  if (is.null(pick) && length(pois) > 0) pick <- pois[[1]]
  univ[[i]] <- data.frame(
    name = qs$name[i], category = qs$category[i], narrow = qs$narrow[i],
    poi_name = if (is.null(pick)) "" else s(pick$name),
    district = if (is.null(pick)) "" else s(pick$adname),
    poi_type = if (is.null(pick)) "" else s(pick$type),
    location = if (is.null(pick)) "" else s(pick$location),
    stringsAsFactors = FALSE)
  Sys.sleep(0.35)
}
save_csv(do.call(rbind, univ), "data/intermediate/covariates_univ.csv")
message("Universities and institutes: ", nrow(qs), " done")

# ---------- 2. Boundaries of Beijing and its districts ----------
dist_url <- function(kw, sub) {
  paste0("https://restapi.amap.com/v3/config/district?key=", KEY,
         "&keywords=", enc(kw), "&subdistrict=", sub, "&extensions=all")
}
bj <- call_amap(dist_url("北京市", 1))
b0 <- bj$districts[[1]]
bounds <- list(data.frame(name = s(b0$name), level = s(b0$level), adcode = s(b0$adcode),
                          polyline = s(b0$polyline), stringsAsFactors = FALSE))
for (d in b0$districts) {
  dj <- call_amap(dist_url(s(d$adcode), 0))
  dd <- if (!is.null(dj) && length(dj$districts) > 0) dj$districts[[1]] else NULL
  bounds[[length(bounds) + 1]] <- data.frame(
    name = s(d$name), level = s(d$level), adcode = s(d$adcode),
    polyline = if (is.null(dd)) "" else s(dd$polyline), stringsAsFactors = FALSE)
  Sys.sleep(0.35)
}
save_csv(do.call(rbind, bounds), "data/intermediate/covariates_boundary.csv")
message("Boundaries: ", length(bounds), " done (Beijing + districts)")
message("\nDone.")
