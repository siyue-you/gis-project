# =========================================================
# Round 5: geocode the registered addresses of 63 firms (from corporate registry records)
# Run:    source("scripts/geocoding/geocode_round5.R") from the project folder
# Input:  data/intermediate/round5_addresses.csv, amap_key.txt (not in the repository)
# Output: data/intermediate/round5_geocoded.csv
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!file.exists("amap_key.txt")) stop("amap_key.txt not found")
if (!file.exists("data/intermediate/round5_addresses.csv")) stop("data/intermediate/round5_addresses.csv not found")
options(timeout = 15)
KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
qs <- read.csv("data/intermediate/round5_addresses.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

s <- function(v) if (is.null(v) || length(v) == 0 || is.list(v)) "" else as.character(v)
enc <- function(x) utils::URLencode(enc2utf8(x), reserved = TRUE)

# On errors, do not print the URL (it contains the key)
fetch <- function(u) {
  con <- url(u, encoding = "UTF-8")
  txt <- tryCatch(suppressWarnings(readLines(con, warn = FALSE, encoding = "UTF-8")),
                  error = function(e) NULL)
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
    Sys.sleep(2)
  }
  NULL
}

rows <- list()
for (i in seq_len(nrow(qs))) {
  u <- paste0("https://restapi.amap.com/v3/geocode/geo?key=", KEY,
              "&address=", enc(qs$addr_query[i]), "&city=", enc("北京"))
  j <- call_amap(u)
  g <- if (!is.null(j) && length(j$geocodes) > 0) j$geocodes[[1]] else NULL
  rows[[i]] <- data.frame(
    unit = qs$unit[i], addr_query = qs$addr_query[i],
    formatted = if (is.null(g)) "" else s(g$formatted_address),
    district = if (is.null(g)) "" else s(g$district),
    level = if (is.null(g)) "" else s(g$level),
    location = if (is.null(g)) "" else s(g$location),
    stringsAsFactors = FALSE)
  if (i %% 10 == 0) message("Progress: ", i, " / ", nrow(qs))
  Sys.sleep(0.35)
}
df <- do.call(rbind, rows)
con <- file("data/intermediate/round5_geocoded.csv", "w", encoding = "UTF-8")
cat("﻿", file = con)
write.csv(df, con, row.names = FALSE)
close(con)
message("\nDone.")
