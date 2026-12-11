# =========================================================
# Tech park locations (and a corrected coordinate for Kegu 1st Street, Yizhuang)
# Run:    source("scripts/geocoding/get_parks.R") from the project folder
# Input:  data/intermediate/park_queries.csv, amap_key.txt (not in the repository)
# Output: data/intermediate/parks_raw.csv
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!file.exists("amap_key.txt")) stop("amap_key.txt not found")
if (!file.exists("data/intermediate/park_queries.csv")) stop("data/intermediate/park_queries.csv not found")
options(timeout = 15)
KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
qs <- read.csv("data/intermediate/park_queries.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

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
  u <- paste0("https://restapi.amap.com/v3/place/text?key=", KEY,
              "&keywords=", enc(qs$kw[i]), "&city=", enc("北京"),
              "&citylimit=true&offset=5&page=1&extensions=base")
  j <- call_amap(u)
  pois <- if (!is.null(j)) j$pois else list()
  top <- pois[seq_len(min(3, length(pois)))]
  for (k in seq_along(top)) {
    p <- top[[k]]
    rows[[length(rows) + 1]] <- data.frame(
      name = qs$name[i], kw = qs$kw[i], scope = qs$scope[i], rank = k,
      poi_name = s(p$name), district = s(p$adname), poi_type = s(p$type),
      location = s(p$location), stringsAsFactors = FALSE)
  }
  if (length(top) == 0) rows[[length(rows) + 1]] <- data.frame(
    name = qs$name[i], kw = qs$kw[i], scope = qs$scope[i], rank = 0,
    poi_name = "", district = "", poi_type = "", location = "", stringsAsFactors = FALSE)
  message("  ", qs$name[i], if (length(top) == 0) "  (not found)" else "")
  Sys.sleep(0.35)
}
df <- do.call(rbind, rows)
con <- file("data/intermediate/parks_raw.csv", "w", encoding = "UTF-8")
cat("﻿", file = con)
write.csv(df, con, row.names = FALSE)
close(con)
message("\nDone.")
