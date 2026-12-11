# =========================================================
# Boundaries of Beijing's 16 districts (Amap district API)
# Run:    source("scripts/geocoding/get_districts.R") from the project folder
# Output: data/intermediate/covariates_districts.csv
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!file.exists("amap_key.txt")) stop("amap_key.txt not found")
options(timeout = 15)
KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])

DISTRICTS <- c("东城区", "西城区", "朝阳区", "海淀区", "丰台区", "石景山区",
               "通州区", "大兴区", "昌平区", "顺义区", "房山区", "门头沟区",
               "怀柔区", "平谷区", "密云区", "延庆区")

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
for (d in DISTRICTS) {
  u <- paste0("https://restapi.amap.com/v3/config/district?key=", KEY,
              "&keywords=", enc(d), "&filter=110000&subdistrict=0&extensions=all")
  j <- call_amap(u)
  dd <- NULL
  if (!is.null(j)) for (x in j$districts) if (startsWith(s(x$adcode), "11")) { dd <- x; break }
  rows[[length(rows) + 1]] <- data.frame(
    name = d, adcode = if (is.null(dd)) "" else s(dd$adcode),
    polyline = if (is.null(dd)) "" else s(dd$polyline), stringsAsFactors = FALSE)
  message("  ", d, if (is.null(dd)) "  (not found)" else "")
  Sys.sleep(0.35)
}
df <- do.call(rbind, rows)
con <- file("data/intermediate/covariates_districts.csv", "w", encoding = "UTF-8")
cat("﻿", file = con)
write.csv(df, con, row.names = FALSE)
close(con)
message("\nDone.")
