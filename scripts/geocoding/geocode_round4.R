# =========================================================
# Round 4: re-query the remaining 61 firms by short brand name
# Run:    source("scripts/geocoding/geocode_round4.R") from the project folder
# Input:  data/intermediate/round4_queries.csv, amap_key.txt (not in the repository)
# Output: data/intermediate/round4_candidates.csv
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!file.exists("amap_key.txt")) stop("amap_key.txt not found")
if (!file.exists("data/intermediate/round4_queries.csv")) stop("data/intermediate/round4_queries.csv not found")

KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
qs <- read.csv("data/intermediate/round4_queries.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
OUT <- "data/intermediate/round4_candidates.csv"
TYPES <- "170000|140000|130000|120000"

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

poi_url <- function(kw) {
  paste0("https://restapi.amap.com/v3/place/text?key=", KEY,
         "&keywords=", enc(kw), "&types=", enc(TYPES), "&city=", enc("北京"),
         "&citylimit=true&offset=10&page=1&extensions=base")
}
geo_url <- function(addr) {
  paste0("https://restapi.amap.com/v3/geocode/geo?key=", KEY,
         "&address=", enc(addr), "&city=", enc("北京"))
}

rows <- list()
add <- function(...) rows[[length(rows) + 1]] <<- list(...)

message(nrow(qs), " firms to query")
for (i in seq_len(nrow(qs))) {
  u <- qs$unit[i]
  if (nzchar(qs$addr[i])) {
    g <- call_amap(geo_url(qs$addr[i]))
    gg <- if (!is.null(g) && length(g$geocodes) > 0) g$geocodes[[1]] else NULL
    add(unit = u, query = "addr", rank = "1", name = qs$addr[i],
        address = if (is.null(gg)) "" else s(gg$formatted_address),
        district = if (is.null(gg)) "" else s(gg$district),
        type = if (is.null(gg)) "" else paste0("level:", s(gg$level)),
        location = if (is.null(gg)) "" else s(gg$location))
  }
  if (nzchar(qs$kw[i])) {
    j <- call_amap(poi_url(qs$kw[i]))
    pois <- if (!is.null(j)) j$pois else NULL
    if (length(pois) == 0) {
      add(unit = u, query = "kw", rank = "0", name = "", address = "", district = "", type = "", location = "")
    } else {
      for (k in seq_along(pois)) {
        p <- pois[[k]]
        add(unit = u, query = "kw", rank = as.character(k), name = s(p$name), address = s(p$address),
            district = s(p$adname), type = s(p$type), location = s(p$location))
      }
    }
  }
  Sys.sleep(0.35)
  if (i %% 20 == 0) message("Progress: ", i, " / ", nrow(qs))
}

df <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
con <- file(OUT, "w", encoding = "UTF-8")
cat("﻿", file = con)
write.csv(df, con, row.names = FALSE)
close(con)
message("\nDone. Results in ", OUT)
