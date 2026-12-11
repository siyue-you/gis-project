# =========================================================
# Round 2: re-query the 117 firms not matched in round 1
# Run:    source("scripts/geocoding/geocode_round2.R") from the project folder
# Input:  data/intermediate/round2_queries.csv, amap_key.txt (not in the repository)
# Output: data/intermediate/round2_candidates.csv
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!file.exists("amap_key.txt")) stop("amap_key.txt not found")
if (!file.exists("data/intermediate/round2_queries.csv")) stop("data/intermediate/round2_queries.csv not found")

KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
qs <- read.csv("data/intermediate/round2_queries.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
OUT <- "data/intermediate/round2_candidates.csv"
# Keep company, science/education, government and office-building POI types; drop restaurants, hotels and shops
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

save_all <- function(rows) {
  df <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  con <- file(OUT, "w", encoding = "UTF-8")
  writeChar("﻿", con, eos = NULL)
  write.csv(df, con, row.names = FALSE)
  close(con)
}

rows <- list()
message(nrow(qs), " firms to query, two queries each")
for (i in seq_len(nrow(qs))) {
  for (qcol in c("q_full", "q_short")) {
    kw <- qs[[qcol]][i]
    j <- call_amap(poi_url(kw))
    pois <- if (!is.null(j)) j$pois else NULL
    if (length(pois) == 0) {
      rows[[length(rows) + 1]] <- list(unit = qs$unit[i], query = qcol, rank = "0",
        name = "", address = "", district = "", type = "", location = "")
    } else {
      for (k in seq_along(pois)) {
        p <- pois[[k]]
        rows[[length(rows) + 1]] <- list(unit = qs$unit[i], query = qcol, rank = as.character(k),
          name = s(p$name), address = s(p$address), district = s(p$adname),
          type = s(p$type), location = s(p$location))
      }
    }
    Sys.sleep(0.35)
  }
  if (i %% 20 == 0 || i == nrow(qs)) {
    save_all(rows)
    message("Progress: ", i, " / ", nrow(qs))
  }
}
message("\nDone. Results in ", OUT)
