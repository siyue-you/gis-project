# =========================================================
# Geocode Beijing filers with the Amap place-search API (GCJ-02 coordinates)
#
# Run:    source("scripts/geocoding/geocode_beijing.R") from the project folder
# Input:  data/intermediate/beijing_filings_units.csv, amap_key.txt (not in the repository)
# Output: data/intermediate/beijing_units_geocoded.csv
# Progress is saved every 20 firms; re-running resumes where it stopped.
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")

if (!file.exists("amap_key.txt")) {
  stop("amap_key.txt not found in the project folder")
}
if (!file.exists("data/intermediate/beijing_filings_units.csv")) {
  stop("data/intermediate/beijing_filings_units.csv not found")
}

KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
units <- read.csv("data/intermediate/beijing_filings_units.csv", fileEncoding = "UTF-8-BOM",
                  stringsAsFactors = FALSE)
OUT <- "data/intermediate/beijing_units_geocoded.csv"
COLS <- c("unit", "type", "method", "match", "poi_name", "poi_address",
          "district", "poi_type", "lng_gcj02", "lat_gcj02", "n_results",
          "candidates", "api_info")

# ---------- helpers ----------
s <- function(v) {
  if (is.null(v) || length(v) == 0 || is.list(v)) "" else as.character(v)
}
enc <- function(x) utils::URLencode(enc2utf8(x), reserved = TRUE)

fetch <- function(u) {
  con <- url(u, encoding = "UTF-8")
  txt <- tryCatch(readLines(con, warn = FALSE, encoding = "UTF-8"),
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
    code <- s(j$infocode)
    if (code == "10001") stop("Invalid key: check amap_key.txt")
    if (code == "10009") stop("Wrong key type: the key must be for the Web Service platform")
    if (code %in% c("10003", "10044")) stop("Daily quota reached; re-run tomorrow to resume")
    if (code %in% c("10014", "10019", "10020", "10021")) { Sys.sleep(2); next }
    return(j)
  }
  NULL
}

poi_url <- function(kw) {
  paste0("https://restapi.amap.com/v3/place/text?key=", KEY,
         "&keywords=", enc(kw), "&city=", enc("北京"),
         "&citylimit=true&offset=5&page=1&extensions=base")
}
geo_url <- function(addr) {
  paste0("https://restapi.amap.com/v3/geocode/geo?key=", KEY,
         "&address=", enc(addr), "&city=", enc("北京"))
}

core_name <- function(x) {
  x <- gsub("（[^）]*）|\\([^)]*\\)", "", x)
  gsub("北京市|北京|中国|有限责任公司|股份有限公司|有限公司|集团|科技|信息|技术|网络|发展|软件", "", x)
}
is_match <- function(unit, poi) {
  core <- core_name(unit)
  nchar(core) >= 2 && grepl(substr(core, 1, 2), poi, fixed = TRUE)
}

empty_row <- function(u) {
  r <- as.list(setNames(rep("", length(COLS)), COLS))
  r$unit <- u
  r$type <- units$type[units$unit == u][1]
  r
}

save_progress <- function(done, results) {
  new <- if (length(results)) do.call(rbind, lapply(results, function(r)
    as.data.frame(r[COLS], stringsAsFactors = FALSE))) else NULL
  all <- rbind(done, new)
  con <- file(OUT, "w", encoding = "UTF-8")
  writeChar("﻿", con, eos = NULL)
  write.csv(all, con, row.names = FALSE)
  close(con)
  all
}

# ---------- main loop ----------
done <- if (file.exists(OUT)) {
  read.csv(OUT, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE,
           colClasses = "character")
} else {
  as.data.frame(setNames(replicate(length(COLS), character(0), simplify = FALSE), COLS))
}
todo <- setdiff(units$unit, done$unit)
message(nrow(units), " firms; ", nrow(done), " already done; ", length(todo), " to query")

results <- list()
tryCatch({
  for (k in seq_along(todo)) {
    u <- todo[k]
    row <- empty_row(u)
    j <- call_amap(poi_url(u))
    pois <- if (!is.null(j)) j$pois else NULL

    if (length(pois) > 0) {
      p <- pois[[1]]
      ll <- strsplit(s(p$location), ",")[[1]]
      row$method <- "poi"
      row$poi_name <- s(p$name)
      row$poi_address <- s(p$address)
      row$district <- s(p$adname)
      row$poi_type <- s(p$type)
      row$lng_gcj02 <- if (length(ll) == 2) ll[1] else ""
      row$lat_gcj02 <- if (length(ll) == 2) ll[2] else ""
      row$n_results <- s(j$count)
      top <- pois[seq_len(min(3, length(pois)))]
      row$candidates <- paste(vapply(top, function(q) paste0(s(q$name), "@", s(q$adname)), ""),
                              collapse = " | ")
      row$match <- if (is_match(u, row$poi_name)) "名称吻合" else "需人工核对"
    } else {
      g <- call_amap(geo_url(u))
      if (!is.null(g) && length(g$geocodes) > 0) {
        gg <- g$geocodes[[1]]
        ll <- strsplit(s(gg$location), ",")[[1]]
        row$method <- paste0("geocode:", s(gg$level))
        row$poi_address <- s(gg$formatted_address)
        row$district <- s(gg$district)
        row$lng_gcj02 <- if (length(ll) == 2) ll[1] else ""
        row$lat_gcj02 <- if (length(ll) == 2) ll[2] else ""
        row$match <- "需人工核对"
      } else {
        row$method <- "未找到"
        row$api_info <- if (!is.null(j)) s(j$info) else "请求失败"
      }
    }

    results[[length(results) + 1]] <- row
    Sys.sleep(0.35)
    if (k %% 20 == 0 || k == length(todo)) {
      save_progress(done, results)
      message("Progress: ", nrow(done) + k, " / ", nrow(units))
    }
  }
}, error = function(e) {
  save_progress(done, results)
  stop(conditionMessage(e), "\n(Results so far are saved; re-run to resume.)")
})

final <- read.csv(OUT, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
message("\nDone. Results in ", OUT)
print(table(final$method))
print(table(final$match))
