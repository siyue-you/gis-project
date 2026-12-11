# =========================================================
# Geocoding check: reverse-geocode all 249 points with the Amap API
# Run:    source("scripts/geocoding/validate_geocodes.R") from the project folder
# Input:  data/beijing_units_final.csv, amap_key.txt (not in the repository)
# Output: data/intermediate/regeo_check.csv
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!file.exists("amap_key.txt")) stop("amap_key.txt not found")
options(timeout = 15)
KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
firms <- read.csv("data/beijing_units_final.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

s <- function(v) if (is.null(v) || length(v) == 0 || is.list(v)) "" else as.character(v)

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

first_item <- function(lst) if (is.list(lst) && length(lst) > 0 && is.list(lst[[1]])) lst[[1]] else NULL

# Query each coordinate once (some firms share an address)
cache <- new.env()
regeo <- function(lng, lat) {
  if (is.na(lng) || is.na(lat)) return(NULL)
  loc <- sprintf("%.6f,%.6f", lng, lat)
  if (!is.null(cache[[loc]])) return(cache[[loc]])
  u <- paste0("https://restapi.amap.com/v3/geocode/regeo?key=", KEY,
              "&location=", loc, "&extensions=all&radius=300&roadlevel=0")
  j  <- call_amap(u)
  rg <- if (!is.null(j)) j$regeocode else NULL
  ac <- if (!is.null(rg)) rg$addressComponent else NULL
  sn <- if (!is.null(ac)) ac$streetNumber else NULL
  aoi  <- if (!is.null(rg)) first_item(rg$aois) else NULL
  pois <- if (!is.null(rg) && is.list(rg$pois)) rg$pois else list()
  pois <- pois[seq_len(min(5, length(pois)))]
  out <- data.frame(
    ok = !is.null(rg),
    formatted = s(rg$formatted_address), district = s(ac$district),
    township = s(ac$township), street = s(sn$street), number = s(sn$number),
    street_dist = s(sn$distance), aoi = s(aoi$name), aoi_dist = s(aoi$distance),
    nearby_pois = paste(vapply(pois, function(p) paste0(s(p$name), "(", s(p$distance), "m)"),
                               character(1)), collapse = "; "),
    stringsAsFactors = FALSE)
  assign(loc, out, envir = cache)
  Sys.sleep(0.35)
  out
}

empty <- data.frame(ok = FALSE, formatted = "", district = "", township = "", street = "",
                    number = "", street_dist = "", aoi = "", aoi_dist = "", nearby_pois = "",
                    stringsAsFactors = FALSE)
rows <- vector("list", nrow(firms))
for (i in seq_len(nrow(firms))) {
  r <- regeo(firms$lng_gcj02[i], firms$lat_gcj02[i])
  if (is.null(r)) r <- empty
  rows[[i]] <- cbind(data.frame(unit = firms$unit[i], geocode_source = firms$geocode_source[i],
                                lng_gcj02 = firms$lng_gcj02[i], lat_gcj02 = firms$lat_gcj02[i],
                                stringsAsFactors = FALSE), r)
  if (i %% 25 == 0) message("  ", i, " / ", nrow(firms))
}
df <- do.call(rbind, rows)

con <- file("data/intermediate/regeo_check.csv", "w", encoding = "UTF-8")
cat("﻿", file = con)
write.csv(df, con, row.names = FALSE)
close(con)
message("\nDone: ", sum(df$ok), " / ", nrow(df), " points reverse-geocoded; results in data/intermediate/regeo_check.csv")
