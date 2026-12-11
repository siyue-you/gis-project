# =========================================================
# Round 8 (2026-12-07): add registry results collected on 12/7 to beijing_units_final.csv
#   1. Feidu Technology: registered address confirmed on Shengfang Road (Daxing Economic
#      Development Zone). The name-based match had picked up a store in Haidian, so the
#      firm is re-geocoded at its registered address (registered address first, the same
#      rule used for 58.com). Core six districts: 193 -> 192 filers; the larger window still
#      has 244 (Daxing is one of the four near-suburban districts).
#   2. Five firms located by name without a registered address: the address is added;
#      coordinates unchanged (same building complex or road segment).
#   3. Shichuang Mengjian: the 12/7 registered address differs from the 11/12 one (a cluster
#      registration). The 11/12 coordinates are kept (closer to its 2026-06-25 filing);
#      the change is recorded in the note column.
#
# Run:    source("scripts/geocoding/geocode_round8.R") from the project folder
# Input:  amap_key.txt (not in the repository), data/beijing_units_final.csv,
#         data/intermediate/yizhuang29_registry_dec7.csv
# Backup: data/intermediate/beijing_units_final_before_round8.csv
# Afterwards, re-run steps 4-8 (they all read beijing_units_final.csv).
# =========================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
for (f in c("amap_key.txt", "data/beijing_units_final.csv", "data/intermediate/yizhuang29_registry_dec7.csv"))
  if (!file.exists(f)) stop(f, " not found (run from the project folder)")
options(timeout = 15)

FINAL  <- "data/beijing_units_final.csv"
BACKUP <- "data/intermediate/beijing_units_final_before_round8.csv"
FEIDU  <- "北京飞渡科技股份有限公司"
FEIDU_REG   <- "北京市大兴区盛坊路5号院6号楼8层801-1"
FEIDU_QUERY <- "北京市大兴区盛坊路5号院6号楼"

# ---------- Coordinate conversion: GCJ-02 (Amap) -> WGS-84 ----------
tr_lat <- function(x, y) {
  r <- -100 + 2 * x + 3 * y + 0.2 * y * y + 0.1 * x * y + 0.2 * sqrt(abs(x))
  r <- r + (20 * sin(6 * x * pi) + 20 * sin(2 * x * pi)) * 2 / 3
  r <- r + (20 * sin(y * pi) + 40 * sin(y / 3 * pi)) * 2 / 3
  r + (160 * sin(y / 12 * pi) + 320 * sin(y * pi / 30)) * 2 / 3
}
tr_lng <- function(x, y) {
  r <- 300 + x + 2 * y + 0.1 * x * x + 0.1 * x * y + 0.1 * sqrt(abs(x))
  r <- r + (20 * sin(6 * x * pi) + 20 * sin(2 * x * pi)) * 2 / 3
  r <- r + (20 * sin(x * pi) + 40 * sin(x / 3 * pi)) * 2 / 3
  r + (150 * sin(x / 12 * pi) + 300 * sin(x / 30 * pi)) * 2 / 3
}
wgs_to_gcj <- function(lng, lat) {
  a <- 6378245.0; ee <- 0.00669342162296594323
  dlat <- tr_lat(lng - 105, lat - 35); dlng <- tr_lng(lng - 105, lat - 35)
  rad <- lat / 180 * pi; m <- 1 - ee * sin(rad)^2; sm <- sqrt(m)
  c(lng + dlng * 180 / (a / sm * cos(rad) * pi),
    lat + dlat * 180 / ((a * (1 - ee)) / (m * sm) * pi))
}
gcj_to_wgs <- function(lng, lat) {           # iterative inverse, error < 1e-9 degrees
  w <- c(lng, lat)
  for (k in 1:50) {
    d <- wgs_to_gcj(w[1], w[2]) - c(lng, lat)
    w <- w - d
    if (max(abs(d)) < 1e-9) break
  }
  w
}
dist_m <- function(lng1, lat1, lng2, lat2) { # great-circle distance (m)
  r <- pi / 180
  a <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lng2 - lng1) * r / 2)^2
  2 * 6371000 * asin(sqrt(a))
}

# ---------- Amap geocoding (URL not printed on errors; it contains the key) ----------
KEY <- trimws(readLines("amap_key.txt", warn = FALSE)[1])
s <- function(v) if (is.null(v) || length(v) == 0 || is.list(v)) "" else as.character(v)
enc <- function(x) utils::URLencode(enc2utf8(x), reserved = TRUE)
fetch <- function(u) {
  con <- url(u, encoding = "UTF-8")
  txt <- tryCatch(suppressWarnings(readLines(con, warn = FALSE, encoding = "UTF-8")), error = function(e) NULL)
  try(close(con), silent = TRUE)
  if (is.null(txt)) return(NULL)
  tryCatch(jsonlite::fromJSON(paste(txt, collapse = ""), simplifyVector = FALSE), error = function(e) NULL)
}
geocode_amap <- function(addr) {
  u <- paste0("https://restapi.amap.com/v3/geocode/geo?key=", KEY, "&address=", enc(addr), "&city=", enc("北京"))
  for (i in 1:4) {
    j <- fetch(u)
    if (!is.null(j) && identical(s(j$status), "1") && length(j$geocodes) > 0) return(j$geocodes[[1]])
    Sys.sleep(2)
  }
  NULL
}

# ---------- Read data (all as character, so number formats are unchanged on write) ----------
df  <- read.csv(FINAL, fileEncoding = "UTF-8-BOM", colClasses = "character", check.names = FALSE)
reg <- read.csv("data/intermediate/yizhuang29_registry_dec7.csv", fileEncoding = "UTF-8-BOM",
                colClasses = "character", check.names = FALSE)
if (!all(c(FEIDU, reg$unit) %in% df$unit)) stop("Some firm names are not in beijing_units_final.csv; data unchanged")

i <- which(df$unit == FEIDU)
if (df$geocode_source[i] == "r8_registered") {
  message("Feidu is already r8_registered: this script has run before; data unchanged.")
} else {
  g <- geocode_amap(FEIDU_QUERY)
  if (is.null(g)) stop("No result from Amap (network or key problem); data unchanged")
  ll <- as.numeric(strsplit(s(g$location), ",")[[1]])
  message(sprintf("Amap result: %s | district: %s | precision: %s | GCJ-02: %s",
                  s(g$formatted_address), s(g$district), s(g$level), s(g$location)))
  if (s(g$district) != "大兴区") stop("Returned district is not Daxing (possibly a wrong match); data unchanged")
  w <- gcj_to_wgs(ll[1], ll[2])
  moved <- dist_m(as.numeric(df$lng_wgs84[i]), as.numeric(df$lat_wgs84[i]), w[1], w[2])

  if (!file.exists(BACKUP)) file.copy(FINAL, BACKUP)

  # 1. Feidu: re-geocode at the registered address
  df$geocode_source[i]     <- "r8_registered"
  df$matched_name[i]       <- s(g$formatted_address)
  df$district[i]           <- "大兴区"
  df$registered_address[i] <- FEIDU_REG
  df$note[i] <- sprintf("原按名称匹配到海淀银科大厦门店；2026-12-07 工商信息确认注册地址在大兴盛坊路（大兴经济开发区），按注册地址重新定位（高德精度：%s），移动约 %.1f km",
                        s(g$level), moved / 1000)
  df$lng_gcj02[i] <- sprintf("%.6f", ll[1]); df$lat_gcj02[i] <- sprintf("%.6f", ll[2])
  df$lng_wgs84[i] <- sprintf("%.6f", w[1]);  df$lat_wgs84[i] <- sprintf("%.6f", w[2])

  # 2. Five name-based firms: add the registered address only
  add_note <- function(old, new) ifelse(old == "", new, paste0(old, "；", new))
  for (u in reg$unit) {
    k <- which(df$unit == u)
    if (df$registered_address[k] == "") {
      df$registered_address[k] <- reg$registered_address_dec7[reg$unit == u]
      df$note[k] <- add_note(df$note[k], "注册地址 2026-12-07 补查（工商信息）；坐标按名称匹配，与注册地址同一楼院/路段，未改")
    }
  }

  # 3. Shichuang Mengjian: record the address change; coordinates unchanged
  k <- which(df$unit == "北京师创梦见科技有限公司")
  df$note[k] <- add_note(df$note[k], paste0("2026-12-07 复查：注册地址已变更为", reg$registered_address_dec7[reg$unit == "北京师创梦见科技有限公司"],
                                             "；坐标保留 11/12 查到的地址（更接近 2026-06-25 备案时）"))

  # Write back in the original format: UTF-8 with BOM, CRLF, quotes only where needed (unchanged rows stay identical)
  q <- function(x) ifelse(grepl('[",\r\n]', x), paste0('"', gsub('"', '""', x, fixed = TRUE), '"'), x)
  out <- c(paste(q(names(df)), collapse = ","),
           vapply(seq_len(nrow(df)), function(r) paste(q(unlist(df[r, ], use.names = FALSE)), collapse = ","), ""))
  con <- file(FINAL, open = "wb")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8(paste0(paste(out, collapse = "\r\n"), "\r\n")))), con)
  close(con)
  message(sprintf("\nUpdated %s (backup: %s)", FINAL, BACKUP))
  message(sprintf("Feidu: Haidian -> Daxing, WGS-84 %.6f, %.6f, moved about %.1f km", w[1], w[2], moved / 1000))
}

# ---------- Check: filers in the core six districts ----------
core6_names <- c("东城区", "西城区", "朝阳区", "海淀区", "丰台区", "石景山区")
message(sprintf("Core six districts: %d filers (expected 192); all: %d", sum(df$district %in% core6_names), nrow(df)))
message("Next: re-run steps 4-8 (bash scripts/rerun_all.sh)")
