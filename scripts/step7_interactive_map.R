# =========================================================
# Step 7: Interactive maps for the showcase (Leaflet)
#
# Map A  maps/map_explained.html
#   Filers coloured by how far the density around them exceeds what
#   model 2 (universities + parks, larger window as in step 6) predicts.
#   Rule for each filer: count the OTHER filers within 1 km and compare
#   with the model-2 expected count in the same disc (the same idea as
#   the step-6 park table, but centred on each filer).
#   1 km zones around universities and parks: hover to highlight,
#   click for observed vs. predicted. Every group can be switched on/off
#   in the layer control (top right).
#
# Map B  maps/map_time.html
#   A month slider (with a Play button) that adds filers in the order of
#   their first filing date. Colour = before / after the Moshu World
#   filing service station opened (first filing training on 2026-04-24).
#
# Run:    source("scripts/step7_interactive_map.R") from the project folder (no simulations)
# Input:  data/beijing_units_final.csv, data/beijing_universities_wgs84.csv,
#         data/beijing_parks_wgs84.csv, data/beijing_districts_wgs84.geojson;
#         optional popup text: data/filer_descriptions.csv, data/place_descriptions.csv
# Output: maps/map_explained.html, maps/map_time.html,
#         results/results_step7_point_labels.csv
# Note:   model 2 is refitted here on the final data, so expected counts can
#         differ slightly from the step 6 park table.
# =========================================================

RADIUS_KM   <- 1      # radius of the zones and of each filer's disc (km)
RATIO_MID   <- 2      # observed / predicted above this = "more than predicted"
RATIO_HIGH  <- 5      # above this = "far more than predicted"
MIN_OTHERS  <- 3      # need at least this many neighbours before a filer is flagged
CENTER_DATE <- as.Date("2026-04-24")   # first filing training at the Moshu World service station
set.seed(6805)

# Colours (same as the step 8 static maps)
COL_FILER <- "#2a78d6"   # filers / "explained by the model"
COL_UNIV  <- "#eb6834"   # universities (hollow triangles)
COL_PARK  <- "#1baf7a"   # tech parks (hollow squares)
COL_MID   <- "#8e6bd1"   # 2-5x predicted
COL_HIGH  <- "#c2185b"   # over 5x predicted; also "after the service station opened"
COL_OUT   <- "#9e9e9e"   # outside the analysis window

# ---------- 0. Packages ----------
pkgs <- c("sf", "spatstat", "leaflet", "htmlwidgets", "htmltools")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressPackageStartupMessages({
  library(sf); library(spatstat); library(leaflet); library(htmlwidgets); library(htmltools)
})
dir.create("maps", showWarnings = FALSE)

# ---------- 1. Data ----------
firms <- read.csv("data/beijing_units_final.csv", fileEncoding = "UTF-8-BOM")
firms <- firms[!is.na(firms$lng_wgs84), ]
firms$first_filing <- as.Date(firms$first_filing, format = "%Y/%m/%d")
stopifnot(!any(is.na(firms$first_filing)))
univ  <- read.csv("data/beijing_universities_wgs84.csv", fileEncoding = "UTF-8-BOM")
parks <- read.csv("data/beijing_parks_wgs84.csv", fileEncoding = "UTF-8-BOM")
dists <- st_read("data/beijing_districts_wgs84.geojson", quiet = TRUE)

# English descriptions for the popups (optional; matched by Chinese name, order unchanged)
read_opt <- function(f) if (file.exists(f)) read.csv(f, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE) else NULL
add_desc <- function(df, key, desc, key_desc, cols) {
  i <- if (is.null(desc)) rep(NA_integer_, nrow(df)) else match(df[[key]], desc[[key_desc]])
  for (v in cols) {
    df[[v]] <- if (is.null(desc)) "" else desc[[v]][i]
    df[[v]][is.na(df[[v]])] <- ""
  }
  df
}
fdesc <- read_opt("data/filer_descriptions.csv")
pdesc <- read_opt("data/place_descriptions.csv")
if (is.null(fdesc)) message("data/filer_descriptions.csv not found: filer popups will show models only")
firms <- add_desc(firms, "unit", fdesc, "unit", c("name_en", "sector", "desc_en"))
univ  <- add_desc(univ,  "name", pdesc, "name", c("name_en", "desc_en"))
parks <- add_desc(parks, "name", pdesc, "name", c("name_en", "desc_en"))
message(sprintf("Filers with an English description: %d of %d", sum(firms$desc_en != ""), nrow(firms)))

UTM <- 32650
to_km <- function(df) st_coordinates(st_transform(
  st_as_sf(df, coords = c("lng_wgs84", "lat_wgs84"), crs = 4326), UTM)) / 1000
fxy <- to_km(firms); uxy <- to_km(univ); pxy <- to_km(parks)

# Same window as step 6: six core + four near-suburban districts
win10 <- dists[dists$core6_plus_near, ] |> st_transform(UTM) |> st_make_valid() |>
  st_union() |> st_buffer(50) |> st_buffer(-50) |>
  st_simplify(preserveTopology = TRUE, dTolerance = 100)
W <- as.owin(win10)
unitname(W) <- c("metre", "metres")
W <- rescale(W, 1000, "km")

in_W  <- inside.owin(fxy[, 1], fxy[, 2], W)
X_raw <- ppp(fxy[in_W, 1], fxy[in_W, 2], window = W)
X <- if (any(duplicated(X_raw))) rjitter(X_raw, radius = 0.02, retry = TRUE) else X_raw

# ---------- 2. Refit model 2 and predict its intensity ----------
bbox_win <- function(m) owin(range(m[, 1]) + c(-1, 1), range(m[, 2]) + c(-1, 1), unitname = "km")
U_all <- ppp(uxy[, 1], uxy[, 2], window = bbox_win(uxy))
P_all <- ppp(pxy[, 1], pxy[, 2], window = bbox_win(pxy))
D_im  <- as.im(distfun(U_all), W = W, dimyx = 256)
Dp_im <- as.im(distfun(P_all), W = W, dimyx = 256)
fit2  <- ppm(X ~ log(D_im + 0.1) + log(Dp_im + 0.1))
lam2  <- predict(fit2, ngrid = 256)
message("Model 2 (universities + parks), refitted in the larger window:")
print(round(coef(fit2), 3))

# ---------- 3. Observed vs. predicted around each filer, university and park ----------
# n = filers (inside the window) within RADIUS_KM of the centre
# e = model-2 expected number of filers in the same disc (clipped to the window)
obs_exp <- function(cx, cy) {
  if (!inside.owin(cx, cy, W)) return(c(n = NA, e = NA))
  Dk <- intersect.owin(disc(RADIUS_KM, c(cx, cy)), W)
  d  <- sqrt((fxy[in_W, 1] - cx)^2 + (fxy[in_W, 2] - cy)^2)
  c(n = sum(d <= RADIUS_KM), e = integral(lam2, domain = Dk))
}
fe <- t(mapply(obs_exp, fxy[, 1], fxy[, 2]))
firms$n_others   <- fe[, "n"] - 1            # do not count the filer itself
firms$n_expected <- fe[, "e"]
firms$ratio      <- firms$n_others / firms$n_expected
firms$status <- with(firms, ifelse(is.na(ratio), "outside",
                ifelse(n_others >= MIN_OTHERS & ratio > RATIO_HIGH, "high",
                ifelse(n_others >= MIN_OTHERS & ratio > RATIO_MID,  "mid", "explained"))))

ue <- t(mapply(obs_exp, uxy[, 1], uxy[, 2])); univ$n_obs  <- ue[, "n"]; univ$n_exp  <- ue[, "e"]
pe <- t(mapply(obs_exp, pxy[, 1], pxy[, 2])); parks$n_obs <- pe[, "n"]; parks$n_exp <- pe[, "e"]

ms <- which(grepl("模数世界", parks$name))
firms$dist_moshu_km <- sqrt((fxy[, 1] - pxy[ms, 1])^2 + (fxy[, 2] - pxy[ms, 2])^2)
firms$near_moshu    <- firms$dist_moshu_km <= RADIUS_KM
firms$after_center  <- firms$first_filing >= CENTER_DATE

# ---------- 4. Console summary + CSV ----------
message(sprintf("\nFilers inside the window: %d of %d", sum(in_W), nrow(firms)))
print(table(factor(firms$status, levels = c("explained", "mid", "high", "outside"))))
hi <- firms[firms$status == "high", c("unit", "district", "n_others", "n_expected", "ratio")]
hi$n_expected <- round(hi$n_expected, 2); hi$ratio <- round(hi$ratio, 1)
message(sprintf("\nFilers with more than %gx the predicted number of neighbours:", RATIO_HIGH))
print(hi[order(-hi$ratio), ], row.names = FALSE)

message(sprintf("\nTiming: filers within %g km of Moshu World, before vs. after %s", RADIUS_KM, CENTER_DATE))
tab <- table(near_moshu = firms$near_moshu, after_center = firms$after_center)
print(tab)
ft <- fisher.test(tab, alternative = "greater")
print(ft)
sh_before <- mean(firms$near_moshu[!firms$after_center])   # share of new Beijing filers near Moshu World
sh_after  <- mean(firms$near_moshu[firms$after_center])

out <- firms[, c("unit", "type", "district", "first_filing", "n_others", "n_expected",
                 "ratio", "status", "dist_moshu_km", "after_center")]
out$n_expected <- round(out$n_expected, 3); out$ratio <- round(out$ratio, 2)
out$dist_moshu_km <- round(out$dist_moshu_km, 2)
write.csv(out, "results/results_step7_point_labels.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 5. Shared map pieces ----------
core_ll <- dists[dists$core6, ]
near_ll <- dists[dists$core6_plus_near & !dists$core6, ]

svg_icon <- function(svg, size) makeIcon(
  iconUrl = paste0("data:image/svg+xml;charset=UTF-8,", utils::URLencode(svg, reserved = TRUE)),
  iconWidth = size, iconHeight = size, iconAnchorX = size / 2, iconAnchorY = size / 2)
icon_univ  <- svg_icon(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="16" height="16"><polygon points="8,2 15,14 1,14" fill="white" fill-opacity="0.75" stroke="%s" stroke-width="2"/></svg>', COL_UNIV), 15)
icon_park  <- svg_icon(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="16" height="16"><rect x="2.5" y="2.5" width="11" height="11" fill="white" fill-opacity="0.75" stroke="%s" stroke-width="2"/></svg>', COL_PARK), 15)
icon_moshu <- svg_icon(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="24" height="24"><polygon points="12,1 15,9 23,9 17,14 19,22 12,17 5,22 7,14 1,9 9,9" fill="%s" stroke="white" stroke-width="1.5"/></svg>', COL_HIGH), 24)
pop_opt <- popupOptions(maxWidth = 380)

base_map <- function() {
  leaflet() |>
    addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Grey basemap") |>
    addProviderTiles(providers$Esri.WorldStreetMap, group = "Street basemap") |>
    addPolygons(data = core_ll, color = "#555555", weight = 1.2, fill = FALSE,
                label = ~name, group = "District borders") |>
    addPolygons(data = near_ll, color = "#888888", weight = 1, dashArray = "4 4", fill = FALSE,
                label = ~name, group = "District borders") |>
    addScaleBar(position = "bottomright") |>
    setView(lng = 116.42, lat = 39.93, zoom = 10)
}

# --- English labels ---
type_en <- c("民企" = "Private firm", "国企/央企" = "State-owned enterprise",
             "高校/科研院所" = "University / research institute",
             "政府机关/事业单位" = "Government / public institution", "外企" = "Foreign firm")
dist_en <- c("东城区" = "Dongcheng", "西城区" = "Xicheng", "朝阳区" = "Chaoyang", "海淀区" = "Haidian",
             "丰台区" = "Fengtai", "石景山区" = "Shijingshan", "通州区" = "Tongzhou", "大兴区" = "Daxing",
             "昌平区" = "Changping", "顺义区" = "Shunyi", "门头沟区" = "Mentougou", "房山区" = "Fangshan",
             "怀柔区" = "Huairou", "平谷区" = "Pinggu", "密云区" = "Miyun", "延庆区" = "Yanqing")
en_or <- function(x, dict) ifelse(x %in% names(dict), unname(dict[x]), x)

# --- University and park popups ---
place_head <- function(name, name_en, desc, extra) {
  title <- ifelse(name_en == "", htmlEscape(name), sprintf("%s (%s)", htmlEscape(name_en), htmlEscape(name)))
  sprintf("<b>%s</b><br>%s<span style='color:#666'>%s</span>", title,
          ifelse(desc == "", "", paste0(htmlEscape(desc), "<br>")), extra)
}
zone_popup <- function(head, n, e) ifelse(is.na(n),
  paste0(head, "<br>Outside the analysis window"),
  sprintf("%s<br>Filers within %g km: <b>%d</b><br>Predicted by model 2: <b>%.1f</b><br>Observed / predicted: <b>%.1f&times;</b>",
          head, RADIUS_KM, as.integer(n), e, n / e))
univ$popup  <- zone_popup(place_head(univ$name, univ$name_en, univ$desc_en,
                                     ifelse(univ$category == "中科院研究所", "CAS research institute", "Double First-Class university")),
                          univ$n_obs, univ$n_exp)
parks$popup <- zone_popup(place_head(parks$name, parks$name_en, parks$desc_en, "Tech park"), parks$n_obs, parks$n_exp)

# --- Moshu World: possible reasons for the cluster (Jeff's suggestion, 11/24 OH) ---
moshu_story <- paste0(
  "<hr style='margin:6px 0'><b>Why might filers cluster here?</b>",
  "<ul style='margin:4px 0 4px 16px;padding:0'>",
  "<li>Since 2024, Beijing E-Town has offered &yen;100 million a year in compute vouchers to AI firms operating in the zone.</li>",
  "<li>A model-filing service station opened here and held its first filing-compliance training on 24 April 2026; qualifying firms that complete filing can receive a &yen;1 million reward.</li>",
  "<li>In July 2026 the zone launched an instant subsidy platform for model vouchers.</li>",
  "<li>By mid-October 2026, firms in E-Town had filed 49 models in total.</li></ul>",
  sprintf("<b>What the data show:</b> %.1f%% of new Beijing filers registered within %g km of here before the station opened, versus %.1f%% after (one-sided Fisher test, p = %.3f; exploratory test).<br>",
          100 * sh_before, RADIUS_KM, 100 * sh_after, ft$p.value),
  "<i>The timing is consistent with local promotion but does not prove it: firms may register here for subsidies while working elsewhere, or cluster for ordinary agglomeration reasons.</i><br>",
  "<span style='font-size:11px'>Sources: ",
  "<a href='https://kfqgw.beijing.gov.cn/zwgkkfq/2024zcwj/202608/W020260826569730189158.doc' target='_blank'>compute vouchers</a> &middot; ",
  "<a href='https://news.zol.com.cn/1173/11730673.html' target='_blank'>service station</a> &middot; ",
  "<a href='https://www.stdaily.com/web/gdxw/2026-07/15/content_547656.html' target='_blank'>model vouchers</a> &middot; ",
  "<a href='https://www.beijing.gov.cn/ywdt/gzdt/202610/t20261015_4903579.html' target='_blank'>49 models</a></span>")
parks$popup[ms] <- paste0(parks$popup[ms], moshu_story)

# --- Filer popups ---
l2 <- ifelse(firms$name_en != "" & firms$sector != "",
             paste0(htmlEscape(firms$name_en), " &middot; ", htmlEscape(firms$sector)),
             ifelse(firms$name_en != "", htmlEscape(firms$name_en), htmlEscape(firms$sector)))
l2 <- ifelse(l2 == "", "", paste0("<span style='color:#444'>", l2, "</span><br>"))
l3 <- ifelse(firms$desc_en == "", "", paste0(htmlEscape(firms$desc_en), "<br>"))
firms$popup_short <- sprintf("<b>%s</b><br>%s%s<span style='color:#666'>%s &middot; %s &middot; first filing %s</span>",
  htmlEscape(firms$unit), l2, l3, en_or(firms$type, type_en), en_or(firms$district, dist_en),
  format(firms$first_filing))
firms$popup <- sprintf("%s<br>Models: %s<br>%s", firms$popup_short, htmlEscape(firms$models),
  ifelse(is.na(firms$ratio), "Outside the analysis window",
         sprintf("Other filers within %g km: %d &middot; predicted: %.1f (%.1f&times;)",
                 RADIUS_KM, as.integer(firms$n_others), firms$n_expected, firms$ratio)))

# ---------- 6. Map A: what the model explains ----------
pal <- c(explained = COL_FILER, mid = COL_MID, high = COL_HIGH, outside = COL_OUT)
grp <- c(explained = "Filers: explained by the model",
         mid       = "Filers: 2-5x predicted",
         high      = "Filers: over 5x predicted",
         outside   = "Filers: outside the window")

mA <- base_map() |>
  addCircles(data = univ, lng = ~lng_wgs84, lat = ~lat_wgs84, radius = RADIUS_KM * 1000,
             color = COL_UNIV, weight = 1, opacity = 0.7, fillOpacity = 0.05,
             highlightOptions = highlightOptions(weight = 3, fillOpacity = 0.25, bringToFront = TRUE),
             label = ~name, popup = ~popup, popupOptions = pop_opt, group = "University 1 km zones") |>
  addCircles(data = parks, lng = ~lng_wgs84, lat = ~lat_wgs84, radius = RADIUS_KM * 1000,
             color = COL_PARK, weight = 1, opacity = 0.8, fillOpacity = 0.06,
             highlightOptions = highlightOptions(weight = 3, fillOpacity = 0.3, bringToFront = TRUE),
             label = ~name, popup = ~popup, popupOptions = pop_opt, group = "Tech park 1 km zones")

for (s in names(grp)) {
  d <- firms[firms$status == s, ]
  if (nrow(d) == 0) next
  mA <- mA |> addCircleMarkers(data = d, lng = ~lng_wgs84, lat = ~lat_wgs84,
    radius = if (s == "high") 6 else 4.5, stroke = TRUE, color = "white", weight = 1,
    fillColor = pal[[s]], fillOpacity = 0.9, label = ~unit, popup = ~popup, popupOptions = pop_opt,
    group = grp[[s]])
}

mA <- mA |>
  addMarkers(data = univ, lng = ~lng_wgs84, lat = ~lat_wgs84, icon = icon_univ,
             label = ~ifelse(name_en == "", name, name_en), popup = ~popup, popupOptions = pop_opt,
             group = "Universities & CAS institutes") |>
  addMarkers(data = parks, lng = ~lng_wgs84, lat = ~lat_wgs84, icon = icon_park,
             label = ~ifelse(name_en == "", name, name_en), popup = ~popup, popupOptions = pop_opt,
             group = "Tech parks") |>
  addLegend(position = "bottomleft", colors = unname(pal), opacity = 1,
            labels = c(sprintf("Up to %gx (or fewer than %d)", RATIO_MID, MIN_OTHERS),
                       sprintf("%g-%gx", RATIO_MID, RATIO_HIGH),
                       sprintf("Over %gx", RATIO_HIGH),
                       "Outside the window"),
            title = sprintf("Filers within %g km,<br>vs. model 2 prediction", RADIUS_KM)) |>
  addLayersControl(baseGroups = c("Grey basemap", "Street basemap"),
                   overlayGroups = c(unname(grp), "Universities & CAS institutes", "Tech parks",
                                     "University 1 km zones", "Tech park 1 km zones", "District borders"),
                   options = layersControlOptions(collapsed = TRUE)) |>
  hideGroup(c("University 1 km zones", "Tech park 1 km zones", grp[["outside"]]))

# ---------- 7. Map B: month slider ----------
tl <- data.frame(lat = firms$lat_wgs84, lng = firms$lng_wgs84,
                 ym = format(firms$first_filing, "%Y-%m"),
                 after = firms$after_center, near = firms$near_moshu,
                 popup = firms$popup_short)
tl <- tl[order(firms$first_filing), ]
months <- format(seq(as.Date(format(min(firms$first_filing), "%Y-%m-01")),
                     as.Date(format(max(firms$first_filing), "%Y-%m-01")), by = "month"), "%Y-%m")

js_slider <- r"---(
function(el, x, data) {
  var map = this;
  var rows = HTMLWidgets.dataframeToD3(data.df);
  var months = [].concat(data.months);
  var centerMonth = String(data.center_month);
  var radius = Number(data.radius);
  var colBefore = String(data.col_before), colAfter = String(data.col_after);
  var colUi = String(data.col_ui);
  var layer = L.layerGroup().addTo(map);
  var markers = rows.map(function(r) {
    var m = L.circleMarker([r.lat, r.lng], {
      radius: r.near ? 6 : 4.5, weight: 1, color: '#ffffff',
      fillColor: r.after ? colAfter : colBefore, fillOpacity: 0.9
    });
    m.bindPopup(r.popup, {maxWidth: 380});
    return m;
  });
  var label, slider, play, timer = null;
  var box = L.control({position: 'bottomleft'});
  box.onAdd = function() {
    var div = L.DomUtil.create('div');
    div.style.cssText = 'background:rgba(255,255,255,0.94);padding:6px 10px;border-radius:5px;' +
      'box-shadow:0 1px 4px rgba(0,0,0,0.3);font:12px/1.35 -apple-system,Helvetica,Arial,sans-serif;max-width:285px;';
    label = L.DomUtil.create('div', '', div);
    label.style.cssText = 'font-weight:600;margin-bottom:3px;min-height:49px';
    slider = L.DomUtil.create('input', '', div);
    slider.type = 'range';
    slider.min = 0; slider.max = months.length - 1; slider.step = 1;
    slider.value = months.length - 1;
    slider.style.cssText = 'width:185px;vertical-align:middle;accent-color:' + colUi;
    play = L.DomUtil.create('button', '', div);
    play.innerHTML = '&#9654; Play';
    play.style.cssText = 'margin-left:6px;cursor:pointer;font:12px sans-serif;padding:1px 8px;' +
      'border:1px solid ' + colUi + ';border-radius:4px;background:#fff;color:' + colUi;
    var dot = function(c) { return '<span style="display:inline-block;width:9px;height:9px;border-radius:50%;' +
      'margin-right:4px;background:' + c + '"></span>'; };
    var key = L.DomUtil.create('div', '', div);
    key.style.cssText = 'margin-top:5px;font-size:11.5px;color:#333';
    key.innerHTML = dot(colBefore) + String(data.lab_before) + '<br>' + dot(colAfter) + String(data.lab_after);
    L.DomEvent.disableClickPropagation(div);
    L.DomEvent.disableScrollPropagation(div);
    return div;
  };
  box.addTo(map);
  function update(i) {
    var cut = months[i], n = 0, nNear = 0;
    layer.clearLayers();
    for (var k = 0; k < rows.length; k++) {
      if (rows[k].ym <= cut) {
        layer.addLayer(markers[k]); n++;
        if (rows[k].near) nNear++;
      }
    }
    label.innerHTML = cut + ': ' + n + ' filers in Beijing, ' + nNear +
      ' within ' + radius + ' km of Moshu World' +
      (cut >= centerMonth ? '<br><span style="color:' + colAfter + '">Service station open (from Apr 2026)</span>' : '<br>&nbsp;');
  }
  function stop() {
    if (timer) { clearInterval(timer); timer = null; }
    play.innerHTML = '&#9654; Play';
  }
  L.DomEvent.on(slider, 'input', function() { stop(); update(+slider.value); });
  L.DomEvent.on(play, 'click', function() {
    if (timer) { stop(); return; }
    if (+slider.value >= months.length - 1) { slider.value = 0; update(0); }
    play.innerHTML = '&#10074;&#10074; Pause';
    timer = setInterval(function() {
      var v = +slider.value + 1;
      if (v > months.length - 1) { stop(); return; }
      slider.value = v; update(v);
    }, 450);
  });
  update(months.length - 1);
}
)---"

mB <- base_map() |>
  addCircles(lng = parks$lng_wgs84[ms], lat = parks$lat_wgs84[ms], radius = RADIUS_KM * 1000,
             color = COL_HIGH, weight = 2, dashArray = "5 5", fill = FALSE,
             group = "Moshu World 1 km") |>
  addMarkers(lng = parks$lng_wgs84[ms], lat = parks$lat_wgs84[ms], icon = icon_moshu,
             label = "Moshu World (模数世界) model-filing service station",
             popup = paste0("<b>Moshu World (模数世界), Beijing E-Town</b><br>Model-filing service station (模数世界大模型生态服务站); first filing training 24 April 2026",
                            moshu_story),
             popupOptions = pop_opt, group = "Moshu World 1 km") |>
  addLayersControl(baseGroups = c("Grey basemap", "Street basemap"),
                   overlayGroups = c("District borders", "Moshu World 1 km"),
                   options = layersControlOptions(collapsed = TRUE)) |>
  onRender(js_slider, data = list(df = tl, months = months, radius = RADIUS_KM,
                                  center_month = format(CENTER_DATE, "%Y-%m"),
                                  col_before = COL_FILER, col_after = COL_HIGH, col_ui = "#0d366b",
                                  lab_before = sprintf("First filing before %s", format(CENTER_DATE, "%d %b %Y")),
                                  lab_after  = sprintf("First filing on or after %s", format(CENTER_DATE, "%d %b %Y"))))

# ---------- 8. Save and show ----------
save_map <- function(w, file, title) {
  ok <- tryCatch({ saveWidget(w, file, selfcontained = TRUE, title = title); TRUE },
    error = function(e) {
      message("Self-contained save failed (", conditionMessage(e), "); saving with a lib folder instead")
      FALSE
    })
  if (!ok) saveWidget(w, file, selfcontained = FALSE, libdir = "lib", title = title)
}
save_map(mA, "maps/map_explained.html", "Generative AI filers in Beijing: what the model explains")
save_map(mB, "maps/map_time.html", "Generative AI filers in Beijing over time")
print(mA)
print(mB)
message("\nDone! Open maps/map_explained.html and maps/map_time.html in a browser.")

# In Quarto: source this script in a code chunk and end the chunk with mA or mB
# to embed the map.
