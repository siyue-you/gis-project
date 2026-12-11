# Mapping China's Generative AI: Where Registered AI Services Cluster, Nationally and in Beijing

Final project for PPOL 6805: GIS for Spatial Data Science (McCourt School of Public Policy, Georgetown University), by Siyue (Sylvia) You.

**Read the manuscript:** <https://siyue-you.github.io/gis-project/> (HTML with interactive maps; a PDF version is linked on the page).

The project asks where China's generative AI industry is located and why it clusters where it does. Nationally, it compares each province's share of filings with the Cyberspace Administration of China (CAC) against its share of GDP. Within Beijing, it geocodes all 249 filing organizations and tests, as a spatial point pattern, whether they cluster near universities, near tech parks, and around one another.

## Reproducing the analysis

All code is in R and should be run with this folder as the working directory (for example, open the folder in Positron).

- **Render the manuscript:** `quarto render` writes the HTML and PDF to `docs/`. The manuscript reads saved results from `results/`, so rendering does not re-run the 999-simulation tests; step 7 (interactive maps) runs during rendering.
- **Re-run the analysis:** `bash scripts/rerun_all.sh` runs steps 3 to 8 in order. Steps 4 to 6 take a few hours.
- **Geocoding:** the scripts in `scripts/geocoding/` call the Amap (高德) API and need a Web Service key saved in `amap_key.txt`, which is not included.

R packages: sf, spatstat, spdep, ggplot2, ggspatial, patchwork, leaflet, htmlwidgets, htmltools, jsonlite.

## Folders

| Folder | Contents |
|---|---|
| `index.qmd` | Manuscript (Quarto Manuscript, PPOL 6805 template); `_quarto.yml` settings; `GIS_Manuscript.bib` references |
| `data/` | Final data used by the analysis: the 249 Beijing filers, universities and CAS institutes, tech parks, district and province boundaries, provincial filing counts, GDP and population, and the short descriptions shown in the interactive maps |
| `data/intermediate/` | Intermediate files from geocoding and registry checks |
| `scripts/` | Analysis scripts, numbered by step: step 3 national, steps 4 to 6 Beijing point-pattern tests, step 7 interactive maps, step 8 static figures |
| `scripts/geocoding/` | Geocoding, covariate and boundary queries, and coordinate checks |
| `results/` | Test results (txt/csv) and model objects saved by steps 4 to 6 (rds), which later steps read |
| `figures/` | Static figures used in the manuscript |
| `maps/` | Stand-alone interactive maps (HTML) |
| `docs/` | Rendered website and PDF (published with GitHub Pages) |

## Data sources

CAC generative AI filing and registration lists (through 31 August 2026); 2025 provincial GDP and year-end population from provincial statistics bureaus; province boundaries from Alibaba DataV.GeoAtlas; Beijing locations from the Amap API; registered addresses from corporate registry records.
