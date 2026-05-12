# ============================================================================
# Morristown Area — 2024 Presidential Election Results by Precinct
# ----------------------------------------------------------------------------
# Downloads NYT precinct-level results (official NJ precinct boundaries +
# vote totals from the 2024 general election), filters to the three-muni
# study area, and builds an interactive leaflet choropleth showing the
# Democratic/Republican margin by precinct.
#
# Data source (free, open):
#   New York Times, "2024 Precinct-Level Election Results"
#   https://github.com/nytimes/presidential-precinct-map-2024
#   NJ uses official precinct boundaries ✅
#
# Fields in the NYT data:
#   GEOID        — "{county_fips}-{precinct_id}"  (Morris County = 34027)
#   votes_dem    — Harris votes
#   votes_rep    — Trump votes
#   votes_total  — total ballots cast in precinct
#   pct_dem_lead — (votes_dem - votes_rep) / votes_total  ∈ [-1, 1]
#
# Strategy for municipality filtering:
#   We dissolve the existing parcel polygons (already filtered to MuniID
#   1422/1423/1424) to create clean municipality boundaries, then spatially
#   join the NJ precincts to find those that intersect our study area.
#   This is more robust than string-matching precinct names.
#
# Output:
#   docs/maps/morristown_election_2024.html  ← self-contained leaflet map
#   data/filtered/precincts_morristown_area.geojson  ← filtered precinct data
#
# To run:   Rscript scripts/03_election_precinct_map.R
# ============================================================================

# ----- 0. Packages -----------------------------------------------------------
required_pkgs <- c(
  "sf", "dplyr", "leaflet", "htmlwidgets", "scales", "stringr"
)
missing_pkgs <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(leaflet)
  library(htmlwidgets)
  library(scales)
  library(stringr)
})

# Rebind dplyr verbs to prevent masking by stats::filter etc.
filter    <- dplyr::filter
mutate    <- dplyr::mutate
select    <- dplyr::select
rename    <- dplyr::rename
summarise <- dplyr::summarise

# Use GEOS planar geometry instead of s2 spherical — s2 rejects degenerate
# edges (duplicate vertices) that occur in some NJ parcel polygons even after
# st_make_valid(). For a local NJ analysis the planar approximation is fine.
sf_use_s2(FALSE)

# ----- 1. Paths --------------------------------------------------------------
get_proj_root <- function() {
  # Works whether run as `Rscript scripts/03_...R` or sourced from the IDE.
  fr <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(fr)) return(normalizePath(file.path(dirname(fr), "..")))
  if (dir.exists("data") && dir.exists("scripts")) return(normalizePath("."))
  if (dir.exists("../data")) return(normalizePath(".."))
  stop("Could not locate project root; run with `Rscript scripts/03_election_precinct_map.R`")
}
proj_root <- get_proj_root()
message(sprintf("Project root: %s", proj_root))

parcels_gpkg   <- file.path(proj_root, "data", "filtered", "parcels_morristown_area.gpkg")
cache_geojson  <- file.path(proj_root, "data", "NJ-precincts-with-results.geojson")
out_filtered   <- file.path(proj_root, "data", "filtered", "precincts_morristown_area.geojson")
docs_maps_dir  <- file.path(proj_root, "docs", "maps")
out_html       <- file.path(docs_maps_dir, "morristown_election_2024.html")

dir.create(docs_maps_dir, showWarnings = FALSE, recursive = TRUE)

if (!file.exists(parcels_gpkg)) {
  stop("Filtered parcel file not found: ", parcels_gpkg,
       "\nRun scripts/00_filter_data.R first.")
}

# ----- 2. Download NYT precinct data (cached) --------------------------------
nyt_url <- "https://int.nyt.com/newsgraphics/elections/map-data/2024/national/NJ-precincts-with-results.geojson.gz"

if (!file.exists(cache_geojson)) {
  message("Downloading NJ precinct data from NYT...")
  tmp_gz <- tempfile(fileext = ".geojson.gz")
  tryCatch(
    download.file(nyt_url, tmp_gz, mode = "wb", quiet = FALSE),
    error = function(e) stop(
      "Download failed. Check your internet connection.\n",
      "URL: ", nyt_url, "\n",
      "Error: ", conditionMessage(e)
    )
  )
  # Decompress: GDAL can read /vsigzip/ paths directly
  message("Decompressing and saving to cache...")
  nj_raw <- read_sf(paste0("/vsigzip/", tmp_gz))
  st_write(nj_raw, cache_geojson, delete_dsn = TRUE, quiet = TRUE)
  unlink(tmp_gz)
  message(sprintf("Cached %s precincts to %s", nrow(nj_raw), cache_geojson))
} else {
  message("Using cached NJ precincts: ", cache_geojson)
}

# ----- 3. Read and pre-filter to Morris County (FIPS 34027) ------------------
message("Reading cached NJ precinct data...")
nj_precincts <- read_sf(cache_geojson)
st_geometry(nj_precincts) <- "geometry"

# Morris County FIPS = 34027  →  GEOID starts with "34027-"
morris_precincts <- nj_precincts |>
  filter(str_starts(GEOID, "34027-"))

message(sprintf("Morris County precincts found: %d", nrow(morris_precincts)))
stopifnot(nrow(morris_precincts) > 0)

# ----- 4. Build municipality boundaries from parcels -------------------------
message("Building municipality boundaries from parcel polygons...")
parcels <- st_read(parcels_gpkg, quiet = TRUE)
st_geometry(parcels) <- "geometry"

muni_names <- c(
  "1422" = "Morris Twp",
  "1423" = "Morris Plains Boro",
  "1424" = "Morristown Town"
)

# Dissolve parcels by MuniID to get clean municipality polygons
# Make valid first to avoid topology errors during union
muni_boundaries <- parcels |>
  filter(MuniID %in% names(muni_names)) |>
  mutate(MuniID = as.character(MuniID)) |>
  st_make_valid() |>
  group_by(MuniID) |>
  summarise(geometry = st_union(geometry), .groups = "drop") |>
  mutate(muni_name = muni_names[MuniID]) |>
  st_transform(4326)   # WGS84 for leaflet and spatial join

# Combined boundary of all three municipalities
study_area <- st_union(muni_boundaries)

message(sprintf("Municipality boundaries built: %d polygons", nrow(muni_boundaries)))

# ----- 5. Reproject precincts and spatial filter -----------------------------
message("Reprojecting Morris County precincts to WGS84...")
morris_wgs <- morris_precincts |>
  st_make_valid() |>
  st_transform(4326)

# Use st_intersects for inclusion: catches every precinct that touches the
# study area, including edge precincts whose centroids sit just outside the
# dissolved parcel boundary (those were the ones being silently dropped).
message("Filtering precincts to three-municipality study area...")
local_precincts <- morris_wgs[
  st_intersects(morris_wgs, study_area, sparse = FALSE)[, 1], ]

message(sprintf("Precincts in study area: %d", nrow(local_precincts)))
stopifnot(nrow(local_precincts) > 0)

# Assign municipality name via nearest-feature lookup on precinct centroids.
# st_nearest_feature always returns a result (no NAs), so boundary-straddling
# precincts get assigned to whichever municipality they overlap most.
precinct_cents <- suppressWarnings(st_centroid(local_precincts))
nearest_idx    <- st_nearest_feature(precinct_cents, muni_boundaries)
local_precincts <- local_precincts |>
  mutate(
    MuniID    = muni_boundaries$MuniID[nearest_idx],
    muni_name = muni_boundaries$muni_name[nearest_idx]
  )

# ----- 6. Derive display fields ----------------------------------------------
local_precincts <- local_precincts |>
  mutate(
    # Strip the county-fips prefix from GEOID to get a readable precinct label
    precinct_id  = str_remove(GEOID, "^34027-"),
    muni_label   = coalesce(muni_name, "Morris County"),

    pct_harris   = ifelse(votes_total > 0, votes_dem / votes_total, NA_real_),
    pct_trump    = ifelse(votes_total > 0, votes_rep / votes_total, NA_real_),

    margin_pts   = round(pct_dem_lead * 100, 1),   # signed %, Harris-positive

    winner       = case_when(
      is.na(pct_dem_lead) ~ "No data",
      pct_dem_lead >  0   ~ "Harris",
      pct_dem_lead <  0   ~ "Trump",
      TRUE                ~ "Tie"
    ),

    popup_html = sprintf(
      "<b>%s — %s</b><br/>
       <table style='width:100%%;border-collapse:collapse;font-size:13px'>
         <tr><td>&#x1F535; Harris</td>
             <td align='right'><b>%s</b></td>
             <td align='right'>(%s%%)</td></tr>
         <tr><td>&#x1F534; Trump</td>
             <td align='right'><b>%s</b></td>
             <td align='right'>(%s%%)</td></tr>
         <tr><td colspan='3'><hr style='margin:3px 0'/></td></tr>
         <tr><td>Total votes</td>
             <td align='right' colspan='2'><b>%s</b></td></tr>
         <tr><td>Margin</td>
             <td align='right' colspan='2'><b>%s%s pts</b></td></tr>
       </table>",
      muni_label, precinct_id,
      comma(votes_dem),  percent(pct_harris, accuracy = 0.1),
      comma(votes_rep),  percent(pct_trump,  accuracy = 0.1),
      comma(votes_total),
      ifelse(margin_pts >= 0, "+", ""), round(margin_pts, 1)
    )
  )

# ----- 7. Save filtered precinct file ----------------------------------------
message("Saving filtered precinct GeoJSON...")
st_write(
  local_precincts |> select(GEOID, precinct_id, muni_label,
                             votes_dem, votes_rep, votes_total,
                             pct_dem_lead, pct_harris, pct_trump, margin_pts),
  out_filtered, delete_dsn = TRUE, quiet = TRUE
)
message(sprintf("Saved: %s", out_filtered))

# ----- 8. Build leaflet map --------------------------------------------------
message("Building leaflet choropleth...")

# Color palette: red = Trump, white = even, blue = Harris
# pct_dem_lead ranges approx [-1, 1]; we clamp display range to ±0.40
pal_domain <- c(-0.40, 0.40)
pal <- colorNumeric(
  palette = c("#C0392B", "#E8A090", "#FFFFFF", "#8EB4DA", "#2471A3"),
  domain  = pal_domain,
  na.color = "#AAAAAA"
)

# Map center (Morristown area)
map_lat <- 40.797
map_lon <- -74.482

map <- leaflet(local_precincts) |>
  addProviderTiles("CartoDB.Positron", group = "Map") |>
  addProviderTiles("Esri.WorldImagery",
                   options = providerTileOptions(opacity = 0.6),
                   group = "Satellite") |>

  # ----- Precinct choropleth --------------------------------------------------
  addPolygons(
    fillColor   = ~pal(pct_dem_lead),
    fillOpacity = 0.55,          # lower so basemap streets/labels show through
    color       = "#999999",     # light grey border — won't read as road lines
    weight      = 0.4,           # thin enough to be nearly invisible at full zoom
    opacity     = 0.6,
    highlightOptions = highlightOptions(
      weight       = 2.0,
      color        = "#333333",
      fillOpacity  = 0.75,
      bringToFront = TRUE
    ),
    popup = ~popup_html,
    label = ~sprintf("%s: %s%s pts",
                     precinct_id,
                     ifelse(margin_pts >= 0, "+", ""),
                     round(margin_pts, 1)),
    labelOptions = labelOptions(
      style     = list("font-weight" = "bold", padding = "3px 8px"),
      textsize  = "13px",
      direction = "auto"
    ),
    group = "Precincts"
  ) |>

  # ----- Municipality outlines ------------------------------------------------
  addPolygons(
    data        = muni_boundaries,
    fill        = FALSE,
    color       = "#222222",
    weight      = 2.5,
    opacity     = 1,
    dashArray   = NULL,
    label       = ~muni_name,
    labelOptions = labelOptions(
      style     = list("font-weight" = "bold", "font-size" = "14px"),
      permanent = FALSE
    ),
    group = "Municipality outlines"
  ) |>

  # ----- Legend ----------------------------------------------------------------
  addLegend(
    pal      = pal,
    values   = ~pct_dem_lead,
    title    = "Margin (Harris − Trump)",
    labFormat = labelFormat(
      suffix    = " pts",
      transform = function(x) round(x * 100, 0)
    ),
    opacity  = 0.85,
    position = "bottomright"
  ) |>

  # ----- Controls --------------------------------------------------------------
  addLayersControl(
    baseGroups   = c("Map", "Satellite"),
    overlayGroups = c("Precincts", "Municipality outlines"),
    options      = layersControlOptions(collapsed = FALSE)
  ) |>

  addControl(
    html = paste0(
      "<div style='background:white;padding:8px 12px;border-radius:6px;",
      "font-size:13px;line-height:1.5;max-width:280px'>",
      "<b>2024 Presidential Election</b><br/>",
      "Precinct results for Morristown, Morris Twp,<br/>",
      "and Morris Plains &mdash; Morris County, NJ<br/>",
      "<span style='color:#888;font-size:11px'>",
      "Source: New York Times / official NJ boundaries</span>",
      "</div>"
    ),
    position = "topleft"
  ) |>

  setView(lng = map_lon, lat = map_lat, zoom = 13)

# ----- 9. Save HTML ----------------------------------------------------------
message("Saving map HTML...")
saveWidget(map, out_html, selfcontained = TRUE, libdir = NULL)
message(sprintf("Map saved: %s", out_html))

# ----- 10. Summary -----------------------------------------------------------
cat("\n========== Summary ==========\n")
cat(sprintf("Precincts mapped:  %d\n", nrow(local_precincts)))
cat(sprintf("Harris precincts:  %d\n", sum(local_precincts$winner == "Harris", na.rm=TRUE)))
cat(sprintf("Trump precincts:   %d\n", sum(local_precincts$winner == "Trump",  na.rm=TRUE)))
cat(sprintf("Total votes:       %s\n", comma(sum(local_precincts$votes_total, na.rm=TRUE))))
cat(sprintf("Harris total:      %s\n", comma(sum(local_precincts$votes_dem,   na.rm=TRUE))))
cat(sprintf("Trump total:       %s\n", comma(sum(local_precincts$votes_rep,    na.rm=TRUE))))
cat("Output:\n")
cat(sprintf("  Map: %s\n", out_html))
cat(sprintf("  Data: %s\n", out_filtered))
cat("==============================\n")
