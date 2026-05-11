# ============================================================================
# Morristown Area Construction Permits — Interactive Map
# ----------------------------------------------------------------------------
# Reads pre-filtered Morristown-area subsets:
#   data/filtered/permits_morristown_area.csv
#   data/filtered/parcels_morristown_area.gpkg
#
# (Run scripts/00_filter_data.R once to produce these.)
#
# Filters permits to Permit Date >= 2021, joins each permit to its parcel on
# (MuniID, Block, Lot), uses the parcel centroid as the location, and builds
# an interactive leaflet HTML map.
#
# Output:
#   docs/maps/morristown_construction_permits.html  (self-contained map)
#   outputs/morristown_permits_geocoded.csv         (joined permits w/ lat/lon)
#
# To run:   Rscript scripts/01_build_permits_map.R
# ============================================================================

# ----- Setup -----------------------------------------------------------------
required_pkgs <- c("readr", "dplyr", "stringr", "lubridate",
                   "sf", "leaflet", "htmlwidgets", "scales")
missing_pkgs <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
  library(lubridate)
  library(sf)
  library(leaflet)
  library(htmlwidgets)
  library(scales)
})

# Defend against `filter` / `lag` / etc. being masked by stats:: or other
# packages loaded later (this is the usual cause of mysterious
# "object 'permit_date' not found" errors in dplyr pipelines).
filter <- dplyr::filter
mutate <- dplyr::mutate
select <- dplyr::select
rename <- dplyr::rename
summarise <- dplyr::summarise

# ----- Paths -----------------------------------------------------------------
# Resolve project root robustly across Rscript / RStudio / sourced contexts.
get_proj_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
  if (!is.na(file_arg) && nzchar(file_arg)) {
    return(normalizePath(file.path(dirname(file_arg), "..")))
  }
  fr <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(fr)) return(normalizePath(file.path(dirname(fr), "..")))
  if (dir.exists("data") && dir.exists("scripts")) return(normalizePath("."))
  if (dir.exists("../data")) return(normalizePath(".."))
  stop("Could not locate project root; run with `Rscript scripts/01_build_permits_map.R` from the project root.")
}
proj_root <- get_proj_root()
message(sprintf("Project root: %s", proj_root))

permits_csv <- file.path(proj_root, "data", "filtered", "permits_morristown_area.csv")
parcels_gpkg <- file.path(proj_root, "data", "filtered", "parcels_morristown_area.gpkg")

if (!file.exists(permits_csv) || !file.exists(parcels_gpkg)) {
  stop("Filtered files not found. Run scripts/00_filter_data.R first.")
}

docs_maps_dir <- file.path(proj_root, "docs", "maps")
out_dir       <- file.path(proj_root, "outputs")
dir.create(docs_maps_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

out_html <- file.path(docs_maps_dir, "morristown_construction_permits.html")
out_csv  <- file.path(out_dir, "morristown_permits_geocoded.csv")

# ----- Load and filter permits -----------------------------------------------
message("Reading filtered permits...")
permits_raw <- read_csv(
  permits_csv,
  col_types = cols(.default = col_character()),
  progress  = FALSE
)

expected_cols <- c("Muni Code", "Municipality Name", "County", "Block", "Lot",
                   "Permit Number", "Permit Date", "Permit Type Description",
                   "Use Group Description", "Construction Cost", "Square Feet")
missing_cols <- setdiff(expected_cols, names(permits_raw))
if (length(missing_cols) > 0) {
  stop("Permits CSV is missing expected columns: ",
       paste(missing_cols, collapse = ", "))
}

permits_named <- permits_raw %>%
  rename(
    muni_code       = `Muni Code`,
    muni_name       = `Municipality Name`,
    county          = County,
    block           = Block,
    lot             = Lot,
    permit_no       = `Permit Number`,
    permit_date_raw = `Permit Date`,
    permit_type     = `Permit Type Description`,
    use_group       = `Use Group Description`,
    cost_raw        = `Construction Cost`,
    sqft_raw        = `Square Feet`
  )

# Parse dates as a separate step so any failure surfaces clearly.
parsed_dates <- suppressWarnings(mdy(permits_named$permit_date_raw))
n_bad_dates <- sum(is.na(parsed_dates) & !is.na(permits_named$permit_date_raw) &
                   permits_named$permit_date_raw != "")
if (n_bad_dates > 0) {
  message(sprintf("Note: %s permit dates failed to parse and will be dropped.",
                  comma(n_bad_dates)))
}
permits_named$permit_date <- parsed_dates

permits <- permits_named %>%
  mutate(
    block = str_trim(block),
    lot   = str_trim(lot),
    cost  = suppressWarnings(as.numeric(str_replace_all(cost_raw, "[^0-9.\\-]", ""))),
    sqft  = suppressWarnings(as.numeric(sqft_raw))
  ) %>%
  filter(!is.na(permit_date), permit_date >= as.Date("2021-01-01"))

message(sprintf("Morristown-area permits 2021+: %s", comma(nrow(permits))))
stopifnot(nrow(permits) > 0)

# ----- Load parcels and build join key ---------------------------------------
message("Reading filtered parcel layer...")
parcels <- st_read(parcels_gpkg, quiet = TRUE)

# Normalize the geometry column name. GeoPackages store it as `geom` by
# default, shapefiles use `geometry` — renaming makes downstream code uniform.
st_geometry(parcels) <- "geometry"

message("Computing parcel centroids and reprojecting to WGS84...")
# st_centroid emits a "attributes are constant over geometries" warning that
# is harmless for our use (we're carrying the parcel's attributes onto the
# centroid point, which is exactly what we want).
parcel_pts <- suppressWarnings({
  parcels %>%
    st_make_valid() %>%
    st_centroid(of_largest_polygon = TRUE) %>%
    st_transform(4326)
})

parcel_lookup <- parcel_pts %>%
  mutate(
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2],
    muni_code = as.character(MuniID),
    block = str_trim(as.character(Block)),
    lot   = str_trim(as.character(Lot))
  ) %>%
  st_drop_geometry() %>%
  select(muni_code, block, lot, QCode, PAMS_PIN, PropLoc, lon, lat) %>%
  group_by(muni_code, block, lot) %>%
  summarise(
    PAMS_PIN = first(PAMS_PIN),
    PropLoc  = first(PropLoc),
    lon = mean(lon, na.rm = TRUE),
    lat = mean(lat, na.rm = TRUE),
    n_parcel_candidates = n(),
    .groups = "drop"
  )

# ----- Join permits -> parcel centroids --------------------------------------
permits_geo <- permits %>%
  left_join(parcel_lookup, by = c("muni_code", "block", "lot"))

n_total   <- nrow(permits_geo)
n_matched <- sum(!is.na(permits_geo$lat))
match_rate <- 100 * n_matched / n_total
message(sprintf("Match rate: %.1f%% (%s of %s)",
                match_rate, comma(n_matched), comma(n_total)))

unmatched_summary <- permits_geo %>%
  filter(is.na(lat)) %>%
  count(muni_code, muni_name, sort = TRUE)
if (nrow(unmatched_summary) > 0) {
  message("Unmatched permits by muni:")
  print(unmatched_summary)
}

write_csv(permits_geo, out_csv)
message(sprintf("Wrote: %s", out_csv))

# ----- Build the leaflet map -------------------------------------------------
mappable <- permits_geo %>% filter(!is.na(lat), !is.na(lon))

mappable <- mappable %>%
  mutate(
    cost_fmt = ifelse(is.na(cost) | cost == 0, "—",
                      paste0("$", comma(cost))),
    popup = paste0(
      "<b>", str_to_title(tolower(muni_name)), "</b><br>",
      "Block ", block, " / Lot ", lot, "<br>",
      ifelse(!is.na(PropLoc) & PropLoc != "",
             paste0(str_to_title(tolower(PropLoc)), "<br>"), ""),
      "Permit ", permit_no, " (", format(permit_date, "%Y-%m-%d"), ")<br>",
      "Type: ", coalesce(permit_type, "—"), "<br>",
      "Construction cost: ", cost_fmt
    )
  )

# Color points by permit type (top categories)
top_types <- mappable %>% count(permit_type, sort = TRUE) %>%
  slice_head(n = 6) %>% pull(permit_type)
mappable <- mappable %>%
  mutate(type_grp = ifelse(permit_type %in% top_types, permit_type, "Other"))

pal <- colorFactor(
  palette = c("#1f77b4", "#d62728", "#2ca02c", "#9467bd",
              "#ff7f0e", "#17becf", "#8c564b"),
  domain  = unique(mappable$type_grp)
)

# Municipality outlines as a context layer.
# When you call summarise() on a grouped sf object WITHOUT naming the
# geometry column, sf's summarise method auto-unions geometry — works
# regardless of whether the column is called "geometry" or "geom".
muni_outlines <- parcels %>%
  group_by(MuniID, Muncipalty) %>%
  summarise(.groups = "drop") %>%
  st_transform(4326)

message("Building leaflet map...")
m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
  addProviderTiles(providers$CartoDB.Positron, group = "Light") %>%
  addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
  addPolygons(
    data = muni_outlines,
    color = "#333", weight = 1.5, opacity = 0.7,
    fillOpacity = 0.03, fillColor = "#888",
    label = ~Muncipalty,
    group = "Municipalities"
  ) %>%
  addCircleMarkers(
    data = mappable,
    lng = ~lon, lat = ~lat,
    radius = 5, weight = 0, fillOpacity = 0.75,
    fillColor = ~pal(type_grp),
    popup = ~popup,
    clusterOptions = markerClusterOptions(maxClusterRadius = 40),
    group = "Permits"
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal, values = mappable$type_grp,
    title = "Permit type", opacity = 0.9
  ) %>%
  addLayersControl(
    baseGroups = c("Light", "Satellite"),
    overlayGroups = c("Permits", "Municipalities"),
    options = layersControlOptions(collapsed = FALSE)
  ) %>%
  setView(lng = -74.482, lat = 40.797, zoom = 13)  # ~Morristown center

# ----- Save the map ----------------------------------------------------------
saveWidget(m, out_html, selfcontained = TRUE,
           title = "Morristown Area Construction Permits 2021+")
message(sprintf("Wrote: %s", out_html))
message("Done.")
