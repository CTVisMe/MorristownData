# ============================================================================
# Morristown Area — Race/Ethnicity & Ancestry Demographics Maps
# ----------------------------------------------------------------------------
# Pulls ACS 5-year estimates (2019–2023) at the census-tract level for the
# three-municipality study area:
#   1422  Morris Township
#   1423  Morris Plains Borough
#   1424  Morristown Town
#
# Produces:
#   docs/maps/morristown_race_ethnicity.html     ← interactive leaflet
#   docs/maps/morristown_dominant_ancestry.html  ← interactive leaflet
#   docs/maps/morristown_demographics_static.png ← static ggplot2 panel
#
# BEFORE RUNNING:
#   1. Get a free Census API key at https://api.census.gov/data/key_signup.html
#   2. Run:  tidycensus::census_api_key("YOUR_KEY_HERE", install = TRUE)
#      (do this once; it writes to your .Renviron so you never need to repeat)
#   3. Then run this script:  Rscript scripts/02_census_demographics_map.R
# ============================================================================

# ----- 0. Packages -----------------------------------------------------------
required_pkgs <- c(
  "tidycensus", "sf", "dplyr", "tidyr", "stringr",
  "leaflet", "htmlwidgets", "ggplot2", "scales", "RColorBrewer"
)
missing_pkgs <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(tidycensus)
  library(sf)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(leaflet)
  library(htmlwidgets)
  library(ggplot2)
  library(scales)
  library(RColorBrewer)
})

# Rebind dplyr verbs to prevent masking by stats::filter etc.
filter    <- dplyr::filter
mutate    <- dplyr::mutate
select    <- dplyr::select
rename    <- dplyr::rename
summarise <- dplyr::summarise


CENSUS_KEY='56c644d196ae148a97782d023d749874e8e98f3a'
#library(tidycensus)
#tidycensus::census_api_key(CENSUS_KEY, install = TRUE) 


# ----- 1. Settings -----------------------------------------------------------
ACS_YEAR   <- 2023      # final year of the 5-year ACS (2019–2023)
STATE      <- "NJ"
COUNTY     <- "Morris"


# Census county-subdivision names for our 3 munis (case-insensitive grep below)
MUNI_PATTERNS <- c("morristown town", "morris township", "morris plains borough")

OUT_DIR    <- "docs/maps"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Cache shapefiles so they're only downloaded once
options(tigris_use_cache = TRUE)

# ----- 2. Geography: get 3-muni boundary polygon ----------------------------
message("Fetching county subdivision boundaries …")
cousub_all <- get_acs(
  geography = "county subdivision",
  variables = "B01001_001",   # total population — just need the geometry
  state     = STATE,
  county    = COUNTY,
  year      = ACS_YEAR,
  geometry  = TRUE
  # note: quiet = TRUE omitted — it conflicts with tigris geometry download
)

# Normalise geometry column name
st_geometry(cousub_all) <- "geometry"

muni_sf <- cousub_all |>
  filter(str_detect(tolower(NAME), paste(MUNI_PATTERNS, collapse = "|"))) |>
  st_transform(4326)

if (nrow(muni_sf) < 3) {
  stop(
    "Expected 3 municipality boundaries, found ", nrow(muni_sf), ".\n",
    "Names found:\n", paste(cousub_all$NAME, collapse = "\n")
  )
}
message("Municipalities matched: ", paste(muni_sf$NAME, collapse = " | "))

# Union for clipping
study_area <- st_union(muni_sf)

# ----- 3. Fetch tract geometry once (reused for all data layers) -------------
message("Fetching tract boundaries for Morris County …")
if (!requireNamespace("tigris", quietly = TRUE)) {
  install.packages("tigris", repos = "https://cloud.r-project.org")
}
library(tigris)

tracts_sf <- tigris::tracts(state = STATE, county = COUNTY, year = ACS_YEAR) |>
  st_transform(4326)
st_geometry(tracts_sf) <- "geometry"

# Clip to 3-muni study area
tracts_sf <- tracts_sf[st_intersects(tracts_sf, study_area, sparse = FALSE)[, 1], ]
message("Tracts in study area: ", nrow(tracts_sf))

# ----- 4. Race / Ethnicity (ACS Table B03002) --------------------------------
message("Fetching race/ethnicity data (B03002) …")

race_vars <- c(
  Total            = "B03002_001",
  White_NH         = "B03002_003",
  Black_NH         = "B03002_004",
  AIAN_NH          = "B03002_005",
  Asian_NH         = "B03002_006",
  NHPI_NH          = "B03002_007",
  Other_NH         = "B03002_008",
  Multiracial_NH   = "B03002_009",
  Hispanic_Latino  = "B03002_012"
)

race_raw <- get_acs(
  geography = "tract",
  variables = race_vars,
  state     = STATE,
  county    = COUNTY,
  year      = ACS_YEAR,
  geometry  = FALSE   # geometry comes from tracts_sf
)

# Filter to our tracts only
race_raw <- race_raw |> filter(GEOID %in% tracts_sf$GEOID)

# Pivot wide, compute dominant group and percentages
race_wide <- race_raw |>
  select(GEOID, variable, estimate) |>
  pivot_wider(names_from = variable, values_from = estimate) |>
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),
    # dominant group (excluding total)
    dominant_race = case_when(
      White_NH        == pmax(White_NH, Black_NH, AIAN_NH, Asian_NH,
                              NHPI_NH, Other_NH, Multiracial_NH, Hispanic_Latino) ~ "White (non-Hispanic)",
      Black_NH        == pmax(White_NH, Black_NH, AIAN_NH, Asian_NH,
                              NHPI_NH, Other_NH, Multiracial_NH, Hispanic_Latino) ~ "Black / African-American",
      Asian_NH        == pmax(White_NH, Black_NH, AIAN_NH, Asian_NH,
                              NHPI_NH, Other_NH, Multiracial_NH, Hispanic_Latino) ~ "Asian (non-Hispanic)",
      Hispanic_Latino == pmax(White_NH, Black_NH, AIAN_NH, Asian_NH,
                              NHPI_NH, Other_NH, Multiracial_NH, Hispanic_Latino) ~ "Hispanic / Latino",
      Multiracial_NH  == pmax(White_NH, Black_NH, AIAN_NH, Asian_NH,
                              NHPI_NH, Other_NH, Multiracial_NH, Hispanic_Latino) ~ "Multiracial",
      TRUE ~ "Other"
    ),
    dominant_race_pct = pmax(White_NH, Black_NH, AIAN_NH, Asian_NH,
                             NHPI_NH, Other_NH, Multiracial_NH, Hispanic_Latino) /
                        pmax(Total, 1),
    # per-category percentages for popup
    pct_White_NH        = White_NH        / pmax(Total, 1),
    pct_Black_NH        = Black_NH        / pmax(Total, 1),
    pct_Asian_NH        = Asian_NH        / pmax(Total, 1),
    pct_Hispanic_Latino = Hispanic_Latino / pmax(Total, 1),
    pct_Multiracial_NH  = Multiracial_NH  / pmax(Total, 1),
    pct_AIAN_NH         = AIAN_NH         / pmax(Total, 1),
    pct_NHPI_NH         = NHPI_NH         / pmax(Total, 1),
    pct_Other_NH        = Other_NH        / pmax(Total, 1)
  )

# Re-attach geometry from tracts_sf
race_sf <- tracts_sf |>
  select(GEOID) |>
  left_join(race_wide, by = "GEOID")
st_geometry(race_sf) <- "geometry"

# ----- 5. Ancestry (ACS Table B04006) ----------------------------------------
message("Fetching ancestry variable list …")

# Load all B04006 variables so we can select by name programmatically
all_vars <- load_variables(ACS_YEAR, "acs5", cache = TRUE)

ancestry_vars_df <- all_vars |>
  filter(str_starts(name, "B04006_"), name != "B04006_001") |>
  mutate(
    ancestry_label = str_remove(label, "^Estimate!!Total:!!"),
    ancestry_label = str_trim(ancestry_label)
  ) |>
  filter(ancestry_label != "", str_length(ancestry_label) > 0)

ancestry_var_names <- setNames(ancestry_vars_df$name, ancestry_vars_df$ancestry_label)

message("Fetching ancestry data (B04006, ", length(ancestry_var_names), " categories) …")

anc_raw <- get_acs(
  geography = "tract",
  variables = ancestry_var_names,
  state     = STATE,
  county    = COUNTY,
  year      = ACS_YEAR,
  geometry  = FALSE   # geometry comes from tracts_sf
)

# Filter to our 3-muni tracts
anc_raw <- anc_raw |> filter(GEOID %in% tracts_sf$GEOID)

# Total population for denominators (use race total we already have)
tract_totals <- race_wide |> select(GEOID, Total)

# For each tract, find the top 5 ancestry groups.
# Note: when get_acs() receives a named vector, it puts the *names* (not the
# B04006_xxx codes) into the variable column — so variable IS the ancestry label.
anc_long <- anc_raw |>
  select(GEOID, variable, estimate) |>
  mutate(
    estimate       = replace_na(estimate, 0),
    ancestry_label = variable          # already the human-readable label
  ) |>
  left_join(tract_totals, by = "GEOID") |>
  mutate(pct = estimate / pmax(Total, 1)) |>
  filter(estimate > 0)

# Top 5 per tract (for popup text)
anc_top5 <- anc_long |>
  group_by(GEOID) |>
  slice_max(order_by = estimate, n = 5) |>
  mutate(rank = row_number()) |>
  ungroup()

# Dominant ancestry per tract
anc_dominant <- anc_long |>
  group_by(GEOID) |>
  slice_max(order_by = estimate, n = 1) |>
  ungroup() |>
  rename(dominant_ancestry = ancestry_label,
         dominant_ancestry_n = estimate,
         dominant_ancestry_pct = pct)

# Build popup text for top-5 ancestry
anc_popup_text <- anc_top5 |>
  group_by(GEOID) |>
  summarise(
    top5_html = paste0(
      "<b>", ancestry_label, "</b>: ",
      scales::comma(estimate), " (", scales::percent(pct, accuracy = 0.1), ")",
      collapse = "<br/>"
    )
  )

# Re-attach geometry from tracts_sf
anc_sf <- tracts_sf |>
  select(GEOID) |>
  left_join(anc_dominant,   by = "GEOID") |>
  left_join(anc_popup_text, by = "GEOID")
st_geometry(anc_sf) <- "geometry"

# Build race popup — vectorized (same 7 categories every tract, just different values)
race_sf <- race_sf |>
  mutate(
    race_popup_html = paste0(
      "<b>White (non-Hispanic)</b>: ",     scales::percent(pct_White_NH,        accuracy = 0.1), "<br/>",
      "<b>Hispanic / Latino</b>: ",        scales::percent(pct_Hispanic_Latino,  accuracy = 0.1), "<br/>",
      "<b>Asian (non-Hispanic)</b>: ",     scales::percent(pct_Asian_NH,         accuracy = 0.1), "<br/>",
      "<b>Black / Afr.-American</b>: ",    scales::percent(pct_Black_NH,         accuracy = 0.1), "<br/>",
      "<b>Multiracial</b>: ",              scales::percent(pct_Multiracial_NH,   accuracy = 0.1), "<br/>",
      "<b>AIAN (non-Hispanic)</b>: ",      scales::percent(pct_AIAN_NH,          accuracy = 0.1), "<br/>",
      "<b>Other / NHPI (non-Hisp.)</b>: ", scales::percent(pct_Other_NH + pct_NHPI_NH, accuracy = 0.1)
    )
  )

# ----- 6. Static maps (ggplot2) ----------------------------------------------
message("Building static maps …")

# Palette: top ancestry groups
top_ancestries <- anc_dominant |>
  count(dominant_ancestry, sort = TRUE) |>
  slice_head(n = 9) |>
  pull(dominant_ancestry)

anc_sf_plot <- anc_sf |>
  mutate(
    ancestry_group = if_else(dominant_ancestry %in% top_ancestries,
                             dominant_ancestry, "Other")
  )

anc_colors <- setNames(
  c(brewer.pal(min(9, length(top_ancestries)), "Set1"),
    "grey70")[seq_len(length(top_ancestries) + 1)],
  c(top_ancestries, "Other")
)

# Race/ethnicity palette
race_colors <- c(
  "White (non-Hispanic)"   = "#4393C3",
  "Black / African-American" = "#D6604D",
  "Asian (non-Hispanic)"   = "#74C476",
  "Hispanic / Latino"      = "#FD8D3C",
  "Multiracial"            = "#9E9AC8",
  "Other"                  = "#BDBDBD"
)

p_ancestry <- ggplot(anc_sf_plot) +
  geom_sf(aes(fill = ancestry_group, alpha = dominant_ancestry_pct),
          color = "white", linewidth = 0.3) +
  geom_sf(data = muni_sf, fill = NA, color = "black", linewidth = 0.7) +
  scale_fill_manual(values = anc_colors, name = "Dominant ancestry") +
  scale_alpha_continuous(range = c(0.45, 1.0),
                         labels = percent_format(accuracy = 1),
                         name   = "Share of\ndominant group") +
  labs(
    title    = "Dominant Ancestry by Census Tract",
    subtitle = "Morristown Town · Morris Township · Morris Plains Borough",
    caption  = "Source: ACS 5-year estimates (2019–2023), Table B04006"
  ) +
  theme_void(base_size = 12) +
  theme(legend.position = "right",
        plot.title    = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption  = element_text(size = 8,  color = "grey60"))

p_race <- ggplot(race_sf) +
  geom_sf(aes(fill = dominant_race, alpha = dominant_race_pct),
          color = "white", linewidth = 0.3) +
  geom_sf(data = muni_sf, fill = NA, color = "black", linewidth = 0.7) +
  scale_fill_manual(values = race_colors, name = "Dominant group") +
  scale_alpha_continuous(range = c(0.45, 1.0),
                         labels = percent_format(accuracy = 1),
                         name   = "Share of\ndominant group") +
  labs(
    title    = "Dominant Race / Ethnicity by Census Tract",
    subtitle = "Morristown Town · Morris Township · Morris Plains Borough",
    caption  = "Source: ACS 5-year estimates (2019–2023), Table B03002"
  ) +
  theme_void(base_size = 12) +
  theme(legend.position = "right",
        plot.title    = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption  = element_text(size = 8,  color = "grey60"))

ggsave(
  file.path(OUT_DIR, "morristown_ancestry_static.png"),
  p_ancestry, width = 10, height = 8, dpi = 150
)
message("Saved: ", file.path(OUT_DIR, "morristown_ancestry_static.png"))

ggsave(
  file.path(OUT_DIR, "morristown_race_static.png"),
  p_race, width = 10, height = 8, dpi = 150
)
message("Saved: ", file.path(OUT_DIR, "morristown_race_static.png"))

# ----- 7. Interactive leaflet: Race / Ethnicity ------------------------------
message("Building interactive race/ethnicity map …")

# Keep palette and domain in the same order so colours align correctly
present_races <- intersect(names(race_colors), unique(race_sf$dominant_race))
race_pal <- colorFactor(
  palette = unname(race_colors[present_races]),
  domain  = present_races
)

# Build popup
race_sf <- race_sf |>
  mutate(
    popup_html = paste0(
      "<b>Tract ", str_extract(GEOID, "\\d{6}$"), "</b><br/>",
      "<i>Population: ", scales::comma(Total), "</i><br/><hr style='margin:4px 0'/>",
      "<b>Dominant: ", dominant_race, "</b> (",
      scales::percent(dominant_race_pct, accuracy = 0.1), ")<br/><br/>",
      "<b>Race / Ethnicity breakdown:</b><br/>",
      race_popup_html
    )
  )

map_race <- leaflet(race_sf, options = leafletOptions(minZoom = 12)) |>
  addProviderTiles(providers$CartoDB.Positron) |>
  addPolygons(
    fillColor   = ~ race_pal(dominant_race),
    fillOpacity = ~ 0.25 + dominant_race_pct * 0.35,
    color       = "white", weight = 1,
    highlightOptions = highlightOptions(
      color = "#333", weight = 2,
      fillOpacity = 0.75, bringToFront = TRUE
    ),
    popup = ~ popup_html,
    label = ~ paste0(dominant_race, " — ", percent(dominant_race_pct, accuracy = 1))
  ) |>
  addPolygons(
    data        = muni_sf,
    fill        = FALSE,
    color       = "black", weight = 2,
    label       = ~ str_extract(NAME, "^[^,]+")
  ) |>
  addLegend(
    pal      = race_pal,
    values   = ~ dominant_race,
    title    = "Dominant group",
    position = "bottomright"
  ) |>
  setView(lng = -74.482, lat = 40.797, zoom = 13)

race_out <- file.path(getwd(), OUT_DIR, "morristown_race_ethnicity.html")
saveWidget(map_race, file = race_out, selfcontained = TRUE,
           title = "Morristown Area — Race & Ethnicity")
message("Saved: ", race_out)

# ----- 8. Interactive leaflet: Dominant Ancestry -----------------------------
message("Building interactive ancestry map …")

# Colour palette for ancestry (top groups + Other)
anc_plot_groups <- c(top_ancestries[seq_len(min(9, length(top_ancestries)))], "Other")
anc_pal_cols <- c(
  brewer.pal(min(9, length(top_ancestries)), "Set1"),
  "grey60"
)[seq_len(length(anc_plot_groups))]
anc_pal_named <- setNames(anc_pal_cols, anc_plot_groups)

anc_sf_leaflet <- anc_sf |>
  mutate(
    ancestry_group = if_else(dominant_ancestry %in% top_ancestries,
                             dominant_ancestry, "Other"),
    popup_html = paste0(
      "<b>Tract ", str_extract(GEOID, "\\d{6}$"), "</b><br/>",
      "<i>Population: ", scales::comma(Total), "</i><br/><hr style='margin:4px 0'/>",
      "<b>Dominant ancestry: ", dominant_ancestry, "</b> (",
      scales::percent(dominant_ancestry_pct, accuracy = 0.1), ")<br/><br/>",
      "<b>Top 5 ancestries:</b><br/>",
      top5_html
    )
  )

anc_pal_fn <- colorFactor(
  palette = unname(anc_pal_named[anc_plot_groups]),
  domain  = anc_plot_groups
)

map_ancestry <- leaflet(anc_sf_leaflet, options = leafletOptions(minZoom = 12)) |>
  addProviderTiles(providers$CartoDB.Positron) |>
  addPolygons(
    fillColor   = ~ anc_pal_fn(ancestry_group),
    fillOpacity = ~ 0.25 + dominant_ancestry_pct * 0.35,
    color       = "white", weight = 1,
    highlightOptions = highlightOptions(
      color = "#333", weight = 2,
      fillOpacity = 0.75, bringToFront = TRUE
    ),
    popup = ~ popup_html,
    label = ~ paste0(dominant_ancestry, " — ", percent(dominant_ancestry_pct, accuracy = 1))
  ) |>
  addPolygons(
    data        = muni_sf,
    fill        = FALSE,
    color       = "black", weight = 2,
    label       = ~ str_extract(NAME, "^[^,]+")
  ) |>
  addLegend(
    pal      = anc_pal_fn,
    values   = ~ ancestry_group,
    title    = "Dominant ancestry",
    position = "bottomright"
  ) |>
  setView(lng = -74.482, lat = 40.797, zoom = 13)

anc_out <- file.path(getwd(), OUT_DIR, "morristown_dominant_ancestry.html")
saveWidget(
  map_ancestry,
  file          = anc_out,
  selfcontained = TRUE,
  title         = "Morristown Area — Dominant Ancestry"
)
message("Saved: ", anc_out)

# ----- Done ------------------------------------------------------------------
message("\n✓ All outputs written to ", OUT_DIR, "/")
message("  morristown_ancestry_static.png")
message("  morristown_race_static.png")
message("  morristown_race_ethnicity.html")
message("  morristown_dominant_ancestry.html")
