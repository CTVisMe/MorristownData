# ============================================================================
# Filter raw datasets to the Morristown area (3 munis) for fast iteration.
# ----------------------------------------------------------------------------
# Run this ONCE after downloading/refreshing the raw files. Downstream scripts
# read the filtered subsets in data/filtered/ instead of the multi-million-row
# raw files in data/.
#
# Scope (per project preference):
#   Morristown Town    MuniID 1424
#   Morris Twp         MuniID 1422
#   Morris Plains Boro MuniID 1423
#
# Inputs:
#   data/NJ_Construction_Permit_Data_20260501.csv  (~2.7M rows, statewide)
#   data/ParcelsMODIV/ParcelsMODIV.shp             (~183K Morris Co. parcels)
#
# Outputs:
#   data/filtered/permits_morristown_area.csv      (~24K rows)
#   data/filtered/parcels_morristown_area.gpkg     (~16K parcels w/ geometry)
#
# To run:   Rscript scripts/00_filter_data.R
# ============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(sf)
  library(scales)
})

filter <- dplyr::filter
mutate <- dplyr::mutate

# Project root resolution (same pattern as map script)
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
  stop("Could not locate project root.")
}
proj_root <- get_proj_root()
message(sprintf("Project root: %s", proj_root))

# Target municipalities (NJ 4-digit county+muni codes)
TARGET_MUNIS <- c(
  "1422" = "Morris Twp",
  "1423" = "Morris Plains Boro",
  "1424" = "Morristown Town"
)

filtered_dir <- file.path(proj_root, "data", "filtered")
dir.create(filtered_dir, showWarnings = FALSE, recursive = TRUE)

# ----- Permits ---------------------------------------------------------------
permits_csv <- file.path(proj_root, "data", "NJ_Construction_Permit_Data_20260501.csv")
stopifnot(file.exists(permits_csv))

message("Filtering permits to Morristown area...")
permits <- read_csv(
  permits_csv,
  col_types = cols(.default = col_character()),
  progress  = FALSE
) %>%
  filter(`Muni Code` %in% names(TARGET_MUNIS))

out_permits <- file.path(filtered_dir, "permits_morristown_area.csv")
write_csv(permits, out_permits)
message(sprintf("  wrote %s rows -> %s", comma(nrow(permits)), out_permits))

# ----- Parcels ---------------------------------------------------------------
parcels_shp <- file.path(proj_root, "data", "ParcelsMODIV", "ParcelsMODIV.shp")
stopifnot(file.exists(parcels_shp))

message("Filtering parcels to Morristown area...")
parcels <- st_read(parcels_shp, quiet = TRUE) %>%
  filter(as.character(MuniID) %in% names(TARGET_MUNIS))

out_parcels <- file.path(filtered_dir, "parcels_morristown_area.gpkg")
# Overwrite if exists
if (file.exists(out_parcels)) file.remove(out_parcels)
st_write(parcels, out_parcels, quiet = TRUE)
message(sprintf("  wrote %s parcels -> %s", comma(nrow(parcels)), out_parcels))

message("Done.")
