#!/usr/bin/env Rscript
# GSA's buildings as points (location_code, name, installation_name,
# owned_or_leased, street_address, city, stusps, zip, zip4, county_geoid,
# cell_geoid, point_in_state), from the buildings spreadsheet of its Inventory
# of Owned and Leased Properties pinned in inputs/: the active buildings GSA
# owns or leases, not those of other agencies. Run counties and
# places-county-subdivisions first.
#
# location_code is GSA's building number (DC0031): two letters for the state
# and four digits, sometimes with a two-letter suffix. It is the Real Property
# Unique Identifier GSA reports to the Federal Real Property Profile, and the
# code on its lease inventory.
#
# county_geoid and cell_geoid are where the point falls. point_in_state is
# FALSE where that is another state than the address: GSA's coordinates put a
# few buildings elsewhere, and those points, counties and cells should not be
# used.

source("code/utils.R")

# GSA replaces the spreadsheet about weekly under a new address and deletes the
# old one, so the copy in inputs/ is pinned by the date in its name; bump
# gsa_version to update it.
catalog_url <- "https://catalog.data.gov/dataset/inventory-of-owned-and-leased-properties-iolp"
gsa_version <- "2026-12-18"
gsa_xlsx <- str_c("inputs/iolp-buildings-", gsa_version, ".xlsx")

if (!file.exists(gsa_xlsx)) {
  link <-
    read_file(catalog_url) |>
    str_extract("https://inventory\\.data\\.gov/[^\"]+iolp-buildings\\.xlsx")
  if (is.na(link)) stop("no buildings spreadsheet linked from ", catalog_url)
  current <- str_extract(basename(link), "^\\d{4}-\\d{1,2}-\\d{1,2}")
  if (current != gsa_version) {
    stop("the current GSA file is dated ", current, ", not gsa_version ", gsa_version)
  }
  options(timeout = 600)
  tmp <- tempfile(fileext = ".xlsx")
  download.file(link, tmp, mode = "wb", quiet = TRUE)
  invisible(file.copy(tmp, gsa_xlsx))
}

# GDAL reads the sheet; every column as text so ZIP codes keep their zeros
sheet <-
  st_read(gsa_xlsx, options = c("FIELD_TYPES=STRING", "HEADERS=FORCE"), quiet = TRUE) |>
  as_tibble() |>
  rename_with(\(x) str_replace_all(str_to_lower(x), "[^a-z0-9]+", "_")) |>
  mutate(across(everything(), \(x) na_if(str_squish(x), "")))

buildings <-
  sheet |>
  transmute(
    location_code,
    name = real_property_asset_name,
    # GSA writes N/A for a building that is not part of an installation
    installation_name = na_if(installation_name, "N/A"),
    owned_or_leased = str_to_lower(owned_or_leased),
    street_address,
    city,
    stusps = state,
    zip = str_extract(zip_code, "^\\d{5}"),
    zip4 = str_match(zip_code, "^\\d{5}-?(\\d{4})$")[, 2],
    lat = as.numeric(latitude),
    long = as.numeric(longitude)
  ) |>
  arrange(location_code)

stopifnot(
  !anyNA(buildings$location_code),
  !anyDuplicated(buildings$location_code),
  all(str_detect(buildings$location_code, "^[A-Z]{2}\\d{4}[A-Z]{0,2}$")),
  all(buildings$owned_or_leased %in% c("owned", "leased")),
  # the sheet has had only active buildings; a new status or type needs a column
  all(sheet$building_status == "ACTIVE"),
  all(sheet$real_property_asset_type == "BUILDING"),
  !anyNA(buildings$lat),
  !anyNA(buildings$long),
  all(buildings$stusps %in% state_codes)
)

buildings_sf <- st_as_sf(buildings, coords = c("long", "lat"), crs = 4326)

# ---- county and cell of each point -------------------------------------------

gsa_sf <-
  buildings_sf |>
  bind_cols(locate_points(buildings_sf)) |>
  mutate(point_in_state = coalesce(point_stusps == stusps, FALSE)) |>
  select(
    location_code, name, installation_name, owned_or_leased, street_address, city,
    stusps, zip, zip4, county_geoid, cell_geoid, point_in_state
  )

stopifnot(
  nrow(gsa_sf) == nrow(buildings),
  !any(st_is_empty(gsa_sf)),
  st_crs(gsa_sf) == st_crs(4326),
  all(is.na(gsa_sf$zip4) | !is.na(gsa_sf$zip)),
  # a building in its state has a county and a cell there
  !anyNA(gsa_sf$county_geoid[gsa_sf$point_in_state]),
  !anyNA(gsa_sf$cell_geoid[gsa_sf$point_in_state]),
  # bad coordinates are rare; many means the sheet's columns moved
  mean(gsa_sf$point_in_state) > 0.98,
  all(validUTF8(na.omit(gsa_sf$name)))
)
# GSA lists about 7,700 buildings
stopifnot(between(nrow(gsa_sf), 6000, 10000))

sf::st_write(
  gsa_sf,
  dsn = "data/gsa-buildings-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/gsa-buildings-sf.parquet"),
  quiet = TRUE
)
