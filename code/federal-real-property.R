#!/usr/bin/env Rscript
# Federal real property as points (reporting_agency, reporting_bureau,
# property_id, using_agency, using_bureau, installation_id, installation_name,
# property_type, property_use, legal_interest, street_address, city, stusps,
# zip, zip4, country, county_geoid, cell_geoid, point_in_state), from the public
# file of the Federal Real Property Profile pinned in inputs/: the buildings,
# structures and land that agencies report to GSA each year, at the coordinates
# they report. Run counties and places-county-subdivisions first.
#
# The public file has no Defense property. Assets reported without coordinates
# are left out here, about 3.5% of the file: nearly all of the Tennessee Valley
# Authority's, half of NASA's, and everything the FBI, the Secret Service and
# the State Department's overseas buildings office report.
#
# property_id is the Real Property Unique Identifier, which an agency keeps the
# same from year to year. It is unique within reporting_agency and
# reporting_bureau, not across them. For property GSA reports it is the
# location_code of gsa-buildings-sf.parquet, and using_bureau says which agency
# is in the building. The two files are from different dates, so each has
# buildings the other lacks.
#
# Many assets share a point: some agencies give every asset of an installation
# the installation's coordinates.
#
# stusps is the state reported, or the territory; NA abroad and on the minor
# outlying islands. county_geoid and cell_geoid are where the point falls.
# point_in_state is FALSE where that is another state than the one reported.
# Most of those points are right: a park, trail or reservoir that spans states
# is reported under one of them. A few are mistyped coordinates.

source("code/utils.R")

# GSA posts each fiscal year's file under its own address, linked from
# https://catalog.data.gov/dataset/fy-2025-federal-real-property-profile-frpp-public-dataset;
# for a new year change frpp_year and frpp_url together.
frpp_year <- 2025L
frpp_url <- str_c(
  "https://inventory.data.gov/dataset/f9c6364b-7d88-4621-b649-f1282a9132f6/resource/",
  "ab42c97a-445f-42d1-81c7-bc8fc92f5407/download/frpp_public_dataset_fy25_final.xlsx"
)
frpp_xlsx <- str_c("inputs/frpp-public-fy", frpp_year, ".xlsx")

if (!file.exists(frpp_xlsx)) {
  options(timeout = 3600)
  tmp <- tempfile(fileext = ".xlsx")
  download.file(frpp_url, tmp, mode = "wb", quiet = TRUE)
  invisible(file.copy(tmp, frpp_xlsx))
}

# GDAL reads the sheet; every column as text so ZIP codes keep their zeros
sheet <-
  st_read(frpp_xlsx, options = c("FIELD_TYPES=STRING", "HEADERS=FORCE"), quiet = TRUE) |>
  as_tibble() |>
  rename_with(\(x) str_replace_all(str_to_lower(x), "[^a-z0-9]+", "_")) |>
  select(
    reporting_agency, reporting_bureau, real_property_unique_identifier,
    using_agency, using_bureau, installation_id, installation_name,
    real_property_type, real_property_use, legal_interest_indicator,
    street_address, city_name, state_code, zip_code, country_name, latitude, longitude
  ) |>
  mutate(across(everything(), \(x) na_if(str_squish(x), "")))

# the file gives a state's FIPS code, and for a territory only its name, as the country
state_fips <-
  st_read("data/states-sf.parquet", quiet = TRUE) |>
  st_drop_geometry() |>
  select(state_code = geoid, state_stusps = stusps)
territories <- c(
  "PUERTO RICO" = "PR", "VIRGIN ISLANDS" = "VI", "GUAM" = "GU",
  "NORTHERN MARIANA ISLANDS" = "MP", "AMERICAN SAMOA" = "AS"
)

assets <-
  sheet |>
  left_join(state_fips, by = "state_code") |>
  transmute(
    reporting_agency,
    reporting_bureau,
    property_id = real_property_unique_identifier,
    using_agency,
    using_bureau,
    installation_id,
    installation_name,
    property_type = str_to_lower(real_property_type),
    property_use = real_property_use,
    legal_interest = str_to_lower(legal_interest_indicator),
    street_address,
    city = city_name,
    stusps = coalesce(state_stusps, unname(territories[country_name])),
    zip = str_extract(zip_code, "^\\d{5}"),
    zip4 = str_match(zip_code, "^\\d{5}-?(\\d{4})$")[, 2],
    country = country_name,
    lat = as.numeric(latitude),
    long = as.numeric(longitude)
  ) |>
  arrange(reporting_agency, reporting_bureau, property_id)

stopifnot(
  !anyNA(assets$property_id),
  !anyDuplicated(assets[c("reporting_agency", "reporting_bureau", "property_id")]),
  # every state code in the file is a state's
  all(is.na(sheet$state_code) | sheet$state_code %in% state_fips$state_code),
  all(is.na(assets$stusps) | assets$stusps %in% state_codes),
  !any(assets$country == "UNITED STATES" & is.na(assets$stusps), na.rm = TRUE)
)

# the Bureau of Reclamation and the Fish and Wildlife Service give 11.111111,
# -111.111111, a point in the Pacific, for assets they have not located
placeholder <- coalesce(assets$lat == 11.111111 & assets$long == -111.111111, FALSE)
located <-
  assets |>
  filter(!placeholder, !is.na(lat), !is.na(long), !(lat == 0 & long == 0))

stopifnot(
  all(between(located$lat, -90, 90)),
  all(between(located$long, -180, 180)),
  all(located$property_type %in% c("building", "structure", "land")),
  # most assets have coordinates; far fewer means the sheet's columns moved
  nrow(located) / nrow(assets) > 0.9
)

assets_sf <- st_as_sf(located, coords = c("long", "lat"), crs = 4326)

# ---- county and cell of each point -------------------------------------------

frpp_sf <-
  assets_sf |>
  bind_cols(locate_points(assets_sf)) |>
  mutate(
    point_in_state = if_else(is.na(stusps), NA, coalesce(point_stusps == stusps, FALSE))
  ) |>
  select(
    reporting_agency, reporting_bureau, property_id, using_agency, using_bureau,
    installation_id, installation_name, property_type, property_use, legal_interest,
    street_address, city, stusps, zip, zip4, country, county_geoid, cell_geoid,
    point_in_state
  )

# another placeholder would show as many assets at one point far from every state
far_points <-
  frpp_sf |>
  filter(is.na(county_geoid), !is.na(stusps), !point_in_state) |>
  st_coordinates() |>
  as_tibble() |>
  count(X, Y)
gsa_ids <- frpp_sf$property_id[frpp_sf$reporting_agency == "GENERAL SERVICES ADMINISTRATION"]

stopifnot(
  nrow(frpp_sf) == nrow(located),
  !any(st_is_empty(frpp_sf)),
  st_crs(frpp_sf) == st_crs(4326),
  all(is.na(frpp_sf$zip4) | !is.na(frpp_sf$zip)),
  all(far_points$n < 50),
  mean(frpp_sf$point_in_state, na.rm = TRUE) > 0.97,
  # GSA's ids are its building numbers
  mean(str_detect(gsa_ids, "^[A-Z]{2}\\d{4}[A-Z]{0,2}$")) > 0.95,
  all(validUTF8(na.omit(frpp_sf$installation_name)))
)
# the FY2025 file has about 296,000 assets with coordinates
stopifnot(between(nrow(frpp_sf), 200000, 400000))

sf::st_write(
  frpp_sf,
  dsn = "data/federal-real-property-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/federal-real-property-sf.parquet"),
  quiet = TRUE
)
