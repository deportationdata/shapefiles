#!/usr/bin/env Rscript
# ICE detention facilities as points, from deportationdata/ice-detention-facilities
# (data/facilities-latest-sf.parquet), read afresh by code/tiles.R at each build
# and kept in no file here. detention_facility_code is ICE's code for the facility.

source("code/utils.R")

# type-detailed is the branch the facility list is published from; main once it merges
facilities <- st_read(
  "/vsicurl/https://github.com/deportationdata/ice-detention-facilities/raw/refs/heads/type-detailed/data/facilities-latest-sf.parquet",
  quiet = TRUE
)

# Facilities ICE has given no code are published without one; the project's
# own XX code for each is in the augmented file, matched on the whole address.
place <- c("name", "address", "city", "state")
project_codes <-
  st_read(
    "/vsicurl/https://github.com/deportationdata/ice-detention-facilities/raw/refs/heads/type-detailed/data/facilities-augmented.parquet",
    quiet = TRUE
  ) |>
  as_tibble() |>
  filter(str_starts(detention_facility_code, "XX")) |>
  select(project_code = detention_facility_code, all_of(place))
stopifnot(!anyDuplicated(select(project_codes, all_of(place))))

facilities <-
  facilities |>
  left_join(project_codes, by = place, na_matches = "never") |>
  mutate(detention_facility_code = coalesce(detention_facility_code, project_code)) |>
  select(-project_code)
stopifnot(!anyNA(facilities$detention_facility_code))

# A map needs a point to draw: facilities with no address to geocode are left out.
detention_facilities_sf <-
  facilities |>
  filter(!st_is_empty(facilities)) |>
  select(detention_facility_code, name, city, state, type_simplified) |>
  arrange(detention_facility_code)

message(glue(
  "{nrow(detention_facilities_sf)} of {nrow(facilities)} facilities: ",
  "{sum(str_starts(facilities$detention_facility_code, 'XX'))} with the project's code, ",
  "{sum(st_is_empty(facilities))} without a point"
))

stopifnot(
  nrow(detention_facilities_sf) >= 600,
  !anyDuplicated(detention_facilities_sf$detention_facility_code),
  !anyNA(detention_facilities_sf$name),
  all(st_geometry_type(detention_facilities_sf) == "POINT"),
  st_crs(detention_facilities_sf) == st_crs(4326)
)

detention_facilities_sf
