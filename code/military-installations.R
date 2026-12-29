#!/usr/bin/env Rscript
# Military installations as polygons (areaid, name, coast_guard, stusps), from
# the geo_vintage TIGER/Line file. Run counties and places-county-subdivisions
# first.
#
# The Census draws the larger installations and some small ones, so a base that
# is missing here may still exist: the Coast Guard's are about 80 of its several
# hundred stations. The areas are the Census's own outlines, not legal
# boundaries. stusps is the state of a point inside the installation; a few
# cross a state line.

source("code/utils.R")

installations <-
  tigris::military(year = geo_vintage) |>
  transmute(
    areaid = AREAID,
    name = FULLNAME,
    coast_guard = str_detect(FULLNAME, "Coast Guard"),
    geometry
  ) |>
  st_transform(4326) |>
  # one outline crosses itself
  st_make_valid() |>
  arrange(areaid)

inside <- suppressWarnings(st_point_on_surface(installations))

military_sf <-
  installations |>
  mutate(stusps = locate_points(inside)$point_stusps, .after = coast_guard)

stopifnot(
  !anyNA(military_sf$areaid),
  !anyDuplicated(military_sf$areaid),
  !anyNA(military_sf$name),
  all(validUTF8(military_sf$name)),
  !any(st_is_empty(military_sf)),
  all(st_is_valid(military_sf)),
  all(st_geometry_type(military_sf) %in% c("POLYGON", "MULTIPOLYGON")),
  st_crs(military_sf) == st_crs(4326),
  between(nrow(military_sf), 600, 1000),
  sum(military_sf$coast_guard) > 50
)

sf::st_write(
  military_sf,
  dsn = "data/military-installations-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/military-installations-sf.parquet"),
  quiet = TRUE
)
