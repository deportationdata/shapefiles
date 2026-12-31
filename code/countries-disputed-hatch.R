#!/usr/bin/env Rscript
# Hatching for the disputed areas of data/countries-disputed-areas-sf.parquet,
# as lines: a fill pattern is drawn at the size of the last whole zoom and
# cross-faded to the next, which smears it at every zoom between. Run
# countries-disputed-areas.R first.
#
# The lines are straight in Web Mercator, y = c - x: down to the right, across
# Western Sahara, which lies the other way. They are HATCH_PX screen pixels
# apart at a whole zoom and up to twice that before the next, where the lines
# between them come in: a line's minzoom is the first zoom it is drawn at, and
# the lines of one zoom are every other line of the next. Past MAX_ZOOM the
# lines only spread.

source("code/utils.R")

HATCH_PX <- 3
MAX_ZOOM <- 6
MERCATOR_WIDTH <- 2 * pi * 6378137 # meters; a MapLibre tile is 512 px wide

areas <-
  st_read("data/countries-disputed-areas-sf.parquet", quiet = TRUE) |>
  st_geometry() |>
  st_transform(3857) |>
  st_make_valid() |>
  st_union()

# c steps by the spacing across the lines times sqrt(2)
step <- HATCH_PX * sqrt(2) * MERCATOR_WIDTH / (512 * 2^MAX_ZOOM)
box <- st_bbox(areas)
line_at <- function(i) {
  rbind(
    c(box[["xmin"]], i * step - box[["xmin"]]),
    c(box[["xmax"]], i * step - box[["xmax"]])
  )
}

# line i enters one zoom earlier for each time 2 divides i
countries_disputed_hatch <-
  tibble(
    i = seq(
      floor((box[["ymin"]] + box[["xmin"]]) / step),
      ceiling((box[["ymax"]] + box[["xmax"]]) / step)
    )
  ) |>
  mutate(
    twos = map_int(i, \(i) sum(i %% 2^seq_len(MAX_ZOOM) == 0)),
    minzoom = as.integer(MAX_ZOOM - twos)
  ) |>
  summarize(
    geometry = st_sfc(st_multilinestring(map(i, line_at)), crs = 3857),
    .by = minzoom
  ) |>
  st_as_sf() |>
  st_intersection(areas) |>
  st_collection_extract("LINESTRING") |>
  suppressWarnings() |>
  summarize(geometry = st_union(geometry), .by = minzoom) |>
  st_cast("MULTILINESTRING") |>
  st_transform(4326) |>
  arrange(minzoom) |>
  mutate(level = minzoom, .before = minzoom)

stopifnot(
  identical(pull(countries_disputed_hatch, minzoom), 0:MAX_ZOOM),
  !any(st_is_empty(countries_disputed_hatch)),
  st_crs(countries_disputed_hatch) == st_crs(4326)
)

sf::st_write(
  countries_disputed_hatch,
  dsn = "data/countries-disputed-hatch-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/countries-disputed-hatch-sf.parquet"),
  quiet = TRUE
)
