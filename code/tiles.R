#!/usr/bin/env Rscript
# PMTiles of each level a map draws, cut by tippecanoe (brew install tippecanoe)
# from data/ and uploaded to R2 by .github/workflows/build-tiles.yml.

source("code/utils.R")

OUT_DIR <- "tiles"

# `cols` ride the tiles as string properties, the first `key` of them the
# feature's id: geoid, the Census identifier, or the level's own code.
# World maps open below zoom 2, so the countries' levels start at 0. With
# `pixel_rule`, a feature enters at the zoom where it first covers a pixel; a
# file with a `minzoom` column of its own says where each feature enters. A
# `file` that is a script is run for its level rather than read from data/.
LEVELS <- tribble(
  ~level                     , ~file                                   , ~cols                                                    , ~key , ~minzoom , ~maxzoom , ~pixel_rule , ~max_bytes ,
  "nationwide"               , "nationwide-sf.parquet"                 , c("geoid", "name")                                       ,    1 ,        2 ,        8 , FALSE       , NA         ,
  "countries"                , "countries-sf.parquet"                  , c("country_code", "name")                                ,    1 ,        0 ,       10 , FALSE       , NA         ,
  "countries_disputes"       , "countries-disputes-sf.parquet"         , c("name", "country_code", "note")                        ,    1 ,        0 ,       10 , FALSE       , NA         ,
  "countries_disputed_areas" , "countries-disputed-areas-sf.parquet"   , c("name", "country_code", "note")                        ,    1 ,        0 ,       10 , FALSE       , NA         ,
  "countries_disputed_hatch" , "countries-disputed-hatch-sf.parquet"   , c("level")                                               ,    1 ,        0 ,        6 , FALSE       , NA         ,
  "states"                   , "states-sf.parquet"                     , c("geoid", "stusps", "name")                             ,    1 ,        2 ,       10 , FALSE       , NA         ,
  "counties"                 , "counties-sf.parquet"                   , c("geoid", "stusps", "name")                             ,    1 ,        2 ,       10 , FALSE       , NA         ,
  "cbsas"                    , "cbsas-sf.parquet"                      , c("geoid", "name", "lsad")                               ,    1 ,        2 ,       10 , FALSE       , NA         ,
  "csas"                     , "csas-sf.parquet"                       , c("geoid", "name")                                       ,    1 ,        2 ,       10 , FALSE       , NA         ,
  "metro_divisions"          , "metro-divisions-sf.parquet"            , c("geoid", "name", "lsad")                               ,    1 ,        2 ,       10 , FALSE       , NA         ,
  "places"                   , "places-sf.parquet"                     , c("geoid", "stusps", "name")                             ,    1 ,        2 ,       12 , TRUE        , NA         ,
  # Northeast tiles at z4-z5 reach ~0.93 MB; the 500 KB default drops a third
  "cells"                    , "places-county-subdivisions-sf.parquet" , c("geoid", "short_name", "name")                         ,    1 ,        2 ,       12 , TRUE        ,        1e6 ,
  # a zone is one row on land and one on water
  "border_zones"             , "border-zones-sf.parquet"               , c("zone", "water", "name")                               ,    2 ,        2 ,       10 , FALSE       , NA         ,
  "border_zones_cbp"         , "border-zones-cbp-sf.parquet"           , c("zone", "water", "name")                               ,    2 ,        2 ,       10 , FALSE       , NA         ,
  "airports_cbp"             , "airports-cbp-sf.parquet"               , c("airport_code", "name", "city", "stusps", "source")    ,    1 ,        2 ,       10 , FALSE       , NA         ,
  "detention_facilities"     , "code/detention-facilities.R"           , c("detention_facility_code", "name", "city", "state")    ,    1 ,        2 ,       10 , FALSE       , NA
)

# The zoom at which a feature first covers a square CSS pixel: a MapLibre tile
# is 512 px wide, so a pixel spans 40075 km * cos(lat) / (512 * 2^z).
pixel_minzoom <- function(x, minzoom, maxzoom) {
  area_km2 <- as.numeric(st_area(x)) / 1e6
  lat <-
    st_centroid(st_geometry(x), of_largest_polygon = TRUE) |>
    st_coordinates() |>
    as_tibble() |>
    pull(Y)
  z <- ceiling(log2(40075.016 * cos(lat * pi / 180) / (512 * sqrt(area_km2))))
  as.integer(pmin(pmax(z, minzoom), maxzoom))
}

# tippecanoe can't read minzoom from a property, but its -j filter can gate on
# `$zoom` per value, then drop the property (-x would drop it before the gate).
zoom_filter <- function(minzoom) {
  gates <- glue(
    '["all",[">=","$zoom",{z}],["==","minzoom",{z}]]',
    z = sort(unique(minzoom))
  )
  glue(
    '{{"*":["all",["any",{str_flatten_comma(gates)}],',
    '["attribute-filter","minzoom",false]]}}'
  )
}

# Read back: the layer, every feature at maxzoom (tile splits duplicate, so
# >=), the pixel tier at a national zoom, and the properties a map keys on.
check_tiles <- function(out, level, cols, minzoom, maxzoom, pixel_rule, x) {
  features_at <- function(z) {
    layers <- st_layers(out, options = glue("ZOOM_LEVEL={z}"))
    stopifnot(identical(pluck(layers, "name"), level))
    pluck(layers, "features")
  }
  stopifnot(features_at(maxzoom) >= nrow(x))
  if (pixel_rule) {
    z <- minzoom + 2
    n <- nrow(filter(x, minzoom <= z))
    stopifnot(between(features_at(z), n * 5 / 6, n * 3))
  }
  probe <- read_sf(
    out,
    query = glue("SELECT * FROM {level} LIMIT 5"),
    options = glue("ZOOM_LEVEL={maxzoom}"),
    quiet = TRUE
  )
  stopifnot(all(cols %in% names(probe)))
}

read_level <- function(file) {
  if (str_ends(file, "\\.R")) {
    return(pluck(source(file, local = TRUE), "value"))
  }
  st_read(file.path("data", file), quiet = TRUE)
}

build_level <- function(
  level,
  file,
  cols,
  key,
  minzoom,
  maxzoom,
  pixel_rule,
  max_bytes
) {
  x <-
    read_level(file) |>
    select(all_of(cols), any_of("minzoom")) |>
    mutate(across(all_of(cols), as.character))
  id <- select(st_drop_geometry(x), all_of(head(cols, key)))
  stopifnot(
    !anyDuplicated(id),
    !anyNA(id),
    !any(st_is_empty(x)),
    all(abs(st_bbox(x)) <= c(180, 90, 180, 90))
  )
  if (pixel_rule) {
    x <- mutate(x, minzoom = pixel_minzoom(x, minzoom, maxzoom))
  }
  gated <- "minzoom" %in% names(x)
  input <- file.path(tempdir(), glue("{level}.geojsons"))
  unlink(input)
  st_write(x, input, driver = "GeoJSONSeq", quiet = TRUE)

  # Oversize tiles drop their smallest features rather than merge neighbours
  # under one id, which a map keyed on that id would mislabel.
  out <- file.path(OUT_DIR, glue("{level}.pmtiles"))
  unlink(out)
  args <- c(
    "-o",
    out,
    "-l",
    level,
    glue("-Z{minzoom}"),
    glue("-z{maxzoom}"),
    "--no-simplification-of-shared-nodes",
    "--drop-smallest-as-needed",
    # points are otherwise thinned below the top zoom
    if (all(st_geometry_type(x) == "POINT")) "-r1",
    if (gated) c("-j", shQuote(zoom_filter(pull(x, minzoom)))),
    if (!is.na(max_bytes)) sprintf("-M%d", max_bytes),
    "-q",
    input
  )
  stopifnot(system2("tippecanoe", args) == 0)
  check_tiles(out, level, cols, minzoom, maxzoom, pixel_rule, x)

  tiers <- ""
  if (pixel_rule) {
    entering <-
      x |>
      st_drop_geometry() |>
      count(minzoom) |>
      mutate(tier = glue("z{minzoom}: {n}")) |>
      pull(tier)
    tiers <- glue(" (entering at {str_flatten(entering, ', ')})")
  }
  message(glue(
    "wrote {out}: {round(file.size(out) / 1e6, 1)} MB, {nrow(x)} features{tiers}"
  ))
}

stopifnot("tippecanoe is required" = nzchar(Sys.which("tippecanoe")))
levels <- commandArgs(trailingOnly = TRUE)
stopifnot(levels %in% pull(LEVELS, level))
dir.create(OUT_DIR, showWarnings = FALSE)

LEVELS |>
  filter(length(levels) == 0 | level %in% levels) |>
  pwalk(build_level)
