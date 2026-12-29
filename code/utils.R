Sys.setenv(ARROW_DEFAULT_MEMORY_POOL = "system")

library(sf)
library(dplyr)
library(readr)
library(stringr)
library(purrr)
library(glue)

geo_vintage <- 2025L # Census boundary vintage used by every script
# the 50 states, DC and the five territories the Census publishes boundaries for
state_codes <- c(state.abb, "DC", "PR", "GU", "VI", "MP", "AS")

options(tigris_use_cache = TRUE)

# Source literals parse as Encoding "unknown", so `==` fails in non-UTF-8 locales.
utf8_literal <- function(x) {
  Encoding(x) <- "UTF-8"
  x
}

# Where each point falls: the county and the cell (place or county subdivision)
# it is in, and the state it is in or off the coast of. Needs counties and
# places-county-subdivisions built. Returns one row per point, in order.
#
# A point outside every polygon (a pier, a shoreline the generalized boundary
# cuts off) takes the nearest county and cell within nearest_max_m. point_stusps
# is the state of the county the point is in, else of the nearest county within
# offshore_max_m, so a light or an island off a state's coast still counts as
# that state's; NA beyond that.
locate_points <- function(points, nearest_max_m = 500, offshore_max_m = 100000) {
  counties <-
    st_read("data/counties-sf.parquet", quiet = TRUE) |>
    select(county_geoid = geoid, county_stusps = stusps)
  cells <-
    st_read("data/places-county-subdivisions-sf.parquet", quiet = TRUE) |>
    select(cell_geoid = geoid)

  # the row of the polygon each point is in (dist_m 0), else of the nearest one
  nearest <- function(polygons) {
    # the partition was built planar; join the same way
    suppressMessages(sf_use_s2(FALSE))
    hit <- suppressMessages(st_within(points, polygons))
    # a point in two polygons means they overlap
    stopifnot(all(lengths(hit) <= 1))
    row <- rep(NA_integer_, nrow(points))
    row[lengths(hit) == 1] <- unlist(hit)
    dist_m <- if_else(is.na(row), NA_real_, 0)
    outside <- which(is.na(row))
    if (length(outside) > 0) {
      suppressMessages(sf_use_s2(TRUE))
      row[outside] <- st_nearest_feature(points[outside, ], polygons)
      dist_m[outside] <- as.numeric(
        st_distance(points[outside, ], polygons[row[outside], ], by_element = TRUE)
      )
    }
    tibble(row, dist_m)
  }

  s2_was <- sf_use_s2()
  on.exit(suppressMessages(sf_use_s2(s2_was)))
  in_county <- nearest(counties)
  in_cell <- nearest(cells)

  tibble(
    county_geoid = if_else(
      in_county$dist_m <= nearest_max_m, counties$county_geoid[in_county$row], NA_character_
    ),
    cell_geoid = if_else(
      in_cell$dist_m <= nearest_max_m, cells$cell_geoid[in_cell$row], NA_character_
    ),
    point_stusps = if_else(
      in_county$dist_m <= offshore_max_m, counties$county_stusps[in_county$row], NA_character_
    )
  )
}
