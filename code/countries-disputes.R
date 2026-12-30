#!/usr/bin/env Rscript
# The disputed borders inside data/countries-simplified-sf.parquet, as lines to
# draw over it. Run countries-simplified.R first: it cuts the territories out and
# leaves the pieces in the cache.

source("code/utils.R")

MIN_PART_KM2 <- 200 # as in countries-simplified.R

territories <- tribble(
  ~name, ~country_code, ~note,
  "Western Sahara", "MAR",
  "Claimed by Morocco and by the Polisario Front; the United States recognizes Morocco's claim",
  "Somaliland", "SOM", "Self-governing; claimed by Somalia",
  "Northern Cyprus", "CYP", "Self-governing; claimed by Cyprus",
  "Crimea", "UKR", "Held by Russia; claimed by Ukraine",
  "Abkhazia", "GEO", "Self-governing; claimed by Georgia",
  "South Ossetia", "GEO", "Self-governing; claimed by Georgia",
  "Transnistria", "MDA", "Self-governing; claimed by Moldova"
)

disputed_areas <- tribble(
  ~country_code, ~name, ~note,
  "XQO", "Aksai Chin", "Administered by China; claimed by India",
  "XSQ", "Siachen", "Claimed by India and by Pakistan",
  "XQN", "Abyei", "Claimed by Sudan and by South Sudan"
)

sf_use_s2(FALSE)
cache <- path.expand(rappdirs::user_cache_dir("us-shapefiles"))
# the parts countries-simplified.R keeps: the cut leaves slivers along the coasts
pieces <- st_read(file.path(cache, "countries-simplified-pieces.parquet"), quiet = TRUE) |>
  st_cast("MULTIPOLYGON") |>
  st_cast("POLYGON", warn = FALSE) |>
  mutate(km2 = as.numeric(st_area(st_transform(geometry, 6933))) / 1e6) |>
  group_by(country_code) |>
  filter(km2 >= MIN_PART_KM2 | km2 == max(km2)) |>
  ungroup()
countries_simplified <- st_read("data/countries-simplified-sf.parquet", quiet = TRUE)

shared_border <- function(a, b) {
  x <- suppressMessages(
    st_intersection(st_boundary(st_union(a)), st_boundary(st_union(b)))
  )
  if (any(st_geometry_type(x) == "GEOMETRYCOLLECTION")) {
    x <- st_collection_extract(x, "LINESTRING")
  }
  x <- st_union(x[st_dimension(x) == 1]) # where they only touch: points
  stopifnot(length(x) == 1, !st_is_empty(x))
  st_line_merge(st_cast(x, "MULTILINESTRING"))
}
piece <- function(country_code, name = NA) {
  st_geometry(pieces)[pieces$country_code == country_code & pieces$piece %in% name]
}

territory_lines <- territories |>
  mutate(geometry = do.call(c, map2(country_code, name, \(g, n) {
    shared_border(piece(g, n), piece(g))
  }))) |>
  select(country_code, name, note, geometry)

# State's Bulletin 23 ends the international boundary at 32 47' 20" N
line_of_control <- tibble(
  country_code = "IND",
  name = "Kashmir: Line of Control",
  note = "Divides the parts of Kashmir administered by India and by Pakistan; the United States considers the whole region in dispute",
  geometry = shared_border(piece("IND"), piece("PAK")) |>
    st_intersection(st_as_sfc(st_bbox(
      c(xmin = 60, ymin = 32 + 47 / 60 + 20 / 3600, xmax = 90, ymax = 40),
      crs = 4326
    )))
)

outline <- function(x) st_cast(st_boundary(st_union(x)), "MULTILINESTRING")

# the islands northeast of Hokkaido (Bulletin 32)
japan <- countries_simplified |>
  filter(country_code == "JPN") |>
  st_cast("POLYGON", warn = FALSE)
japan_xy <- suppressWarnings(st_coordinates(st_centroid(st_geometry(japan))))
northern_islands <- japan[japan_xy[, 1] > 145.3 & japan_xy[, 2] > 43.6, ]

area_lines <- bind_rows(
  disputed_areas |>
    mutate(geometry = do.call(c, map(country_code, \(g) {
      outline(filter(countries_simplified, country_code == g))
    }))),
  tibble(
    country_code = "JPN",
    name = "Etorofu, Kunashiri, Shikotan and the Habomai Islets",
    note = "Occupied by the Soviet Union in 1945, administered by Russia, claimed by Japan; the United States recognizes them as Japan's",
    geometry = outline(northern_islands)
  )
)

countries_disputes <- bind_rows(territory_lines, line_of_control, area_lines) |>
  st_as_sf(crs = 4326) |>
  st_cast("MULTILINESTRING")

stopifnot(
  !any(st_is_empty(countries_disputes)),
  !anyDuplicated(countries_disputes$name),
  nrow(northern_islands) >= 2
)

write_parquet <- function(x, dsn) {
  sf::st_write(
    x,
    dsn = dsn,
    driver = "Parquet",
    layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
    delete_dsn = file.exists(dsn),
    quiet = TRUE
  )
}
write_parquet(countries_disputes, "data/countries-disputes-sf.parquet")
