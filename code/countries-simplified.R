#!/usr/bin/env Rscript
# data/countries-sf.parquet (run countries.R first) simplified for world maps. The
# disputed territories are cut out first and kept as pieces in the cache, so that
# countries-disputes.R and countries-disputed-areas.R share these borders.

source("code/utils.R")

TOLERANCE <- 0.1 # degrees
MIN_PART_KM2 <- 200 # a feature's largest part is always kept
SLIVER <- 0.03 # degrees

# brew install gdal (>= 3.12, for simplify-coverage)
stopifnot("gdal is required" = nzchar(Sys.which("gdal")))

# State draws these territories inside a country; Natural Earth has their limits
ne_url <- "https://raw.githubusercontent.com/nvkelso/natural-earth-vector/v5.1.2/geojson/ne_10m_admin_0_disputed_areas.geojson"
cache <- path.expand(rappdirs::user_cache_dir("us-shapefiles"))
ne_file <- file.path(cache, "ne_10m_admin_0_disputed_areas-v5.1.2.geojson")
if (!file.exists(ne_file)) {
  dir.create(cache, showWarnings = FALSE, recursive = TRUE)
  download.file(ne_url, ne_file, mode = "wb", quiet = TRUE)
}

# areas is Natural Earth's BRK_NAME
territories <- tribble(
  ~name, ~country_code, ~areas,
  "Western Sahara", "MAR", "W. Sahara",
  "Somaliland", "SOM", "Somaliland",
  "Northern Cyprus", "CYP", "N. Cyprus",
  "Crimea", "UKR", "Crimea",
  "Abkhazia", "GEO", "Abkhazia",
  "South Ossetia", "GEO", "South Ossetia",
  "Transnistria", "MDA", "Transnistria"
)

sf_use_s2(FALSE)
countries <- st_read("data/countries-sf.parquet", quiet = TRUE)
natural_earth <- st_make_valid(st_read(ne_file, quiet = TRUE))

# Cut each territory out as a piece, so its edge is a simplified border. The
# slivers left where Natural Earth's coasts differ from State's go to the territory.
pieces <- mutate(countries, piece = NA_character_)
for (i in seq_len(nrow(territories))) {
  t <- territories[i, ]
  whole <- which(pieces$country_code == t$country_code & is.na(pieces$piece))
  stopifnot(length(whole) == 1)
  country <- st_geometry(pieces[whole, ])
  area <- st_union(st_geometry(filter(natural_earth, BRK_NAME == t$areas)))
  suppressMessages(suppressWarnings({
    outside <- st_difference(country, area)
    body <- st_buffer(st_buffer(outside, -SLIVER), SLIVER)
    slivers <- st_intersection(
      st_difference(outside, body),
      st_buffer(area, 3 * SLIVER)
    )
    territory <- st_make_valid(st_union(c(st_intersection(country, area), slivers)))
    rest <- st_make_valid(st_difference(country, territory))
  }))
  stopifnot(!st_is_empty(territory), !st_is_empty(rest))
  cut <- pieces[whole, ]
  cut$piece <- t$name
  st_geometry(cut) <- territory
  st_geometry(pieces)[whole] <- rest
  pieces <- bind_rows(pieces, cut)
}
pieces <- st_collection_extract(pieces, "POLYGON")

full <- file.path(tempdir(), "pieces.gpkg")
simplified <- file.path(tempdir(), "simplified.gpkg")
unlink(c(full, simplified))
st_write(st_cast(pieces, "MULTIPOLYGON"), full, quiet = TRUE)
stopifnot(
  system2(
    "gdal",
    c("vector", "simplify-coverage", "-q", full, simplified, TOLERANCE)
  ) ==
    0
)
pieces <- st_read(simplified, quiet = TRUE) |>
  st_set_geometry("geometry") |>
  st_make_valid()

countries_simplified <- pieces |>
  st_collection_extract("POLYGON") |>
  st_cast("MULTIPOLYGON") |> # a mixed column casts to its first part alone
  st_cast("POLYGON", warn = FALSE) |>
  mutate(km2 = as.numeric(st_area(st_transform(geometry, 6933))) / 1e6) |>
  group_by(country_code) |>
  filter(km2 >= MIN_PART_KM2 | km2 == max(km2)) |>
  summarize(
    name = first(name),
    status = first(status),
    geometry = suppressMessages(st_union(geometry)),
    .groups = "drop"
  ) |>
  st_cast("MULTIPOLYGON") |>
  arrange(country_code)

stopifnot(
  setequal(countries_simplified$country_code, countries$country_code),
  !anyDuplicated(countries_simplified$country_code),
  !any(st_is_empty(countries_simplified)),
  all(st_is_valid(countries_simplified)),
  st_crs(countries_simplified) == st_crs(4326),
  setequal(na.omit(pieces$piece), territories$name)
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
write_parquet(pieces, file.path(cache, "countries-simplified-pieces.parquet"))
write_parquet(countries_simplified, "data/countries-simplified-sf.parquet")
