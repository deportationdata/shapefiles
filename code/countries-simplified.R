#!/usr/bin/env Rscript
# data/countries-sf.parquet (run countries.R first) simplified for world maps.

source("code/utils.R")

TOLERANCE <- 0.1 # degrees
MIN_PART_KM2 <- 200 # a feature's largest part is always kept

# brew install gdal (>= 3.12, for simplify-coverage)
stopifnot("gdal is required" = nzchar(Sys.which("gdal")))

sf_use_s2(FALSE)
countries <- st_read("data/countries-sf.parquet", quiet = TRUE)

full <- file.path(tempdir(), "countries.gpkg")
simplified <- file.path(tempdir(), "simplified.gpkg")
unlink(c(full, simplified))
st_write(st_cast(countries, "MULTIPOLYGON"), full, quiet = TRUE)
stopifnot(
  system2(
    "gdal",
    c("vector", "simplify-coverage", "-q", full, simplified, TOLERANCE)
  ) ==
    0
)
simplified_countries <- st_read(simplified, quiet = TRUE) |>
  st_set_geometry("geometry") |>
  st_make_valid()

countries_simplified <- simplified_countries |>
  st_collection_extract("POLYGON") |>
  st_cast("MULTIPOLYGON") |> # a mixed column casts to its first part alone
  st_cast("POLYGON", warn = FALSE) |>
  mutate(km2 = as.numeric(st_area(st_transform(geometry, 6933))) / 1e6) |>
  group_by(geoid) |>
  filter(km2 >= MIN_PART_KM2 | km2 == max(km2)) |>
  summarize(
    name = first(name),
    status = first(status),
    geometry = suppressMessages(st_union(geometry)),
    .groups = "drop"
  ) |>
  st_cast("MULTIPOLYGON") |>
  arrange(geoid)

stopifnot(
  setequal(countries_simplified$geoid, countries$geoid),
  !anyDuplicated(countries_simplified$geoid),
  !any(st_is_empty(countries_simplified)),
  all(st_is_valid(countries_simplified)),
  st_crs(countries_simplified) == st_crs(4326)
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
write_parquet(countries_simplified, "data/countries-simplified-sf.parquet")
