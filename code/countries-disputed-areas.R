#!/usr/bin/env Rscript
# The disputed areas inside data/countries-sf.parquet, as polygons to hatch
# over it. Run countries-disputes.R first: the pieces it cuts are in the cache,
# and the names and notes are those of its lines.

source("code/utils.R")

MIN_PART_KM2 <- 200 # as in countries-disputes.R

# Kashmir has no line around it in State's borders; areas is Natural Earth's BRK_NAME
kashmir <- tribble(
  ~country_code , ~name                               , ~areas                                , ~note                                                                          ,
  "IND"         , "Kashmir: administered by India"    , "Jammu and Kashmir"                   , "Claimed by Pakistan; the United States considers the whole region in dispute" ,
  "PAK"         , "Kashmir: administered by Pakistan" , c("Azad Kashmir", "Gilgit-Baltistan") , "Claimed by India; the United States considers the whole region in dispute"
)

sf_use_s2(FALSE)
cache <- path.expand(rappdirs::user_cache_dir("us-shapefiles"))
# the countries the disputes touch, the territories cut out as pieces
pieces <- st_read(
  file.path(cache, "countries-disputed-pieces.parquet"),
  quiet = TRUE
)
countries <- filter(pieces, is.na(piece))

natural_earth <- st_make_valid(st_read(
  file.path(cache, "ne_10m_admin_0_disputed_areas-v5.1.2.geojson"),
  quiet = TRUE
))
notes <-
  st_read("data/countries-disputes-sf.parquet", quiet = TRUE) |>
  st_drop_geometry() |>
  filter(name != "Kashmir: Line of Control") |>
  bind_rows(select(kashmir, country_code, name, note))

# the islands northeast of Hokkaido (Bulletin 32)
northern_islands <-
  countries |>
  filter(country_code == "JPN") |>
  st_cast("MULTIPOLYGON") |>
  st_cast("POLYGON", warn = FALSE) |>
  mutate(km2 = as.numeric(st_area(st_transform(geometry, 6933))) / 1e6) |>
  filter(km2 >= MIN_PART_KM2) |>
  mutate(as_tibble(suppressWarnings(st_coordinates(st_centroid(geometry))))) |>
  filter(X > 145.3, Y > 43.6) |>
  select(-X, -Y, -km2)

disputed_parts <- bind_rows(
  pieces |>
    filter(!is.na(piece)) |>
    st_cast("POLYGON", warn = FALSE) |>
    mutate(km2 = as.numeric(st_area(st_transform(geometry, 6933))) / 1e6) |>
    filter(km2 >= MIN_PART_KM2) |>
    select(name = piece),
  countries |>
    filter(country_code %in% c("XQO", "XSQ", "XQN")) |>
    bind_rows(northern_islands) |>
    select(country_code) |>
    inner_join(select(notes, country_code, name), by = "country_code") |>
    select(name),
  kashmir |>
    mutate(
      geometry = map2(country_code, areas, \(g, a) {
        suppressMessages(st_intersection(
          st_geometry(filter(countries, country_code == g)),
          st_union(st_geometry(filter(natural_earth, BRK_NAME %in% a)))
        ))
      }) |>
        reduce(c)
    ) |>
    st_as_sf(crs = 4326) |>
    select(name)
)

countries_disputed_areas <-
  disputed_parts |>
  group_by(name) |>
  summarize(geometry = suppressMessages(st_union(geometry))) |>
  st_cast("MULTIPOLYGON") |>
  left_join(notes, by = "name") |>
  select(country_code, name, note, geometry) |>
  arrange(match(name, pull(notes, name)))

stopifnot(
  nrow(countries_disputed_areas) == nrow(notes),
  !anyNA(countries_disputed_areas$country_code),
  !any(st_is_empty(countries_disputed_areas)),
  all(st_is_valid(countries_disputed_areas)),
  st_crs(countries_disputed_areas) == st_crs(4326),
  nrow(northern_islands) >= 2
)

sf::st_write(
  countries_disputed_areas,
  dsn = "data/countries-disputed-areas-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/countries-disputed-areas-sf.parquet"),
  quiet = TRUE
)
