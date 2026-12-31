#!/usr/bin/env Rscript
# The disputed borders inside data/countries-sf.parquet (run countries.R
# first), as lines to draw over it. The disputed territories are cut out of
# their countries and left as pieces in the cache, so that
# countries-disputed-areas.R shares these borders.

source("code/utils.R")

MIN_PART_KM2 <- 200 # smaller parts of a piece are slivers the cut leaves
SLIVER <- 0.03 # degrees

# State draws these territories inside a country; Natural Earth has their limits
ne_url <- "https://github.com/nvkelso/natural-earth-vector/raw/v5.1.2/geojson/ne_10m_admin_0_disputed_areas.geojson"
cache <- path.expand(rappdirs::user_cache_dir("us-shapefiles"))
ne_file <- file.path(cache, "ne_10m_admin_0_disputed_areas-v5.1.2.geojson")
if (!file.exists(ne_file)) {
  dir.create(cache, showWarnings = FALSE, recursive = TRUE)
  download.file(ne_url, ne_file, mode = "wb", quiet = TRUE)
}

# areas is Natural Earth's BRK_NAME
territories <- tribble(
  ~name             , ~country_code , ~areas          , ~note                                                                                         ,
  "Western Sahara"  , "MAR"         , "W. Sahara"     , "Claimed by Morocco and by the Polisario Front; the United States recognizes Morocco's claim" ,
  "Somaliland"      , "SOM"         , "Somaliland"    , "Self-governing; claimed by Somalia"                                                          ,
  "Northern Cyprus" , "CYP"         , "N. Cyprus"     , "Self-governing; claimed by Cyprus"                                                           ,
  "Crimea"          , "UKR"         , "Crimea"        , "Held by Russia; claimed by Ukraine"                                                          ,
  "Abkhazia"        , "GEO"         , "Abkhazia"      , "Self-governing; claimed by Georgia"                                                          ,
  "South Ossetia"   , "GEO"         , "South Ossetia" , "Self-governing; claimed by Georgia"                                                          ,
  "Transnistria"    , "MDA"         , "Transnistria"  , "Self-governing; claimed by Moldova"
)

disputed_areas <- tribble(
  ~country_code , ~name        , ~note                                     ,
  "XQO"         , "Aksai Chin" , "Administered by China; claimed by India" ,
  "XSQ"         , "Siachen"    , "Claimed by India and by Pakistan"        ,
  "XQN"         , "Abyei"      , "Claimed by Sudan and by South Sudan"
)

sf_use_s2(FALSE)
# the countries a dispute touches
codes <- c(
  pull(territories, country_code),
  pull(disputed_areas, country_code),
  "IND",
  "PAK",
  "JPN"
)
countries <- st_read(
  "data/countries-sf.parquet",
  query = glue(
    "SELECT * FROM \"countries-sf\" WHERE country_code IN ({in_list})",
    in_list = str_flatten_comma(glue("'{unique(codes)}'"))
  ),
  quiet = TRUE
)
natural_earth <- st_make_valid(st_read(ne_file, quiet = TRUE))
stopifnot(setequal(pull(countries, country_code), codes))

# Cut a territory out as a piece. The slivers left where Natural Earth's coasts
# differ from State's go to the territory.
cut_out <- function(pieces, territory_name) {
  territory <- filter(territories, name == territory_name)
  whole <-
    pieces |>
    semi_join(territory, by = "country_code") |>
    filter(is.na(piece))
  stopifnot(nrow(whole) == 1)
  country <- st_geometry(whole)
  area <-
    natural_earth |>
    semi_join(territory, by = c(BRK_NAME = "areas")) |>
    st_geometry() |>
    st_union()
  suppressMessages(suppressWarnings({
    outside <- st_difference(country, area)
    body <- st_buffer(st_buffer(outside, -SLIVER), SLIVER)
    slivers <- st_intersection(
      st_difference(outside, body),
      st_buffer(area, 3 * SLIVER)
    )
    cut <- st_make_valid(st_union(c(
      st_intersection(country, area),
      slivers
    )))
    rest <- st_make_valid(st_difference(country, cut))
  }))
  stopifnot(!st_is_empty(cut), !st_is_empty(rest))
  pieces |>
    mutate(
      geometry = replace(
        geometry,
        country_code %in% pull(territory, country_code) & is.na(piece),
        rest
      )
    ) |>
    bind_rows(st_set_geometry(mutate(whole, piece = territory_name), cut))
}
# one after another: Georgia is cut twice
all_pieces <-
  pull(territories, name) |>
  reduce(cut_out, .init = mutate(countries, piece = NA_character_)) |>
  st_collection_extract("POLYGON")
stopifnot(setequal(na.omit(pull(all_pieces, piece)), pull(territories, name)))

pieces_file <- file.path(cache, "countries-disputed-pieces.parquet")
sf::st_write(
  all_pieces,
  dsn = pieces_file,
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists(pieces_file),
  quiet = TRUE
)

pieces <-
  all_pieces |>
  st_cast("MULTIPOLYGON") |>
  st_cast("POLYGON", warn = FALSE) |>
  mutate(km2 = as.numeric(st_area(st_transform(geometry, 6933))) / 1e6) |>
  group_by(country_code) |>
  filter(km2 >= MIN_PART_KM2 | km2 == max(km2)) |>
  ungroup()

shared_border <- function(a, b) {
  x <- suppressMessages(
    st_intersection(st_boundary(st_union(a)), st_boundary(st_union(b)))
  )
  if (any(st_geometry_type(x) == "GEOMETRYCOLLECTION")) {
    x <- st_collection_extract(x, "LINESTRING")
  }
  # where they only touch: points
  x <- st_sf(geometry = x) |> filter(st_dimension(geometry) == 1) |> st_union()
  stopifnot(length(x) == 1, !st_is_empty(x))
  st_line_merge(st_cast(x, "MULTILINESTRING"))
}
piece <- function(code, territory = NA) {
  pieces |> filter(country_code == code, piece %in% territory) |> st_geometry()
}

territory_lines <-
  territories |>
  mutate(
    geometry = map2(country_code, name, \(g, n) {
      shared_border(piece(g, n), piece(g))
    }) |>
      reduce(c)
  ) |>
  select(country_code, name, note, geometry)

# State's Bulletin 23 ends the international boundary at 32 47' 20" N, a
# latitude that boundary crosses again further east
north_of_boundary <-
  shared_border(piece("IND"), piece("PAK")) |>
  st_intersection(st_as_sfc(st_bbox(
    c(xmin = 60, ymin = 32 + 47 / 60 + 20 / 3600, xmax = 90, ymax = 40),
    crs = 4326
  ))) |>
  st_cast("LINESTRING")
line_of_control <- tibble(
  country_code = "IND",
  name = "Kashmir: Line of Control",
  note = "Divides the parts of Kashmir administered by India and by Pakistan; the United States considers the whole region in dispute",
  geometry = north_of_boundary[which.max(st_length(st_transform(
    north_of_boundary,
    6933
  )))]
)

outline <- function(x) st_cast(st_boundary(st_union(x)), "MULTILINESTRING")

# the islands northeast of Hokkaido (Bulletin 32)
northern_islands <-
  pieces |>
  filter(country_code == "JPN", km2 >= MIN_PART_KM2) |>
  mutate(as_tibble(suppressWarnings(st_coordinates(st_centroid(geometry))))) |>
  filter(X > 145.3, Y > 43.6) |>
  select(-X, -Y, -km2, -piece)

area_lines <- bind_rows(
  disputed_areas |>
    mutate(
      geometry = map(country_code, \(g) {
        outline(filter(countries, country_code == g))
      }) |>
        reduce(c)
    ),
  tibble(
    country_code = "JPN",
    name = "Etorofu, Kunashiri, Shikotan and the Habomai Islets",
    note = "Occupied by the Soviet Union in 1945, administered by Russia, claimed by Japan; the United States recognizes them as Japan's",
    geometry = outline(northern_islands)
  )
)

countries_disputes <-
  bind_rows(territory_lines, line_of_control, area_lines) |>
  st_as_sf(crs = 4326) |>
  st_cast("MULTILINESTRING")

stopifnot(
  !any(st_is_empty(countries_disputes)),
  !anyDuplicated(countries_disputes$name),
  nrow(northern_islands) >= 2
)

sf::st_write(
  countries_disputes,
  dsn = "data/countries-disputes-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/countries-disputes-sf.parquet"),
  quiet = TRUE
)
