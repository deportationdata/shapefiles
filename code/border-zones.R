#!/usr/bin/env Rscript
# Land within 100 nautical miles of the border, the territorial sea and the
# interior (zone, name, water, geometry). Internal waters (bays and sounds behind
# the baseline) take the zone of the land around them, in rows with water TRUE.
#
# border-zones: the border as in 8 CFR 287.1(a), through the Great Lakes and
# along the outer limit of the territorial sea.
# border-zones-cbp: the Great Lakes' shores count too, extending to all five lakes
# a CBP map of Michigan in Michigan Immigrant Rights Center v. DHS (E.D. Mich.
# 16-cv-14192, complaint p. 13).
#
# What the law leaves open:
# - Where at sea the 100 miles start. The outer limit of the territorial sea is
#   the immigration service's practice, but the Justice Department called the
#   regulation ambiguous (17 Op. O.L.C. 77, 101-02 (1993)).
# - What an "air mile" is. It is taken as a nautical mile, as in CRS R46601; with
#   statute miles the zone would be about 15 miles narrower.

source("code/utils.R")
library(furrr)

NAUTICAL_MILE <- 1852
REACH <- 100 * NAUTICAL_MILE
# candidate waters: wide enough to reach NOAA's limit off every closed bay, too
# narrow to reach the Great Lakes from the ocean shore
OFFSHORE <- 60 * NAUTICAL_MILE
# around the limit itself, for the islands Natural Earth leaves out
INSIDE_LIMIT <- 30 * NAUTICAL_MILE
# half-width of the cut along NOAA's lines, to close gaps at the shore and the
# antimeridian
CUT <- 100
TERRITORIAL_SEA <- 12 * NAUTICAL_MILE
# how wide a mouth is looked at where no agency has drawn a closing line
MOUTH <- 4 * NAUTICAL_MILE
# the widest a bay's mouths can be, added together
WIDEST_BAY <- 24 * NAUTICAL_MILE
PLANE <- "ESRI:102008"

cache <- path.expand(rappdirs::user_cache_dir("us-shapefiles"))
natural_earth <- function(layer) {
  file <- file.path(cache, str_c(layer, "-v5.1.2.geojson"))
  if (!file.exists(file)) {
    dir.create(cache, showWarnings = FALSE, recursive = TRUE)
    url <- "https://github.com/nvkelso/natural-earth-vector/raw/v5.1.2/geojson/"
    download.file(
      str_c(url, layer, ".geojson"),
      file,
      mode = "wb",
      quiet = TRUE
    )
  }
  st_read(file, quiet = TRUE)
}
flat <- function(x) st_make_valid(st_transform(x, PLANE))
near <- function(x, reach) {
  st_zm(x) |>
    st_transform(PLANE) |>
    st_segmentize(5000) |>
    st_transform("+proj=longlat +datum=WGS84 +pm=180") |>
    terra::vect() |>
    terra::buffer(reach, quadsegs = 100) |>
    terra::aggregate() |>
    st_as_sf() |>
    st_geometry()
}
polygons <- function(x) {
  st_union(st_collection_extract(st_make_valid(x), "POLYGON"))
}
# a table with a row for each polygon
pieces <- function(x) {
  st_make_valid(x) |>
    st_collection_extract("POLYGON") |>
    st_cast("POLYGON") |>
    st_sf(geometry = _)
}
# a list with each geometry by itself
singly <- function(x) map(x, \(g) st_sfc(g, crs = st_crs(x)))

# NOAA Office of Coast Survey, U.S. Maritime Limits and Boundaries
maritime_file <- fresh(
  "https://maritimeboundaries.noaa.gov/downloads/USMaritimeLimitsAndBoundariesSHP.zip",
  file.path(cache, "USMaritimeLimitsAndBoundariesSHP.zip")
)
maritime <- st_read(
  str_c("/vsizip/", maritime_file, "/USMaritimeLimitsNBoundaries.shp"),
  quiet = TRUE
)
# the 12 nautical mile limit, or the boundary with a neighbor where closer
sea_limit <- st_geometry(filter(maritime, TS == 1))
stopifnot(length(sea_limit) > 100)
# NOAA does not mark the boundary with Canada through the straits as a limit of
# the territorial sea, so it counts only as a border
strait <- filter(maritime, str_detect(coalesce(NOTE, ""), "Straits of Georgia"))
canal <- filter(maritime, str_detect(coalesce(NOTE, ""), "Portland Canal"))
stopifnot(nrow(strait) == 1, nrow(canal) == 1)
sea_border <- c(sea_limit, st_geometry(strait))
# every line: those up Portland Canal and through Dixon Entrance are not marked
# as territorial sea
sea_cut <-
  maritime |>
  st_geometry() |>
  flat() |>
  st_buffer(CUT) |>
  st_union()

# NOAA's electronic charts (ENC Direct, coastal scale) have the baseline's closing
# lines in the layer of the territorial sea, with its outer limit (dropped below)
closing_file <- fresh(
  str_c(
    "https://encdirect.noaa.gov/arcgis/rest/services/encdirect/enc_coastal/MapServer/142/query",
    "?where=1%3D1&outFields=INFORM,DSNM,SORDAT&outSR=4326&f=geojson"
  ),
  file.path(cache, "enc-coastal-territorial-sea-area.geojson")
)
closing_lines <- flat(st_read(closing_file, quiet = TRUE))
# the service returns at most 1,000
stopifnot(between(nrow(closing_lines), 500, 999))
closing_lines <- filter(
  closing_lines,
  as.numeric(st_distance(closing_lines, st_union(flat(sea_limit)))) >
    TERRITORIAL_SEA / 2
)

ne_countries <- natural_earth("ne_50m_admin_0_countries")
country <- function(code) {
  st_make_valid(st_union(st_geometry(filter(ne_countries, ADM0_A3 == code))))
}
outline <- st_boundary(country("USA"))
neighbors <- c(country("CAN"), country("MEX"))
# The land border is the runs of points that the State Department's polygons
# (code/countries.R) share, except along Portland Canal, where they do not meet
points_of <- function(code) {
  countries |>
    filter(country_code == code) |>
    st_coordinates() |>
    as_tibble() |>
    mutate(point = paste(round(X, 7), round(Y, 7)))
}
countries <- st_read("data/countries-sf.parquet", quiet = TRUE)
theirs <- bind_rows(points_of("CAN"), points_of("MEX"))
land_border <-
  points_of("USA") |>
  mutate(
    is_shared = point %in% pull(theirs, point),
    ring = paste(L1, L2, L3),
    goes_on = is_shared &
      lag(is_shared, default = FALSE) &
      ring == lag(ring, default = ""),
    run = cumsum(!goes_on)
  ) |>
  filter(is_shared) |>
  filter(n() > 1, .by = run) |>
  summarize(line = list(st_linestring(cbind(X, Y))), .by = run) |>
  pull(line) |>
  st_sfc(crs = 4326)
# about 12,000 km in all
stopifnot(between(sum(as.numeric(st_length(land_border))) / 1000, 11000, 12500))
land_border <-
  c(flat(land_border), flat(st_geometry(canal))) |>
  st_simplify(dTolerance = 50) |>
  st_transform(4326)
# wider than the border margin, so no stub beside it is left as coast
shore <- st_difference(outline, st_union(st_buffer(neighbors, 25000)))

states <- flat(st_read("data/states-sf.parquet", quiet = TRUE))
# American Samoa is outside the "United States" of 8 U.S.C. 1101(a)(38)
islands <- st_union(st_geometry(filter(
  states,
  stusps %in% c("PR", "VI", "GU", "MP")
)))
mainland <- st_union(st_geometry(filter(
  states,
  stusps %in% c(state.abb, "DC")
)))

land <- st_intersection(mainland, flat(near(land_border, REACH)))
inland <- st_difference(mainland, land)
near_coast <- polygons(flat(near(sea_border, REACH)))
coast <- st_intersection(inland, near_coast)
interior <- st_difference(inland, near_coast)

us_land <- st_union(mainland, islands)
offshore <- st_union(c(
  polygons(flat(near(shore, OFFSHORE))),
  polygons(flat(near(st_transform(islands, 4326), OFFSHORE))),
  polygons(flat(near(sea_limit, INSIDE_LIMIT)))
))
# gaps along the land border are land drawn differently, not sea
shared_border <- st_intersection(
  flat(outline),
  st_buffer(st_union(flat(neighbors)), 200)
)
border_gaps <- st_intersection(
  flat(country("USA")),
  st_buffer(shared_border, 5000)
)
foreign <-
  ne_countries |>
  filter(!ADM0_A3 %in% c("USA", "PRI", "VIR", "GUM", "MNP")) |>
  st_make_valid() |>
  st_filter(st_transform(offshore, 4326))
# the waters inside NOAA's limit, bays included, are the pieces that still touch
# U.S. land once the limit is cut out
waters <-
  offshore |>
  st_difference(st_union(st_geometry(flat(foreign)))) |>
  st_difference(us_land) |>
  st_difference(st_union(border_gaps)) |>
  st_difference(sea_cut) |>
  st_collection_extract("POLYGON") |>
  st_cast("POLYGON") |>
  st_sf(geometry = _)
sea <- waters |> st_filter(us_land) |> st_union()
# a gap in NOAA's lines would let the sea out to the edge of the candidate waters
spill <- st_intersection(sea, st_buffer(st_boundary(offshore), 3 * CUT))
stopifnot(sum(as.numeric(st_area(spill))) < 1e6)

# The internal waters, which no agency publishes as a map:
# 1. The water that NOAA's closing lines shut off from the open sea.
# 2. The water behind the Census Bureau's lines (code/census-closing-lines.R) or
#    narrow mouths, where it is a bay under article 7 of the 1958 Convention on the
#    Territorial Sea, the rule the Supreme Court applies (United States v.
#    California, 381 U.S. 139 (1965)):
#    - its mouths add up to at most 24 nautical miles (United States v. Louisiana,
#      394 U.S. 11, n. 74 (1969)), unless NOAA or a court has closed two thirds of
#      that width already;
#    - its area is at least that of a semicircle on the same width;
#    - it is not shared with Canada (7(1)); and
#    - with more than one mouth, most of its shore is the mainland's (United States
#      v. California, 382 U.S. 448, par. 6 (1966)).
#    Water that fails may have a smaller bay within it, so narrower mouths are
#    tried too.
# Whether an indentation is "well-marked" is a judgment; `rulings` has the courts'.
limit <- st_union(st_simplify(flat(sea_limit), dTolerance = 50))
canada <-
  maritime |>
  filter(str_detect(coalesce(NOTE, ""), "US/Canada")) |>
  st_geometry() |>
  flat() |>
  st_union()
open_water <- st_union(limit, canada)
# the water the open sea reaches past the cuts, through mouths wider than `mouth`
reached <- function(water, mouth) {
  core <-
    st_simplify(water, dTolerance = 200) |>
    st_buffer(-mouth / 2, nQuadSegs = 6) |>
    pieces() |>
    filter(as.numeric(st_distance(geometry, open_water)) < mouth / 2 + 1500) |>
    st_union()
  # back out to the shore, but not over a spit into the lagoon behind it
  st_buffer(core, mouth / 2 + 1000, nQuadSegs = 6) |>
    st_intersection(water) |>
    pieces() |>
    st_filter(core) |>
    st_union()
}
cut_at <- function(lines) {
  st_make_valid(st_difference(
    st_make_valid(sea),
    st_union(st_buffer(st_geometry(lines), 500, nQuadSegs = 2))
  ))
}
near_limit <-
  flat(sea_limit) |>
  st_simplify(dTolerance = 50) |>
  st_transform(4326) |>
  near(TERRITORIAL_SEA) |>
  flat() |>
  polygons()
beyond <- st_make_valid(st_difference(st_make_valid(sea), near_limit))
enclosed <- function(open) {
  st_difference(st_make_valid(sea), st_make_valid(st_union(open))) |>
    pieces() |>
    filter(as.numeric(st_area(geometry)) > 1e6) |>
    st_filter(beyond) |>
    filter(
      map_dbl(singly(geometry), \(water) {
        sum(as.numeric(st_area(st_intersection(water, beyond))))
      }) >
        1e6
    )
}
# Waters whose status is settled, by a point in each; those that are not inland
# are never taken for bays
rulings <- tribble(
  ~water                   , ~lon    , ~lat  , ~inland , ~source                                                     ,
  "Mississippi Sound"      ,  -88.70 , 30.30 , TRUE    , "Alabama and Mississippi Boundary Case, 470 U.S. 93 (1985)" ,
  "Long Island Sound"      ,  -72.80 , 41.10 , TRUE    , "United States v. Maine, 469 U.S. 504 (1985)"               ,
  "Vineyard Sound"         ,  -70.75 , 41.40 , TRUE    , "United States v. Maine, 475 U.S. 89 (1986)"                ,
  "Monterey Bay"           , -121.90 , 36.80 , TRUE    , "United States v. California, 381 U.S. 139 (1965)"          ,
  "Upper Cook Inlet"       , -151.40 , 60.90 , TRUE    , "conceded in United States v. Alaska, 422 U.S. 184 (1975)"  ,
  "Glacier Bay"            , -136.10 , 58.60 , TRUE    , "Alaska v. United States, 545 U.S. 75 (2005)"               ,
  "Atchafalaya Bay"        ,  -91.45 , 29.42 , TRUE    , "United States v. Louisiana, 422 U.S. 13 (1975)"            ,
  "Vermilion Bay"          ,  -92.00 , 29.72 , TRUE    , "United States v. Louisiana, 422 U.S. 13 (1975)"            ,
  "Nantucket Sound"        ,  -70.20 , 41.45 , FALSE   , "United States v. Maine, 475 U.S. 89 (1986)"                ,
  "Santa Barbara Channel"  , -119.60 , 34.20 , FALSE   , "United States v. California, 381 U.S. 139 (1965)"          ,
  "Lower Cook Inlet"       , -152.10 , 59.75 , FALSE   , "United States v. Alaska, 422 U.S. 184 (1975)"              ,
  "Stefansson Sound"       , -147.50 , 70.35 , FALSE   , "United States v. Alaska, 521 U.S. 1 (1997)"                ,
  "Sitka Sound"            , -135.60 , 57.00 , FALSE   , "Alaska v. United States, 546 U.S. 413 (2006)"              ,
  "Cordova Bay"            , -132.60 , 54.85 , FALSE   , "Alaska v. United States, 546 U.S. 413 (2006)"              ,
  "Chatham Strait"         , -134.80 , 57.50 , FALSE   , "Alaska v. United States, 545 U.S. 75 (2005)"               ,
  "Florida Bay"            ,  -80.70 , 25.05 , FALSE   , "United States v. Florida, 425 U.S. 791, par. 6 (1976)"     ,
  "Florida Bay, east"      ,  -80.50 , 25.10 , FALSE   , "United States v. Florida, 425 U.S. 791, par. 6 (1976)"     ,
  "Florida Bay, north"     ,  -80.79 , 25.14 , FALSE   , "United States v. Florida, 425 U.S. 791, par. 6 (1976)"     ,
  "Marquesas Keys"         ,  -82.12 , 24.57 , FALSE   , "United States v. Florida, 425 U.S. 791, par. 6 (1976)"     ,
  "Caillou Bay"            ,  -90.91 , 29.09 , FALSE   , "United States v. Louisiana, 420 U.S. 529 (1975)"           ,
  # not a ruling: the decree of 1975 puts Louisiana's coastline beyond the sound,
  # but only for rights to the seabed
  "Chandeleur Sound"       ,  -89.05 , 29.90 , FALSE   , "NOAA's closing lines"                                      ,
  "Chandeleur Sound, east" ,  -88.90 , 29.86 , FALSE   , "NOAA's closing lines"
) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326)
not_inland <- flat(filter(rulings, !inland))
# closing lines from the rulings that NOAA's charts lack: Glacier Bay's mouth, and
# Point au Fer to Marsh Island in Louisiana (decree of 1975)
ruled_lines <- st_sfc(
  st_linestring(rbind(c(-136.05, 58.33), c(-135.91, 58.37))),
  st_linestring(rbind(c(-91.354, 29.332), c(-91.760, 29.490))),
  crs = 4326
) |>
  flat()
# Channels between the Alexander Archipelago's islands are not bays, but an inlet
# with one mouth can be (Alaska v. United States, 545 U.S. 75 (2005)). The Census's
# lines predate the ruling and are left out there.
archipelago <- st_bbox(
  c(xmin = -138, ymin = 54.4, xmax = -129.9, ymax = 59.6),
  crs = 4326
) |>
  st_as_sfc() |>
  flat()
census_lines <- flat(st_read(
  "data/census-closing-lines-sf.parquet",
  quiet = TRUE
))
census_lines <- st_filter(census_lines, archipelago, .predicate = st_disjoint)
charted_lines <- c(st_geometry(closing_lines), ruled_lines)
# Biscayne Bay's mouth is too wide for the search below and in neither set of
# lines. This only marks where to test: no ruling on the bay was found.
biscayne <- st_linestring(rbind(
  c(-80.160, 25.672),
  c(-80.161, 25.590),
  c(-80.175, 25.524)
)) |>
  st_sfc(crs = 4326) |>
  flat()
lines <- c(charted_lines, st_geometry(census_lines), biscayne)

by_noaa <-
  cut_at(closing_lines) |>
  pieces() |>
  filter(as.numeric(st_distance(geometry, open_water)) < 500) |>
  enclosed()

# a candidate's mouths are the parts of its edge that are not shore; nor is the
# line with Canada
canada_edge <- st_buffer(canada, 1000)
shore_edge <-
  st_boundary(st_make_valid(sea)) |>
  st_union() |>
  st_difference(canada_edge) |>
  st_buffer(30, nQuadSegs = 1)
along_canada <- function(water) {
  sum(as.numeric(st_length(st_intersection(
    st_cast(st_boundary(water), "MULTILINESTRING"),
    canada_edge
  ))))
}
charted <- st_buffer(st_union(charted_lines), 1000, nQuadSegs = 2)

# coastal land in small tiles, to look up what is beside a mouth
grid <-
  st_make_grid(us_land, cellsize = 40000) |>
  st_sf(geometry = _) |>
  st_filter(sea) |>
  st_filter(us_land) |>
  st_geometry()
coastal_land <- pieces(st_intersection(grid, us_land))
# the 48 states and Alaska, without the islands
continent <-
  pieces(us_land) |>
  arrange(desc(as.numeric(st_area(geometry)))) |>
  slice(1:2) |>
  st_union()
continent <- pieces(st_intersection(grid, continent))
beside <- function(land, x, distance) {
  st_filter(land, x, .predicate = st_is_within_distance, dist = distance)
}

strands <- function(edge) {
  edge <- st_collection_extract(st_sfc(edge, crs = PLANE), "LINESTRING")
  if (!length(edge) || all(st_is_empty(edge))) {
    return(st_sfc(crs = PLANE))
  }
  st_cast(
    st_line_merge(st_cast(st_union(edge), "MULTILINESTRING")),
    "LINESTRING"
  )
}
ends <- function(line) {
  st_coordinates(line) |>
    as_tibble() |>
    slice(c(1, n())) |>
    select(X, Y)
}
span <- function(end) sqrt(sum(diff(pull(end, X))^2, diff(pull(end, Y))^2))
# from land to land across a mouth, on the globe
width_between <- function(end) {
  land_at <- function(point) {
    around <- st_buffer(point, min(1500, span(end) / 2))
    land <- beside(coastal_land, around, 0)
    if (nrow(land)) {
      point <- st_union(st_intersection(st_geometry(land), around))
    }
    st_make_valid(st_transform(point, 4326))
  }
  st_as_sf(end, coords = c("X", "Y"), crs = PLANE) |>
    st_geometry() |>
    singly() |>
    map(land_at) |>
    reduce(st_distance) |>
    as.numeric()
}
# The widths of the mouths along an edge, without the stretches where a closing
# line runs just off an island's shore
OFF_SHORE <- 650
across <- function(edge) {
  wide <- function(lines) keep(singly(lines), \(line) span(ends(line)) > 50)
  each <- map(wide(strands(edge)), \(line) {
    lines <- list(line)
    if (span(ends(line)) > 2 * OFF_SHORE) {
      lines <- wide(strands(st_difference(
        line,
        st_union(st_buffer(beside(coastal_land, line, OFF_SHORE), OFF_SHORE))
      )))
    }
    map_dbl(lines, \(line) width_between(ends(line)))
  })
  as.numeric(unlist(each))
}
mainland_share <- function(x) {
  edge <- st_cast(st_boundary(x), "MULTILINESTRING")
  along <- function(land) {
    land <- beside(land, edge, 60)
    if (!nrow(land)) {
      return(0)
    }
    sum(as.numeric(st_length(st_intersection(
      edge,
      st_union(st_buffer(land, 60))
    ))))
  }
  along(continent) / max(along(coastal_land), 1)
}
# the water behind the lines and the mouths no wider than `mouth`
candidates <- function(lines, mouth) {
  behind <- enclosed(st_union(
    reached(cut_at(lines), mouth),
    st_buffer(st_union(by_noaa), 1)
  ))
  st_sf(mouth = mouth, geometry = st_geometry(behind))
}
measured <- function(waters) {
  each <- singly(st_geometry(waters))
  edges <- map(each, \(water) {
    st_difference(st_cast(st_boundary(water), "MULTILINESTRING"), shore_edge)
  })
  widths <- map(edges, across)
  waters |>
    mutate(
      mouths = lengths(widths),
      total = map_dbl(widths, sum),
      # slow, so measured only where the answer turns on them
      uncharted = map2_dbl(edges, total, \(edge, width) {
        if (width > WIDEST_BAY) {
          sum(across(st_difference(edge, charted)))
        } else {
          NA
        }
      }),
      mainland = map2_dbl(each, mouths, \(water, n) {
        if (n > 1) mainland_share(water) else NA
      }),
      shared = map_dbl(each, along_canada) > 3000
    )
}
plan(multicore, workers = 8)
one_at_a_time <- furrr_options(scheduling = Inf)
test_lines <- list(lines, charted_lines, lines, lines, lines)
test_mouths <- MOUTH * c(1, 1, 2, 1 / 2, 1 / 4)
bays <-
  future_map2(test_lines, test_mouths, candidates, .options = one_at_a_time) |>
  bind_rows(.id = "test")
bays <-
  split(bays, seq_len(nrow(bays)) %% 80) |>
  future_map(measured, .options = one_at_a_time) |>
  bind_rows() |>
  mutate(
    in_archipelago = lengths(st_intersects(geometry, archipelago)) > 0,
    decided = lengths(st_intersects(geometry, flat(filter(rulings, inland)))) >
      0,
    is_bay = (total <= WIDEST_BAY | coalesce(uncharted, Inf) <= total / 3) &
      as.numeric(st_area(geometry)) >= pi / 8 * total^2 &
      !shared &
      (mouths <= 1 |
        coalesce(mainland, 0) >= 0.5 & (!in_archipelago | decided)) &
      !lengths(st_intersects(geometry, not_inland))
  )
# At narrower mouths, a bay has to be less than half of any water around it that
# has failed already: otherwise it is the same water again
bays <- mutate(bays, row = row_number())
failed_before <- function(i) {
  water <- filter(bays, row == i)
  around <-
    bays |>
    filter(!is_bay, mouth <= MOUTH, mouth > pull(water, mouth)) |>
    st_filter(st_point_on_surface(st_geometry(water)))
  any(as.numeric(st_area(around)) < 2 * as.numeric(st_area(water)))
}
same_water <-
  bays |>
  filter(is_bay, mouth < MOUTH) |>
  pull(row) |>
  keep(failed_before)
bays <- mutate(bays, is_bay = is_bay & !row %in% same_water)
internal_waters <-
  st_union(c(st_geometry(by_noaa), st_geometry(filter(bays, is_bay)))) |>
  st_intersection(beyond) |>
  pieces() |>
  filter(as.numeric(st_area(geometry)) > 1e6) |>
  st_union()
sea <- polygons(st_difference(sea, internal_waters))
near_land <- flat(near(land_border, REACH))
land_waters <- polygons(st_intersection(internal_waters, near_land))
coast_waters <- polygons(st_intersection(
  st_difference(internal_waters, near_land),
  near_coast
))
# the tidal Potomac below Washington, and the head of Cook Inlet
interior_waters <- polygons(st_difference(
  st_difference(internal_waters, near_land),
  near_coast
))

great_lakes <-
  natural_earth("ne_50m_lakes") |>
  filter(
    name %in%
      str_c(
        "Lake ",
        c(
          "Superior",
          "Michigan",
          "Huron",
          "Erie",
          "Ontario",
          "Saint Clair",
          "St. Clair"
        )
      )
  )
stopifnot(n_distinct(great_lakes$name) >= 5)
# by way of the plane, which mends outlines that the sphere refuses
near_lakes <-
  great_lakes |>
  st_geometry() |>
  flat() |>
  st_transform(4326) |>
  st_make_valid() |>
  near(REACH) |>
  flat() |>
  polygons()

labels <- c(
  land = "Within 100 nautical miles of a land border",
  lakes = "Within 100 nautical miles of a Great Lakes shore",
  coast = "Within 100 nautical miles of the coastal border",
  interior = "Interior",
  sea = "Territorial sea (12 nautical miles)"
)
stopifnot(!any(st_intersects(internal_waters, near_lakes, sparse = FALSE)))

zones_sf <- function(...) {
  zones <- list(
    ...,
    land = land_waters,
    coast = coast_waters,
    interior = interior_waters
  )
  st_sf(
    zone = names(zones),
    name = recode(names(zones), !!!labels),
    water = names(zones) == "sea" | seq_along(zones) > ...length(),
    geometry = map(zones, polygons) |> unname() |> reduce(c)
  ) |>
    st_transform(4326) |>
    # the Aleutians cross the antimeridian
    st_wrap_dateline(c("WRAPDATELINE=YES", "DATELINEOFFSET=20")) |>
    planar_valid()
}
planar_valid <- function(x) {
  s2 <- suppressMessages(sf_use_s2(FALSE))
  on.exit(suppressMessages(sf_use_s2(s2)))
  st_make_valid(x) |>
    st_collection_extract("POLYGON") |>
    group_by(zone, name, water) |>
    summarize(
      geometry = suppressMessages(st_union(geometry)),
      .groups = "drop"
    ) |>
    st_cast("MULTIPOLYGON") |>
    arrange(water, match(zone, names(labels)))
}

border_zones <- zones_sf(
  land = land,
  coast = st_union(coast, islands),
  interior = interior,
  sea = sea
)
border_zones_cbp <- zones_sf(
  land = land,
  lakes = st_intersection(inland, near_lakes),
  coast = st_union(st_difference(coast, near_lakes), islands),
  interior = st_difference(interior, near_lakes),
  sea = sea
)

check <- function(x, expected) {
  suppressMessages(sf_use_s2(FALSE))
  on.exit(suppressMessages(sf_use_s2(TRUE)))
  places <- tribble(
    ~place                                          , ~lon     , ~lat   ,
    "Detroit"                                       ,  -83.10  , 42.38  ,
    "Chicago"                                       ,  -87.68  , 41.84  ,
    "Indianapolis"                                  ,  -86.15  , 39.78  ,
    "Denver"                                        , -104.95  , 39.74  ,
    "El Paso"                                       , -106.44  , 31.80  ,
    "Houston"                                       ,  -95.38  , 29.76  ,
    "San Juan"                                      ,  -66.06  , 18.40  ,
    "Guam"                                          ,  144.80  , 13.47  ,
    "Saipan"                                        ,  145.75  , 15.19  ,
    # near the zones' edges, with distances in nautical miles
    "Gilbert, AZ (99.0 to Mexico)"                  , -111.746 , 33.310 ,
    "Columbus (102.3 to Canada, 87.2 to a lake)"    ,  -82.986 , 39.986 ,
    "Springfield, OH (97.9 to a lake)"              ,  -83.794 , 39.930 ,
    "Grove City, OH"                                ,  -83.08  , 39.88  ,
    "McKeesport, PA (103.4 to a lake)"              ,  -79.844 , 40.342 ,
    "Andover, MN (103.1 to a lake)"                 ,  -93.326 , 45.257 ,
    "Enumclaw, WA (by the boundary in the straits)" , -121.990 , 47.200 ,
    "Roseville, CA (97.3 to the sea's limit)"       , -121.320 , 38.770 ,
    "Chico, CA (103.9)"                             , -121.817 , 39.757 ,
    "Rocky Mount, NC (98.6)"                        ,  -77.805 , 35.969 ,
    "Washington, DC (103.5)"                        ,  -77.016 , 38.905
  ) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326)
  on_land <- st_transform(filter(x, !water), PLANE)
  waters <- tribble(
    ~place                 , ~lon    , ~lat  , ~zone      ,
    "Chesapeake Bay"       ,  -76.35 , 38.30 , "coast"    ,
    "Delaware Bay"         ,  -75.20 , 39.10 , "coast"    ,
    "Tampa Bay"            ,  -82.55 , 27.70 , "coast"    ,
    "Galveston Bay"        ,  -94.85 , 29.50 , "coast"    ,
    "San Francisco Bay"    , -122.30 , 37.70 , "coast"    ,
    "Puget Sound"          , -122.45 , 47.70 , "land"     ,
    "Pamlico Sound"        ,  -75.90 , 35.30 , "coast"    ,
    "Prince William Sound" , -147.00 , 60.60 , "coast"    ,
    "Biscayne Bay"         ,  -80.25 , 25.50 , "coast"    ,
    "Biscayne Bay, middle" ,  -80.22 , 25.60 , "coast"    ,
    "Haro Strait"          , -123.17 , 48.55 , "sea"      ,
    "San Juan Channel"     , -122.97 , 48.55 , "sea"      ,
    "Potomac at Quantico"  ,  -77.28 , 38.50 , "interior" ,
    "off New Jersey"       ,  -73.95 , 39.60 , "sea"      ,
    "Maui channels"        , -156.75 , 20.90 , "sea"
  ) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326)
  # a place in no zone, or in two, is wrong as well
  zone_at <- function(points) {
    points |>
      transmute(point = row_number()) |>
      st_join(select(x, zone, water)) |>
      st_drop_geometry() |>
      summarize(
        at = if_else(
          n() == 1 & !is.na(first(zone)),
          str_c(first(zone), if_else(first(water), " water", "")),
          "none"
        ),
        .by = point
      ) |>
      pull(at) |>
      suppressMessages()
  }
  wrong <- c(
    places |> filter(zone_at(places) != expected) |> pull(place),
    waters |>
      filter(zone_at(waters) != str_c(zone, " water")) |>
      pull(place),
    rulings |>
      filter(
        !str_ends(zone_at(rulings), " water") |
          (zone_at(rulings) != "sea water") != inland
      ) |>
      pull(water)
  )
  if (length(wrong)) {
    stop("in the wrong zone: ", str_flatten_comma(wrong))
  }
  total <- as.numeric(st_area(us_land))
  stopifnot(
    !any(st_is_empty(x)),
    all(st_is_valid(x)),
    st_crs(x) == st_crs(4326),
    abs(sum(as.numeric(st_area(on_land))) / total - 1) < 1e-4
  )
}
check(
  border_zones,
  c(
    "land",
    "interior",
    "interior",
    "interior",
    "land",
    "coast",
    "coast",
    "coast",
    "coast",
    "land",
    "interior",
    "interior",
    "interior",
    "interior",
    "interior",
    "coast",
    "coast",
    "interior",
    "coast",
    "interior"
  )
)
check(
  border_zones_cbp,
  c(
    "land",
    "lakes",
    "interior",
    "interior",
    "land",
    "coast",
    "coast",
    "coast",
    "coast",
    "land",
    "lakes",
    "lakes",
    "lakes",
    "interior",
    "interior",
    "coast",
    "coast",
    "interior",
    "coast",
    "interior"
  )
)

sf::st_write(
  border_zones,
  dsn = "data/border-zones-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/border-zones-sf.parquet"),
  quiet = TRUE
)
sf::st_write(
  border_zones_cbp,
  dsn = "data/border-zones-cbp-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/border-zones-cbp-sf.parquet"),
  quiet = TRUE
)
