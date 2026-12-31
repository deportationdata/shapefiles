#!/usr/bin/env Rscript
# Civilian airports on CBP's list of general aviation airports or named in the
# customs and immigration regulations. airport_code is the FAA's identifier.

source("code/utils.R")
source("code/faa-airports.R")

list_url <- "https://www.cbp.gov/travel/general-aviation-processing/general-aviation-airports"
ecfr_url <- "https://www.ecfr.gov/api/versioner/v1/versions/"

# cbp.gov refuses requests without a browser's user agent
agent <- httr::user_agent(
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/126.0 Safari/537.36"
)
get_page <- function(url, ...) {
  res <- httr::RETRY("GET", url, ..., agent, quiet = TRUE)
  httr::stop_for_status(res)
  httr::content(res, "text", encoding = "UTF-8")
}

codes <-
  get_page(list_url) |>
  str_extract_all('(?s)<th scope="row">.*?</th>') |>
  pluck(1) |>
  str_remove_all("<[^>]+>") |>
  str_squish() |>
  unique()

# airports the regulations name that are not on CBP's list; check them again, and
# update the date, when a section is amended
named <- tribble(
  ~airport_code , ~source         ,
  "SMX"         , "19 CFR 122.15" , # Santa Maria, CA
  "SNA"         , "19 CFR 122.15" , # John Wayne, Santa Ana, CA
  "TLH"         , "19 CFR 122.15" , # Tallahassee, FL
  "1RL"         , "8 CFR 100.4"   , # Point Roberts, WA
  "1WA"         , "8 CFR 100.4"   , # Dorothy Scott Seaplane Base, Oroville, WA
  "68A"         , "8 CFR 100.4"   , # Wrangell Seaplane Base, AK
  "AKR"         , "8 CFR 100.4"   , # Akron Fulton, OH
  "BIL"         , "8 CFR 100.4"   , # Billings, MT
  "EFK"         , "8 CFR 100.4"   , # Newport, VT
  "FSO"         , "8 CFR 100.4"   , # Franklin County, Highgate, VT
  "GGW"         , "8 CFR 100.4"   , # Glasgow, MT
  "HVR"         , "8 CFR 100.4"   , # Havre, MT
  "MFR"         , "8 CFR 100.4"   , # Medford, OR
  "MSO"         , "8 CFR 100.4"   , # Missoula, MT
  "OKV"         , "8 CFR 100.4"   , # Winchester, VA
  "ONT"         , "8 CFR 100.4"   , # Ontario, CA
  "TNI"         , "8 CFR 100.4"   , # Tinian, MP
  "W33"         , "8 CFR 100.4"   , # Friday Harbor Seaplane Base, WA
  "X44"         , "8 CFR 100.4" # Chalk Seaplane Base, Miami, FL
)
amended <- map_chr(
  c(
    "title-8.json?section=100.4",
    str_c("title-19.json?section=122.", c(13, 15, 24))
  ),
  \(section) {
    get_page(str_c(ecfr_url, section)) |>
      jsonlite::fromJSON() |>
      pluck("meta", "latest_amendment_date")
  }
)
if (max(amended) > "2026-12-07") {
  stop(
    "8 CFR 100.4 or 19 CFR 122.13, 122.15 or 122.24 was amended on ",
    max(amended),
    ": check the airports in `named`"
  )
}

# codes CBP made up, some of which are other airports' identifiers
recode <- tribble(
  ~code   , ~recoded ,
  "KINC"  , "09I"    , # International Falls Seaplane Base
  "KLKE"  , "W55"    , # Lake Union, Seattle
  "KNY27" , "NY0"    , # Fulton County, Johnstown
  "KWA47" , "W36"    , # Will Rogers-Wiley Post Seaplane Base, Renton
  "KNY47" , "K21"    , # Rouses Point
  "KMN41" , "6MY8"   , # Shagawa
  "KME8"  , "ME8"    , # Vanceboro
  "K75Y"  , "75Y" # Warroad Seaplane Base
)
# seaplane bases the FAA's current data lacks or, for Shagawa, puts mid-lake;
# all but Rouses Point are placed from aerial images
seaplane <- tribble(
  ~airport_code , ~name          , ~city          , ~stusps , ~longitude , ~latitude ,
  "K21"         , "Rouses Point" , "Rouses Point" , "NY"    , -73.363467 , 44.991706 , # FAA data, June 2022
  "ME8"         , "Vanceboro"    , "Vanceboro"    , "ME"    , -67.425480 , 45.570930 , # public boat landing, Water Street (CBP fact sheet)
  "6MY8"        , "Shagawa"      , "Ely"          , "MN"    , -91.883600 , 47.904130 , # Forest Service dock
  "75Y"         , "Warroad"      , "Warroad"      , "MN"    , -95.300070 , 48.905530 # approximate: public dock at the harbor mouth
)
stopifnot(
  "the FAA now has a seaplane base placed by hand" = !any(
    c("K21", "ME8", "75Y") %in% faa$airport_code
  )
)
faa <-
  anti_join(faa, seaplane, by = "airport_code") |>
  bind_rows(mutate(seaplane, military = FALSE, private = FALSE))

# Hickam, an Air Force base on Honolulu's runways
not_in_faa <- "PHWR"

# CBP puts a K in front of identifiers that have no ICAO code (K0S7)
listed <-
  tibble(code = setdiff(codes, not_in_faa)) |>
  left_join(recode, by = "code") |>
  left_join(
    faa |> filter(!is.na(icao)) |> select(code = icao, by_icao = airport_code),
    by = "code",
    multiple = "first"
  ) |>
  mutate(unprefixed = str_remove(code, "^[KP]")) |>
  left_join(
    transmute(faa, unprefixed = airport_code, by_unprefixed = airport_code),
    by = "unprefixed"
  ) |>
  left_join(
    transmute(faa, code = airport_code, by_code = airport_code),
    by = "code"
  ) |>
  transmute(
    code,
    airport_code = coalesce(recoded, by_icao, by_unprefixed, by_code),
    source = "CBP list"
  )
stopifnot(!anyNA(listed$airport_code))

airports_cbp_sf <-
  listed |>
  bind_rows(anti_join(named, listed, by = "airport_code")) |>
  inner_join(faa, by = "airport_code") |>
  filter(!military) |>
  arrange(airport_code)

stopifnot(
  length(codes) >= 350,
  named$airport_code %in% faa$airport_code,
  setequal(filter(airports_cbp_sf, private)$airport_code, c("NUQ", "4MN2")), # else a wrong match
  !anyDuplicated(airports_cbp_sf$airport_code),
  all(airports_cbp_sf$stusps %in% state_codes),
  all(
    c("JFK", "LAX", "ORD", "ATL", "SJU", "SAN", "LAS", "GUM", "GSN") %in%
      airports_cbp_sf$airport_code
  )
)

airports_cbp_sf <-
  airports_cbp_sf |>
  select(airport_code, icao, name, city, stusps, source, longitude, latitude) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
stopifnot(!any(st_is_empty(airports_cbp_sf)))

sf::st_write(
  airports_cbp_sf,
  dsn = "data/airports-cbp-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/airports-cbp-sf.parquet"),
  quiet = TRUE
)
