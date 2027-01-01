#!/usr/bin/env Rscript
# The lines the Census Bureau closed bays, inlets and river mouths with (tlid,
# county, geometry), for inlets NOAA's charts have no line for
# (code/border-zones.R). They have no legal force. Feature class H74 of TIGER/Line
# 2006 Second Edition, the last edition to code them.
#
# Read from the Census, or from the folder TIGER2006 names. New Castle, Delaware
# (10003) is left out: the Census's server refuses its file.

source("code/utils.R")
library(furrr)

files <- read_lines("code/census-closing-lines-counties.txt")
folder <- Sys.getenv("TIGER2006")

closing <- function(file) {
  zip <- file.path(folder, basename(file))
  if (!nzchar(folder)) {
    zip <- tempfile(fileext = ".zip")
    on.exit(unlink(zip))
    download.file(
      str_c("https://www2.census.gov/geo/tiger/tiger2006se/", file),
      zip,
      mode = "wb",
      quiet = TRUE
    )
  }
  record <- function(type) {
    name <- str_subset(
      pull(unzip(zip, list = TRUE), Name),
      regex(str_c("\\.RT", type, "$"), ignore_case = TRUE)
    )
    if (!length(name)) {
      return(character())
    }
    con <- unz(zip, name)
    on.exit(close(con))
    iconv(readLines(con, warn = FALSE), "latin1", "UTF-8")
  }
  degrees <- function(x) as.numeric(x) / 1e6
  ends <-
    tibble(record = record(1)) |>
    filter(str_sub(record, 56, 58) == "H74") |>
    transmute(
      line = row_number(),
      tlid = str_sub(record, 6, 15),
      from_lon = degrees(str_sub(record, 191, 200)),
      from_lat = degrees(str_sub(record, 201, 209)),
      to_lon = degrees(str_sub(record, 210, 219)),
      to_lat = degrees(str_sub(record, 220, 228))
    )
  if (nrow(ends) == 0) {
    return(NULL)
  }
  between_ends <-
    tibble(record = record(2)) |>
    transmute(
      tlid = str_sub(record, 6, 15),
      sequence = as.integer(str_sub(record, 16, 18)),
      record_number = row_number(),
      record
    ) |>
    inner_join(
      select(ends, line, tlid),
      by = "tlid",
      relationship = "many-to-many"
    ) |>
    # ten points to a record, the unused ones zero
    cross_join(tibble(start = 19 + 19 * (0:9))) |>
    mutate(
      lon = degrees(str_sub(record, start, start + 9)),
      lat = degrees(str_sub(record, start + 10, start + 18))
    ) |>
    filter(!is.na(lon), lon != 0)
  bind_rows(
    transmute(ends, line, part = 1, lon = from_lon, lat = from_lat),
    mutate(between_ends, part = 2),
    transmute(ends, line, part = 3, lon = to_lon, lat = to_lat)
  ) |>
    arrange(line, part, sequence, record_number, start) |>
    summarize(geometry = list(st_linestring(cbind(lon, lat))), .by = line) |>
    inner_join(select(ends, line, tlid), by = "line") |>
    transmute(
      tlid = str_trim(tlid),
      county = str_extract(file, "\\d{5}"),
      geometry = st_sfc(geometry, crs = 4269)
    ) |>
    st_as_sf()
}

# a few at a time: the Census's server is shared (forked processes crash on macOS
# when they download)
plan(multisession, workers = 4)
lines <-
  future_map(files, closing, .options = furrr_options(scheduling = Inf)) |>
  compact() |>
  bind_rows() |>
  distinct(tlid, .keep_all = TRUE) |>
  st_transform(4326)
stopifnot(
  nrow(lines) > 5000,
  n_distinct(lines$county) > 200,
  all(st_is_valid(lines))
)

sf::st_write(
  lines,
  dsn = "data/census-closing-lines-sf.parquet",
  driver = "Parquet",
  layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists("data/census-closing-lines-sf.parquet"),
  quiet = TRUE
)
