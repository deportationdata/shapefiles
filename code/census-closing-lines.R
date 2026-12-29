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
    download.file(str_c("https://www2.census.gov/geo/tiger/tiger2006se/", file), zip, mode = "wb", quiet = TRUE)
  }
  record <- function(type) {
    name <- str_subset(unzip(zip, list = TRUE)$Name, regex(str_c("\\.RT", type, "$"), ignore_case = TRUE))
    if (!length(name)) return(character())
    con <- unz(zip, name)
    on.exit(close(con))
    iconv(readLines(con, warn = FALSE), "latin1", "UTF-8")
  }
  degrees <- function(x) as.numeric(x) / 1e6
  ends <- record(1)
  ends <- ends[substr(ends, 56, 58) == "H74"]
  if (!length(ends)) return(NULL)
  id <- substr(ends, 6, 15)
  shape <- record(2)
  shape <- shape[substr(shape, 6, 15) %in% id]
  shape <- shape[order(substr(shape, 6, 15), as.integer(substr(shape, 16, 18)))]
  # ten points to a record, the unused ones zero
  start <- 19 + 19 * (0:9)
  between_ends <- lapply(id, function(i) {
    x <- shape[substr(shape, 6, 15) == i]
    points <- do.call(rbind, lapply(x, function(r) {
      cbind(degrees(substring(r, start, start + 9)), degrees(substring(r, start + 10, start + 18)))
    }))
    if (is.null(points)) return(NULL)
    points[!is.na(points[, 1]) & points[, 1] != 0, , drop = FALSE]
  })
  lines <- lapply(seq_along(id), function(i) {
    st_linestring(rbind(
      c(degrees(substr(ends[i], 191, 200)), degrees(substr(ends[i], 201, 209))),
      between_ends[[i]],
      c(degrees(substr(ends[i], 210, 219)), degrees(substr(ends[i], 220, 228)))
    ))
  })
  st_sf(tlid = str_trim(id), county = str_extract(file, "\\d{5}"), geometry = st_sfc(lines, crs = 4269))
}

# a few at a time: the Census's server is shared (forked processes crash on macOS
# when they download)
plan(multisession, workers = 4)
lines <- future_map(files, closing, .options = furrr_options(scheduling = Inf)) |>
  compact() |>
  bind_rows() |>
  distinct(tlid, .keep_all = TRUE) |>
  st_transform(4326)
stopifnot(nrow(lines) > 5000, n_distinct(lines$county) > 200, all(st_is_valid(lines)))

dsn <- "data/census-closing-lines-sf.parquet"
st_write(
  lines, dsn, driver = "Parquet", layer_options = "USE_PARQUET_GEO_TYPES=ONLY",
  delete_dsn = file.exists(dsn), quiet = TRUE
)
