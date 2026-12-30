#!/usr/bin/env Rscript
# Changes in data/airports-cbp-sf.parquet since an earlier copy, as markdown:
#   Rscript code/airports-cbp-diff.R <old.parquet>

source("code/utils.R")
source("code/faa-airports.R")

read_airports <- function(path) {
  x <- st_read(path, quiet = TRUE)
  xy <- round(st_coordinates(x), 4)
  st_drop_geometry(x) |>
    mutate(location = str_c(xy[, 2], ", ", xy[, 1])) |>
    as_tibble()
}
# copies from before the column was renamed call it geoid
old <- read_airports(commandArgs(trailingOnly = TRUE)[1]) |>
  rename(any_of(c(airport_code = "geoid")))
new <- read_airports("data/airports-cbp-sf.parquet")

label <- function(x) str_c("- ", x$airport_code, " ", x$name, " (", x$city, ", ", x$stusps, ")")
section <- function(title, lines) {
  if (length(lines) > 0) cat("**", title, "**\n\n", str_c(lines, collapse = "\n"), "\n\n", sep = "")
}

both <- inner_join(old, new, by = "airport_code", suffix = c("_old", "_new"))
changed <- function(col, what) {
  a <- both[[str_c(col, "_old")]]
  b <- both[[str_c(col, "_new")]]
  i <- which(coalesce(a, "") != coalesce(b, ""))
  str_c("- ", both$airport_code[i], " ", what, ": ", coalesce(a[i], "none"), " → ", coalesce(b[i], "none"))
}

added <- anti_join(new, old, by = "airport_code")
removed <- anti_join(old, new, by = "airport_code")
now_military <- removed$airport_code %in% filter(faa, military)$airport_code
section("Added", str_c(label(added), ": ", added$source))
section("Removed: no longer on CBP's list or in the regulations", label(removed[!now_military, ]))
section("Removed: now a military airport in the FAA's data", label(removed[now_military, ]))
section("Named by a different source", changed("source", "source"))
section(
  "Changed in the FAA's data",
  c(changed("name", "name"), changed("city", "city"), changed("stusps", "state"), changed("icao", "ICAO code"), changed("location", "location"))
)
