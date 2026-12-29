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
old <- read_airports(commandArgs(trailingOnly = TRUE)[1])
new <- read_airports("data/airports-cbp-sf.parquet")

label <- function(x) str_c("- ", x$geoid, " ", x$name, " (", x$city, ", ", x$stusps, ")")
section <- function(title, lines) {
  if (length(lines) > 0) cat("**", title, "**\n\n", str_c(lines, collapse = "\n"), "\n\n", sep = "")
}

both <- inner_join(old, new, by = "geoid", suffix = c("_old", "_new"))
changed <- function(col, what) {
  a <- both[[str_c(col, "_old")]]
  b <- both[[str_c(col, "_new")]]
  i <- which(coalesce(a, "") != coalesce(b, ""))
  str_c("- ", both$geoid[i], " ", what, ": ", a[i], " → ", b[i])
}

added <- anti_join(new, old, by = "geoid")
removed <- anti_join(old, new, by = "geoid")
now_military <- removed$geoid %in% filter(faa, military)$geoid
section("Added", str_c(label(added), ": ", added$source))
section("Removed: no longer on CBP's list or in the regulations", label(removed[!now_military, ]))
section("Removed: now a military airport in the FAA's data", label(removed[now_military, ]))
section("Named by a different source", changed("source", "source"))
section("Fact sheet reissued by CBP", changed("fact_sheet", "sheet") |> str_remove_all("https://www.cbp.gov/sites/default/files/"))
section(
  "Changed in the FAA's data",
  c(changed("name", "name"), changed("city", "city"), changed("stusps", "state"), changed("icao", "ICAO code"), changed("location", "location"))
)
