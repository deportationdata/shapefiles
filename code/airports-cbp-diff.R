#!/usr/bin/env Rscript
# Changes in data/airports-cbp-sf.parquet since an earlier copy, as markdown:
#   Rscript code/airports-cbp-diff.R <old.parquet>

source("code/utils.R")
source("code/faa-airports.R")

# copies from before the column was renamed call it geoid
read_airports <- function(path) {
  st_read(path, quiet = TRUE) |>
    mutate(as_tibble(round(st_coordinates(geometry), 4))) |>
    st_drop_geometry() |>
    as_tibble() |>
    rename(any_of(c(airport_code = "geoid"))) |>
    mutate(
      location = str_c(Y, ", ", X),
      label = str_c(
        "- ",
        airport_code,
        " ",
        name,
        " (",
        city,
        ", ",
        stusps,
        ")"
      )
    ) |>
    select(-X, -Y)
}
old <- read_airports(first(commandArgs(trailingOnly = TRUE)))
new <- read_airports("data/airports-cbp-sf.parquet")

section <- function(title, lines) {
  if (length(lines) > 0) {
    cat("**", title, "**\n\n", str_c(lines, collapse = "\n"), "\n\n", sep = "")
  }
}

both <- inner_join(old, new, by = "airport_code", suffix = c("_old", "_new"))
changed <- function(column, what) {
  both |>
    select(
      airport_code,
      old = all_of(str_c(column, "_old")),
      new = all_of(str_c(column, "_new"))
    ) |>
    filter(coalesce(old, "") != coalesce(new, "")) |>
    mutate(
      line = str_c(
        "- ",
        airport_code,
        " ",
        what,
        ": ",
        coalesce(old, "none"),
        " → ",
        coalesce(new, "none")
      )
    ) |>
    pull(line)
}

added <- anti_join(new, old, by = "airport_code")
removed <- anti_join(old, new, by = "airport_code")
military <- filter(faa, military)
section("Added", pull(mutate(added, line = str_c(label, ": ", source)), line))
section(
  "Removed: no longer on CBP's list or in the regulations",
  pull(anti_join(removed, military, by = "airport_code"), label)
)
section(
  "Removed: now a military airport in the FAA's data",
  pull(semi_join(removed, military, by = "airport_code"), label)
)
section("Named by a different source", changed("source", "source"))
section(
  "Changed in the FAA's data",
  c(
    changed("name", "name"),
    changed("city", "city"),
    changed("stusps", "state"),
    changed("icao", "ICAO code"),
    changed("location", "location")
  )
)
