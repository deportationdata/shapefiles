#!/usr/bin/env Rscript
# Every country name in the ICE, EOIR and USCIS data with the code
# country_code() gives it, the rule that decided it and how many rows carry
# it: docs/country-codes-lookup.csv, the table behind docs/country-codes.md.
#
# Reads the data repos' outputs from checkouts beside this one, so it is not
# part of build.sh; run it after a data release or a change to the function.

library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(arrow)

source("code/functions/country_code.R")

repos <- Sys.getenv("DATA_REPOS", "..")

# the country-name columns of each published file
sources <- tribble(
  ~system , ~file                                        , ~columns                                             ,
  "ICE"   , "ice/data/arrests-latest.parquet"            , c("citizenship_country", "departure_country")        ,
  "ICE"   , "ice/data/detainers-latest.parquet"          , c("birth_country", "citizenship_country", "departure_country") ,
  "ICE"   , "ice/data/detention-stints-latest.parquet"   , c("citizenship_country", "departure_country")        ,
  "ICE"   , "ice/data/ice-detentions-2012-2023.feather"  , "departure_country"                                  ,
  "ICE"   , "ice/data/ice-removals-2012-2023.feather"    , c("birth_country", "citizenship_country", "departure_country") ,
  "EOIR"  , "eoir/data/cases.parquet"                    , c("nationality", "deported_1", "deported_2")         ,
  "USCIS" , "uscis/data/tps-latest.parquet"              , "ben_country_of_birth"                               ,
  "USCIS" , "uscis/data/daca-latest.parquet"             , "ben_country_of_birth"                               ,
  "USCIS" , "uscis/data/i821_radp_public.parquet"        , "country"
)

count_names <- function(system, file, columns) {
  path <- file.path(repos, file)
  tbl <- if (str_ends(file, "feather")) {
    read_feather(path, col_select = all_of(columns))
  } else {
    read_parquet(path, col_select = all_of(columns))
  }
  tbl |>
    mutate(across(everything(), as.character)) |>
    pivot_longer(everything(), names_to = "column", values_to = "name") |>
    filter(!is.na(name)) |>
    mutate(system = system, name = toupper(trimws(name))) |>
    count(system, name)
}

names_df <-
  purrr::pmap(sources, count_names) |>
  bind_rows() |>
  summarize(n = sum(n), .by = c(system, name)) |>
  pivot_wider(
    names_from = system,
    values_from = n,
    values_fill = 0,
    names_glue = "rows_{str_to_lower(system)}"
  )

override_rules <-
  tibble::enframe(country_code_overrides, "rule", "name") |>
  mutate(name = purrr::map(name, names)) |>
  unnest(name)

countries <-
  read_parquet("data/countries-sf.parquet", col_select = c("country_code", "name")) |>
  rename(code = country_code, coded_as = name)

lookup <-
  names_df |>
  # a name the function does not know warns here
  mutate(code = country_code(name)) |>
  left_join(override_rules, by = "name") |>
  left_join(countries, by = "code") |>
  mutate(
    rule = case_when(
      !is.na(rule) ~ rule,
      !is.na(code) ~ "Current country or territory",
      .default = "No rule yet"
    )
  ) |>
  select(name, code, coded_as, rule, rows_ice, rows_eoir, rows_uscis) |>
  arrange(name)

stopifnot(
  !anyDuplicated(lookup$name),
  # every code has a polygon
  !anyNA(lookup$coded_as[!is.na(lookup$code)]),
  # every blank is a decision
  !any(lookup$rule == "No rule yet")
)

write_csv(lookup, "docs/country-codes-lookup.csv", na = "")
