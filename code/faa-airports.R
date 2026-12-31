# The FAA's airport data (NASR)

faa_url <- "https://nfdc.faa.gov/webContent/28DaySub/extra/"

# the FAA names each 28-day cycle's file by its effective date
cycle <- as.Date("2026-12-24")
cycle <- cycle +
  28 * as.integer(difftime(Sys.Date(), cycle, units = "days")) %/% 28
cache <- path.expand(rappdirs::user_cache_dir("us-shapefiles"))
faa_zip <- file.path(cache, format(cycle, "%d_%b_%Y_APT_CSV.zip"))
if (!file.exists(faa_zip)) {
  dir.create(cache, showWarnings = FALSE, recursive = TRUE)
  download.file(
    str_c(faa_url, basename(faa_zip)),
    faa_zip,
    mode = "wb",
    quiet = TRUE
  )
}

faa <-
  read_csv(unz(faa_zip, "APT_BASE.csv"), col_types = cols(.default = "c")) |>
  transmute(
    airport_code = ARPT_ID,
    icao = ICAO_ID,
    name = str_to_title(ARPT_NAME),
    city = str_to_title(CITY),
    stusps = STATE_CODE,
    military = (OWNERSHIP_TYPE_CODE %in% c("MA", "MN", "MR", "CG")) &
      !JOINT_USE_FLAG %in% "Y", # civilians also use Charleston, Yuma, ...
    private = FACILITY_USE_CODE == "PR",
    longitude = as.numeric(LONG_DECIMAL),
    latitude = as.numeric(LAT_DECIMAL)
  )
