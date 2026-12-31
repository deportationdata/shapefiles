library(countrycode)

# GENC 3-letter code (US government ISO 3166 profile; the country_code of
# data/countries-sf.parquet) from the country names in the ICE, EOIR and USCIS
# data. The one copy of this function: the data repos source it from here.
# Rules and sources are in docs/country-codes.md.
#
# A name gets the code of the one entity on the State Department's lists whose
# territory, as the US government draws it, contains the whole place. A name no
# single entity contains gets no code. Names are matched without regard to case.
#
# Every name the matcher cannot place by itself is listed here under the rule
# that decides it, including the ones with no code, so only new names warn.
country_code_overrides <- list(
  "Current country or territory, name fixed" = c(
    "CONGO" = "COG", # State: "Congo" is the short name of the Republic of the Congo only
    "DEM REP OF THE CONGO" = "COD",
    "SINT MAARTEN(DUTCH)" = "SXM",
    "SAINT MARTIN(FRENCH)" = "MAF",
    "SAINT MARTIN" = "MAF",
    "SINT EUSTATIUS" = "BES",
    "SABA" = "BES",
    "BONAIRE" = "BES",
    "GAZA STRIP" = "XGZ", # otherwise matched to the West Bank
    "ST. KIITTS, WEST INDIES" = "KNA", # EOIR's spelling
    "SALVADOR" = "SLV",
    "BYELARUS" = "BLR",
    "AL-KUWAYT" = "KWT",
    "CAICOS ISLANDS" = "TCA",
    # the newer USCIS records' label for the older records' code INICA, which
    # the agency's 2001 list of CLAIMS country codes defines as Dominica
    "INCIA" = "DMA",
    # coded as recorded, like Bouvet Island and the other uninhabited
    # territories on State's list, though most are keying errors: EOIR's code
    # for Midway is MQ, beside MX for Mexico
    "MIDWAY ISLANDS" = "XMW"
  ),
  "Former state now within one country" = c(
    "NORTH VIETNAM" = "VNM",
    "SOUTH VIETNAM" = "VNM",
    "EAST GERMANY" = "DEU",
    "GERMAN DEMOCRATIC REPUBLIC" = "DEU",
    "WEST GERMANY" = "DEU",
    "FEDERAL REPUBLIC OF GERMANY" = "DEU",
    "YEMEN-SANAA" = "YEM",
    "YEMEN-ADEN" = "YEM",
    "NORTHERN YEMEN" = "YEM",
    "FRENCH SOMALILAND" = "DJI"
  ),
  "Place within one country" = c(
    "ENGLAND" = "GBR",
    "SCOTLAND" = "GBR",
    "AZORES" = "PRT",
    "MELILLA" = "ESP",
    "HUON ISLANDS" = "NCL",
    "CAMPBELL ISLAND" = "NZL"
  ),
  # the country the US government recognizes them as part of, which is also
  # where the shapefile draws them
  "Contested place the US recognizes as part of one country" = c(
    "TIBET" = "CHN", # 8 FAM 403.4-7(F)
    "WESTERN SAHARA" = "MAR", # Moroccan sovereignty recognized by the US in 2020
    "HABOMAI ISLANDS" = "JPN" # administered by Russia
  ),
  "Best guess at what was meant" = c(
    "KOREA" = "KOR", # SOUTH KOREA and NORTH KOREA are coded separately
    # the USCIS code list maps every Polynesia code to French Polynesia, and
    # Samoa, Tonga and the rest of the region have entries of their own; a
    # few applicants may still have meant the wider region
    "POLYNESIA" = "PYF"
  ),
  "Former state now split across several countries" = c(
    "USSR" = NA,
    "SOVIET UNION" = NA,
    "YUGOSLAVIA" = NA,
    "CZECHOSLOVAKIA" = NA,
    "CZECHOSLOVAK SOCIALIST REPUBLIC" = NA,
    "SERBIA AND MONTENEGRO" = NA,
    "SERBIA MONTENEGRO" = NA,
    "NETHERLANDS ANTILLES" = NA,
    "TRUST TERRITORY OF THE PACIFIC ISLANDS" = NA
  ),
  "Region spanning several countries" = c(
    "EUROPEAN UNION" = NA,
    "ARABIAN PENINSULA" = NA,
    "OCEANIA" = NA,
    "AFRICA" = NA,
    "FRENCH WEST INDIES" = NA,
    "BRITISH WEST INDIES" = NA
  ),
  # GENC codes the West Bank and Gaza Strip separately and has no code for
  # Palestine, so a name that does not say which gets none; a birthplace in
  # Palestine before 1948 may also be in what is now Israel (8 FAM 403.4-4(A))
  "Name that could mean any of several coded areas" = c(
    "PALESTINE" = NA,
    "PALESTINIAN" = NA,
    "PALESTINE, STATE OF" = NA,
    "PALESTINE BORN BEFORE 1948" = NA # the State Department's passport birthplace for Mandate Palestine
  ),
  "Not a place of origin" = c(
    "BE REMOVED FROM UNITED STATES" = NA, # an EOIR deported-to value, otherwise matched to the US
    "NON-QUOTA IMMIGRANT" = NA,
    "IIDS ETL NULL" = NA,
    "TOTAL" = NA,
    "UNKNOWN" = NA,
    "UNKNOWN NATIONALITY" = NA,
    "IN ABSENTIA/UNKNOWN" = NA,
    "NOT DESIGNATED BY IJ" = NA,
    "UNLISTED ENTRY (ANY FOREIGN COUNTRY NOT LISTED)" = NA,
    "STATELESS" = NA,
    "NO NATIONALITY" = NA,
    "STATELESS - ALIEN UNABLE TO NAME A COUNTRY" = NA
  )
)

country_code <- function(x) {
  names <- dplyr::tibble(name = toupper(trimws(x)))
  codes <-
    names |>
    dplyr::distinct() |>
    dplyr::mutate(
      code = countrycode(
        name,
        "country.name",
        "genc3c",
        custom_match = unlist(unname(country_code_overrides))
      )
    )
  names |>
    dplyr::left_join(codes, by = "name") |>
    dplyr::pull(code)
}
