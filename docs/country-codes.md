# Country codes

The ICE, EOIR and USCIS data each record countries by name, and each spells
them its own way. `country_code()` in
[`code/functions/country_code.R`](../code/functions/country_code.R) turns any of
those names into one three-letter code, so the three systems can be joined to
each other and to the countries shapefile.

The code is the US government's GENC code (its profile of ISO 3166), which is
the `country_code` of [`data/countries-sf.parquet`](../data/countries-sf.parquet).

Every name that appears in the data, the code it gets and the rule that decided
it are in [`country-codes-lookup.csv`](country-codes-lookup.csv).

## Where the codes appear

Each code column sits beside the name column it was made from. The name is
never changed or dropped.

| Data | Name column | Code column |
|---|---|---|
| ICE arrests, detainers, detention | `citizenship_country`, `birth_country`, `departure_country` | the same name with `_code` added |
| EOIR cases | `nationality`, `deported_1`, `deported_2` | `nationality_country_code`, `deported_1_country_code`, `deported_2_country_code` |
| USCIS TPS and DACA | `ben_country_of_birth` | `ben_country_of_birth_code` |

EOIR's own `nationality_code`, `deported_1_code` and `deported_2_code` are a
different thing: EOIR's internal two-letter codes.

## The rule

A name gets the code of the one entity on the State Department's lists whose
territory, as the US government draws it today, contains the whole place. A
name that no single entity contains gets no code.

This is a rule about territory, not about legal succession. Russia is the
continuing state of the USSR in law, but a person recorded as born in the USSR
may have been born in what is now Ukraine or Kazakhstan, so "USSR" gets no code.

| Kind of name | What it gets | Examples |
|---|---|---|
| Current country or territory on the State Department's lists | Its own code | Mexico → `MEX`; French Polynesia → `PYF`; West Bank → `XWB`; Gaza Strip → `XGZ` |
| Former state now within one country | That country's code | East Germany, West Germany → `DEU`; North Vietnam, South Vietnam → `VNM` |
| Place within one country | That country's code | England, Scotland → `GBR`; Azores → `PRT` |
| Contested place the US recognizes as part of one country | That country's code | Tibet → `CHN`; Western Sahara → `MAR`; Habomai Islands → `JPN` |
| Former state now split across several countries | No code | USSR, Yugoslavia, Czechoslovakia, Netherlands Antilles |
| Region spanning several countries | No code | Africa, Oceania, British West Indies |
| Name that could mean any of several coded areas | No code | Palestine (West Bank, Gaza Strip or, for a birth before 1948, Israel) |
| Not a place of origin | No code | Unknown, Stateless, Total |

Two names are coded on a best guess at what was meant, not by the rule:

- **Korea**, with no North or South, is coded South Korea (`KOR`).
- **Polynesia** is coded French Polynesia (`PYF`). The USCIS code list maps its
  Polynesia codes there, and Samoa, Tonga and the rest of the region have
  entries of their own.

## Whose borders

The codes follow US government recognition, because the shapefile does. They
do not follow the United Nations' list or a place's own claim.

- The shapefile is built from the State Department's World Polygons, the
  polygon form of its Large Scale International Boundaries. State describes
  that data as reflecting "U.S. Government policy on international boundary
  alignment, political recognition, and dispute status"
  ([metadata](https://geodata.state.gov/geonetwork/srv/api/records/3bdb81a0-c1b9-439a-a0b1-85dac30c59b2)).
- The entities are those on State's
  [Independent States in the World](https://www.state.gov/independent-states-in-the-world/)
  and [Dependencies and Areas of Special Sovereignty](https://www.state.gov/dependencies-and-areas-of-special-sovereignty/)
  lists.
- **Tibet** has no entry and no boundary of its own in that data: it lies
  inside the China polygon. The passport rules say "The United States
  recognizes the Tibet Autonomous Region (TAR) and Tibetan autonomous counties
  and prefectures in other provinces to be a part of CHINA"
  ([8 FAM 403.4-7(F)](https://fam.state.gov/FAM/08FAM/08FAM040304.html)).
- **Western Sahara** is drawn inside Morocco, following the US recognition of
  Moroccan sovereignty in 2020
  ([State cartographic guidance 38](https://data.geodata.state.gov/guidance/DoS_Bulletin_38-Morocco-Western-Sahara-2020.pdf)).
- **The West Bank and Gaza Strip** are separate entities and there is no code
  for Palestine, so "Palestine" with nothing more gets no code. The same
  passport rules list them as separate places of birth
  ([8 FAM 403.4-4(A)](https://fam.state.gov/FAM/08FAM/08FAM040304.html)).
- **The Habomai Islands** are administered by Russia and recognized by the US
  as Japan's
  ([State cartographic guidance 32](https://data.geodata.state.gov/guidance/DoS_Bulletin_32-Japan-2013.pdf)).

## Where the names come from

- **USCIS.** Older (CLAIMS 3) records hold a five-letter code, which the uscis
  repo turns into a name with
  [`code/country_codes.R`](https://github.com/deportationdata/uscis/blob/main/code/country_codes.R)
  from the
  [List of CLAIMS Country Codes](https://assets.aila.org/files/04ce553f-5e8b-4228-b961-3ee7b8d23d16/01121433.pdf?1697590015)
  (2001, posted by the American Immigration Lawyers Association). Newer (ELIS)
  records hold names.
- **EOIR.** Records hold EOIR's two-letter code, which the eoir repo turns into
  a name with the `tblLookupAlienNat` table in each EOIR data release.
- **ICE.** Records hold names as ICE released them.

## Reading the codes

- **A blank code is not a missing country.** The name column still says what
  the agency recorded. Blank means the rule gives that name no single code.
- **Counts by code for contested places are not counts of those populations.**
  The agencies use the separate label for only a small share of the people it
  could apply to. In the EOIR data as of December 2026, 3,921 cases have
  Tibetan as the language and none has Tibet as the nationality; they are
  recorded as China, Nepal, stateless, India and Bhutan. Hassaniya speakers are
  recorded as Moroccan about four times as often as Western Saharan.
- **Uninhabited territories are coded as recorded, and are mostly keying
  errors.** Midway Islands, Bouvet Island, Heard Island and McDonald Islands,
  the British Indian Ocean Territory and the French Southern and Antarctic
  Lands are on the State Department's list, so each gets its code. EOIR's
  "Midway Islands" cases are mostly Spanish speakers ordered removed to Mexico.
  EOIR's two-letter codes largely follow the older federal country code list,
  in which Midway Islands is `MQ` and Mexico is `MX`; the same codes are in the
  [national death-record standard](https://hl7.org/fhir/us/vrdr/STU2.2/CodeSystem-vrdr-country-code-cs.html).
  Other publishers of these data, such as
  [TRAC](https://tracreports.org/immigration/reports/462/include/table7.html),
  also leave these names as recorded.
- **"Deported to" in EOIR** is the country named in the judge's order, not a
  record of where a person was sent.

## Adding a name

`country_code()` warns when it meets a name it cannot place. Add the name to
`country_code_overrides` under the rule that decides it, with `NA` if the rule
gives it no code, then run `Rscript code/country-codes-lookup.R` to rebuild the
lookup table. That script stops if any name is left without a rule or any code
has no polygon in the shapefile.
