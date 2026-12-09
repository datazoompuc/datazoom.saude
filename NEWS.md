# datazoom.saude (development version)

* `load_vaccines()` without `data` now retrieves `2023` from the new DATASUS dashboard (`infoms.saude.gov.br`) instead of the legacy SI-PNI Web portal. The legacy portal is very incomplete for `2023` (for example, in AC, Routine, Yellow Fever, it has 6,799 doses concentrated in Jan–Mar and none after May, whereas the new dashboard has 46,437 doses across the full year). Manual `.xls` files downloaded from the legacy portal for `2023` are still accepted via `data`. Results for `2023` obtained with previous versions will change.
* `load_vaccines()` fixes the dose column order in automated retrieval from the legacy SI-PNI Web portal (`1994`–`2023`). The header matching against the portal's HTML table was case-sensitive (`"Rev"` in the header vs `"REV"` in the filter), so whenever a vaccine included both revaccination (`REV`) and booster doses (`R1`, `R2`), the function fell back to alphabetical order (`R1`, `R2`, `REV`) instead of the table's actual column order (`REV`, `R1`, `R2`), swapping those dose labels. Combinations with both `REV` and booster doses (such as oral polio and `dT`) were affected; combinations without that overlap (such as yellow fever and `DTP`) were not. Total doses per vaccine do not change; only the breakdown across `REV`, `R1`, and `R2` is corrected. The function now stops with an error if the recognized header columns do not match the exported data columns instead of falling back silently.

* `load_vaccines()` fixes the automated retrieval from `2024` onwards, which returned the doses of every year available in the DATASUS dashboard (2023 to present) added together and labelled as the requested year. The year was sent to the dashboard as text, which is accepted but selects nothing in a numeric field. It is now sent as a number, and the function stops if any of its selections (year, state, strategy, product) does not take effect. This path was never part of a CRAN release; results obtained with the development version should be downloaded again.
* `load_vaccines()` with a manually downloaded file (`data`):
  * The parser is now chosen from the layout of the file instead of the year. `2023` is published both by the legacy SI-PNI Web portal and by the new DATASUS dashboard, and a legacy `2023` file used to fail.
  * Files from the new dashboard now return the same nine columns as the automated retrieval, including `munic_code`. Months are full English names (`"january"`) instead of Portuguese abbreviations (`"jan"`), `product` is the value given in the argument, and the leading code is removed from `munic_name`.
  * A legacy file without `dose`, or with a `dose` that does not match the number of columns in the file, now stops with a clear message.
* `load_vaccines()` now returns the official SI-PNI dose types, with code and name, in the `dose` column for every year: `"1 - 1ª Dose"`, `"8 - Dose"`, `"9 - Única"`, `"38 - Reforço"` and so on.
  * Data from the new DATASUS dashboard (`2024` onwards in the automated retrieval, and files downloaded from the dashboard) keep the dose types as the dashboard publishes them. They used to be mapped to the abbreviations of the legacy portal (`"D1"`, `"REF"`), which merged different dose types under one label and produced repeated rows for the same municipality, month and dose.
  * Data from the legacy SI-PNI Web portal (`1994`–`2023`) used to carry the abbreviations of that portal (`"D1"`, `"DU"`, `"REF"`). The portal identifies each dose by the same official code as the dashboard, so the abbreviations are now replaced by the official code and name. In manually downloaded files, the `dose` argument still takes the abbreviations shown in the portal.

* `load_mortality()` fixes two bugs in the SIM cleaning:
  * Underlying causes with 3 characters (ICD-10 categories with no subdivision, such as `R99`, `I10` and `C61`) were padded as letter + `0` + digits, creating codes that do not exist and sometimes belong to another disease (`C61`, prostate cancer, became `C061`, mouth). They are now kept as published. A non-digit 4th character (the `X` filler some years use) is dropped.
  * In the `IDADE` field, unit `0` was documented as "unknown age" and `idade_anos` was `NA` for it. It means minutes (values such as `001`, `010`, `030`), so `idade_anos` is now `"0"`, which adds about 2,500 deaths per year to those under one year. Unknown age is unit `9`. With this, deaths under one year in the general file match the `infant` (DOINF) file exactly (30,020 in 2024).
* `load_mortality()` gains a `municipality` argument. With `keep_all = FALSE`, `municipality = "residence"` aggregates deaths by the deceased's municipality of residence (`CODMUNRES`) instead of the municipality of occurrence (`CODMUNOCOR`, still the default). Residence is the right choice for municipal mortality rates.

* The help page of `load_outpatient_procedures()` now describes each dataset correctly. The previous descriptions did not match the datasets and listed names the function does not accept (`"chemotherapy"`, `"radiotherapy"` and `"post_bariatric_surgery_follow_up"`).
* Documentation fixes: `load_hospital_beds()` with `raw_data = TRUE` returns one combined tibble, not a list; `time_period` accepts numbers; the `states = "all"` default is stated in every loader.
* The outpatient procedures vignette now gives the periods actually available on the DATASUS FTP server: `ambulatory_production` starts in 2008, `nephrology` ends in Oct/2014, `home_care` ends in Oct/2018, and `bariatric_surgery` and `bariatric_surgery_follow_up` (both multiprofessional follow-up after bariatric surgery) cover only some states.
* Replaced headless Chrome (`chromote`) web scraping in `load_vaccines()` with direct, fast HTTP requests using `curl`. Removed external Google Chrome requirement, eliminated 70 seconds of fixed sleeps and download timeouts, and expanded automated ingestion coverage through 2023.
* Download URLs now live in a CSV manifest (`inst/extdata/manifest/v1/datasets_link.csv`) instead of being hardcoded. At runtime the package reads the latest copy from GitHub, so a fixed link reaches users without a new CRAN release, and falls back silently to the copy shipped with the package when offline. Set `options(datazoom.saude.use_remote_manifest = FALSE)` to always use the packaged copy.
* Corrected and gap-aware available year ranges across DATASUS datasets to reflect actual upstream FTP holdings:
  * `datasus_sinasc`: available from 1996 to 2024 (pre-1996 files removed upstream).
  * `datasus_po`: available 2013-2026.
  * SIM subsystems (`datasus_sim_dofet`, `doext`, `doinf`, `domat`): available 1996-2025.
  * `datasus_sih` and `datasus_siasus_pa`: pre-2008 years removed from active directories (now 2008-2026).
  * `datasus_siasus_sad`: available 2012-2018.
  * `datasus_siasus_ab`: gap-aware range `"2008-2017, 2025"` (reflecting missing 2018-2024 files on FTP).
  * `datasus_cnes_ee`: gap-aware range `"2007-2019, 2021"` (missing year 2020 on FTP).
  `check_params()` now validates against these empirical ranges upfront, rejecting invalid years with clear error messages before attempting FTP downloads.
* Removed unused dependencies: `data.table`, `sf` and `XML` from Imports; `googledrive`, `terra` and `units` from Suggests.

# datazoom.saude 0.1.1

* Fixed non-ASCII characters in R source files
* Added missing imports (jsonlite, tidyr, stats) to DESCRIPTION
* Excluded hex_dzsaude.png from build
* Fixed global variable binding notes
* Generated missing documentation for load_vaccines()
* Fixed typo in dbc2dbf.R (succeded -> succeeded)
* Updated Title and Description in DESCRIPTION
* Updated institutional URL to datazoom.com.br/en/dz_saude/
* Added CRAN install instructions to README
* Added @export to dbc2dbf_wrapper and read.dbc
* Added LICENSE.note for bundled third-party code
* Updated LICENSE year to 2026
* Added BugReports field to DESCRIPTION
