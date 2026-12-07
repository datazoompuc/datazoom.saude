# Loads outpatient procedure data from Brazil provided by 'SIASUS' (Ambulatory Information System)

This function downloads and organizes public health data from 'SIASUS' –
the Ambulatory Information System from Brazil's national health
database, 'DATASUS'. It contains records of outpatient medical
procedures performed throughout the country.

## Usage

``` r
load_outpatient_procedures(
  dataset,
  time_period,
  states = "all",
  raw_data = FALSE,
  language = "eng"
)
```

## Arguments

- dataset:

  A string indicating the type of 'SIASUS' dataset to download. Accepted
  values: `"ambulatory_production"`, `"diverse_reports"`, `"medicines"`,
  `"nephrology"`, `"dialytic_treatment"`, `"fistula_confection"`,
  `"bariatric_surgery"`, `"bariatric_surgery_follow_up"`,
  `"psychosocial"`, `"home_care"`. See the 'Details' section for
  descriptions.

- time_period:

  A numeric value or vector indicating the year(s) of the data to be
  downloaded. For example, `2020` or `2015:2020`.

- states:

  A string or vector of strings indicating the Brazilian state(s) for
  which the data should be downloaded. Use `"all"` (default) to download
  data for the entire country. For specific states, use abbreviations
  like `"SP"`, `"RJ"`, or `c("SP", "RJ")`.

- raw_data:

  Logical. If `TRUE`, returns the raw data exactly as provided by
  DATASUS. If `FALSE` (default), returns a cleaned and standardized
  version of the dataset.

- language:

  A string indicating the desired language of variable names and labels.
  Accepts `"eng"` (default) for English or `"pt"` for Portuguese.

## Value

A data frame containing outpatient procedure records from SIASUS for the
specified period and states.

## Details

Each dataset corresponds to one type of SIASUS file, identified by the
prefix of the file name on the DATASUS FTP server (shown in
parentheses). Most of them are APAC records (Autorização de Procedimento
Ambulatorial, the authorization required for high-complexity and
high-cost outpatient procedures). `"psychosocial"` and `"home_care"` are
RAAS records (Registro das Ações Ambulatoriais de Saúde).

- ambulatory_production:

  Outpatient production (PA): the broadest SIASUS file, with the
  outpatient procedures billed to SUS by each health establishment.
  Available from 2008.

- diverse_reports:

  APAC for miscellaneous reports (AD): high-complexity procedures that
  do not have a dedicated APAC file.

- medicines:

  APAC for medicines (AM): dispensing of high-cost medicines from the
  specialized pharmaceutical care program.

- nephrology:

  APAC for nephrology (AN): renal replacement therapy and related
  procedures.

- dialytic_treatment:

  APAC for dialysis treatment (ATD).

- fistula_confection:

  APAC for arteriovenous fistula creation (ACF), the vascular access
  used for hemodialysis.

- bariatric_surgery:

  APAC for multiprofessional follow-up after bariatric surgery (AB), in
  the original file layout. Only some states have files.

- bariatric_surgery_follow_up:

  APAC for multiprofessional follow-up after bariatric surgery (ABO), in
  a newer file layout with more variables. Only some states have files.

- psychosocial:

  RAAS for psychosocial care (PS), mainly services provided by the
  Psychosocial Care Centers (CAPS).

- home_care:

  RAAS for home care (SAD), provided by the home care services of SUS.
  DATASUS stopped publishing these files in 2018.

## Connection Reliability

The DATASUS FTP server (`ftp.datasus.gov.br`) intermittently drops
connections mid-transfer. Downloads are automatically retried up to 3
times.

## Examples

``` r
if (FALSE) { # interactive()
load_outpatient_procedures(dataset = "diverse_reports",
                           time_period = 2016,
                           states = "PI",
                           language = "pt")
}
```
