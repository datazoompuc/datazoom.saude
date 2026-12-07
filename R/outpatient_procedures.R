#' Loads outpatient procedure data from Brazil provided by 'SIASUS' (Ambulatory Information System)
#'
#' This function downloads and organizes public health data from 'SIASUS' – the Ambulatory Information System from Brazil's national health database, 'DATASUS'.
#' It contains records of outpatient medical procedures performed throughout the country.
#'
#' @param dataset A string indicating the type of 'SIASUS' dataset to download. Accepted values:
#' `"ambulatory_production"`, `"diverse_reports"`, `"medicines"`, `"nephrology"`, `"dialytic_treatment"`, `"fistula_confection"`, `"bariatric_surgery"`, `"bariatric_surgery_follow_up"`, `"psychosocial"`, `"home_care"`.
#' See the 'Details' section for descriptions.
#'
#' @param time_period A numeric value or vector indicating the year(s) of the data to be downloaded.
#' For example, `2020` or `2015:2020`.
#' @param states A string or vector of strings indicating the Brazilian state(s) for which the data should be downloaded.
#' Use `"all"` (default) to download data for the entire country. For specific states, use abbreviations like `"SP"`, `"RJ"`, or `c("SP", "RJ")`.
#' @param raw_data Logical. If `TRUE`, returns the raw data exactly as provided by DATASUS. If `FALSE` (default),
#' returns a cleaned and standardized version of the dataset.
#' @param language A string indicating the desired language of variable names and labels. Accepts `"eng"` (default) for English or `"pt"` for Portuguese.
#'
#' @return A data frame containing outpatient procedure records from SIASUS for the specified period and states.
#'
#' @details
#' Each dataset corresponds to one type of SIASUS file, identified by the prefix
#' of the file name on the DATASUS FTP server (shown in parentheses). Most of them
#' are APAC records (Autorização de Procedimento Ambulatorial, the authorization
#' required for high-complexity and high-cost outpatient procedures). `"psychosocial"`
#' and `"home_care"` are RAAS records (Registro das Ações Ambulatoriais de Saúde).
#'
#' \describe{
#'   \item{ambulatory_production}{
#'   Outpatient production (PA): the broadest SIASUS file, with the outpatient
#'   procedures billed to SUS by each health establishment. Available from 2008.}
#'
#'   \item{diverse_reports}{
#'   APAC for miscellaneous reports (AD): high-complexity procedures that do not
#'   have a dedicated APAC file.}
#'
#'   \item{medicines}{
#'   APAC for medicines (AM): dispensing of high-cost medicines from the
#'   specialized pharmaceutical care program.}
#'
#'   \item{nephrology}{
#'   APAC for nephrology (AN): renal replacement therapy and related procedures.}
#'
#'   \item{dialytic_treatment}{
#'   APAC for dialysis treatment (ATD).}
#'
#'   \item{fistula_confection}{
#'   APAC for arteriovenous fistula creation (ACF), the vascular access used
#'   for hemodialysis.}
#'
#'   \item{bariatric_surgery}{
#'   APAC for multiprofessional follow-up after bariatric surgery (AB), in the
#'   original file layout. Only some states have files.}
#'
#'   \item{bariatric_surgery_follow_up}{
#'   APAC for multiprofessional follow-up after bariatric surgery (ABO), in a
#'   newer file layout with more variables. Only some states have files.}
#'
#'   \item{psychosocial}{
#'   RAAS for psychosocial care (PS), mainly services provided by the
#'   Psychosocial Care Centers (CAPS).}
#'
#'   \item{home_care}{
#'   RAAS for home care (SAD), provided by the home care services of SUS.
#'   DATASUS stopped publishing these files in 2018.}
#' }
#'
#' @section Connection Reliability:
#' The DATASUS FTP server (`ftp.datasus.gov.br`) intermittently drops connections
#' mid-transfer. Downloads are automatically retried up to 3 times.
#'
#' @examplesIf interactive()
#' load_outpatient_procedures(dataset = "diverse_reports",
#'                            time_period = 2016,
#'                            states = "PI",
#'                            language = "pt")
#'
#' @export
load_outpatient_procedures <- function(dataset,
                                       time_period,
                                       states = "all",
                                       raw_data = FALSE,
                                       language = "eng") {

  if (!requireNamespace("foreign", quietly = TRUE)){
    stop("Package 'foreign' required.", call. = FALSE)
  }

  if (!requireNamespace("RCurl", quietly = TRUE)){
    stop("Package 'RCurl' required.", call. = FALSE)
  }

  # Declare global variables to avoid check notes

  . <- file_name <- link <- name_eng <- label_eng <- NULL
  name_pt <- label_pt <- var_code <- NULL

  ap_mvm <- ap_cmp <- ap_dtinic <- ap_dtfim <- ap_dtocor <- NULL
  ap_dtsolic <- ap_dtaut <- ap_vl_ap <- ap_nuidade <- ap_mndif <- NULL
  ap_tpapac <- ap_motsai <- NULL

  # Map dataset names to SIASUS codes
  dataset_map <- c(
    "bariatric_surgery"               = "ab",
    "diverse_reports"                 = "ad",
    "medicines"                       = "am",
    "nephrology"                      = "an",
    "ambulatory_production"           = "pa",
    "psychosocial"                    = "ps",
    "bariatric_surgery_follow_up"     = "abo",
    "fistula_confection"              = "acf",
    "dialytic_treatment"              = "atd",
    "home_care"                       = "sad"
  )

  # Checking if the entered dataset is correct

  normalized_dataset <- tolower(dataset)

  if (!normalized_dataset %in% names(dataset_map)){
    stop("Invalid dataset name. Use one of: ", paste(names(dataset_map), collapse = ", "))
  }

  # Create param list with specific parameters for SIASUS

  param <- list()

  param$source   <- "datasus_siasus"
  param$dataset  <- paste0("datasus_siasus_", dataset_map[normalized_dataset])
  param$origin_dataset <- dataset
  param$raw_data <- raw_data
  param$language <- language
  param$suffix   <- toupper(dataset_map[[normalized_dataset]])

  # Auxiliary parameters to be passed to external_download

  param$time_period    <- time_period
  param$time_period_yy <- substr(param$time_period, 3,4)

  param$states <- if(length(states) == 1 && tolower(states) == "all") {
    "all"
  } else {
    toupper(states)}


  param$filenames <- NULL

  # check if dataset and time_period are valid

  check_params(param)

  #############################
  ## Downloading SIASUS Data ##
  #############################

  url <- dataset_url(param$source, param$dataset)

  filenames <- RCurl::getURL(url, ftp.use.epsv = TRUE, dirlistonly = TRUE) %>%
    stringr::str_split("\r*\n") %>%
    unlist()

  ### Filtering by suffix and dataset type
  siasus_two_digits <- c("datasus_siasus_ab","datasus_siasus_ad","datasus_siasus_am","datasus_siasus_an",
                         "datasus_siasus_aq","datasus_siasus_ar","datasus_siasus_pa","datasus_siasus_ps")
  siasus_three_digits <- c("datasus_siasus_abo","datasus_siasus_acf","datasus_siasus_atd","datasus_siasus_sad")

  filenames <- filenames[stringr::str_starts(filenames, param$suffix)]

  # Extract year and state from filenames
  # FRAGILE: Assumes 2-digit vs 3-digit prefix layout (UF at 3:4/4:5 and year at 5:6/6:7).
if (param$dataset %in% siasus_two_digits) {
  file_state <- substr(filenames, 3, 4)
  file_years_yy <- substr(filenames, 5, 6)
} else {
  file_state <- substr(filenames, 4, 5)
  file_years_yy <- substr(filenames, 6, 7)
}

# Filter by year and state in one step
idx <- file_years_yy %in% param$time_period_yy &
       (param$states == "all" | file_state %in% param$states)

# Apply filter
filenames <- filenames[idx]
file_state <- file_state[idx]
file_years_yy <- file_years_yy[idx]

param$filenames <- filenames

if (length(param$filenames) == 0) {
  msg <- sprintf(
    "No data files found for the '%s' dataset for the year(s) %s and state(s) %s.",
    dataset,
    paste(param$time_period, collapse = ", "),
    paste(param$states, collapse = ", ")
  )
  stop(msg)
  return(tibble::tibble())
}

  # Download each file
  dat <- param$filenames %>%
    purrr::imap(
      function(file_name, iteration) {
        base::message(paste0("Downloading file ", file_name, " (", iteration, " out of ", length(filenames), ")"))

        external_download(
          source = param$source,
          dataset = param$dataset,
          file_name = file_name
        )
      }
    )

  names(dat) <- filenames

  # Combine all dataframes into one
  dat <- dat %>%
    purrr::imap(~ dplyr::mutate(.x, file_name = .y)) %>%
    dplyr::bind_rows()


  ## Return Raw Data if requested
  if (param$raw_data) {
    return(dat)
  }

  ######################
  ## Data Engineering ##
  ######################

  dat <- dat %>%
    dplyr::select(-tidyselect::any_of(c("AP_CNSPCN", "CNS_PAC", "file_name"))) %>%
    janitor::clean_names() %>%
    dplyr::mutate(dplyr::across(tidyselect::where(is.factor), as.character))

  # 1. Define lists of potential columns based on their now-confirmed data format
  potential_ym_cols <- c("ap_cmp", "ap_mvm")
  potential_ymd_cols <- c("ap_dtinic", "ap_dtfim", "ap_dtocor",
                          "ap_dtsolic", "ap_dtaut", "ab_dtcirur")
  potential_numeric_cols <- c("ap_vl_ap", "ap_nuidade", "ap_mndif", "ap_tpapac", "ap_motsai")

  # 2. Identify which of these columns actually exist in the current data
  cols_to_format_as_ym <- intersect(potential_ym_cols, names(dat))
  cols_to_format_as_ymd <- intersect(potential_ymd_cols, names(dat))
  cols_to_format_as_numeric <- intersect(potential_numeric_cols, names(dat))

  # 3. Apply formatting safely, handling invalid values before conversion
  dat <- dat %>%
    dplyr::mutate(
      # Safely convert Year-Month columns (e.g., "201601")
      dplyr::across(
        tidyselect::all_of(cols_to_format_as_ym),
        # Convert YYYYMM to a date object (first day of the month)
        ~ lubridate::ym(as.character(.x))
      ),
      # Safely convert Year-Month-Day columns, handling invalid entries
      dplyr::across(
        tidyselect::all_of(cols_to_format_as_ymd),
        # First, replace common invalid date strings with NA, then parse
        ~ lubridate::ymd(
          dplyr::na_if(as.character(.x), "00000000")
        )
      ),
      # Safely convert numeric columns
      dplyr::across(
        tidyselect::all_of(cols_to_format_as_numeric),
        ~ as.numeric(.x)
      )
    )


  tem_zero_a_esquerda <- function(x) {
    # Força o encoding como latin1 → UTF-8 para evitar warnings
    x <- enc2utf8(iconv(x, from = "latin1", to = "UTF-8"))
    any(grepl("^0", x))
  }

  coluna_numerica_valida <- function(x) {
    x <- enc2utf8(iconv(x, from = "latin1", to = "UTF-8"))
    all(grepl("^\\d+$", x))
  }

  dat <- dat %>%
    dplyr::mutate(
      dplyr::across(
        tidyselect::where(is.character),
        ~ {
          if (!tem_zero_a_esquerda(.x) && coluna_numerica_valida(.x)) {
            suppressWarnings(as.numeric(.x))
          } else {
            .x
          }
        }
      )
    )

  ###############
  ## Labelling ##
  ###############

  dic <- load_dictionary(param$dataset)

  row_numbers <- match(names(dat), dic$var_code)

  if (param$language == "pt") {
    dic <- dic %>%
      dplyr::select(label_pt)
  }
  if (param$language == "eng") {
    dic <- dic %>%
      dplyr::select(label_eng)
  }

  labels <- dic %>%
    dplyr::slice(row_numbers) %>%
    unlist()

  # Making sure 'labels' is the same length as the number of columns

  labels_full <- character(length = ncol(dat))

  labels_full[which(!is.na(row_numbers))] <- labels

  Hmisc::label(dat) <- as.list(labels_full)

  ################################
  ## Harmonizing Variable Names ##
  ################################

  dat_mod <- dat %>%
    tibble::as_tibble()

  dic <- load_dictionary(param$dataset)

  if (param$language == "pt") {
    var_names <- dic$name_pt
  }
  if (param$language == "eng") {
    var_names <- dic$name_eng
  }

  names(var_names) <- dic$var_code

  dat_mod <- dat_mod %>%
    dplyr::rename_with(
      ~ dplyr::recode(., !!!var_names)
    )

  ####################
  ## Returning Data ##
  ####################

  return(dat_mod)

}
