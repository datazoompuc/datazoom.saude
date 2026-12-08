#' Load Brazilian mortality data from the SIM system via DATASUS
#'
#' Retrieves mortality records from Brazil's official Mortality Information System (SIM),
#' made available through DATASUS (Department of Informatics of the Brazilian Unified Health System).
#' This dataset includes detailed information on deaths by cause, location, sex, age, and other demographic characteristics.
#' Data is useful for public health research, epidemiology, and demographic analysis.
#'
#' @param dataset A string identifying the specific mortality dataset to download.
#' Accepted values are:
#' - `"general"`: General death records
#' - `"fetal"`: Fetal deaths
#' - `"external_causes"`: Deaths by external causes
#' - `"infant"`: Infant deaths
#' - `"maternal"`: Maternal deaths
#'
#' @param time_period A numeric value or vector indicating the year(s) of the data to be downloaded.
#' For example, `2020` or `2015:2020`.
#' @param states A string or vector of strings indicating the Brazilian state(s) for which the data should be downloaded.
#' Use `"all"` (default) to download data for the entire country. For specific states, use abbreviations like `"SP"`, `"RJ"`, or `c("SP", "RJ")`.
#' @param raw_data Logical. If `TRUE`, returns the raw data exactly as provided by DATASUS. If `FALSE` (default),
#' returns a cleaned and standardized version of the dataset.
#' @param keep_all A \code{boolean} choosing whether to aggregate the data by municipality,
#' losing individual-level variables (\code{FALSE}) or to keep all original variables (\code{TRUE}).
#' Only applies when \code{raw_data} is \code{FALSE}.
#' @param language A string indicating the desired language of variable names and labels. Accepts `"eng"` (default) for English or `"pt"` for Portuguese.
#' @param municipality A string choosing which municipality deaths are assigned to when aggregating
#' (\code{keep_all = FALSE}): `"occurrence"` (default), where the death happened (`CODMUNOCOR`), or
#' `"residence"`, where the deceased lived (`CODMUNRES`). Use `"residence"` to compute mortality rates
#' with the municipal population as denominator; by occurrence, municipalities with hospitals concentrate
#' deaths of residents from the whole region. The output column keeps the same name in both cases.
#'
#' @return A data frame containing the mortality records.
#' @section Connection Reliability:
#' The DATASUS FTP server (`ftp.datasus.gov.br`) intermittently drops connections
#' mid-transfer. Downloads are automatically retried up to 3 times.
#'
#' @examplesIf interactive()
#' load_mortality(dataset = "general",
#'                time_period = 2022,
#'                states = "RJ")
#'
#' load_mortality(dataset = "maternal",
#'                time_period = 2020,
#'                raw_data = FALSE,
#'                language = "pt")
#'
#' @export
load_mortality <- function(dataset,
                           time_period,
                           states = "all",
                           raw_data = FALSE,
                           keep_all = FALSE,
                           language = "eng",
                           municipality = "occurrence") {

  # Checking for foreign package (in Suggests)
  if (!requireNamespace("foreign", quietly = TRUE)) {
    stop(
      "Package \"foreign\" must be installed to use this function.",
      call. = FALSE
    )
  }

  # Checking for RCurl package (in Suggests)
  if (!requireNamespace("RCurl", quietly = TRUE)) {
    stop(
      "Package \"RCurl\" must be installed to use this function.",
      call. = FALSE
    )
  }

  # Binding global variables to avoid check notes
  . <- file_name <- link <- name_eng <- label_eng <- ano <- NULL
  name_pt <- label_pt <- var_code <- causabas <- NULL
  dtobito <- is_cid_code <- code_muni_6 <- value <- n <- setNames <- NULL
  rename <- munic <- idade <- NULL

  ###############################
  ### Define Basic Parameters ###
  ###############################

  # Renaming and normalizing the dataset name
  param <- list()
  dataset_map <- c(
    "general" = "do",
    "external_causes" = "doext",
    "infant" = "doinf",
    "maternal" = "domat",
    "fetal" = "dofet"
  )

  normalized_dataset <- tolower(dataset)

  if (!normalized_dataset %in% names(dataset_map)) {
    stop("Invalid dataset name. Please use one of: `general`, `external_causes`, `infant`, `maternal` or `fetal`.")
  }

  param$source <- "datasus"
  param$dataset <- paste0("datasus_sim_", dataset_map[normalized_dataset])
  param$raw_data <- raw_data
  param$language <- language
  param$suffix <- toupper(dataset_map[normalized_dataset])
  param$keep_all <- keep_all

  if (!(is.character(municipality) && length(municipality) == 1 &&
        municipality %in% c("occurrence", "residence"))) {
    stop("Invalid `municipality`. Please use `occurrence` or `residence`.")
  }
  param$munic_col <- if (municipality == "residence") "codmunres" else "codmunocor"

  param$time_period <- time_period
  param$time_period_yy <- substr(time_period, 3, 4)

  param$states <- if (length(states) == 1 && tolower(states) == "all") {
    param$states <- "all"
  } else {
    param$states <- toupper(states)
  }

  param$filenames <- NULL

  # check if dataset and time_period are valid
  check_params(param)

  ############################
  ### Downloading SIM Data ###
  ############################

  url <- dataset_url(param$source, param$dataset)

  filenames <- RCurl::getURL(url, ftp.use.epsv = TRUE, dirlistonly = TRUE) %>%
    stringr::str_split("\r*\n") %>%
    unlist()

  # Define which datasets are only national
  national_only_datasets <- c("DOEXT", "DOINF", "DOMAT", "DOFET")

  # Check if filtering by state is requested for a national dataset
  if (identical(param$states, "all") == FALSE && param$suffix %in% national_only_datasets) {
    warning("The selected dataset is only available at the national level. Downloading data for all of Brazil.")
    param$states <- "all"
  }

  # Filtering by year and states when possible for each dataset
  file_years <- NULL
  file_years_yy <- NULL

  # DO
  if (param$suffix == "DO") {
    # FRAGILE: Assumes FTP filenames strictly follow pattern DO<UF><YYYY>.dbc,
    # with a 4-digit year at positions 5:8.
    file_years <- filenames %>%
      substr(5, 8)

    if (!is.null(file_years)) {
      filenames <- filenames[file_years %in% param$time_period]
    }

    # FRAGILE: Assumes state abbreviation is at positions 3:4 and 'BR' denotes countrywide files.
    file_state <- filenames %>%
      substr(3, 4)

    if (identical(param$states, "all")) {
      filenames <- filenames[file_state == "BR"]
    } else {
      filenames <- filenames[file_state %in% param$states]
    }
  }

  # DOEXT, DOINF, DOMAT, DOFET
  if (param$suffix %in% national_only_datasets) {

    # Filter by the correct dataset prefix first
    filenames <- filenames[stringr::str_starts(filenames, param$suffix)]

    # Extract the years YY and filter
    # FRAGILE: Assumes filename year is 2-digit YY after prefix (e.g. DOEXT00.DBC).
    # Two-digit YY will collide or break if naming convention shifts to 4 digits.
    file_years_yy <- filenames %>%
      stringr::str_extract("\\d+")

    if (!is.null(file_years_yy)) {
      filenames <- filenames[file_years_yy %in% param$time_period_yy]
    }
  }

  param$filenames <- filenames

  # Downloading each file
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

  dat <- dat %>%
    purrr::imap(~ dplyr::mutate(.x, file_name = .y)) %>%
    dplyr::bind_rows() %>%
    janitor::clean_names()

  # Return Raw Data if requested
  if (param$raw_data) {
    return(dat)
  }

  ########################
  ### Data Engineering ###
  ########################

  # Making sure all columns that will be processed exist before processing
  for (col in intersect(c("codmunocor", "codmunres"), names(dat))) {
    dat[[col]] <- as.numeric(as.character(dat[[col]]))
  }

  if ("causabas" %in% names(dat)) {
    dat <- dat %>%
      dplyr::mutate(
        causabas = as.character(causabas)
      )
  }

  if ("dtobito" %in% names(dat)) {
    dat <- dat %>%
      dplyr::mutate(
        # FRAGILE: Assumes date of death (dtobito) is formatted as day-month-year without separators (%d%m%Y).
        dtobito = as.Date(as.character(dtobito), format = "%d%m%Y")
      )
  }

  # This part was causing the error, it is now conditional
  if ("idade" %in% names(dat)) {
    dat <- dat %>%
      dplyr::mutate(idade_anos = sim_age_years(idade))
  }

  # This part was also causing the error if 'causabas' didn't exist
  if ("causabas" %in% names(dat)) {
    dat <- dat %>%
      dplyr::mutate(causabas = sim_normalize_cid(causabas))
  }

  # Renaming columns dynamically based on the chosen language
  dic <- load_dictionary("datasus_sim")

  if (param$language == "pt") {
    names_map <- setNames(dic$name_pt, dic$var_code)
  } else {
    names_map <- setNames(dic$name_eng, dic$var_code)
  }

  # Remove any NA values from the names_map to avoid errors
  names_map <- names_map[!is.na(names_map)]

  # Only rename if the original column exists in the data and in the map
  dat <- dat %>%
    dplyr::rename(dplyr::any_of(names_map))

  ###################
  ### Aggregating ###
  ###################

  # This section is only executed if the user chooses keep_all = FALSE
  if (!param$keep_all) {

    # Adding a check to ensure that the municipality and 'causabas' columns exist
    if ((param$munic_col %in% names(dat)) && ("causabas" %in% names(dat))) {

      rename_vars <- if (language == "pt") {
        list(cod_munic = "munic", causa_de_morte = "causabas", ano = "ano", num_de_mortes = "num_de_mortes")
      } else {
        list(munic_code = "munic", cause_of_death = "causabas", year = "ano", num_of_deaths = "num_de_mortes")
      }

      # Adding a new 'ano' column to group by
      dat <- dat %>%
        dplyr::mutate(
          ano = lubridate::year(dtobito)
        ) %>%
        # Municipality of occurrence or of residence, depending on `municipality`
        dplyr::rename(munic = dplyr::all_of(param$munic_col)) %>%
        # Grouping by municipality, year, and individual CID code
        dplyr::group_by(munic, ano, causabas) %>%
        # Counting the number of deaths for each group
        dplyr::summarise(
          num_de_mortes = dplyr::n(),
          .groups = "drop" # Removes the grouping after summarization
        ) %>%
        dplyr::rename(!!!rename_vars)
    } else {
      # If the required columns are not found, return a warning message and the non-aggregated data
      message("Warning: Columns '", param$munic_col, "' or 'causabas' not found for aggregation. Returning non-aggregated data.")
    }
  }

  #################
  ### Labelling ###
  #################

  # Now use the new column names for labeling
  if (param$language == "pt") {
    labels_map <- setNames(dic$label_pt, dic$name_pt)
  } else {
    labels_map <- setNames(dic$label_eng, dic$name_eng)
  }
  labels_map <- labels_map[!is.na(labels_map)]

  # Apply labels to the dataset
  current_names <- names(dat)
  new_labels <- labels_map[current_names]

  # Convert to list and apply labels
  labels_list <- as.list(new_labels)
  names(labels_list) <- current_names
  Hmisc::label(dat) <- labels_list

  ############################
  ### Harmonizing Variable ###
  ############################

  dat_mod <- dat %>%
    tibble::as_tibble()

  ######################
  ### Returning Data ###
  ######################

  return(dat_mod)
}

# Age in completed years from the SIM IDADE field, as character (e.g. "0", "25", "105").
# The first digit is the unit and the other two the amount:
#   0 minutes, 1 hours, 2 days, 3 months, 4 years, 5 years (100 + amount), 9 unknown.
# Unit 0 means minutes, not "unknown": in the data (2000-2024) it comes with values
# such as 001, 010, 030, and counting it as under one year makes infant deaths match
# the DOINF files exactly. Unknown age (unit 9, blank or NA) returns NA.
sim_age_years <- function(idade) {
  idade <- trimws(as.character(idade))
  unit <- substr(idade, 1, 1)
  amount <- substr(idade, 2, 3)
  dplyr::case_when(
    unit %in% c("0", "1", "2", "3") & grepl("^[0-9]{2}$", amount) ~ "0",
    unit == "4" & grepl("^[0-9]{2}$", amount) ~ as.character(as.integer(amount)),
    unit == "5" & grepl("^[0-9]{2}$", amount) ~ as.character(100L + as.integer(amount)),
    TRUE ~ NA_character_
  )
}

# Underlying cause (CAUSABAS) as published: a 4-character ICD-10 subcategory
# (e.g. "I219") or a 3-character category with no subdivision (e.g. "R99", "C61").
# Three-character codes are kept as they are: padding them as letter + 0 + digits
# turned "C61" (prostate) into "C061" (mouth). A non-digit 4th character (the "X"
# filler some years use) is dropped.
sim_normalize_cid <- function(causabas) {
  cid <- toupper(gsub("[^A-Za-z0-9]", "", as.character(causabas)))
  filler <- !is.na(cid) & nchar(cid) == 4 & !grepl("[0-9]$", cid)
  cid[filler] <- substr(cid[filler], 1, 3)
  cid[!is.na(cid) & cid == ""] <- NA_character_
  cid
}
