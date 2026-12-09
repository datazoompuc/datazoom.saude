# R/pni_after_2023.R
#
# Manually downloaded SI-PNI files (the `data` argument of load_vaccines()).
#
# Two layouts exist, and 2023 is published in both:
# - "legacy": export of the SI-PNI Web portal (1994-2023), one row per
#   municipality and one column per month x dose. Parsed by parse_pni_table().
# - "dashboard": export of the DATASUS interactive dashboard (2023 onwards),
#   one row per municipality x dose type and one column per month. Parsed by
#   pni_after_2023().
#
# The layout is detected from the file header, not from the year.

# FRAGILE: column headers of the dashboard export depend on the upstream
# pivot table (SEIDIGI_DEMAS_VACINACAO_CALENDARIO_NACIONAL_OCORRENCIA). Older
# exports used the "... Ocorrencia" headers (with a circumflex on the e).
PNI_MANUAL_COLS <- list(
  state      = c("UF Ocorr\u00eancia", "UF"),
  munic_code = c("C\u00f3d. Munic\u00edpio", "C\u00f3d. Munic\u00edpio Ocorr\u00eancia"),
  munic_name = c("Munic\u00edpio Ocorr\u00eancia", "Munic\u00edpio"),
  product    = c("Abrevia\u00e7\u00e3o Vacina", "ABV Vacina"),
  dose       = c("Tipo de Dose", "Tipo Dose")
)

PNI_MONTHS_PT <- c("jan", "fev", "mar", "abr", "mai", "jun",
                   "jul", "ago", "set", "out", "nov", "dez")

# Read a manually downloaded file (.xls/.xlsx, or .csv) as a data frame
pni_read_manual_file <- function(path) {
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  if (grepl("\\.xlsx?$", path, ignore.case = TRUE)) {
    suppressMessages(readxl::read_excel(path))
  } else {
    suppressMessages(
      readr::read_csv(path, show_col_types = FALSE, locale = readr::locale(encoding = "ISO-8859-1"))
    )
  }
}

# First column of `dat` whose name matches one of `aliases` (NA if none)
pni_manual_col <- function(dat, aliases) {
  nms <- stringr::str_squish(names(dat))
  idx <- match(tolower(aliases), tolower(nms))
  idx <- idx[!is.na(idx)]
  if (length(idx) == 0) NA_integer_ else idx[1]
}

# "dashboard" when the file has a dose-type column, "legacy" otherwise
pni_manual_layout <- function(dat) {
  if (is.na(pni_manual_col(dat, PNI_MANUAL_COLS$dose))) "legacy" else "dashboard"
}

# Legacy SI-PNI Web export: the dose columns are not labelled in the file, so
# the user must say which doses were selected when downloading it
pni_manual_legacy <- function(dat, year, state, strategy, product, dose) {
  if (is.null(dose) || length(dose) == 0) {
    stop(
      "This file is an export of the legacy SI-PNI Web portal, which does not label its dose columns. ",
      "Please provide `dose` with the dose categories selected when downloading it (e.g., dose = c(\"D1\", \"D2\")).",
      call. = FALSE
    )
  }

  n_value_cols <- ncol(dat) - 1
  if (n_value_cols != 12 * length(dose)) {
    stop(
      "The file has ", n_value_cols, " data columns, but `dose` has ", length(dose),
      " categor", if (length(dose) == 1) "y" else "ies", " (expected ", 12 * length(dose),
      " columns: 12 months x doses). Check that `dose` lists every dose selected when downloading the file.",
      call. = FALSE
    )
  }

  out <- parse_pni_table(dat, state, year, strategy, product, dose)
  # Name the doses with the official SI-PNI code and name ("1 - 1a Dose")
  out$dose <- pni_official_dose_name(out$dose)
  out
}

# Dashboard export (2023 onwards). `data` is a file path or a data frame.
# Returns the same 9 columns as load_pni() and load_pni_2024().
pni_after_2023 <- function(year, state, strategy, product, data) {

  if (is.null(data)) {
    message("Please, input a 'data' file.")
    return(invisible(NULL))
  }

  raw <- if (is.data.frame(data)) data else pni_read_manual_file(data)
  names(raw) <- stringr::str_squish(names(raw))

  i_munic <- pni_manual_col(raw, PNI_MANUAL_COLS$munic_name)
  i_dose  <- pni_manual_col(raw, PNI_MANUAL_COLS$dose)
  i_code  <- pni_manual_col(raw, PNI_MANUAL_COLS$munic_code)
  i_state <- pni_manual_col(raw, PNI_MANUAL_COLS$state)
  i_prod  <- pni_manual_col(raw, PNI_MANUAL_COLS$product)

  month_idx <- match(PNI_MONTHS_PT, tolower(names(raw)))
  month_idx <- month_idx[!is.na(month_idx)]

  if (is.na(i_munic) || is.na(i_dose) || length(month_idx) == 0) {
    stop(
      "The file does not look like an export of the DATASUS vaccination dashboard. ",
      "Expected a municipality column (\"Munic\u00edpio\"), a dose column (\"Tipo de Dose\") ",
      "and monthly columns (\"jan\" to \"dez\"). Columns found: ",
      paste(names(raw), collapse = ", "),
      call. = FALSE
    )
  }

  munic_raw <- as.character(raw[[i_munic]])

  # Drop total rows and rows without a municipality
  keep <- !is.na(munic_raw) & !grepl("^tota(l|is)$", trimws(munic_raw), ignore.case = TRUE)
  raw <- raw[keep, , drop = FALSE]
  munic_raw <- munic_raw[keep]

  # The file is expected to hold a single vaccine; all rows get `product`
  if (!is.na(i_prod)) {
    n_prod <- length(unique(stats::na.omit(raw[[i_prod]])))
    if (n_prod > 1) {
      warning(
        "The file contains ", n_prod, " different vaccines, but all rows are labelled as '", product,
        "'. Filter a single vaccine when downloading the file.",
        call. = FALSE
      )
    }
  }

  # Municipality code: own column when present, otherwise the "120001 - name" prefix
  munic_code <- if (!is.na(i_code)) {
    as.character(raw[[i_code]])
  } else {
    stringr::str_extract(munic_raw, "^[0-9]+(?=\\s*-)")
  }

  state_out <- if (!is.na(i_state)) toupper(as.character(raw[[i_state]])) else rep(toupper(state), nrow(raw))

  months <- raw[, month_idx, drop = FALSE]
  months[] <- lapply(months, as.character)
  names(months) <- tolower(names(months))

  wide <- tibble::tibble(
    state      = state_out,
    year       = as.integer(year),
    munic_code = suppressWarnings(as.numeric(munic_code)),
    munic_name = stringr::str_to_lower(stringr::str_remove(munic_raw, "^[0-9]+\\s*-\\s*")),
    strategy   = strategy,
    product    = product,
    dose       = as.character(raw[[i_dose]])
  )

  dat_long <- tidyr::pivot_longer(
    dplyr::bind_cols(wide, months),
    cols = dplyr::all_of(names(months)),
    names_to = "month",
    values_to = "quantity"
  )

  # "-" marks an empty cell in the dashboard export
  qty <- trimws(dat_long$quantity)
  qty[!is.na(qty) & qty == "-"] <- "0"
  dat_long$quantity <- suppressWarnings(as.numeric(qty))
  dat_long$month <- pni_2024_map_month(dat_long$month)

  dat_long[, c("state", "year", "munic_code", "munic_name", "strategy", "product", "month", "dose", "quantity")]
}
