# Offline unit tests for manually downloaded SI-PNI files (the `data` argument)

pni_cols <- c("state", "year", "munic_code", "munic_name", "strategy", "product", "month", "dose", "quantity")

# Export of the new DATASUS dashboard: one row per municipality x dose type
mock_dashboard <- function() {
  out <- tibble::tibble(
    UF = c("AC", "AC", "AC"),
    `Município` = c("120001 - Acrelândia", "120001 - Acrelândia", "120005 - Assis Brasil"),
    `Abreviação Vacina` = "FA",
    `Tipo de Dose` = c("1 - 1ª Dose", "2 - 2ª Dose", "9 - Única")
  )
  months <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")
  for (m in months) out[[m]] <- c("3", "-", "7")
  out
}

# Export of the legacy SI-PNI Web portal: one column per month x dose
mock_legacy <- function(ndoses = 1) {
  out <- tibble::tibble(Municipio = c("120001 - Acrelandia", "120005 - Assis Brasil"))
  for (i in seq_len(12 * ndoses)) out[[paste0("col_", i)]] <- c("10", "5")
  out
}

test_that("pni_manual_layout() tells the dashboard export from the legacy export", {
  expect_equal(pni_manual_layout(mock_dashboard()), "dashboard")
  expect_equal(pni_manual_layout(mock_legacy()), "legacy")
})

test_that("pni_after_2023() returns the same 9 columns as the automated retrieval", {
  res <- pni_after_2023(
    year = 2024, state = "ac", strategy = "Rotina",
    product = "Febre amarela - FA", data = mock_dashboard()
  )

  expect_s3_class(res, "tbl_df")
  expect_named(res, pni_cols)
  expect_equal(nrow(res), 3 * 12)
  expect_equal(unique(res$state), "AC")
  expect_equal(unique(res$year), 2024L)
  expect_equal(unique(res$munic_code), c(120001, 120005))
  expect_equal(unique(res$munic_name), c("acrelândia", "assis brasil"))
  expect_equal(unique(res$strategy), "Rotina")
  # product comes from the argument, as in the automated retrieval
  expect_equal(unique(res$product), "Febre amarela - FA")
  expect_equal(unique(res$month), tolower(month.name))
  expect_equal(unique(res$dose), c("D1", "D2", "DU"))
  # "-" marks an empty cell
  expect_equal(unique(res$quantity[res$dose == "D2"]), 0)
  expect_equal(unique(res$quantity[res$dose == "DU"]), 7)
})

test_that("pni_after_2023() accepts the older headers and a municipality code column", {
  old <- mock_dashboard()
  names(old)[1:2] <- c("UF Ocorrência", "Município Ocorrência")
  old[["Município Ocorrência"]] <- c("Acrelândia", "Acrelândia", "Assis Brasil")
  old[["Cód. Município"]] <- c("120001", "120001", "120005")

  res <- pni_after_2023(year = 2023, state = "AC", strategy = "Rotina", product = "Febre amarela - FA", data = old)

  expect_named(res, pni_cols)
  expect_equal(unique(res$munic_code), c(120001, 120005))
  expect_equal(unique(res$munic_name), c("acrelândia", "assis brasil"))
})

test_that("pni_after_2023() drops total rows and warns when the file has several vaccines", {
  dat <- mock_dashboard()
  dat[["Município"]][3] <- "Totais"
  res <- pni_after_2023(year = 2024, state = "AC", strategy = "Rotina", product = "Febre amarela - FA", data = dat)
  expect_equal(unique(res$munic_code), 120001)

  mixed <- mock_dashboard()
  mixed[["Abreviação Vacina"]] <- c("FA", "FA", "BCG")
  expect_warning(
    pni_after_2023(year = 2024, state = "AC", strategy = "Rotina", product = "Febre amarela - FA", data = mixed),
    "2 different vaccines"
  )
})

test_that("pni_after_2023() fails clearly on a file that is not a dashboard export", {
  expect_error(
    pni_after_2023(year = 2024, state = "AC", strategy = "Rotina", product = "BCG - BCG", data = mock_legacy()),
    "does not look like an export"
  )
})

test_that("pni_manual_legacy() requires `dose` and checks it against the file", {
  expect_error(
    pni_manual_legacy(mock_legacy(), 2020, "AC", "Rotina", "BCG - BCG", dose = NULL),
    "Please provide `dose`"
  )
  expect_error(
    pni_manual_legacy(mock_legacy(ndoses = 2), 2020, "AC", "Rotina", "BCG - BCG", dose = "DU"),
    "24 data columns"
  )

  res <- pni_manual_legacy(mock_legacy(ndoses = 2), 2020, "AC", "Rotina", "BCG - BCG", dose = c("D1", "D2"))
  expect_named(res, pni_cols)
  expect_equal(nrow(res), 2 * 12 * 2)
  expect_equal(unique(res$dose), c("D1", "D2"))
})

test_that("load_vaccines() picks the parser from the file layout, also for 2023", {
  write_latin1 <- function(dat, path) {
    con <- file(path, open = "w", encoding = "ISO-8859-1")
    on.exit(close(con))
    utils::write.csv(dat, con, row.names = FALSE)
  }

  legacy_file <- withr::local_tempfile(fileext = ".csv")
  write_latin1(mock_legacy(), legacy_file)
  dashboard_file <- withr::local_tempfile(fileext = ".csv")
  write_latin1(mock_dashboard(), dashboard_file)

  # 2023 exported from the legacy portal
  res_legacy <- load_vaccines(
    year = 2023, state = "AC", strategy = "Rotina", product = "BCG - BCG",
    dose = "DU", data = legacy_file
  )
  expect_named(res_legacy, pni_cols)
  expect_equal(unique(res_legacy$dose), "DU")
  expect_equal(unique(res_legacy$munic_code), c(120001, 120005))

  # 2023 exported from the new dashboard: `dose` is not needed
  res_dash <- load_vaccines(
    year = 2023, state = "AC", strategy = "Rotina", product = "Febre amarela - FA",
    data = dashboard_file
  )
  expect_named(res_dash, pni_cols)
  expect_equal(unique(res_dash$dose), c("D1", "D2", "DU"))
  expect_equal(unique(res_dash$munic_code), c(120001, 120005))

  # Legacy file without `dose` fails with a clear message
  expect_error(
    load_vaccines(year = 2023, state = "AC", strategy = "Rotina", product = "BCG - BCG", data = legacy_file),
    "Please provide `dose`"
  )
})

test_that("load_vaccines() reads a real export of the DATASUS dashboard", {
  # Downloaded from the dashboard with "Baixar Dados": AC, 2024, Rotina,
  # "14 - vacina febre amarela", with "Tipo de Dose" added and all rows expanded
  fixture <- testthat::test_path("fixtures", "sipni_dashboard_ac_2024_fa.xlsx")

  res <- load_vaccines(
    year = 2024, state = "AC", strategy = "Rotina",
    product = "Febre amarela - FA", data = fixture
  )

  expect_named(res, pni_cols)
  # 91 rows in the file, but "1 - 1a Dose" and "8 - Dose" are both D1
  expect_equal(nrow(res), 68 * 12)
  expect_equal(anyDuplicated(res[c("munic_code", "month", "dose")]), 0L)
  expect_equal(unique(as.character(res$state)), "AC")
  expect_equal(length(unique(res$munic_code)), 22)
  expect_false(anyNA(res$munic_code))
  expect_equal(as.character(res$munic_name[1]), "acrelândia")
  expect_equal(as.numeric(res$munic_code[1]), 120001)
  expect_equal(unique(as.character(res$month)), tolower(month.name))
  expect_setequal(unique(as.character(res$dose)), c("D1", "DU", "REF", "REV"))
  # Same total as the dashboard shows for this selection
  expect_equal(sum(res$quantity), 38295)
})
