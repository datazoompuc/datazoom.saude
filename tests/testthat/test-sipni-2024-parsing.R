# Offline unit tests for SI-PNI 2024+ (Qlik dashboard) mapping, parsing, and routing

test_that("pni_2024_map_month() translates Portuguese abbreviations to full English names", {
  expect_equal(
    pni_2024_map_month(c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")),
    tolower(month.name)
  )
})

test_that("pni_2024_map_product() maps legacy names and passes through native 2024+ names", {
  expect_equal(pni_2024_map_product("BCG - BCG"), "15 - vacina BCG")
  expect_equal(pni_2024_map_product("Febre amarela - FA"), "14 - vacina febre amarela")
  expect_equal(pni_2024_map_product("DTP/HB/Hib - Penta"), "42 - vacina penta (DTP/HB/Hib)")
  expect_equal(
    pni_2024_map_product("87 - vacina covid-19-RNAm, Pfizer (Comirnaty)"),
    "87 - vacina covid-19-RNAm, Pfizer (Comirnaty)"
  )
})

test_that("pni_2024_map_strategy() maps renamed monitoring strategy and preserves others", {
  expect_equal(
    pni_2024_map_strategy("Monitoramento R\u00e1pido de Cobertura Vacinal"),
    "Monitoramento das Estrat\u00e9gias de Vacina\u00e7\u00e3o"
  )
  expect_equal(pni_2024_map_strategy("Rotina"), "Rotina")
})

test_that("pni_2024_parse_rows() returns harmonized 9-column tibble", {
  mock_raw <- tibble::tibble(
    munic_code = c("120001", "120005"),
    munic_raw = c("120001 - Acrel\u00e2ndia", "120005 - Assis Brasil"),
    month_pt = c("jan", "fev"),
    dose_raw = c("9 - \u00danica", "1 - 1\u00aa Dose"),
    quantity = c(7, 3)
  )

  res <- pni_2024_parse_rows(mock_raw, state = "ac", year = 2024, strategy = "Rotina", product = "BCG - BCG")

  expect_s3_class(res, "tbl_df")
  expect_named(res, c("state", "year", "munic_code", "munic_name", "strategy", "product", "month", "dose", "quantity"))
  expect_equal(res$state, c("AC", "AC"))
  expect_equal(res$year, c(2024L, 2024L))
  expect_equal(res$munic_code, c(120001, 120005))
  expect_equal(res$munic_name, c("acrel\u00e2ndia", "assis brasil"))
  expect_equal(res$month, c("january", "february"))
  # Dose names are kept as the dashboard publishes them
  expect_equal(res$dose, c("9 - \u00danica", "1 - 1\u00aa Dose"))
  expect_equal(res$quantity, c(7, 3))

  empty <- pni_2024_parse_rows(NULL, state = "AC", year = 2024, strategy = "Rotina", product = "BCG - BCG")
  expect_equal(nrow(empty), 0L)
  expect_named(empty, c("state", "year", "munic_code", "munic_name", "strategy", "product", "month", "dose", "quantity"))
})

test_that("load_vaccines() routes year >= 2023 without data to load_pni_2024() and applies dictionary", {
  called <- character(0)
  make_mock <- function(y) {
    tibble::tibble(
      state = "AC",
      year = as.integer(y),
      munic_code = 120001,
      munic_name = "acrel\u00e2ndia",
      strategy = "Rotina",
      product = "BCG - BCG",
      month = "january",
      dose = "9 - \u00danica",
      quantity = 7
    )
  }

  testthat::local_mocked_bindings(
    load_pni_2024 = function(year, state, strategy, product) {
      called <<- c(called, paste0("2024:", year))
      make_mock(year)
    },
    load_pni = function(...) {
      called <<- c(called, "legacy")
      make_mock(2022)
    },
    .package = "datazoom.saude"
  )

  res_eng <- load_vaccines(year = 2024, state = "AC", strategy = "Rotina", product = "BCG - BCG", language = "eng")
  expect_named(res_eng, c("state", "year", "munic_code", "munic_name", "strategy", "product", "month", "dose", "quantity"))

  res_pt <- load_vaccines(year = 2024, state = "AC", strategy = "Rotina", product = "BCG - BCG", language = "pt")
  expect_named(res_pt, c("estado", "ano", "cod_munic", "nome_munic", "estrategia", "produto", "mes", "dose", "quantidade"))

  res_2023 <- load_vaccines(year = 2023, state = "AC", strategy = "Rotina", product = "BCG - BCG", language = "eng")
  expect_equal(as.integer(res_2023$year), 2023L)
  expect_equal(called, c("2024:2024", "2024:2024", "2024:2023"))
})

test_that("load_vaccines() routes year <= 2022 without data to load_pni()", {
  called <- character(0)
  mock_legacy <- tibble::tibble(
    state = "AC",
    year = 2022L,
    munic_code = 120001,
    munic_name = "acrel\u00e2ndia",
    strategy = "Rotina",
    product = "BCG - BCG",
    month = "january",
    dose = "9 - \u00danica",
    quantity = 5
  )

  testthat::local_mocked_bindings(
    load_pni = function(year, state, strategy, product, dose, data, language) {
      called <<- c(called, paste0("legacy:", year))
      mock_legacy
    },
    load_pni_2024 = function(...) {
      called <<- c(called, "2024")
      mock_legacy
    },
    .package = "datazoom.saude"
  )

  res_2022 <- load_vaccines(year = 2022, state = "AC", strategy = "Rotina", product = "BCG - BCG", language = "eng")
  expect_equal(as.integer(res_2022$year), 2022L)
  expect_equal(called, "legacy:2022")
})

test_that("pni_2024_field_value() selects numeric fields by number and text fields by text", {
  # "Ano Vacina" is numeric: a text-only value selects nothing in the dashboard
  expect_equal(
    pni_2024_field_value("2024", 2024),
    list(qText = "2024", qIsNumeric = TRUE, qNumber = 2024)
  )
  # Qlik reports "NaN" as the number of text values
  expect_equal(pni_2024_field_value("AC", "NaN"), list(qText = "AC"))
  expect_equal(pni_2024_field_value("Rotina", NULL), list(qText = "Rotina"))
})

test_that("pni_2024_check_selected() stops unless exactly one value is selected", {
  expect_true(pni_2024_check_selected(1L, "Ano Vacina", "2024"))
  expect_error(pni_2024_check_selected(0L, "Ano Vacina", "2024"), "did not take effect")
  expect_error(pni_2024_check_selected(NULL, "Ano Vacina", "2024"), "did not take effect")
})
