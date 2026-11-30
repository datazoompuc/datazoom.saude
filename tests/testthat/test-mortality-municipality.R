test_that("load_mortality() rejects an invalid `municipality` before downloading", {
  expect_error(
    load_mortality(dataset = "maternal", time_period = 2020, municipality = "birth"),
    "Invalid `municipality`"
  )
  expect_error(
    load_mortality(dataset = "maternal", time_period = 2020,
                   municipality = c("occurrence", "residence")),
    "Invalid `municipality`"
  )
})

test_that("load_mortality() aggregates by residence or occurrence", {
  # Six deaths: all occurred in Belem (150140), but residents of three municipalities
  fake_dbf <- data.frame(
    DTOBITO    = rep("15062020", 6),
    CAUSABAS   = c("O150", "O150", "O720", "O150", "O720", "O720"),
    CODMUNOCOR = rep("150140", 6),
    CODMUNRES  = c("150140", "150080", "150080", "150553", "150140", "150553"),
    IDADE      = rep("425", 6),
    stringsAsFactors = FALSE
  )

  local_mocked_bindings(
    getURL = function(...) "DOMAT19.dbc\r\nDOMAT20.dbc\r\n",
    .package = "RCurl"
  )
  local_mocked_bindings(external_download = function(...) fake_dbf)

  ocor <- suppressMessages(
    load_mortality(dataset = "maternal", time_period = 2020, language = "pt")
  )
  res <- suppressMessages(
    load_mortality(dataset = "maternal", time_period = 2020, language = "pt",
                   municipality = "residence")
  )

  expect_named(res, names(ocor))
  expect_equal(unique(ocor$cod_munic), 150140)
  expect_setequal(unique(res$cod_munic), c(150140, 150080, 150553))
  # Same deaths, assigned to different municipalities
  expect_equal(sum(ocor$num_de_mortes), 6)
  expect_equal(sum(res$num_de_mortes), 6)
  expect_equal(
    as.vector(res$num_de_mortes[res$cod_munic == 150080 & res$causa_de_morte == "O150"]),
    1L
  )
})
