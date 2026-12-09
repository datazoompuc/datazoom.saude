# Offline unit tests for the official SI-PNI dose names

test_that("the packaged dose tables are consistent", {
  expect_equal(names(PNI_DOSE_TYPES), as.character(1:82))
  expect_equal(anyDuplicated(names(PNI_LEGACY_DOSE_CODES)), 0L)
  expect_true(all(PNI_LEGACY_DOSE_CODES %in% names(PNI_DOSE_TYPES)))
})

test_that("pni_official_dose_name() names legacy abbreviations with the official code and name", {
  expect_equal(
    pni_official_dose_name(c("D1", "DU", "REV", "DI", "REF", "D", "R1")),
    c(
      "1 - 1\u00aa Dose", "9 - \u00danica", "10 - Revacina\u00e7\u00e3o", "36 - Dose Inicial",
      "38 - Refor\u00e7o", "8 - Dose", "6 - 1\u00ba Refor\u00e7o"
    )
  )
  # Spacing and case of the portal labels do not matter
  expect_equal(pni_official_dose_name(c("d1   ", " du")), c("1 - 1\u00aa Dose", "9 - \u00danica"))
  # An abbreviation with no known code is returned unchanged
  expect_equal(pni_official_dose_name("XYZ"), "XYZ")
})

test_that("pni_official_dose_name() prefers the codes read from the portal", {
  # A new abbreviation that the packaged table does not know yet
  page_codes <- c("NOVA" = "57", "D1" = "1")
  expect_equal(
    pni_official_dose_name(c("NOVA", "D1", "DU"), page_codes),
    c("57 - Dose Zero", "1 - 1\u00aa Dose", "9 - \u00danica")
  )
})

test_that("pni_legacy_dose_codes_from_html() pairs each dose label with its code", {
  html <- paste0(
    '<input id="dosesAplicadasMensalForm:dosePesquisa:0" name="dosesAplicadasMensalForm:dosePesquisa" type="checkbox" value="36" />',
    '<label for="dosesAplicadasMensalForm:dosePesquisa:0">DI   </label>',
    '<input id="dosesAplicadasMensalForm:dosePesquisa:1" name="dosesAplicadasMensalForm:dosePesquisa" type="checkbox" value="9" />',
    '<label for="dosesAplicadasMensalForm:dosePesquisa:1">DU   </label>'
  )
  expect_equal(pni_legacy_dose_codes_from_html(html), c(DI = "36", DU = "9"))
  expect_equal(pni_legacy_dose_codes_from_html("<update></update>"), character(0))
})

test_that("legacy abbreviations and dashboard dose types give the same names", {
  # The dashboard publishes "1 - 1a Dose"; the legacy portal publishes code 1 as "D1"
  expect_equal(pni_official_dose_name("D1"), "1 - 1\u00aa Dose")
  expect_equal(pni_official_dose_name("REF"), "38 - Refor\u00e7o")
})
