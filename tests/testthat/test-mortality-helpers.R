test_that("sim_age_years() reads unit 0 as minutes and unit 9 as unknown", {
  idade <- c("001", "030", "105", "223", "311", "400", "425", "499", "502", "999", "", NA)
  expect_equal(
    sim_age_years(idade),
    c("0", "0", "0", "0", "0", "0", "25", "99", "102", NA, NA, NA)
  )
})

test_that("sim_age_years() accepts factors, as read from the .dbc files", {
  expect_equal(sim_age_years(factor(c("010", "465"))), c("0", "65"))
})

test_that("sim_normalize_cid() keeps 3-character categories as published", {
  expect_equal(
    sim_normalize_cid(c("R99", "C61", "I10", "I219", "B342")),
    c("R99", "C61", "I10", "I219", "B342")
  )
})

test_that("sim_normalize_cid() drops the X filler, trims and uppercases", {
  expect_equal(
    sim_normalize_cid(factor(c("I10X", " r99 ", "c61-", "U071"))),
    c("I10", "R99", "C61", "U071")
  )
  expect_equal(sim_normalize_cid(c("", NA)), c(NA_character_, NA_character_))
})
