# Golden test: datasets_link() must return exactly what the old hardcoded
# tribble returned (captured before the migration into
# fixtures/datasets_link_pre_migration.rds), with only these deltas:
#   - the `link` column is now named `url`
#   - `sidra_code` (always NA) is dropped
#   - documented post-migration deltas for onboarded datasets

old <- readRDS(test_path("fixtures", "datasets_link_pre_migration.rds"))

expected <- old %>%
  dplyr::select(-sidra_code) %>%
  dplyr::rename(url = link)

# Documented post-migration deltas based on empirical FTP coverage:

# 1. SINASC & Painel de Oncologia
expected$available_time[expected$dataset == "datasus_sinasc"] <- "1996-2024"
expected$available_time[expected$dataset == "datasus_po"] <- "2013-2026"

# 2. CNES
cnes_2007 <- c("datasus_cnes_hb", "datasus_cnes_ep", "datasus_cnes_rc", "datasus_cnes_in", "datasus_cnes_ef", "datasus_cnes_gm")
expected$available_time[expected$dataset %in% cnes_2007] <- "2007-2026"
expected$available_time[expected$dataset == "datasus_cnes_ee"] <- "2007-2019, 2021, 2026"

# 3. SIHSUS
expected$available_time[expected$dataset %in% c("datasus_sih_rd", "datasus_sih_rj", "datasus_sih_sp")] <- "2008-2026"
expected$available_time[expected$dataset == "datasus_sih_er"] <- "2011-2026"

# 4. SIASUS
expected$available_time[expected$dataset == "datasus_siasus_ab"] <- "2008-2017, 2025"
expected$available_time[expected$dataset == "datasus_siasus_pa"] <- "2008-2026"
expected$available_time[expected$dataset == "datasus_siasus_ps"] <- "2012-2026"
expected$available_time[expected$dataset %in% c("datasus_siasus_abo", "datasus_siasus_acf")] <- "2014-2026"
expected$available_time[expected$dataset == "datasus_siasus_sad"] <- "2012-2018"

# 5. SI-PNI Web URL added post-migration
po_idx <- which(expected$survey == "datasus" & expected$dataset == "datasus_po")
sipni_row <- tibble::tibble(
  survey = c("datasus", "datasus"),
  dataset = c("datasus_sipni", "datasus_sipni_2024"),
  available_time = c("1994-2023", "2023-2026"),
  available_geo = c("State", "Municipality"),
  url = c(
    "https://sipni.datasus.gov.br/si-pni-web/faces/relatorio/consolidado/dosesAplicadasMensal.jsf",
    "https://infoms.saude.gov.br/extensions/SEIDIGI_DEMAS_VACINACAO_CALENDARIO_NACIONAL_OCORRENCIA/index.html?app=eb8f8efd-114c-4c45-9c23-6faff35e28fd"
  )
)
expected <- dplyr::bind_rows(
  expected[1:po_idx, ],
  sipni_row,
  expected[(po_idx + 1):nrow(expected), ]
)

# The manifest refresh robot may rewrite datasets_link.csv in a different row
# order, so rows are compared by key (survey, dataset), not by position.
sort_by_key <- function(x) {
  x <- as.data.frame(x)
  x <- x[order(x$survey, x$dataset, method = "radix"), , drop = FALSE]
  rownames(x) <- NULL
  x
}

test_that("datasets_link() reproduces the pre-migration table", {
  clear_manifest_cache()
  new <- datasets_link()

  expect_identical(names(new), names(expected))
  expect_identical(nrow(unique(new[, c("survey", "dataset")])), nrow(new))
  expect_identical(sort_by_key(new), sort_by_key(expected))
})

test_that("datasets_link() filters by source and dataset", {
  sih <- datasets_link(source = "datasus_sih")
  expect_setequal(sih$dataset, expected$dataset[expected$survey == "datasus_sih"])
  expect_identical(nrow(sih), sum(expected$survey == "datasus_sih"))

  one <- datasets_link(source = "datasus", dataset = "datasus_sinasc")
  expect_equal(nrow(one), 1)

  po <- datasets_link(source = "datasus", dataset = "datasus_po")
  expect_equal(nrow(po), 1)

  pni <- datasets_link(source = "datasus", dataset = "datasus_sipni")
  expect_equal(nrow(pni), 1)
})

test_that("datasets_link(url = TRUE) and dataset_url() return the same url", {
  for (i in seq_len(nrow(expected))) {
    s <- expected$survey[i]
    d <- expected$dataset[i]
    expect_identical(datasets_link(source = s, dataset = d, url = TRUE), expected$url[i])
    expect_identical(dataset_url(s, d), expected$url[i])
  }
})
