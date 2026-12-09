# R/sipni_doses.R
#
# Official SI-PNI dose types (code and name), as published by the DATASUS
# vaccination dashboard in the field "Tipo de Dose". The legacy SI-PNI Web
# portal uses the same codes, with an abbreviation instead of the name.

# FRAGILE: copied from the dashboard; new dose types have to be added here to
# be named in data from the legacy portal.
PNI_DOSE_TYPES <- c(
  "1" = "1\u00aa Dose",
  "2" = "2\u00aa Dose",
  "3" = "3\u00aa Dose",
  "4" = "4\u00aa Dose",
  "5" = "5\u00aa Dose",
  "6" = "1\u00ba Refor\u00e7o",
  "7" = "2\u00ba Refor\u00e7o",
  "8" = "Dose",
  "9" = "\u00danica",
  "10" = "Revacina\u00e7\u00e3o",
  "11" = "Tratamento com uma dose",
  "12" = "Tratamento com duas doses",
  "13" = "Tratamento com tr\u00eas doses",
  "14" = "Tratamento com quatro doses",
  "15" = "Tratamento com cinco doses",
  "16" = "Tratamento com seis doses",
  "17" = "Tratamento com sete doses",
  "18" = "Tratamento com oito doses",
  "19" = "Tratamento com nove doses",
  "20" = "Tratamento com dez doses",
  "21" = "Tratamento com onze doses",
  "22" = "Tratamento com doze doses",
  "23" = "Tratamento com treze doses",
  "24" = "Tratamento com quatorze doses",
  "25" = "Tratamento com quinze doses",
  "26" = "Tratamento com dezesseis doses",
  "27" = "Tratamento com dezessete doses",
  "28" = "Tratamento com dezoito doses",
  "29" = "Tratamento com dezenove doses",
  "30" = "Tratamento com vinte doses",
  "31" = "Tratamento com vinte e quatro doses",
  "32" = "1\u00aa Dose Revacina\u00e7\u00e3o",
  "33" = "2\u00aa Dose Revacina\u00e7\u00e3o",
  "34" = "3\u00aa Dose Revacina\u00e7\u00e3o",
  "35" = "4\u00aa Dose Revacina\u00e7\u00e3o",
  "36" = "Dose Inicial",
  "37" = "Dose Adicional",
  "38" = "Refor\u00e7o",
  "39" = "3\u00ba Refor\u00e7o",
  "40" = "4\u00ba Refor\u00e7o",
  "41" = "5\u00ba Refor\u00e7o",
  "42" = "6\u00ba Refor\u00e7o",
  "43" = "5\u00aa Dose Revacina\u00e7\u00e3o",
  "44" = "1\u00aa Dose Fracionada",
  "45" = "2\u00aa Dose Fracionada",
  "46" = "3\u00aa Dose Fracionada",
  "47" = "4\u00aa Dose Fracionada",
  "48" = "5\u00aa Dose Fracionada",
  "49" = "1\u00aa Dose Dobrada",
  "50" = "2\u00aa Dose Dobrada",
  "51" = "3\u00aa Dose Dobrada",
  "52" = "4\u00aa Dose Dobrada",
  "53" = "1\u00aa Dose Revacina\u00e7\u00e3o Dobrada",
  "54" = "2\u00aa Dose Revacina\u00e7\u00e3o Dobrada",
  "55" = "3\u00aa Dose Revacina\u00e7\u00e3o Dobrada",
  "56" = "4\u00aa Dose Revacina\u00e7\u00e3o Dobrada",
  "57" = "Dose Zero",
  "58" = "Refor\u00e7o Zero",
  "59" = "Profilaxia/Tratamento com 1 unidade",
  "60" = "Profilaxia/Tratamento com 2 unidades",
  "61" = "Profilaxia/Tratamento com 3 unidades",
  "62" = "Profilaxia/Tratamento com 4 unidades",
  "63" = "Profilaxia/Tratamento com 5 unidades",
  "64" = "Profilaxia/Tratamento com 6 unidades",
  "65" = "Profilaxia/Tratamento com 7 unidades",
  "66" = "Profilaxia/Tratamento com 8 unidades",
  "67" = "Profilaxia/Tratamento com 9 unidades",
  "68" = "Profilaxia/Tratamento com 10 unidades",
  "69" = "Profilaxia/Tratamento com 11 unidades",
  "70" = "Profilaxia/Tratamento com 12 unidades",
  "71" = "Profilaxia/Tratamento com 13 unidades",
  "72" = "Profilaxia/Tratamento com 14 unidades",
  "73" = "Profilaxia/Tratamento com 15 unidades",
  "74" = "Profilaxia/Tratamento com 16 unidades",
  "75" = "Profilaxia/Tratamento com 17 unidades",
  "76" = "Profilaxia/Tratamento com 18 unidades",
  "77" = "Profilaxia/Tratamento com 19 unidades",
  "78" = "Profilaxia/Tratamento com 20 unidades",
  "79" = "Profilaxia/Tratamento com 21 unidades",
  "80" = "Profilaxia/Tratamento com 22 unidades",
  "81" = "Profilaxia/Tratamento com 23 unidades",
  "82" = "Profilaxia/Tratamento com 24 unidades"
)

# Abbreviations of the legacy SI-PNI Web portal and their official codes
PNI_LEGACY_DOSE_CODES <- c(
  "D1" = "1", "D2" = "2", "D3" = "3", "D4" = "4", "D5" = "5", "R1" = "6",
  "R2" = "7", "D" = "8", "DU" = "9", "REV" = "10", "T1" = "11", "T2" = "12",
  "T3" = "13", "T4" = "14", "T5" = "15", "T6" = "16", "T7" = "17", "T8" = "18",
  "T9" = "19", "T10" = "20", "T11" = "21", "T12" = "22", "T13" = "23", "T14" = "24",
  "T15" = "25", "T16" = "26", "T17" = "27", "T18" = "28", "T19" = "29", "T20" = "30",
  "T24" = "31", "D1REV" = "32", "D2REV" = "33", "D3REV" = "34", "D4REV" = "35", "DI" = "36",
  "DA" = "37", "REF" = "38", "R3" = "39", "R4" = "40", "R5" = "41", "R6" = "42"
)

# Dose abbreviations offered by the legacy portal for one product, read from the
# AJAX response that lists the dose checkboxes: named vector label -> code
pni_legacy_dose_codes_from_html <- function(html) {
  inputs <- regmatches(html, gregexpr('<input id="[^"]*dosePesquisa:[0-9]+"[^>]*value="[^"]+"', html))[[1]]
  labels <- regmatches(html, gregexpr('<label for="[^"]*dosePesquisa:[0-9]+"[^>]*>[^<]*</label>', html))[[1]]
  if (length(inputs) == 0 || length(labels) == 0) {
    return(character(0))
  }
  input_idx <- sub('.*dosePesquisa:([0-9]+)".*', "\\1", inputs)
  input_code <- sub('.*value="([^"]+)".*', "\\1", inputs)
  label_idx <- sub('.*dosePesquisa:([0-9]+)".*', "\\1", labels)
  label_txt <- toupper(trimws(gsub("<[^>]+>", "", labels)))
  stats::setNames(input_code[match(label_idx, input_idx)], label_txt)
}

# Official name ("1 - 1a Dose") of dose abbreviations of the legacy portal
# ("D1"). `codes` is the label -> code vector read from the portal, when
# available; abbreviations it does not cover fall back to the packaged table.
# An abbreviation with no known code is returned unchanged.
pni_official_dose_name <- function(label, codes = NULL) {
  label <- as.character(label)
  key <- toupper(trimws(label))
  code <- if (length(codes) == 0) rep(NA_character_, length(key)) else unname(codes[key])
  missing_code <- is.na(code)
  code[missing_code] <- unname(PNI_LEGACY_DOSE_CODES[key[missing_code]])
  name <- unname(PNI_DOSE_TYPES[code])
  ifelse(is.na(name), label, paste(code, name, sep = " - "))
}
