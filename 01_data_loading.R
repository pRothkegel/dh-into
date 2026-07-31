# =============================================================================
# 01_data_loading.R 

# =============================================================================
library(pdftools)
library(tidyverse)
source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")

# ── [A] Arbeitsverzeichnis ────────────────────────────────────────────────────

DATA_DIR <- PFADE$roh
message("Datenpfad: ", DATA_DIR)

# ── [D] Dateinamen-Mapping ────────────────────────────────────────────────────
dokument_metadaten <- tribble(
  ~datei,                                   ~partei,   ~ebene,  ~jahr,  ~wahltyp,
  # BTW 2021
  "afd_wahlprogramm_bt2021.pdf",            "AfD",     "Bund",  2021,   "BTW",
  "cdu_wahlprogramm_bt2021.pdf",            "CDU",     "Bund",  2021,   "BTW",
  "fdp_wahlprogramm_bt2021.pdf",            "FDP",     "Bund",  2021,   "BTW",
  "gruene_wahlprogramm_bt2021.pdf",         "Gruene",  "Bund",  2021,   "BTW",
  "linke_wahlprogramm_bt2021.pdf",          "Linke",   "Bund",  2021,   "BTW",
  "spd_wahlprogramm_bt2021.pdf",            "SPD",     "Bund",  2021,   "BTW",
  
  "afd_wahlprogramm_bt2025.pdf",            "AfD",     "Bund",  2025,   "BTW",
  "cdu_wahlprogramm_bt2025.pdf",            "CDU",     "Bund",  2025,   "BTW",  
  "fdp_wahlprogramm_bt2025.pdf",            "FDP",     "Bund",  2025,   "BTW",
  "gruene_wahlprogramm_bt2025.pdf",         "Gruene",  "Bund",  2025,   "BTW",  
  "linke_wahlprogramm_bt2025.pdf",          "Linke",   "Bund",  2025,   "BTW",  
  "spd_wahlprogramm_bt2025.pdf",            "SPD",     "Bund",  2025,   "BTW",  
  "bsw_wahlprogramm_bt2025.pdf",            "BSW",     "Bund",  2025,   "BTW",  # nur BTW 2025
  # LTW BW 2021
  "afd_bw_wahlprogramm_ltw2021.pdf",        "AfD",     "BW",    2021,   "LTW",
  "cdu_bw_wahlprogramm_ltw2021.pdf",        "CDU",     "BW",    2021,   "LTW",
  "fdp_bw_wahlprogramm_ltw2021.pdf",        "FDP",     "BW",    2021,   "LTW",
  "gruene_bw_wahlprogramm_ltw2021.pdf",     "Gruene",  "BW",    2021,   "LTW",
  "linke_bw_wahlprogramm_ltw2021.pdf",      "Linke",   "BW",    2021,   "LTW",
  "spd_bw_wahlprogramm_ltw2021.pdf",        "SPD",     "BW",    2021,   "LTW",
  # LTW BW 2026
  "afd_bw_wahlprogramm_ltw2026.pdf",        "AfD",     "BW",    2026,   "LTW",
  "cdu_bw_wahlprogramm_ltw2026.pdf",        "CDU",     "BW",    2026,   "LTW",
  "fdp_bw_wahlprogramm_ltw2026.pdf",        "FDP",     "BW",    2026,   "LTW",  
  "gruene_bw_wahlprogramm_ltw2026.pdf",     "Gruene",  "BW",    2026,   "LTW",
  "linke_bw_wahlprogramm_ltw2026.pdf",      "Linke",   "BW",    2026,   "LTW",
  "spd_bw_wahlprogramm_ltw2026.pdf",        "SPD",     "BW",    2026,   "LTW"
) |>
  mutate(
    doc_id = paste0(tolower(partei), "_", wahltyp, "_", ebene, "_", jahr),
    pfad   = file.path(DATA_DIR, datei)
  )

# ── PDF-Text-Extraktion mit Encoding-Kontrolle ───────────────────────────

lese_pdf <- function(pfad, doc_id) {
  if (!file.exists(pfad)) {
    warning("Datei nicht gefunden: ", pfad)
    return(tibble(doc_id = doc_id, text = NA_character_,
                  encoding_ok = FALSE))
  }
  tryCatch({
    seiten <- pdf_text(pfad)
    text   <- paste(seiten, collapse = "\n")

    # Encoding-Prüfung: validUTF8() prüft ob Text sauber ist
    encoding_ok <- validUTF8(text)
    if (!encoding_ok) {
      message("  ⚠ Encoding-Problem bei: ", doc_id, " — konvertiere nach UTF-8")
      text <- iconv(text, from = "latin1", to = "UTF-8", sub = "?")
    }

    message("✓ Geladen: ", doc_id,
            " | Seiten: ", length(seiten),
            " | Encoding OK: ", encoding_ok)
    tibble(doc_id = doc_id, text = text, encoding_ok = encoding_ok)
  }, error = function(e) {
    warning("Fehler beim Lesen von: ", pfad, " – ", e$message)
    tibble(doc_id = doc_id, text = NA_character_, encoding_ok = FALSE)
  })
}

# ── pmap_dfr → pmap + list_rbind ─────────────────────────────────────────

korpus_raw <- dokument_metadaten |>
  select(pfad, doc_id) |>
  purrr::pmap(\(pfad, doc_id) lese_pdf(pfad, doc_id)) |>
  purrr::list_rbind() |>
  left_join(dokument_metadaten, by = "doc_id") |>
  filter(!is.na(text))

# ── Dokumentlängen dokumentieren + Längen-Kategorisierung ────────────────

korpus_raw <- korpus_raw |>
  mutate(
    n_zeichen     = nchar(text),
    n_woerter_roh = str_count(text, "\\S+"),
    # Längen-Kategorie für spätere Transparenz
    laenge_kategorie = case_when(
      n_woerter_roh < quantile(n_woerter_roh, 0.25) ~ "kurz (Q1)",
      n_woerter_roh < quantile(n_woerter_roh, 0.75) ~ "mittel (Q2-Q3)",
      TRUE                                           ~ "lang (Q4)"
    )
  )

# Übersichtstabelle
doc_laengen_tabelle <- korpus_raw |>
  select(doc_id, partei, ebene, jahr, wahltyp,
         n_zeichen, n_woerter_roh, laenge_kategorie) |>
  arrange(partei, ebene, jahr)

message("\n=== Dokumentlängen-Übersicht ===")
print(doc_laengen_tabelle)

# Warnung bei extremen Längenunterschieden (Faktor > 5 zwischen Min/Max)
laengen_ratio <- max(korpus_raw$n_woerter_roh) / min(korpus_raw$n_woerter_roh)
if (laengen_ratio > 5) {
  warning(
    "Extreme Längenunterschiede im Korpus (Faktor: ", round(laengen_ratio, 1), ").\n",
    "Gamma-Schätzungen können durch sehr kurze Dokumente (BSW: ~40 S.) verzerrt sein.\n",
    "Empfehlung: In Hausarbeit als Limitierung diskutieren."
  )
}

speichere(korpus_raw,          "korpus_raw")
speichere(doc_laengen_tabelle, "doc_laengen")

message("01_data_loading.R abgeschlossen. ",
        nrow(korpus_raw), " Dokumente geladen (",
        sum(is.na(korpus_raw$encoding_ok) | !korpus_raw$encoding_ok),
        " Encoding-Probleme).")

