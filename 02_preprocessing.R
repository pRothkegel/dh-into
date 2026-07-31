# =============================================================================
# 02_preprocessing.R 
# =============================================================================

source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")

korpora <- lade("korpus_raw")

# ── 1. udpipe-Modell laden ────────────────────────────────────────────────────
UDPIPE_MODELL_PFAD <- file.path(PFADE$roh, "german-gsd-ud-2.5-191206.udpipe")

if (!file.exists(UDPIPE_MODELL_PFAD)) {
  message("Lade udpipe-Modell herunter (einmalig ~15 MB)...")
  udpipe::udpipe_download_model(language = "german", model_dir = PFADE$roh)
}
ud_modell <- udpipe::udpipe_load_model(UDPIPE_MODELL_PFAD)
message("udpipe-Modell geladen.")

# ── 2. [KRITISCH-1] Umlaut-Normalisierung ─────────────────────────────────────
normalisiere_umlaute <- function(text) {
  text |>
    # Großbuchstaben zuerst (vor tolower!)
    stringr::str_replace_all("\u00c4", "Ae") |>   # Ä → Ae
    stringr::str_replace_all("\u00d6", "Oe") |>   # Ö → Oe
    stringr::str_replace_all("\u00dc", "Ue") |>   # Ü → Ue
    # Kleinbuchstaben
    stringr::str_replace_all("\u00e4", "ae") |>   # ä → ae
    stringr::str_replace_all("\u00f6", "oe") |>   # ö → oe
    stringr::str_replace_all("\u00fc", "ue") |>   # ü → ue
    stringr::str_replace_all("\u00df", "ss")       # ß → ss
}

# Normalisierung auf Korpusebene anwenden
korpora <- korpora |>
  mutate(text = normalisiere_umlaute(text))

message("Umlaut-Normalisierung abgeschlossen.")

# ── 3. Stopp-Nomen ────────────────────────────────────────────────────────────
STOPP_NOMEN <- c(
  "deutschland", "land", "mensch", "buerger", "partei", "politik",
  "prozent", "ziel", "weg", "schritt", "grundlage", "rahmen",
  "bereich", "ebene", "massnahme", "vorhaben", "ansatz",
  "moeglichkeit", "notwendigkeit", "herausforderung", "verantwortung",
  "aufgabe", "engagement", "jahr", "jahrzehnt", "zukunft",
  "gegenwart", "vergangenheit", "gesetz", "regelung", "verordnung",
  "grundgesetz", "seite", "punkt", "frage", "antwort", "thema",
  "ergebnis", "beispiel", "grund", "teil", "stelle", "art", "form",
  "ende", "anfang", "versprechen", "programm", "wahlprogramm",
  "koalition", "regierung", "bundesregierung", "bundesland",
  "bundesrepublik", "fraktion", "bundestag", "landtag", "kapitel",
  "regierungsprogramm",

  #vorher: "rung", "die", "wrttemberg" als Stoppnomen
  #        → diese Artefakte entstanden AUS dem fehlerhaften Preprocessing!
  #        → nach Umlaut-Fix (oben) entstehen diese Artefakte gar nicht mehr
  #nachher: Artefakt-Stoppwörter entfernt (da Ursache behoben);
  #         stattdessen echte Füllnomen ergänzt
  "und", "oder", "aber", "denn",       # Konjunktionen (POS-Tagger-Fehler)
  "lan",                                # Truncation-Artefakt (Bindestrichtoken)

  # BW-spezifisch
  "baden", "wuerttemberg", "badenwuerttemberg",
  "landtagswahl", "ltw", "landesregierung", "landeshaushalt",
  "landesverwaltung", "landespolitik", "landesebene",
  "kommunen", "kommune", "kreis",
  # Bund-spezifisch
  "bundestagswahl", "btw", "bundesebene", "bundespolitik",
  "ampel", "bundesstaat", "mitgliedstaat",
  # Parteien
  "cdu", "csu", "spd", "gruene", "fdp", "linke", "afd", "bsw",
  # Füllbegriffe
  "system", "prozess", "struktur", "entwicklung",
  "strategie", "konzept", "modell", "instrument",
  "umsetzung", "staerkung", "foerderung", "ausbau",
  "sicherung", "verbesserung", "reform"
)

# ── 4. POS-Tagging ────────────────────────────────────────────────────────────
extrahiere_nomen <- function(text, doc_id, modell = ud_modell) {
  message(glue::glue("  POS-Tagging: {doc_id}"))
  ann <- udpipe::udpipe_annotate(
    modell, x = text, doc_id = doc_id,
    tokenizer = "tokenizer", tagger = "default", parser = "none"
  ) |> as.data.frame()

  ann |>
    dplyr::filter(upos %in% c("NOUN", "PROPN")) |>
    dplyr::mutate(
      lemma_clean = dplyr::coalesce(lemma, token),
      lemma_clean = tolower(lemma_clean),
      lemma_clean = stringr::str_remove_all(lemma_clean,
                                             "[^a-z0-9\\-]"),  # nur ASCII + Bindestrich
      # Bindestrich-Artefakte bereinigen: "start-" → entfernen
      lemma_clean = stringr::str_remove_all(lemma_clean, "-$|^-"),
      n_z         = nchar(lemma_clean)
    ) |>

    dplyr::filter(n_z >= 4, !lemma_clean %in% STOPP_NOMEN) |>
    dplyr::pull(lemma_clean) |>
    paste(collapse = " ")
}

tictoc::tic("POS-Tagging gesamt")

korpora_nomen <- korpora |>
  dplyr::mutate(
    text_nomen = purrr::map2_chr(text, doc_id, extrahiere_nomen),
    n_nomen    = stringr::str_count(text_nomen, "\\S+")
  )
tictoc::toc()

# Qualitätsprüfung: Warnung bei extrem niedrigen Nomen-Zahlen
min_nomen <- min(korpora_nomen$n_nomen)
if (min_nomen < 500) {
  warning(
    "Mindestens ein Dokument hat sehr wenige Nomen (min: ", min_nomen, ").\n",
    "Prüfe, ob PDF-Extraktion für dieses Dokument korrekt war:\n",
    korpora_nomen |> filter(n_nomen == min_nomen) |> pull(doc_id)
  )
}

cat("\n=== Nomen-Statistiken ===\n")
korpora_nomen |>
  dplyr::select(doc_id, partei, ebene, jahr, n_nomen) |>
  dplyr::arrange(ebene, partei, jahr) |>
  print(n = 30)

speichere(korpora_nomen, "korpora_nomen")

# ── 5. tm-Corpus und DTM ─────────────────────────────────────────────────────
corpus <- tm::VCorpus(tm::VectorSource(korpora_nomen$text_nomen))
for (i in seq_along(corpus)) {
  NLP::meta(corpus[[i]], "doc_id") <- korpora_nomen$doc_id[i]
  NLP::meta(corpus[[i]], "partei") <- korpora_nomen$partei[i]
  NLP::meta(corpus[[i]], "ebene")  <- korpora_nomen$ebene[i]
}

n_docs <- nrow(korpora_nomen)

dtm <- tm::DocumentTermMatrix(
  corpus,
  control = list(
    wordLengths = c(4, Inf),     # konsistent mit n_z >= 4 oben
    bounds      = list(global = c(3, floor(n_docs * 0.70))),
    weighting   = tm::weightTf
  )
)

dtm_filter    <- slam::row_sums(dtm) > 0
dtm           <- dtm[dtm_filter, ]
rownames(dtm) <- korpora_nomen$doc_id[dtm_filter]

cat("\n=== DTM ===\n")
cat("Dokumente:", nrow(dtm), "\n")
cat("Terme:    ", ncol(dtm), "\n")
cat("Sparsity: ",
    round((1 - sum(dtm > 0) / (nrow(dtm) * ncol(dtm))) * 100, 1), "%\n")

# Top-Terme auf verbleibende Artefakte prüfen
top30 <- sort(colSums(as.matrix(dtm)), decreasing = TRUE)[1:30]
cat("\nTop-30-Terme (Artefakt-Check):\n"); print(top30)

# Manuelle Artefakt-Prüfung: Terme unter 4 Zeichen oder reine Zahlen?
potenzielle_artefakte <- names(top30)[nchar(names(top30)) < 4 |
                                        grepl("^[0-9]+$", names(top30))]
if (length(potenzielle_artefakte) > 0) {
  warning("Mögliche Artefakt-Terme in Top-30: ",
          paste(potenzielle_artefakte, collapse = ", "),
          "\nPrüfe STOPP_NOMEN-Liste und Umlaut-Normalisierung.")
}

tidy_dtm <- tidytext::tidy(dtm) |>
  dplyr::rename(doc_id = document, n = count) |>
  dplyr::left_join(
    dplyr::select(korpora_nomen, doc_id, partei, ebene, jahr),
    by = "doc_id"
  )

speichere(corpus,   "tm_corpus")
speichere(dtm,      "dtm")
speichere(tidy_dtm, "tidy_dtm")

message("=== 02_preprocessing.R abgeschlossen ===")
message("DTM: ", nrow(dtm), " Dokumente × ", ncol(dtm), " Terme")

