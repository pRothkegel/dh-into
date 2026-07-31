# =============================================================================
# 07_begriffsfelder.R 
# =============================================================================

source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")

nomen_tf <- lade("tidy_dtm") |>
  dplyr::rename(lemma_clean = term, tf = n) |>
  dplyr::select(doc_id, lemma_clean, tf)

korpus_meta <- lade("korpus_raw") |>
  select(doc_id, partei, ebene, jahr, n_woerter_roh)

# ── Begriffsfeld-Definitionen ─────────────────────────────────────────────────

BEGRIFFSFELDER <- list(

  "Demokratie_Rechtsstaat" = c(
    "demokratie", "rechtsstaat", "verfassung", "grundgesetz", "parlament",
    "bundestag", "wahlrecht", "buergerrecht", "freiheit", "zivilgesellschaft",
    "transparenz", "korruption", "pressefreiheit", "meinungsfreiheit",
    "demonstrationsrecht", "gewaltenteilung", "rechtsstaatlichkeit",
    "verfassungsschutz", "bundesverfassungsgericht", "grundrecht",
    "desinformation", "extremismus", "antidemokratisch"
  ),

  "Klima_Energie" = c(
    "klimaschutz", "klimawandel", "klimakrise", "erneuerbarenergie",
    "energiewende", "solarenergie", "windenergie", "co2", "emission",
    "treibhausgas", "klimaziel", "pariser",
    "photovoltaik", "waermepumpe", "gebaeude", "sanierung", "netzausbau",
    "energieversorgung", "energiesicherheit", "kohleausstieg", "atomausstieg",
    "wasserstoff", "speicher", "stromerzeugung", "energieeffizienz"
  ),

  "Migration_Sicherheit" = c(
    "migration", "fluechtling", "asyl", "integration", "einwanderung",
    "abschiebung", "grenzschutz", "sicherheit", "polizei", "kriminalitaet",
    "asylverfahren", "aufenthaltsrecht", "staatsbuergerschaft",
    "abschreckung", "grenzkontrollen", "bundespolizei", "auslaender",
    "fachkraeftezuwanderung", "integrationsgesetz", "syrien",
    "straftaeter", "ausgrenzung", "aussiedler"
  ),

  "Soziales_Gerechtigkeit" = c(
    "rente", "sozialleistung", "buergergeld", "armut", "ungleichheit",
    "mindestlohn", "tarifvertrag", "gewerkschaft", "sozialhilfe",
    "krankenversicherung", "pflegeversicherung",
    "rentenreform", "altersvorsorge", "grundrente", "einkommensungleichheit",
    "kinderarmut", "familienleistung", "kindergeld", "elterngeld",
    "sozialstaat", "gerechtigkeitsgrundsatz", "umverteilung",
    "solidaritaetsprinzip", "sozialversicherung"
  ),

  "Wirtschaft_Industrie" = c(
    "wirtschaft", "industrie", "unternehmen", "innovation", "wachstum",
    "investition", "mittelstand", "handwerk", "arbeitsmarkt", "beschaeftigung",
    "steuerpolitik", "buerookratieabbau", "digitalisierung", "infrastruktur",
    "export", "freihandel", "standort", "wettbewerb",
    "startup", "forschung", "technologie", "hightech", "automobilindustrie",
    "mehrwertsteuer", "unternehmenssteuer", "staatshaushalt"
  )
)

# ── Überlappungs-Check ────────────────────────────────────────────────────────
BEGRIFFSFELDER$Migration_Sicherheit <- unique(BEGRIFFSFELDER$Migration_Sicherheit)

alle_terme_liste <- unlist(BEGRIFFSFELDER)
duplikate <- alle_terme_liste[duplicated(alle_terme_liste)]

if (length(duplikate) > 0) {
  stop("FEHLER: Doppelte Term-Zuordnungen: ", paste(duplikate, collapse = ", "))
} else {
  message("Überlappungs-Check: OK")
}

# ── Appendix-Tabelle ──────────────────────────────────────────────────────────
begriffsfeld_appendix <- BEGRIFFSFELDER |>
  imap_rows(\(terme, feldname) {
    tibble(
      begriffsfeld  = feldname,
      term          = terme,
      konstruktion  = if_else(
        seq_along(terme) <= 8,
        "deduktiv (theoriebasiert)",
        "induktiv (korpusbasiert)"
      )
    )
  })

write_csv(begriffsfeld_appendix,
          file.path(PFADE$tabellen, "begriffsfelder_appendix.csv"))
message("Begriffsfeld-Appendix: ", nrow(begriffsfeld_appendix),
        " Terme in ", length(BEGRIFFSFELDER), " Feldern")

# ── Häufigkeiten: normalisiert ────────────────────────────────────────────────
#vorher: tf_summe = sum(tf) ohne Längennormalisierung
#nachher: tf_norm_summe = sum(tf_norm) — pro 1000 Wörter normalisiert
term_to_feld <- BEGRIFFSFELDER |>
  imap_rows(\(terme, feldname) {
    tibble(lemma_clean = terme, begriffsfeld = feldname)
  })

begriffsfeld_counts <- nomen_tf |>
  left_join(korpus_meta, by = "doc_id") |>
  mutate(tf_norm = if_else(n_woerter_roh > 0,
                            tf / n_woerter_roh * 1000, tf)) |>
  inner_join(term_to_feld, by = "lemma_clean") |>
  group_by(doc_id, partei, ebene, jahr, begriffsfeld) |>
  summarise(
    tf_summe      = sum(tf),
    tf_norm_summe = sum(tf_norm),
    .groups = "drop"
  )

# ── RQ3: Begriffsfelder BW vs. Bund ──────────────────────────────────────────
bw_felder_vergleich <- begriffsfeld_counts |>
  filter(
    partei %in% c("CDU","AfD","FDP","Gruene","Linke","SPD"),
    (jahr == 2025 & ebene == "Bund") | (jahr == 2026 & ebene == "BW")
  ) |>
  mutate(wahl_label = if_else(ebene == "Bund",
                               "Bundestagswahl 2025", "Landtagswahl BW 2026")) |>
  group_by(begriffsfeld, wahl_label) |>
  summarise(tf_mittel = mean(tf_norm_summe), .groups = "drop")

BW_FELDER <- c("Soziales_Gerechtigkeit", "Demokratie_Rechtsstaat", "Klima_Energie")

p_bw_felder <- bw_felder_vergleich |>
  filter(begriffsfeld %in% BW_FELDER) |>
  ggplot(aes(x = wahl_label, y = tf_mittel, fill = wahl_label)) +
  geom_col() +
  facet_wrap(~ begriffsfeld, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = c("Bundestagswahl 2025"   = "#2c7bb6",
                               "Landtagswahl BW 2026"  = "#1a9641")) +
  labs(
    title    = "BW-Begriffsfelder in BTW vs. LTW-BW (RQ3)",
    subtitle = "Ø TF per 1000 Wörter (normalisiert) | 6 Parteien",
    y = "Ø Häufigkeit (TF/1k Wörter)", x = NULL, fill = NULL,
    caption  = paste0("Begriffsfelder: begriffsfelder_appendix.csv | ",
                       nrow(begriffsfeld_appendix), " Terme")
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", axis.text.x = element_blank())

speichere_plot(p_bw_felder, "abb6_begriffsfelder_rev", breite = 10, hoehe = 5)

# ── RQ4: Grüne vs. CDU + Chi-Quadrat-Test ────────────────────────────────────
#vorher: nur visueller Vergleich, kein statistischer Test
#nachher: Chi-Quadrat-Test je Begriffsfeld (H0: gleiche rel. Häufigkeit)
rq4_felder <- begriffsfeld_counts |>
  filter(partei %in% c("Gruene", "CDU"), ebene == "Bund", jahr == 2025)

# Chi-Quadrat-Test: beobachtete Häufigkeiten Grüne vs. CDU
chi2_tests <- rq4_felder |>
  select(partei, begriffsfeld, tf_summe) |>
  pivot_wider(names_from = partei, values_from = tf_summe,
              values_fill = 0) |>
  mutate(
    chi2_p = purrr::map2_dbl(Gruene, CDU, \(g, c) {
      tryCatch({
        ct <- matrix(c(g, c, sum(rq4_felder$tf_summe[rq4_felder$partei=="Gruene"]) - g,
                       sum(rq4_felder$tf_summe[rq4_felder$partei=="CDU"]) - c),
                     nrow = 2)
        chisq.test(ct)$p.value
      }, error = \(e) NA_real_)
    }),
    signifikant = case_when(
      chi2_p < 0.001 ~ "***",
      chi2_p < 0.01  ~ "**",
      chi2_p < 0.05  ~ "*",
      TRUE            ~ "n.s."
    )
  )

message("\n=== Chi-Quadrat-Test: Grüne vs. CDU (BTW 2025) ===")
print(chi2_tests |> select(begriffsfeld, Gruene, CDU, chi2_p, signifikant))

p_rq4_felder <- rq4_felder |>
  ggplot(aes(x = begriffsfeld, y = tf_norm_summe, fill = partei)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("Gruene" = "#41ae76", "CDU" = "#252525")) +
  labs(
    title    = "Thematische Schwerpunkte: Grüne vs. CDU (RQ4)",
    subtitle = "TF per 1000 Wörter (normalisiert) | BTW 2025",
    x = NULL, y = "TF/1k Wörter", fill = NULL,
    caption  = "CDU only | Terme: begriffsfelder_appendix.csv"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

speichere_plot(p_rq4_felder, "abb9a_rq4_begriffsfelder_rev",
               breite = 9, hoehe = 5)

speichere(begriffsfeld_counts, "begriffsfeld_counts")
speichere(BEGRIFFSFELDER,      "begriffsfelder_definitionen")
speichere(chi2_tests,          "rq4_chi2_tests")
message("07_begriffsfelder.R abgeschlossen.")
