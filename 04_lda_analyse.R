# =============================================================================
# 04_lda_analyse.R 
# =============================================================================
source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")
library(tidytext)
library(topicmodels)
library(scales)

lda_final   <- readRDS(file.path(PFADE$modelle, "lda_final.rds"))
K_OPTIMAL   <- readRDS(file.path(PFADE$modelle, "K_optimal.rds"))
korpus_meta <- lade("korpus_raw") |> select(doc_id, partei, ebene, jahr)

PARTEIEN_ORDER <- c("CDU", "AfD", "FDP", "Gruene", "Linke", "SPD", "BSW")

# ── Beta-Terme ────────────────────────────────────────────────────────────────
beta_terms <- tidy(lda_final, matrix = "beta")

top_terms_je_thema <- beta_terms |>
  group_by(topic) |>
  slice_max(beta, n = 15) |>
  ungroup() |>
  arrange(topic, desc(beta))

message("=== Top-15 Terme je Thema (Grundlage für Label-Vergabe) ===")
print(top_terms_je_thema |>
        group_by(topic) |>
        summarise(terme = paste(term, collapse = ", ")))

# Themen-Labels — NACH Inspektion der Beta-Terme anpassen!
themen_labels_manuell <- tibble(
  topic       = 1:K_OPTIMAL,
  thema_label = c(
    "Außen- & Sicherheitspolitik",
    "Wirtschaft & Migration",
    "Soziales & Wohlfahrt",
    "Zivilgesellschaft & Klima"
  )[1:K_OPTIMAL]    # automatisch auf K_OPTIMAL-Länge anpassen
)

saveRDS(themen_labels_manuell,
        file.path(PFADE$verarbeit, "themen_labels.rds"))

# ── Gamma-Werte ───────────────────────────────────────────────────────────────
gamma_df <- tidy(lda_final, matrix = "gamma") |>
  rename(doc_id = document) |>
  left_join(korpus_meta, by = "doc_id") |>
  left_join(themen_labels_manuell, by = "topic")

gamma_mittel <- gamma_df |>
  group_by(partei, ebene, jahr, thema_label) |>
  summarise(gamma = mean(gamma), .groups = "drop")

# ── ABB. 1: Gamma-Heatmap ─────────────────────────────────────────────────────
heatmap_data <- gamma_mittel |>
  filter(
    partei %in% PARTEIEN_ORDER,
    (jahr == 2025 & ebene == "Bund") | (jahr == 2026 & ebene == "BW")
  ) |>
  mutate(
    partei     = factor(partei, levels = PARTEIEN_ORDER),
    wahl_label = if_else(ebene == "Bund",
                         "Bundestagswahl 2025", "Landtagswahl BW 2026"),
    thema_label = factor(thema_label)
  )

p_heatmap <- heatmap_data |>
  ggplot(aes(x = partei, y = thema_label, fill = gamma)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(gamma, 2)), size = 2.8) +
  scale_fill_gradient(low = "#deebf7", high = "#08306b",
                      name = "gamma", limits = c(0, NA)) +
  facet_wrap(~ wahl_label, scales = "free_x") +
  labs(
    title    = "Themenprävalenz (gamma) nach Partei und Wahlebene",
    subtitle = paste0("CDU only | LDA K=", K_OPTIMAL, " | Nomen-gefiltert"),
    x = NULL, y = NULL,
    caption  = paste0("LDA K=", K_OPTIMAL,
                      " | Nomen-gefiltert | K empirisch bestimmt via ldatuning")
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(size = 11, face = "bold"),
        legend.position = "bottom")

speichere_plot(p_heatmap, "abb1_heatmap_gamma_rev", breite = 12, hoehe = 7)

# ── ABB. 2: Delta-Theta Bund vs. Land ─────────────────────────────────────────
delta_theta <- gamma_mittel |>
  filter(
    partei %in% c("CDU", "AfD", "FDP", "Gruene", "Linke", "SPD"),
    (jahr == 2025 & ebene == "Bund") | (jahr == 2026 & ebene == "BW")
  ) |>
  group_by(thema_label, ebene) |>
  summarise(gamma_mittel = mean(gamma), .groups = "drop") |>
  pivot_wider(names_from = ebene, values_from = gamma_mittel) |>
  rename(gamma_bund = Bund, gamma_bw = BW) |>
  mutate(
    delta_theta = gamma_bw - gamma_bund,
    richtung    = case_when(
      delta_theta >  0.01 ~ "Staerker auf Landesebene",
      delta_theta < -0.01 ~ "Staerker auf Bundesebene",
      TRUE                ~ "Aehnlich auf beiden Ebenen"
    ),
    richtung = factor(richtung, levels = c(
      "Staerker auf Bundesebene", "Aehnlich auf beiden Ebenen",
      "Staerker auf Landesebene"))
  ) |>
  arrange(delta_theta)

p_delta <- delta_theta |>
  mutate(thema_label = fct_reorder(thema_label, delta_theta)) |>
  ggplot(aes(x = delta_theta, y = thema_label, fill = richtung)) +
  geom_col() +
  geom_vline(xintercept = 0, color = "black") +
  scale_fill_manual(values = c(
    "Staerker auf Bundesebene"   = "#2c7bb6",
    "Aehnlich auf beiden Ebenen" = "#ffffbf",
    "Staerker auf Landesebene"   = "#1a9641"
  )) +
  labs(
    title    = "Thematische Verschiebung: Bund vs. Land (RQ1)",
    subtitle = "Delta-theta = mittlere Prävalenz (LTW BW) minus mittlere Prävalenz (BTW)",
    x = "Delta-Theta", y = NULL, fill = NULL,
    caption  = paste0("Mittelwert über 6 Vergleichsparteien",
                      " | CDU only | LDA K=", K_OPTIMAL)
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

speichere_plot(p_delta, "abb2_delta_theta_rev", breite = 9, hoehe = 6)

# ── ABB. 3: Delta-Theta je Partei (BUG-FIX) ──────────────────────────────────
#vorher: pivot_wider(..., names_from = ebene) erzeugte NA-Spalten weil
#        die Kombination (partei × thema_label × ebene) für bestimmte
#        Dokumente nicht vollständig war → ALLE Zellen wurden NA
#        Der Bug: rename(gamma_bund = Bund, gamma_bw = BW) schlug still fehl
#
#nachher: Vollständigkeit vor pivot_wider() sicherstellen;
#         explizite Diagnose fehlender Kombinationen
delta_partei_check <- gamma_mittel |>
  filter(
    partei %in% c("CDU", "AfD", "FDP", "Gruene", "Linke", "SPD"),
    (jahr == 2025 & ebene == "Bund") | (jahr == 2026 & ebene == "BW")
  )

# Diagnostik: Welche Kombinationen fehlen?
vollstaendigkeit <- delta_partei_check |>
  count(partei, thema_label, ebene) |>
  pivot_wider(names_from = ebene, values_from = n, values_fill = 0)

fehlende_kombi <- vollstaendigkeit |>
  filter(Bund == 0 | BW == 0)

if (nrow(fehlende_kombi) > 0) {
  message("⚠ Fehlende Partei-Thema-Ebene-Kombinationen (führen zu NA in Abb.3):")
  print(fehlende_kombi)
  message("Tipp: Prüfe ob alle LTW-BW-Dokumente korrekt geladen wurden.")
}

delta_partei <- delta_partei_check |>
  # Sicherheitsfilter: nur Parteien mit Daten auf BEIDEN Ebenen behalten
  group_by(partei, thema_label) |>
  filter(n() == 2) |>   # genau eine Bund + eine BW-Zeile
  ungroup() |>
  pivot_wider(
    id_cols    = c(partei, thema_label),
    names_from = ebene,
    values_from = gamma
  ) |>
  rename(gamma_bund = Bund, gamma_bw = BW) |>
  mutate(
    delta       = gamma_bw - gamma_bund,
    delta_label = sprintf("%+.2f", delta)
  )

# Prüfe ob noch NAs vorhanden
na_anteil <- mean(is.na(delta_partei$delta))
if (na_anteil > 0) {
  warning("Abb.3 enthält noch ", round(na_anteil * 100), "% NA-Werte.",
          " Prüfe fehlende Ebenen-Daten für betroffene Parteien.")
} else {
  message("✓ Abb.3-Daten vollständig: kein NA in delta")
}

p_delta_partei <- delta_partei |>
  mutate(partei = factor(partei,
                         levels = c("CDU","SPD","Gruene","AfD","FDP","Linke"))) |>
  ggplot(aes(x = partei, y = thema_label, fill = delta)) +
  geom_tile(color = "white") +
  geom_text(aes(label = delta_label), size = 2.8) +
  scale_fill_gradient2(
    low = "#2c7bb6", mid = "white", high = "#1a9641",
    midpoint = 0, name = "Delta",
    limits = c(-0.3, 0.3), oob = scales::squish
  ) +
  labs(
    title    = "Delta-Theta je Partei und Thema (RQ2)",
    subtitle = "Grün = auf Landesebene stärker | Blau = auf Bundesebene stärker",
    x = NULL, y = NULL,
    caption  = paste0("CDU only | LDA K=", K_OPTIMAL)
  ) +
  theme_minimal(base_size = 12)

speichere_plot(p_delta_partei, "abb3_delta_partei_heatmap_rev",
               breite = 10, hoehe = 7)

# ── [MODERAT-3] Auffällige Werte dokumentieren ────────────────────────────────
#nachher: Verdächtige hohe Gamma-Werte flaggen (Peer-Review: AfD LTW-BW)
verdaechtig <- heatmap_data |>
  filter(gamma > 0.55) |>
  select(partei, ebene, wahl_label, thema_label, gamma) |>
  arrange(desc(gamma))

if (nrow(verdaechtig) > 0) {
  message("\n=== Hohe Gamma-Werte (> 0.55) — mögliche Modellartefakte ===")
  print(verdaechtig)
  message("Hinweis: Werte > 0.55 bei thematisch unerwarteten Parteien")
  message("(z.B. AfD auf 'Zivilgesellschaft & Klima') sollten in der")
  message("Hausarbeit als potenzielle Modellartefakte diskutiert werden.")
}

# Ergebnisse speichern
speichere(gamma_df,              "gamma_df")
speichere(gamma_mittel,          "gamma_mittel")
speichere(delta_theta,           "delta_theta")
speichere(delta_partei,          "delta_partei")
speichere(themen_labels_manuell, "themen_labels")

message("04_lda_analyse.R abgeschlossen.")
message("WICHTIG: Themen-Labels nach Beta-Inspektion anpassen!")
