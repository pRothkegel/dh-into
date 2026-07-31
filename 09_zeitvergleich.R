# =============================================================================
# 09_zeitvergleich.R — ÜBERARBEITET (Peer-Review-Integration)
# =============================================================================
source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")
library(tidytext)
library(topicmodels)
library(lsa)
library(boot)

nomen_filter <- lade("tidy_dtm") |>
  dplyr::rename(lemma_clean = term, tf = n) |>
  dplyr::select(doc_id, lemma_clean, tf)
korpus_meta  <- lade("korpus_raw") |>
  select(doc_id, partei, ebene, jahr)
K_OPTIMAL    <- readRDS(file.path(PFADE$modelle, "K_optimal.rds"))

# ── DTM für Zeitkorpus (alle 4 Wahlkontexte) ─────────────────────────────────
PARTEIEN_ZEITVGL <- c("CDU", "AfD", "FDP", "Gruene", "Linke", "SPD")

dtm_zeitvgl <- nomen_filter |>
  left_join(korpus_meta, by = "doc_id") |>
  filter(partei %in% PARTEIEN_ZEITVGL) |>
  count(doc_id, lemma_clean, name = "n") |>
  cast_dtm(document = doc_id, term = lemma_clean, value = n) |>
  removeSparseTerms(sparse = 0.95)

set.seed(SEED)
lda_zeitvgl <- LDA(dtm_zeitvgl, k = K_OPTIMAL,
                   method = "Gibbs",
                   control = list(seed = SEED, burnin = 1000,
                                  iter = 3000, thin = 300))

gamma_zeitvgl <- tidy(lda_zeitvgl, matrix = "gamma") |>
  rename(doc_id = document) |>
  left_join(korpus_meta, by = "doc_id") |>
  left_join(readRDS(file.path(PFADE$verarbeit, "themen_labels.rds")),
            by = "topic")

# Gamma-DF für Clustering in 08_ speichern
speichere(gamma_zeitvgl, "gamma_df_zeitvgl")

# ── Delta-Theta je Wahlzyklus ─────────────────────────────────────────────────
delta_theta_zeitvgl <- gamma_zeitvgl |>
  filter(partei %in% PARTEIEN_ZEITVGL) |>
  mutate(
    wahlzyklus = case_when(
      jahr == 2021 ~ "2021 (BTW 2021 / LTW 2021)",
      jahr %in% c(2025, 2026) ~ "2025/26 (BTW 2025 / LTW 2026)",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(wahlzyklus)) |>
  group_by(thema_label, ebene, wahlzyklus) |>
  summarise(gamma_mittel = mean(gamma), .groups = "drop") |>
  pivot_wider(names_from = ebene, values_from = gamma_mittel) |>
  rename(gamma_bund = Bund, gamma_bw = BW) |>
  mutate(delta_theta = gamma_bw - gamma_bund)

# Plot: Zeitvergleich
delta_vergleich <- delta_theta_zeitvgl |>
  group_by(thema_label, wahlzyklus) |>
  summarise(delta_theta = mean(delta_theta, na.rm = TRUE), .groups = "drop")

p_zeitvgl <- delta_vergleich |>
  filter(!is.na(delta_theta)) |>
  ggplot(aes(x = delta_theta,
             y = fct_reorder(thema_label, delta_theta),
             color = wahlzyklus, shape = wahlzyklus)) +
  geom_point(size = 4, alpha = 0.85) +
  geom_vline(xintercept = 0, color = "black") +
  scale_color_manual(values = c(
    "2021 (BTW 2021 / LTW 2021)"    = "#bdbdbd",
    "2025/26 (BTW 2025 / LTW 2026)" = "#2c7bb6"
  )) +
  labs(
    title    = "Thematische Bund-Land-Verschiebungen: 2021 vs. 2025/26 (RQ-NEU)",
    subtitle = "Delta-Theta = Ø Prävalenz LTW minus BTW | 6 Parteien",
    x = "Delta-Theta", y = NULL,
    color = "Wahlzyklus", shape = "Wahlzyklus",
    caption  = paste0("CDU only | LDA K=", K_OPTIMAL,
                      " | Aggregiert über 6 Parteien")
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

speichere_plot(p_zeitvgl, "abb_neu_zeitvergleich", breite = 10, hoehe = 6)

# ── Stabilitätsanalyse ─────────────────────────────

stabilitaet <- delta_vergleich |>
  pivot_wider(names_from = wahlzyklus, values_from = delta_theta) |>
  rename(
    thema       = thema_label,
    delta_2021  = `2021 (BTW 2021 / LTW 2021)`,
    delta_2025  = `2025/26 (BTW 2025 / LTW 2026)`
  ) |>
  filter(!is.na(delta_2021), !is.na(delta_2025))

n_punkte <- nrow(stabilitaet)
message("\n=== KRITISCHE METHODENREFLEXION: Stabilitätsanalyse ===")
message("N = ", n_punkte, " Datenpunkte (Themen)")
message("Pearson-r mit N=", n_punkte, " hat df=", n_punkte - 2)
message("Kritischer r-Wert (α=0.05, zweiseitig): ",
        round(qt(0.975, df = n_punkte - 2) /
              sqrt(n_punkte - 2 + qt(0.975, df = n_punkte - 2)^2), 3))

if (n_punkte < 10) {
  message(
    "\n⚠ WARNUNG: N=", n_punkte, " ist zu gering für belastbare Korrelationsschätzung.\n",
    "  Bei N=4 reicht JEDE monotone Anordnung für r≈0.99.\n",
    "  Der Befund kann maximal aussagen: 'Die Richtung der Verschiebungen\n",
    "  ist in beiden Wahlzyklen konsistent' — aber NICHT 'strukturell stabil'.\n",
    "  In der Hausarbeit als explorativen Befund kennzeichnen."
  )
}

korrelation <- cor(stabilitaet$delta_2021, stabilitaet$delta_2025,
                   method = "pearson")

# P-Wert (cor.test)
cor_test <- cor.test(stabilitaet$delta_2021, stabilitaet$delta_2025,
                     method = "pearson")

# Bootstrap-CI für r
set.seed(SEED)
B <- 5000

boot_r_fn <- function(data, indices) {
  d <- data[indices, ]
  cor(d$delta_2021, d$delta_2025)
}

if (n_punkte >= 4) {
  boot_r <- boot(stabilitaet, statistic = boot_r_fn, R = B)
  boot_ci <- tryCatch(
    boot.ci(boot_r, type = "perc", conf = 0.95),
    error = \(e) NULL
  )

  message("\n=== Stabilitätsanalyse: Pearson-r Ergebnis ===")
  message("r = ", round(korrelation, 3))
  message("p = ", round(cor_test$p.value, 3),
          if (cor_test$p.value < 0.05) " (< 0.05)" else " (≥ 0.05, n.s.)")

  if (!is.null(boot_ci)) {
    ci_lo <- boot_ci$percent[4]
    ci_hi <- boot_ci$percent[5]
    message("Bootstrap-95%-CI: [", round(ci_lo, 3), ", ", round(ci_hi, 3), "]")
    message("(B=", B, " Replikationen)")
    if (ci_lo < 0 | (ci_hi - ci_lo) > 1.5) {
      message("Breites CI deutet auf instabile Schätzung bei kleinem N hin.")
    }
  }
} else {
  message("Zu wenige Punkte für Bootstrap (N < 4)")
  boot_ci <- NULL
}

# Streudiagramm mit korrektem Hinweis auf N-Limitation
subtitle_text <- paste0(
  "r = ", round(korrelation, 2),
  " | p = ", round(cor_test$p.value, 3),
  if (!is.null(boot_ci)) paste0(
    " | 95%-CI: [", round(boot_ci$percent[4], 2), ", ",
    round(boot_ci$percent[5], 2), "]"
  ) else "",
  " | N=", n_punkte, " Themen",
  if (n_punkte < 10) " Limitierte Stichprobe" else ""
)
# 1. Caption-Text definieren (Sicherheitsnetz für N < 10)
caption_text <- paste0(
  "Daten: 6 Parteien aggregiert | CDU only",
  if (n_punkte < 10) paste0(
    "\n⚠ Vorsicht: N=", n_punkte,
    " — r bei kleinem N statistisch wenig aussagekräftig"
  ) else ""
)

# 2. Plot mit allen Korrekturen ausführen
p_stabilitaet <- stabilitaet |>
  ggplot(aes(x = delta_2021, y = delta_2025, label = thema)) +
  geom_point(size = 3, color = "#2c7bb6") +
  ggrepel::geom_text_repel(size = 3, color = "gray30") +
  geom_smooth(method = "lm", se = TRUE, color = "#d7191c", linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_hline(yintercept = 0, linetype = "dotted") +
  ggplot2::annotate(
    geom  = "text",
    x     = min(stabilitaet$delta_2021, na.rm = TRUE), 
    y     = max(stabilitaet$delta_2025, na.rm = TRUE), 
    label = paste0("r = ", round(korrelation, 2)),
    hjust = 0, vjust = 1, size = 5, color = "#d7191c"
  ) +
  labs(
    title    = "Strukturstabilität der Bund-Land-Verschiebungen",
    subtitle = subtitle_text,
    x = "Delta-Theta (2021)",
    y = "Delta-Theta (2025/26)",
    caption  = caption_text
  ) +
  theme_minimal(base_size = 12)

# 3. Plot anzeigen und speichern
print(p_stabilitaet)
speichere_plot(p_stabilitaet, "abb_neu_stabilitaet_final", breite = 8, hoehe = 6)

speichere_plot(p_stabilitaet, "abb_neu_stabilitaet", breite = 8, hoehe = 7)

speichere(delta_theta_zeitvgl, "delta_theta_zeitvgl")
speichere(list(r = korrelation,
               p = cor_test$p.value,
               n = n_punkte,
               boot_ci = if (!is.null(boot_ci))
                 c(lo = boot_ci$percent[4], hi = boot_ci$percent[5]) else NULL),
          "stabilitaet_ergebnisse")

message("09_zeitvergleich.R abgeschlossen.")
message("r = ", round(korrelation, 3), " | N = ", n_punkte,
        if (n_punkte < 10) " Limitierte Stichprobe" else "")
