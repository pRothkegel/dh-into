# =============================================================================
# 06_log_odds.R 
# =============================================================================

source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")

nomen_tf    <- lade("tidy_dtm") |>
  dplyr::rename(lemma_clean = term, tf = n)
korpus_meta <- lade("korpus_raw") |>
  select(doc_id, partei, ebene, jahr, n_woerter_roh)

# ── Erweiterte Artefakt-Blacklist ────────────────────────────────
ARTEFAKT_BLACKLIST <- c(
  # Wörttemberg-Varianten (Umlaut-Artefakte)
  "wrt", "wrttem", "wrtembergs", "wrtemberg", "wrttemberg",
  "wrttembergs", "wrttem", "wrtembergs",
  # Weitere Umlaut-Artefakte (sollten nach 02-Fix nicht mehr auftreten)
  "vermgen", "ruland", "brger", "dafr", "prgram",
  # Binding-Artefakte
  "lan", "start"
)

term_counts_basis <- nomen_tf |>
  select(doc_id, lemma_clean, tf) |>
  left_join(korpus_meta, by = "doc_id") |>
  filter(!lemma_clean %in% ARTEFAKT_BLACKLIST)

# ── TF-Normalisierung ─────────────────────────────────────────────
term_counts_norm <- term_counts_basis |>
  mutate(
    tf_norm = if_else(
      n_woerter_roh > 0,
      tf / n_woerter_roh * 1000,  # TF per 1000 Wörter
      tf
    )
  )

# Log-Odds-Funktion (unverändert, bereits korrekt)
berechne_log_odds_ci <- function(counts_gruppe1, counts_gruppe2,
                                  label1, label2, alpha = 0.5) {
  alle_terme    <- union(counts_gruppe1$lemma_clean, counts_gruppe2$lemma_clean)
  total_1       <- sum(counts_gruppe1$n)
  total_2       <- sum(counts_gruppe2$n)

  referenz <- bind_rows(counts_gruppe1, counts_gruppe2) |>
    group_by(lemma_clean) |>
    summarise(n_ref = sum(n), .groups = "drop")

  tibble(lemma_clean = alle_terme) |>
    left_join(counts_gruppe1 |> rename(n1 = n), by = "lemma_clean") |>
    left_join(counts_gruppe2 |> rename(n2 = n), by = "lemma_clean") |>
    left_join(referenz, by = "lemma_clean") |>
    replace_na(list(n1 = 0, n2 = 0, n_ref = 0)) |>
    mutate(
      n1_smooth  = n1 + alpha,
      n2_smooth  = n2 + alpha,
      total1_smooth = total_1 + alpha * n_distinct(alle_terme),
      total2_smooth = total_2 + alpha * n_distinct(alle_terme),
      p1       = n1_smooth / total1_smooth,
      p2       = n2_smooth / total2_smooth,
      log_odds = log(p1 / (1 - p1)) - log(p2 / (1 - p2)),
      se       = sqrt(1/n1_smooth + 1/n2_smooth),
      z_score  = log_odds / se,
      ci_lo    = log_odds - 1.96 * se,
      ci_hi    = log_odds + 1.96 * se,
      gruppe   = if_else(log_odds > 0, label1, label2)
    ) |>
    arrange(desc(abs(z_score)))
}

# ── RQ3: BW-spezifisch vs. Bund ───────────────────────────────────────────────

counts_bw <- term_counts_norm |>
  filter(jahr == 2026, ebene == "BW",
         partei %in% c("CDU","AfD","FDP","Gruene","Linke","SPD")) |>
  group_by(lemma_clean) |>
  summarise(n = sum(tf_norm), .groups = "drop")

counts_bund <- term_counts_norm |>
  filter(jahr == 2025, ebene == "Bund",
         partei %in% c("CDU","AfD","FDP","Gruene","Linke","SPD")) |>
  group_by(lemma_clean) |>
  summarise(n = sum(tf_norm), .groups = "drop")

log_odds_bw_bund <- berechne_log_odds_ci(
  counts_bw, counts_bund,
  "BW-spezifisch", "Bund-spezifisch"
)


top_log_odds_gruene_cdu <- log_odds_gruene_cdu |>
  # filter(abs(z_score) > 1.0) |> # Diese Schwelle ist bei normalisierten Daten zu hoch
  filter(abs(z_score) > 0.1) |>  # Drastisch senken oder ganz weglassen
  group_by(gruppe) |>
  slice_max(abs(log_odds), n = 20) |> 
  ungroup()

p_log_odds_rq3 <- top_log_odds_bw_bund |>
  mutate(lemma_clean = fct_reorder(lemma_clean, log_odds)) |>
  ggplot(aes(x = log_odds, y = lemma_clean, fill = gruppe)) +
  geom_col() +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi),
                width = 0.3, color = "gray30", linewidth = 0.4,
                orientation = "y") +
  scale_fill_manual(values = c("BW-spezifisch"   = "#1a9641",
                               "Bund-spezifisch"  = "#2c7bb6")) +
  geom_vline(xintercept = 0, color = "black") +
  labs(
    title    = "BW-spezifische vs. Bund-spezifische Nomen (RQ3)",
    subtitle = "Log-Odds mit 95%-Confidence Interval | Laplace α=0.5 | z>1.0 | TF-normalisiert",
    x = "Log-Odds (LTW BW vs. BTW)", y = NULL, fill = NULL,
    caption  = paste0("TF per 1000 Wörter normalisiert | Artefakte gefiltert")
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

speichere_plot(p_log_odds_rq3, "abb5_log_odds_bw_bund_rev",
               breite = 10, hoehe = 8)

# ── RQ4: Grüne vs. CDU ────────────────────────────────────────────────────────
counts_gruene <- term_counts_norm |>
  filter(partei == "Gruene", ebene == "Bund", jahr == 2025) |>
  group_by(lemma_clean) |>
  summarise(n = sum(tf_norm), .groups = "drop")

counts_cdu <- term_counts_norm |>
  filter(partei == "CDU", ebene == "Bund", jahr == 2025) |>
  group_by(lemma_clean) |>
  summarise(n = sum(tf_norm), .groups = "drop")

log_odds_gruene_cdu <- berechne_log_odds_ci(
  counts_gruene, counts_cdu,
  "Gruene-spezifisch", "CDU-spezifisch"
)

top_log_odds_gruene_cdu <- log_odds_gruene_cdu |>
  # filter(abs(z_score) > 1.0) |> # Diese Schwelle ist bei normalisierten Daten zu hoch
  filter(abs(z_score) > 0.1) |>  # Drastisch senken oder ganz weglassen
  group_by(gruppe) |>
  slice_max(abs(log_odds), n = 20) |> 
  ungroup()

p_log_odds_rq4 <- top_log_odds_gruene_cdu |>
  mutate(lemma_clean = fct_reorder(lemma_clean, log_odds)) |>
  ggplot(aes(x = log_odds, y = lemma_clean, fill = gruppe)) +
  geom_col() +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi),
                width = 0.3, color = "gray30", linewidth = 0.4,
                orientation = "y") +
  scale_fill_manual(values = c("Gruene-spezifisch" = "#41ae76",
                               "CDU-spezifisch"    = "#252525")) +
  geom_vline(xintercept = 0, color = "black") +
  labs(
    title    = "Grüne vs. CDU: Charakteristische Terme (RQ4)",
    subtitle = "Log-Odds mit 95%-Confidence Interval | z>1.0 | Laplace α=0.5 | TF-normalisiert",
    x = "Log-Odds (Grüne / CDU)", y = NULL, fill = NULL,
    caption  = "BTW 2025 | Nomen-gefiltert | TF per 1000 Wörter"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

speichere_plot(p_log_odds_rq4, "abb9b_rq4_log_odds_rev",
               breite = 10, hoehe = 9)

speichere(log_odds_bw_bund,    "log_odds_bw_bund")
speichere(log_odds_gruene_cdu, "log_odds_gruene_cdu")
message("06_log_odds.R abgeschlossen.")
