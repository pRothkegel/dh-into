# =============================================================================
# 05_cosine_konsistenz.R — ÜBERARBEITET (Peer-Review-Integration)
# =============================================================================

source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")
library(lsa)
library(scales)

nomen_tf    <- lade("tidy_dtm") |>
  dplyr::rename(lemma_clean = term, tf = n)
korpus_meta <- lade("korpus_raw") |>
  select(doc_id, partei, ebene, jahr)

# Breites TF-Format
tf_wide <- nomen_tf |>
  # 1. Schritt: Alte Metadaten-Spalten entfernen, damit keine .x/.y Dubletten entstehen
  select(-any_of(c("jahr", "ebene", "partei"))) |> 
  
  # 2. Schritt: Saubere Metadaten dazuspielen
  left_join(
    korpus_meta |> select(doc_id, jahr, ebene, partei), 
    by = "doc_id"
  ) |>
  
  # 3. Schritt: Filtern (jetzt sind 'jahr', 'ebene' und 'partei' eindeutig vorhanden)
  filter(
    ((jahr == 2025 & ebene == "Bund") | (jahr == 2026 & ebene == "BW")),
    partei %in% c("CDU", "AfD", "FDP", "Gruene", "Linke", "SPD")
  ) |>
  
  # 4. Schritt: Transformation ins breite Format
  select(doc_id, lemma_clean, tf) |>
  pivot_wider(
    names_from = lemma_clean, 
    values_from = tf, 
    values_fill = 0
  )





parteien_vergleich <- c("CDU", "AfD", "FDP", "Gruene", "Linke", "SPD")

# Hilfsfunktion: Cosine zwischen zwei Dokumentvektoren
cosine_pair <- function(v1, v2) {
  if (all(v1 == 0) | all(v2 == 0)) return(NA_real_)
  cosine(v1, v2)[1, 1]
}

cosine_ergebnisse <- purrr::map(\(p) {
  meta_bund <- korpus_meta |>
    filter(partei == p, ebene == "Bund", jahr == 2025)
  meta_bw   <- korpus_meta |>
    filter(partei == p, ebene == "BW", jahr == 2026)

  if (nrow(meta_bund) == 0 | nrow(meta_bw) == 0) {
    warning("Fehlende Dokumente für Partei: ", p); return(NULL)
  }

  vec_bund <- tf_wide |> filter(doc_id == meta_bund$doc_id) |>
    select(-doc_id) |> as.numeric()
  vec_bw   <- tf_wide |> filter(doc_id == meta_bw$doc_id) |>
    select(-doc_id) |> as.numeric()

  cos_sim <- cosine_pair(vec_bund, vec_bw)
  tibble(partei = p, cosine = cos_sim)
}, .x = parteien_vergleich) |>
  purrr::list_rbind()

# ── Nullmodell ────────────────────────────────────────────────────────────────
set.seed(SEED)
n_sim <- 500

bund_docs <- tf_wide |>
  semi_join(korpus_meta |> filter(ebene == "Bund", jahr == 2025), by = "doc_id") |>
  pull(doc_id)
bw_docs   <- tf_wide |>
  semi_join(korpus_meta |> filter(ebene == "BW",   jahr == 2026), by = "doc_id") |>
  pull(doc_id)

nullmodell_raw <- purrr::map_dbl(1:n_sim, \(i) {
  d1 <- sample(bund_docs, 1)
  d2 <- sample(bw_docs,   1)
  p1 <- korpus_meta |> filter(doc_id == d1) |> pull(partei)
  p2 <- korpus_meta |> filter(doc_id == d2) |> pull(partei)
  if (p1 == p2) return(NA_real_)
  v1 <- tf_wide |> filter(doc_id == d1) |> select(-doc_id) |> as.numeric()
  v2 <- tf_wide |> filter(doc_id == d2) |> select(-doc_id) |> as.numeric()
  tryCatch(cosine_pair(v1, v2), error = \(e) NA_real_)
})

#vorher: keine Warnung bei zu wenigen validen Simulationen
#nachher: Warnung wenn < 100 valide Paare → Quantile instabil
nullmodell_cosine <- na.omit(nullmodell_raw)
n_valide <- length(nullmodell_cosine)
message("Nullmodell: ", n_valide, " von ", n_sim, " Paare valide ",
        "(", round(n_valide / n_sim * 100), "%)")

if (n_valide < 100) {
  warning(
    "Nur ", n_valide, " valide Nullmodell-Paare. ",
    "Quantil-Schwellenwerte instabil. ",
    "Empfehlung: n_sim auf 1000 erhöhen oder same-Partei-Filter lockern."
  )
}

q75 <- quantile(nullmodell_cosine, 0.75)
q90 <- quantile(nullmodell_cosine, 0.90)
q95 <- quantile(nullmodell_cosine, 0.95)

message("=== Empirische Cosine-Schwellenwerte (Nullmodell, n=", n_valide, ") ===")
message("75. Perzentil: ", round(q75, 3))
message("90. Perzentil: ", round(q90, 3))
message("95. Perzentil: ", round(q95, 3))

# ── [ERGÄNZUNG] Bootstrap-CI für Cosine-Schätzwerte ─────────────────────────
#vorher: Cosine-Punkt-Schätzung ohne Konfidenzintervall
#nachher: Bootstrap-CI (B=1000) zeigt Schätzunsicherheit
#         (wichtig: bei einem Dokument pro Partei ist Bootstrap auf Wortebene)
set.seed(SEED)
B <- 1000

cosine_mit_ci <- purrr::map(\(p) {
  meta_bund <- korpus_meta |> filter(partei == p, ebene == "Bund", jahr == 2025)
  meta_bw   <- korpus_meta |> filter(partei == p, ebene == "BW",   jahr == 2026)

  if (nrow(meta_bund) == 0 | nrow(meta_bw) == 0) return(NULL)

  # Terme als Zeichenvektor (Sampling-Einheit für Bootstrap)
  terme_bund <- nomen_tf |>
    filter(doc_id == meta_bund$doc_id) |>
    select(lemma_clean, tf) |>
    uncount(tf) |>
    pull(lemma_clean)

  terme_bw <- nomen_tf |>
    filter(doc_id == meta_bw$doc_id) |>
    select(lemma_clean, tf) |>
    uncount(tf) |>
    pull(lemma_clean)

  # Bootstrap: zufälliges Re-Sampling der Terme
  boot_cos <- replicate(B, {
    s_bund <- table(sample(terme_bund, replace = TRUE))
    s_bw   <- table(sample(terme_bw,   replace = TRUE))
    alle_t <- union(names(s_bund), names(s_bw))
    v1 <- as.numeric(s_bund[alle_t]); v1[is.na(v1)] <- 0
    v2 <- as.numeric(s_bw  [alle_t]); v2[is.na(v2)] <- 0
    tryCatch(cosine_pair(v1, v2), error = \(e) NA_real_)
  })

  boot_cos <- na.omit(boot_cos)
  tibble(
    partei  = p,
    cosine  = cosine_ergebnisse |> filter(partei == p) |> pull(cosine),
    ci_lo   = quantile(boot_cos, 0.025),
    ci_hi   = quantile(boot_cos, 0.975),
    boot_sd = sd(boot_cos)
  )
}, .x = parteien_vergleich) |>
  purrr::list_rbind()

# Klassifikation
cosine_ergebnisse <- cosine_ergebnisse |>
  left_join(cosine_mit_ci |> select(partei, ci_lo, ci_hi), by = "partei") |>
  mutate(
    kategorie = case_when(
      cosine < q75 ~ "Divergent",
      cosine < q90 ~ "Mäßig konsistent",
      cosine < q95 ~ "Konsistent",
      TRUE          ~ "Sehr konsistent"
    ),
    kategorie = factor(kategorie,
                       levels = c("Divergent", "Mäßig konsistent",
                                  "Konsistent", "Sehr konsistent"))
  ) |>
  arrange(desc(cosine))

farb_palette <- c(
  "Divergent"          = "#d7191c",
  "Mäßig konsistent"   = "#fdae61",
  "Konsistent"         = "#a6d96a",
  "Sehr konsistent"    = "#1a9641"
)

#vorher: kein Bootstrap-CI im Plot
#nachher: Fehlerbalken zeigen Bootstrap-95%-CI
p_cosine <- cosine_ergebnisse |>
  mutate(partei = fct_reorder(partei, cosine)) |>
  ggplot(aes(x = cosine, y = partei, fill = kategorie)) +
  geom_col() +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi),
                width = 0.3, color = "gray30", linewidth = 0.5) +
  geom_vline(xintercept = c(q75, q90, q95), linetype = "dashed",
             color = "gray40", linewidth = 0.6) +
  # Expliziter Aufruf von ggplot2::annotate
  ggplot2::annotate("text",
                    x     = q75 + 0.01,
                    y     = 0.5,
                    label = "Q75",
                    hjust = 0, color = "gray30", size = 3) +
  ggplot2::annotate("text",
                    x     = q90 + 0.01,
                    y     = 0.5,
                    label = "Q90",
                    hjust = 0, color = "gray30", size = 3) +
  ggplot2::annotate("text",
                    x     = q95 + 0.01,
                    y     = 0.5,
                    label = "Q95",
                    hjust = 0, color = "gray30", size = 3) +
  scale_fill_manual(values = farb_palette) +
  scale_x_continuous(labels = percent, limits = c(0, 1)) +
  labs(
    title    = "Parteikonsistenz BTW 2025 vs. LTW BW 2026 (RQ2)",
    subtitle = paste0("Cosine-Ähnlichkeit + Bootstrap-95%-CI (B=", B, ") | ",
                      "Schwellenwerte: Q75=", round(q75, 2),
                      ", Q90=", round(q90, 2),
                      ", Q95=", round(q95, 2),
                      " (Nullmodell n=", n_valide, ")"),
    x = "Cosine-Ähnlichkeit", y = NULL, fill = NULL,
    caption = "CDU only | TF-Vektoren | Fehlerbalken: Bootstrap-95%-KI"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

speichere_plot(p_cosine, "abb4_cosine_konsistenz_rev", breite = 9, hoehe = 5)

speichere(cosine_ergebnisse, "cosine_ergebnisse")
speichere(nullmodell_cosine, "nullmodell_cosine")
speichere(c(q75=q75, q90=q90, q95=q95), "cosine_schwellenwerte")

message("05_cosine_konsistenz.R abgeschlossen.")
