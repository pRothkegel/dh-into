# =============================================================================
# 03_lda_modellselektion.R
# =============================================================================

source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")

library(topicmodels)
library(ldatuning)
library(tidytext)

dtm_alle <- tidy_dtm |> 
  select(-jahr, -ebene) |>  # Entfernt die existierenden (vielleicht leeren/alten) Spalten
  left_join(
    korpus_raw |> select(doc_id, jahr, ebene), 
    by = "doc_id"
  ) |> 
  filter((jahr == 2025 & ebene == "Bund") | (jahr == 2026 & ebene == "BW")) |> 
  cast_dtm(document = doc_id, term = term, value = n)

dtm_gefiltert <- removeSparseTerms(dtm_alle, sparse = 0.80)

message("DTM-Dimensionen: ", nrow(dtm_gefiltert), " Dokumente × ",
        ncol(dtm_gefiltert), " Terme")

# ── Holdout-Split ─────────────────────────────────────────────────────────────

set.seed(SEED)
n_docs <- nrow(dtm_gefiltert)

if (n_docs < 20) {
  message(
    "Hinweis: N = ", n_docs, " < 20 — verwende Leave-One-Out-CV (LOO) ",
    "statt festem 80/20-Split für Perplexität-Schätzung."
  )
  USE_LOO <- TRUE
} else {
  USE_LOO <- FALSE
  train_idx <- sample(1:n_docs, size = floor(0.8 * n_docs))
  dtm_train <- dtm_gefiltert[train_idx, ]
  dtm_test  <- dtm_gefiltert[-train_idx, ]
}

# ── Kohärenzmaße: breiteres K-Spektrum ──────────────────────────
message("Berechne Kohärenzmaße für K=", min(K_WERTE), "..", max(K_WERTE),
        " — dauert ca. 15-20 Minuten...")

kohaerenz_ergebnisse <- FindTopicsNumber(
  dtm_gefiltert,          # ganzer Datensatz für Kohärenz
  topics  = K_WERTE,
  metrics = c("CaoJuan2009", "Arun2010", "Deveaud2014"),
  method  = "Gibbs",
  control = list(seed = SEED, burnin = 500, iter = 1000, thin = 100),
  mc.cores = 2L,
  verbose  = TRUE
)

FindTopicsNumber_plot(kohaerenz_ergebnisse)
ggsave(file.path(PFADE$abbildung, "abb0a_lda_modellselektion.png"),
       width = 10, height = 6, dpi = 150)

# ── [KRITISCH-2] Kombinierter Score + transparente Begründung ─────────────────
kohaerenz_normiert <- kohaerenz_ergebnisse |>
  mutate(
    deveaud_norm   = (Deveaud2014 - min(Deveaud2014)) /
                     (max(Deveaud2014) - min(Deveaud2014)),
    caojuan_inv    = 1 - (CaoJuan2009 - min(CaoJuan2009)) /
                         (max(CaoJuan2009) - min(CaoJuan2009)),
    # Optional: Arun2010 (minimize) einbeziehen
    arun_inv       = 1 - (Arun2010 - min(Arun2010)) /
                         (max(Arun2010) - min(Arun2010)),
    # Kombinierter Score (alle drei Maße gleichgewichtet)
    score_gesamt   = (deveaud_norm + caojuan_inv + arun_inv) / 3
  ) |>
  arrange(desc(score_gesamt))

K_KOHAERENZ <- kohaerenz_normiert$topics[1]
message("=== Optimales K basierend auf kombiniertem Kohärenz-Score: K = ",
        K_KOHAERENZ, " ===")

# ── [KRITISCH-1] Perplexität: mehr Stützpunkte ────────────────────────────────

k_kandidaten <- K_WERTE  # teste alle K, nicht nur 3

berechne_perplexitaet <- function(k, dtm_voll, loo = TRUE) {
  if (loo) {
    # LOO-CV: jedes Dokument einmal als Holdout
    perp_werte <- sapply(1:nrow(dtm_voll), function(i) {
      dtm_train_i <- dtm_voll[-i, ]
      dtm_test_i  <- dtm_voll[i,  , drop = FALSE]
      # Leere Zeilen/Spalten entfernen
      dtm_train_i <- dtm_train_i[slam::row_sums(dtm_train_i) > 0, ]
      dtm_test_i  <- dtm_test_i[ , colnames(dtm_train_i), drop = FALSE]
      tryCatch({
        lda_i <- LDA(dtm_train_i, k = k, method = "Gibbs",
                     control = list(seed = SEED, burnin = 200, iter = 500))
        perplexity(lda_i, newdata = dtm_test_i)
      }, error = function(e) NA_real_)
    })
    mean(perp_werte, na.rm = TRUE)
  } else {
    lda_mod <- LDA(dtm_train, k = k, method = "Gibbs",
                   control = list(seed = SEED, burnin = 500, iter = 2000))
    perplexity(lda_mod, newdata = dtm_test)
  }
}

message("Berechne Perplexität für K=", paste(k_kandidaten, collapse = ","), "...")
message("Methode: ", if (USE_LOO) "LOO-CV" else "Holdout-Split")

perplexitaet_ergebnisse <- tibble(K = k_kandidaten) |>
  mutate(
    perplexitaet = purrr::map_dbl(K, \(k) {
      message("  K = ", k, " ...")
      berechne_perplexitaet(k, dtm_voll = dtm_gefiltert, loo = USE_LOO)
    })
  )

message("\n=== Perplexität je K (",
        if (USE_LOO) "LOO-CV" else "Holdout", ") ===")
print(perplexitaet_ergebnisse)

K_PERPLEXITAET <- perplexitaet_ergebnisse |>
  slice_min(perplexitaet, n = 1) |>
  pull(K)
message("K mit niedrigster Perplexität: ", K_PERPLEXITAET)

# Perplexitäts-Plot
p_perp <- ggplot(perplexitaet_ergebnisse, aes(x = K, y = perplexitaet)) +
  geom_line(color = "#2c7bb6", linewidth = 1.2) +
  geom_point(color = "#2c7bb6", size = 3) +
  scale_x_continuous(breaks = k_kandidaten) +
  labs(
    title    = paste0("LDA-Modellselektion: Perplexität (",
                      if (USE_LOO) "LOO-CV" else "Holdout", ")"),
    subtitle = "Niedrigere Perplexität = bessere Generalisierung",
    x = "Anzahl Themen (K)", y = "Perplexität"
  ) +
  theme_minimal(base_size = 13)

ggsave(file.path(PFADE$abbildung, "abb0b_perplexitaet.png"),
       p_perp, width = 8, height = 5, dpi = 150)

# ── [MODERAT-4] Finale Modellwahl: transparent dokumentieren ──────────────────

message("\n=== FINALE MODELLWAHL ===")
message("K nach Kohärenz-Score:    K = ", K_KOHAERENZ)
message("K nach min. Perplexität:  K = ", K_PERPLEXITAET)

if (K_KOHAERENZ == K_PERPLEXITAET) {
  K_OPTIMAL <- K_KOHAERENZ
  message("Beide Kriterien stimmen überein → K_OPTIMAL = ", K_OPTIMAL)
} else {
  # Kompromiss: Kohärenz bevorzugen (interpretierbarkeit > fit auf Holdout)
  # Bei sehr kleinem N ist Perplexität weniger stabil
  K_OPTIMAL <- K_KOHAERENZ
  message("Diskrepanz: Kohärenz = ", K_KOHAERENZ,
          " vs. Perplexität = ", K_PERPLEXITAET)
  message("→ Kohärenz-Score bevorzugt (Interpretierbarkeit über statistischen Fit)")
  message("→ Sensitivitätsanalyse für K=", K_PERPLEXITAET,
          " wird ergänzend durchgeführt")

  # Sensitivitätsmodell für alternatives K
  message("Trainiere Sensitivitätsmodell K=", K_PERPLEXITAET, "...")
  set.seed(SEED)
  lda_sens <- LDA(dtm_gefiltert, k = K_PERPLEXITAET,
                  method = "Gibbs",
                  control = list(seed = SEED, burnin = 1000, iter = 3000))
  saveRDS(lda_sens,
          file.path(PFADE$modelle, paste0("lda_sens_k", K_PERPLEXITAET, ".rds")))
}

# Finales Modell trainieren
message("Trainiere finales LDA-Modell mit K = ", K_OPTIMAL, " ...")
set.seed(SEED)
lda_final <- LDA(dtm_gefiltert, k = K_OPTIMAL,
                 method  = "Gibbs",
                 control = list(seed = SEED, burnin = 1000, iter = 3000, thin = 300))

saveRDS(lda_final,             file.path(PFADE$modelle, "lda_final.rds"))
saveRDS(dtm_gefiltert,         file.path(PFADE$modelle, "dtm_gefiltert.rds"))
saveRDS(kohaerenz_ergebnisse,  file.path(PFADE$modelle, "kohaerenz_ergebnisse.rds"))
saveRDS(K_OPTIMAL,             file.path(PFADE$modelle, "K_optimal.rds"))

message("03_lda_modellselektion.R abgeschlossen. K_OPTIMAL = ", K_OPTIMAL)
