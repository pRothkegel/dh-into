# =============================================================================
# 08_clustering.R
#   [ERGÄNZUNG] BSW-Artefakt: BSW hat ~40 Seiten — viel kürzer
#     als andere. Gamma-Vektoren kurzer Dokumente können stärker rauschen.
#     → BSW-Robustheitsprüfung: Clustering mit und ohne BSW vergleichen
# =============================================================================

source("C:/Users/Pauline/Documents/wahlprogramme_r/R/00_setup.R")
library(cluster)    # für Silhouette

gamma_df    <- lade("gamma_df")
K_OPTIMAL   <- readRDS(file.path(PFADE$modelle, "K_optimal.rds"))
korpus_meta <- lade("korpus_raw") |>
  select(doc_id, partei, ebene, jahr, n_woerter_roh)

# Parteifarben
partei_farben <- c(
  "CDU" = "#333333", "SPD" = "#e3000f", "Gruene" = "#46962b",
  "AfD" = "#009ee0", "FDP" = "#ffed00", "Linke" = "#be3075",
  "BSW" = "#ff6600"
)

# ── Dendrogramm-Funktion ──────────────────────────────────────────────────────
erstelle_dendrogramm <- function(gamma_data, titel, dateiname,
                                  zeige_silhouette = TRUE) {

  gamma_wide <- gamma_data |>
    select(doc_id, topic, gamma) |>
    pivot_wider(names_from = topic, values_from = gamma, values_fill = 0) |>
    column_to_rownames("doc_id")

  if (nrow(gamma_wide) < 3) {
    warning("Zu wenige Dokumente: ", titel); return(invisible(NULL))
  }

  cosine_aehnlichkeit <- proxy::simil(as.matrix(gamma_wide), method = "cosine")
  distanz_matrix      <- as.dist(1 - cosine_aehnlichkeit)

  # Ward.D2
  hc <- hclust(distanz_matrix, method = "ward.D2")

  # ── [ERGÄNZUNG] Silhouette-Score ──────────────────────────────────────────
  #vorher: kein Silhouette-Score → keine Güteangabe für Cluster-Trennung
  #nachher: Silhouette für k=2..min(5, n-1) berechnen → optimale Cluster-Anzahl
  if (zeige_silhouette && nrow(gamma_wide) > 4) {
    sil_scores <- sapply(2:min(5, nrow(gamma_wide) - 1), function(k) {
      cluster_zuordnung <- cutree(hc, k = k)
      sil <- silhouette(cluster_zuordnung, distanz_matrix)
      mean(sil[, "sil_width"])
    })
    k_opt_sil <- which.max(sil_scores) + 1
    message("Silhouette-Scores für ", titel, ":")
    message(paste0("  k=", 2:length(sil_scores)+1, ": ", round(sil_scores, 3),
                   collapse = "\n"))
    message("Optimale Cluster-Anzahl (Silhouette): k=", k_opt_sil,
            " (Silhouette=", round(max(sil_scores), 3), ")")
  }

  # Labels
  doc_labels <- gamma_data |>
    distinct(doc_id, partei, ebene, jahr) |>
    mutate(
      label = paste0(partei, "_",
                     if_else(ebene == "Bund", "BTW", "LTW"), "_", jahr)
    )

  dend_data <- ggdendro::dendro_data(hc, type = "rectangle")

  dend_data$labels <- dend_data$labels |>
    left_join(doc_labels |> select(doc_id, label, partei),
              by = c("label" = "doc_id")) |>
    mutate(label_display = coalesce(label.y, label))

  p_dend <- ggplot(dend_data$segments) +
    geom_segment(aes(x = x, y = y, xend = xend, yend = yend),
                 color = "gray40") +
    geom_text(
      data = dend_data$labels,
      aes(x = x, y = y - 0.01, label = label_display, color = partei),
      angle = 90, hjust = 1, size = 3
    ) +
    scale_color_manual(values = partei_farben, na.value = "gray50") +
    scale_y_continuous(expand = expansion(mult = c(0.3, 0.05))) +
    labs(
      title    = titel,
      subtitle = paste0("Distanzmaß: 1 – Cosine(Gamma-Vektoren) | ",
                        "Linkage: Ward.D2 | K=", K_OPTIMAL),
      x = NULL, y = "Ward-Distanz", color = "Partei",
      caption  = paste0(
        "Ward.D2: minimiert Intra-Cluster-Varianz, robust ggü. Ausreißern",
        if (zeige_silhouette && nrow(gamma_wide) > 4)
          paste0(" | Silhouette opt. k=", k_opt_sil) else ""
      )
    ) +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
          panel.grid = element_blank(), legend.position = "bottom")

  speichere_plot(p_dend, tools::file_path_sans_ext(basename(dateiname)),
                 breite = 14, hoehe = 7)
  message("Dendrogramm gespeichert: ", dateiname)
  return(hc)
}

# ── Hauptkorpus 2025/26 ───────────────────────────────────────────────────────
gamma_2025 <- gamma_df |>
  filter(
    partei != "CSU",
    (jahr == 2025 & ebene == "Bund") | (jahr == 2026 & ebene == "BW"),
    partei %in% c("CDU","AfD","FDP","Gruene","Linke","SPD","BSW")
  )

hc_2025 <- erstelle_dendrogramm(
  gamma_data = gamma_2025,
  titel      = "Cluster-Dendrogramm: Themenprofile 2025/26 (CDU only)",
  dateiname  = "abb7_dendrogramm_rev_2025"
)

# ── [ERGÄNZUNG] BSW-Robustheitsprüfung ────────────────────────────────────────
#vorher: BSW immer enthalten, aber sehr kurzes Programm (~40 S.)
#nachher: Clustering auch ohne BSW berechnen — wenn Cluster-Struktur stabil,
#         ist BSW kein verzerrter Ausreißer
message("\n=== BSW-Robustheitsprüfung: Clustering ohne BSW ===")

gamma_ohne_bsw <- gamma_2025 |> filter(partei != "BSW")

hc_ohne_bsw <- erstelle_dendrogramm(
  gamma_data = gamma_ohne_bsw,
  titel      = "Cluster-Dendrogramm: 2025/26 ohne BSW (Robustheitsprüfung)",
  dateiname  = "abb7b_dendrogramm_ohne_bsw",
  zeige_silhouette = FALSE
)

# ── Zeitkorpus 2021 ───────────────────────────────────────────────────────────
gamma_zeitvgl_pfad <- file.path(PFADE$verarbeit, "gamma_df_zeitvgl.rds")

if (file.exists(gamma_zeitvgl_pfad)) {
  gamma_2021 <- readRDS(gamma_zeitvgl_pfad) |>
    filter(
      partei != "CSU",
      (jahr == 2021 & ebene == "Bund") | (jahr == 2021 & ebene == "BW"),
      partei %in% c("CDU","AfD","FDP","Gruene","Linke","SPD")
    )

  hc_2021 <- erstelle_dendrogramm(
    gamma_data = gamma_2021,
    titel      = "Cluster-Dendrogramm: Themenprofile 2021",
    dateiname  = "abb7c_dendrogramm_2021"
  )
} else {
  message("Zeitvergleichs-LDA noch nicht vorhanden → 09_zeitvergleich.R zuerst ausführen")
}

# ── Koalitionstheoretische Lesart ─────────────────────────────────────────────
if (!is.null(hc_2025)) {
  gamma_wide_2025 <- gamma_2025 |>
    select(doc_id, topic, gamma) |>
    pivot_wider(names_from = topic, values_from = gamma, values_fill = 0) |>
    column_to_rownames("doc_id")

  cos_sim_matrix <- proxy::simil(as.matrix(gamma_wide_2025), method = "cosine")

  doc_labels_vgl <- gamma_2025 |>
    distinct(doc_id, partei, ebene, jahr) |>
    mutate(kurz = paste0(partei, "_", if_else(ebene == "Bund", "B", "L")))

  cos_bund_pairs <- as.matrix(cos_sim_matrix) |>
    as.data.frame() |>
    rownames_to_column("doc1") |>
    pivot_longer(-doc1, names_to = "doc2", values_to = "cosine") |>
    filter(doc1 < doc2) |>
    left_join(doc_labels_vgl |> select(doc_id, partei) |>
                rename(partei1 = partei), by = c("doc1" = "doc_id")) |>
    left_join(doc_labels_vgl |> select(doc_id, partei) |>
                rename(partei2 = partei), by = c("doc2" = "doc_id")) |>
    filter(!is.na(partei1), !is.na(partei2)) |>
    arrange(desc(cosine))

  message("\n=== Koalitionstheoretische Lesart: Programmatische Nähe 2025/26 ===")
  print(cos_bund_pairs |>
          filter(str_detect(doc1, "2025") & str_detect(doc2, "2025|2026")) |>
          select(partei1, partei2, cosine) |>
          slice_head(n = 10))

  speichere(cos_bund_pairs, "koalitions_aehnlichkeit")
}

message("08_clustering.R abgeschlossen.")
