# =============================================================================
# 00_diagnose.R
# prüft: Pakete, Arbeitsverzeichnis, Dateinamen - sonst geht ich crash-out
# =============================================================================

# 1. Paket-Check ----------------------------------------------------------
pakete_benoetigt <- c("pdftools", "tidyverse")
pakete_fehlend   <- pakete_benoetigt[!sapply(pakete_benoetigt, requireNamespace, quietly = TRUE)]

if (length(pakete_fehlend) > 0) {
  message("Fehlende Pakete — werden jetzt installiert:")
  install.packages(pakete_fehlend)
}
library(pdftools)
library(tidyverse)
message("Pakete OK.")

# 2. Arbeitsverzeichnis ---------------------------------------------------
message("\nArbeitsverzeichnis: ", getwd())
message("Erwartet: Ordner, der 'data/raw/' enthält.")

# Ordner prüfen
if (!dir.exists("data/raw")) {
  stop("FEHLER: Ordner 'data/raw' nicht gefunden!\n",
       "Bitte setze das Arbeitsverzeichnis korrekt:\n",
       "  setwd('C:/Users/.../wahlprogramme_r')")
}
message("Ordner 'data/raw' gefunden.")

# 3. Tatsächliche Dateien im Ordner ---------------------------------------
vorhandene_dateien <- list.files("data/raw", pattern = "\\.pdf$", ignore.case = TRUE)
message("\n=== Vorhandene PDF-Dateien (", length(vorhandene_dateien), " gesamt) ===")
print(sort(vorhandene_dateien))

# 4. Erwartete Dateinamen aus 01_data_loading.R ---------------------------
erwartete_dateien <- c(
  "afd_wahlprogramm_bt2021.pdf",
  "afd_wahlprogramm_bt2025.pdf",
  "afd_bw_wahlprogramm_ltw2021.pdf",
  "afd_bw_wahlprogramm_ltw2026.pdf",
  "cdu_wahlprogramm_bt2021.pdf",
  "cdu_wahlprogramm_bt2025.pdf",      
  "cdu_bw_wahlprogramm_ltw2021.pdf",
  "cdu_bw_wahlprogramm_ltw2026.pdf",
  "fdp_wahlprogramm_bt2021.pdf",
  "fdp_wahlprogramm_bt2025.pdf",
  "fdp_bw_wahlprogramm_ltw2021.pdf",
  "fdp_bw_wahlprogramm_ltw2026.pdf",   
  "gruene_wahlprogramm_bt2021.pdf",
  "gruene_wahlprogramm_bt2025.pdf",
  "gruene_bw_wahlprogramm_ltw2021.pdf",
  "gruene_bw_wahlprogramm_ltw2026.pdf",
  "linke_wahlprogramm_bt2021.pdf",
  "linke_wahlprogramm_bt2025.pdf",
  "linke_bw_wahlprogramm_ltw2021.pdf",
  "linke_bw_wahlprogramm_ltw2026.pdf",
  "spd_wahlprogramm_bt2021.pdf",
  "spd_wahlprogramm_bt2025.pdf",
  "spd_bw_wahlprogramm_ltw2021.pdf",
  "spd_bw_wahlprogramm_ltw2026.pdf",
  "bsw_wahlprogramm_bt2025.pdf"
)

# 5. Abgleich: Was fehlt, was stimmt nicht? --------------------------------
vorhandene_lower   <- tolower(vorhandene_dateien)
erwartete_lower    <- tolower(erwartete_dateien)

fehlende_dateien   <- erwartete_dateien[!erwartete_lower %in% vorhandene_lower]
unerwartete_dateien <- vorhandene_dateien[!vorhandene_lower %in% erwartete_lower]

if (length(fehlende_dateien) == 0) {
  message("\n✅ Alle erwarteten Dateien vorhanden!")
} else {
  message("\n❌ Folgende erwarteten Dateien fehlen:")
  print(fehlende_dateien)
}

if (length(unerwartete_dateien) > 0) {
  message("\nℹ️  Dateien im Ordner, die nicht im Skript stehen:")
  print(unerwartete_dateien)
  message("→ Dateinamen in 01_data_loading.R ggf. anpassen!")
}

# 6. Test-PDF lesen -------------------------------------------------------
if (length(vorhandene_dateien) > 0) {
  test_datei <- file.path("data/raw", vorhandene_dateien[1])
  message("\nTest: Lese '", vorhandene_dateien[1], "' ...")
  tryCatch({
    txt <- pdf_text(test_datei)
    message("✅ PDF-Lesen funktioniert. Seiten: ", length(txt),
            " | Zeichen auf Seite 1: ", nchar(txt[1]))
  }, error = function(e) {
    message("❌ PDF-Lesen fehlgeschlagen: ", e$message)
  })
}

# 7. Automatischer Dateinamen-Abgleich ------------------------------------
message("\n=== Auto-generierte Dateiliste (zum Einfügen in 01_data_loading.R) ===")
auto_meta <- tibble(datei = vorhandene_dateien) %>%
  mutate(
    datei_lower = tolower(datei),
    partei = case_when(
      str_detect(datei_lower, "^afd")    ~ "AfD",
      str_detect(datei_lower, "^cdu")    ~ "CDU",
      str_detect(datei_lower, "^csu")    ~ "CSU",   # wird gefiltert
      str_detect(datei_lower, "^fdp|^fpd") ~ "FDP",
      str_detect(datei_lower, "^gruen")  ~ "Gruene",
      str_detect(datei_lower, "^linke")  ~ "Linke",
      str_detect(datei_lower, "^spd")    ~ "SPD",
      str_detect(datei_lower, "^bsw")    ~ "BSW",
      TRUE ~ "UNBEKANNT"
    ),
    ebene = if_else(str_detect(datei_lower, "_bw_"), "BW", "Bund"),
    jahr  = as.integer(str_extract(datei_lower, "20[0-9]{2}")),
    wahltyp = case_when(
      str_detect(datei_lower, "bt20|btw") ~ "BTW",
      str_detect(datei_lower, "ltw")      ~ "LTW",
      TRUE ~ "UNBEKANNT"
    )
  ) %>%
  filter(partei != "CSU", partei != "UNBEKANNT")   # CSU raus

cat('\ndokument_metadaten <- tribble(\n')
cat('  ~datei,                                   ~partei,   ~ebene,  ~jahr,  ~wahltyp,\n')
auto_meta %>%
  pwalk(function(datei, datei_lower, partei, ebene, jahr, wahltyp) {
    cat(sprintf('  %-45s %-10s %-8s %-6s "%s",\n',
                paste0('"', datei, '",'),
                paste0('"', partei, '",'),
                paste0('"', ebene, '",'),
                paste0(jahr, ','),
                wahltyp))
  })
cat(')\n')

