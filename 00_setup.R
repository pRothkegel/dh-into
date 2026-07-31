# =============================================================================
# 00_setup.R 
# Pakete, Konfiguration, globale Konstanten
# =============================================================================
setwd("C:/Users/Pauline/Documents/wahlprogramme_r/R")

if (getRversion() < "4.1.0") {
  stop("Dieses Projekt benoetigt R >= 4.1.0\n",
       "Installierte Version: ", R.version.string)
}
message("R-Version: ", R.version.string, " [OK]")

# ── 1. Pakete ─────────────────────────────────────────────────────────────────

pakete <- c(
  "pdftools", "tidyverse", "readr",
  "udpipe", "tidytext", "tm", "SnowballC",
  "topicmodels", "ldatuning",
  "lsa", "proxy",
  "ggplot2", "ggrepel", "patchwork", "scales",
  "RColorBrewer", "kableExtra",
  "here", "glue", "tictoc", "slam", "forcats",
  "factoextra",
  "ggdendro", "dendextend",
  "boot"
)

optionale_pakete <- c("topicdoc", "manifestoR")

neu <- pakete[!pakete %in% installed.packages()[, "Package"]]
if (length(neu) > 0) {
  message("Installiere fehlende Pakete: ", paste(neu, collapse = ", "))
  install.packages(neu, dependencies = TRUE)
}

neu_opt <- optionale_pakete[!optionale_pakete %in% installed.packages()[, "Package"]]
if (length(neu_opt) > 0) {
  tryCatch(
    install.packages(neu_opt, dependencies = TRUE),
    error = \(e) message("Optionales Paket nicht verfuegbar: ",
                         paste(neu_opt, collapse = ", "))
  )
}

invisible(lapply(pakete, library, character.only = TRUE))

TOPICDOC_VERFUEGBAR <- "topicdoc" %in% installed.packages()[, "Package"]
if (TOPICDOC_VERFUEGBAR) library(topicdoc) else
  message("Info: topicdoc nicht installiert – Kohaerenz-Score wird uebersprungen.")

message("Alle Pakete geladen.")

# ── 2. Pfade ──────────────────────────────────────────────────────────────────
# vorher: here::here("data", "raw") → falscher Ausgangspunkt
# nachher: getwd() nach setwd() oben
setwd("C:/Users/Pauline/Documents/wahlprogramme_r/R")
DATA_ROOT <- getwd()

PFADE <- list(
  roh       = file.path(DATA_ROOT, "data", "raw"),
  verarbeit = file.path(DATA_ROOT, "data", "processed"),
  abbildung = file.path(DATA_ROOT, "output", "figures"),
  modelle   = file.path(DATA_ROOT, "output", "models"),
  tabellen  = file.path(DATA_ROOT, "output", "tables"),
  docs      = file.path(DATA_ROOT, "docs")
)


# ── 3. Parteien-Konfiguration ─────────────────────────────────────────────────
PARTEI_META <- tibble::tribble(
  ~partei,   ~label_lang,                         ~farbe,    ~beide_ebenen,
  "CDU",     "CDU (ohne CSU)",                    "#000000",  TRUE,
  "SPD",     "SPD",                               "#E3000F",  TRUE,
  "Gruene",  "Buendnis 90/Die Gruenen",            "#46962B",  TRUE,
  "AfD",     "AfD",                               "#009EE0",  TRUE,
  "FDP",     "FDP",                               "#FFED00",  TRUE,
  "Linke",   "Die Linke",                         "#BE3075",  TRUE,
  "BSW",     "BSW",                               "#6A0F49",  FALSE
)

PARTEIEN_VERGLEICH <- PARTEI_META |>
  dplyr::filter(beide_ebenen) |>
  dplyr::pull(partei)

PARTEI_FARBEN <- setNames(PARTEI_META$farbe, PARTEI_META$partei)

EBENE_LABELS <- c(
  "BTW_2025"    = "Bundestagswahl 2025",
  "LTW_BW_2026" = "Landtagswahl BW 2026"
)

ebene_label <- function(x) {
  dplyr::case_match(
    x,
    "BTW_2025"    ~ "Bundestagswahl 2025",
    "LTW_BW_2026" ~ "Landtagswahl BW 2026",
    .default = x
  )
}

# ── 4. LDA-Parameter ──────────────────────────────────────────────────────────
K_WERTE   <- seq(2, 15, by = 1)   # für ldatuning
K_OPTIMAL <- NULL                 # wird in 03_ gesetzt, nicht hier
SEED      <- 42
set.seed(SEED)

# ── 5. Hilfsfunktionen ────────────────────────────────────────────────────────
speichere <- function(obj, name, pfad = PFADE$verarbeit) {
  datei <- file.path(pfad, paste0(name, ".rds"))
  saveRDS(obj, datei)
  message(glue::glue("Gespeichert: {datei}"))
  invisible(datei)
}

lade <- function(name, pfad = PFADE$verarbeit) {
  datei <- file.path(pfad, paste0(name, ".rds"))
  if (!file.exists(datei)) stop(glue::glue("Nicht gefunden: {datei}"))
  readRDS(datei)
}

speichere_plot <- function(plot, name, breite = 10, hoehe = 6) {
  for (ext in c("png", "pdf")) {
    ggplot2::ggsave(
      filename = file.path(PFADE$abbildung, paste0(name, ".", ext)),
      plot     = plot,
      width    = breite,
      height   = hoehe,
      dpi      = if (ext == "png") 300 else 72
    )
  }
  message(glue::glue("Plot gespeichert: {name}"))
}

# Kompatibilitäts-Wrapper (purrr >= 1.0.0)
map_rows  <- function(.x, .f, ...) purrr::map(.x,  .f, ...) |> purrr::list_rbind()
imap_rows <- function(.x, .f, ...) purrr::imap(.x, .f, ...) |> purrr::list_rbind()

message("=== 00_setup.R abgeschlossen ===")

