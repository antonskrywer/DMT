# Builds kids_drum_matrix: the item bank for children (DMT(item_bank = "kids")).
#
# 37 child-friendly patterns (K01-K37) taken from the first lessons of drum
# methods and beginner lesson pages. K01-K05 (one layer only) are practice
# patterns and are NOT part of the item bank: the practice phase keeps using
# demo_drum_matrix (K02, K03 and K05 equal its Easy_1, Easy_2 and Easy_3).
# K06-K37 (32 patterns) form the item bank.
#
# Overview with grids, complexity values and sources:
# kids_patterns_overview.html (approved by Anton Schreiber, 2026-12-17).
#
# Sources (retrieved 2026-12-17):
#   G4M  Oakshott, B. (2025). 13 Basic Drum Beats for Beginners. Gear4music
#        Blog. https://www.gear4music.com/blog/?p=43811
#   WB   Wikibooks contributors (2025). Learn to Play Drums / Lesson 1: A 4/4
#        Beat (oldid 4567473). https://en.wikibooks.org/wiki/Learn_to_Play_Drums/Lessons/A_4%5C4_Beat
#   BON  Behm, C. (2018). 5 einfache Grooves, die jeder Schlagzeuger kennen
#        sollte. bonedo.de. https://www.bonedo.de/artikel/5-grooves-die-jeder-schlagzeuger-kennen-sollte/
#   DN   Cardini, D. (2026). 15 Basic Drum Beats for Beginners. The Drum Ninja.
#        https://thedrumninja.com/basic-drum-beats-for-beginners/
#   OD   Brown, N. Four-on-the-Floor Drum Beats. OnlineDrummer.com.
#        https://onlinedrummer.com/blogs/drum-lessons/four-on-the-floor-drum-beats
#   JZ   Music Will. Drum Grooves (JamZone), lesson overview.
#        https://jamzone.musicwill.org/lessons/the-train-beat/
#   LP   Excerpt of a German drum method (lehmanns.ch, media 535137); title
#        not verified. https://www.lehmanns.ch/media/535137/1
#   EIS  Eisenhauer, G. Bum Bum Tschack 1 (chapter order only).
#
# Strata: the 32 patterns are split into four complexity quarters (8 each),
# stored as ComplexityHalves = "Kids1" (easiest) ... "Kids4" (hardest). The
# column keeps its name so that sampling and results code work unchanged;
# DMT(item_bank = "kids") maps Kids1-Kids4 to the strata easy_easy,
# easy_hard, normal_easy and normal_hard.
#
# Run from the package folder:
#   & "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" data-raw/kids_stimuli.R

devtools::load_all(".")

# Step positions (1-16): quarters, eighths, backbeat, offbeats
q   <- c(1, 5, 9, 13)
e   <- c(1, 3, 5, 7, 9, 11, 13, 15)
bb  <- c(5, 13)
off <- c(3, 7, 11, 15)

# id, stage, name, sources, hi-hat, snare, kick
pattern <- function(id, stage, name, sources, H = NULL, S = NULL, K = NULL) {
  list(id = id, stage = stage, name = name, sources = sources, H = H, S = S, K = K)
}

kids_patterns <- list(
  # Stage A: one layer (practice only)
  pattern("K01", "A", "Herzschlag",                        "DN, G4M, OD", K = q),
  pattern("K02", "A", "Bum ... Bum",                       "BON, WB",     K = c(1, 9)),
  pattern("K03", "A", "Backbeat pur",                      "G4M, WB",     S = bb),
  pattern("K04", "A", "Hi-Hat in Vierteln",                "BON, WB",     H = q),
  pattern("K05", "A", "Hi-Hat in Achteln",                 "G4M, EIS",    H = e),
  # Stage B: bass drum + snare
  pattern("K06", "B", "Bum-Tschak",                        "BON, WB, LP", S = bb, K = c(1, 9)),
  pattern("K07", "B", "Halftime, nur Trommeln",            "G4M",         S = 9, K = 1),
  pattern("K08", "B", "Four on the Floor + Backbeat",      "G4M, WB",     S = bb, K = q),
  pattern("K09", "B", "Stampf, stampf, klatsch",           "DN, G4M",     S = bb, K = c(1, 3, 9, 11)),
  pattern("K10", "B", "Pop-Bassdrum",                      "G4M",         S = bb, K = c(1, 11)),
  pattern("K11", "B", "Bassdrum 1-3-3+",                   "WB",          S = bb, K = c(1, 9, 11)),
  # Stage C: hi-hat + one drum
  pattern("K12", "C", "Hi-Hat-Viertel + Bassdrum",         "BON, LP",     H = q, K = c(1, 9)),
  pattern("K13", "C", "Hi-Hat-Achtel + Bassdrum",          "LP, G4M",     H = e, K = c(1, 9)),
  pattern("K14", "C", "Hi-Hat-Viertel + Snare",            "BON, LP",     H = q, S = bb),
  pattern("K15", "C", "Hi-Hat-Achtel + Snare",             "LP, G4M",     H = e, S = bb),
  pattern("K25", "C", "Disco-Fuesse",                      "DN, WB",      H = q, K = q),
  pattern("K26", "C", "Disco ohne Snare",                  "G4M",         H = off, K = q),
  pattern("K27", "C", "Hi-Hat-Viertel + Pop-Bassdrum",     "G4M",         H = q, K = c(1, 11)),
  pattern("K28", "C", "Hi-Hat-Achtel + Four on the Floor", "G4M, OD",     H = e, K = q),
  pattern("K29", "C", "Hi-Hat-Achtel + Halftime-Snare",    "G4M",         H = e, S = 9),
  pattern("K30", "C", "Stampf, stampf, Hi-Hat",            "G4M, DN",     H = bb, K = c(1, 3, 9, 11)),
  pattern("K32", "C", "Hi-Hat-Achtel + Bassdrum 1-3-3+",   "WB",          H = e, K = c(1, 9, 11)),
  # Stage D: three layers, hi-hat in quarters
  pattern("K16", "D", "Gustav",                            "BON, WB",     H = q, S = bb, K = c(1, 9)),
  pattern("K17", "D", "Halftime mit Viertel-Hi-Hat",       "G4M",         H = q, S = 9, K = 1),
  pattern("K18", "D", "Four on the Floor, Viertel-Hi-Hat", "WB, G4M",     H = q, S = bb, K = q),
  pattern("K19", "D", "Disco",                             "G4M",         H = off, S = bb, K = q),
  pattern("K20", "D", "Pop-Beat, Viertel-Hi-Hat",          "G4M",         H = q, S = bb, K = c(1, 11)),
  pattern("K21", "D", "Bassdrum 1-3-3+, Viertel-Hi-Hat",   "WB",          H = q, S = bb, K = c(1, 9, 11)),
  pattern("K31", "D", "One Drop, vereinfacht",             "DN, JZ",      H = q, S = 9, K = 9),
  pattern("K33", "D", "Ballade, Viertel-Hi-Hat",           "G4M",         H = q, S = bb, K = c(1, 7, 11)),
  pattern("K34", "D", "Rock Pop, Viertel-Hi-Hat",          "BON",         H = q, S = bb, K = c(1, 7, 9)),
  # Stage E: three layers, hi-hat in eighths
  pattern("K22", "E", "Basic Rock Beat",                   "G4M, DN, WB", H = e, S = bb, K = c(1, 9)),
  pattern("K23", "E", "Halftime-Groove",                   "G4M",         H = e, S = 9, K = 1),
  pattern("K24", "E", "Pop-Beat",                          "G4M",         H = e, S = bb, K = c(1, 11)),
  pattern("K35", "E", "Rock Pop",                          "BON",         H = e, S = bb, K = c(1, 7, 9)),
  pattern("K36", "E", "Ballade",                           "G4M",         H = e, S = bb, K = c(1, 7, 11)),
  pattern("K37", "E", "Four on the Floor mit Achtel-Hi-Hat", "G4M, OD",   H = e, S = bb, K = q)
)

pattern_rows <- function(p) {
  onsets <- list(HiHat = p$H, Snare = p$S, Kick = p$K)
  rows <- lapply(names(onsets), function(inst) {
    pos <- onsets[[inst]]
    if (length(pos) == 0) return(NULL)
    tibble::tibble(Instrument = inst, BeatPositionSixteenth = as.integer(pos))
  })
  dplyr::bind_rows(rows) %>%
    dplyr::mutate(
      OriginalStimulusId = p$id,
      Stimulus           = p$id,
      Stage              = p$stage,
      PatternName        = p$name,
      PatternSources     = p$sources
    )
}

all_kids_patterns <- purrr::map_dfr(kids_patterns, pattern_rows)

stopifnot(
  dplyr::n_distinct(all_kids_patterns$Stimulus) == 37,
  all(all_kids_patterns$BeatPositionSixteenth %in% 1:16),
  !any(duplicated(all_kids_patterns[, c("Stimulus", "Instrument", "BeatPositionSixteenth")]))
)

# No two patterns may be identical
onsets <- stimulus_onset_matrix(all_kids_patterns)
stopifnot(!any(duplicated(onsets)))

# The complexity model must reproduce the stored values of the existing banks
check <- predict_complexity(stimuli_df_to_matrix(demo_drum_matrix, "Easy_1"))
stopifnot(isTRUE(all.equal(check, unique(demo_drum_matrix$Complexity[demo_drum_matrix$Stimulus == "Easy_1"]))))

complexity <- vapply(
  unique(all_kids_patterns$Stimulus),
  function(id) predict_complexity(stimuli_df_to_matrix(all_kids_patterns, id)),
  numeric(1)
)

practice_ids <- sprintf("K%02d", 1:5)

# Four complexity quarters over the 32 item bank patterns (one value per
# pattern, ties broken by pattern id so that the split is reproducible)
strata <- tibble::tibble(Stimulus = names(complexity), Complexity = unname(complexity)) %>%
  dplyr::filter(!Stimulus %in% practice_ids) %>%
  dplyr::arrange(Complexity, Stimulus) %>%
  dplyr::mutate(ComplexityHalves = paste0("Kids", dplyr::ntile(Complexity, 4)))

stopifnot(nrow(strata) == 32, all(table(strata$ComplexityHalves) == 8))

kids_drum_matrix <- all_kids_patterns %>%
  dplyr::filter(!Stimulus %in% practice_ids) %>%
  dplyr::left_join(strata, by = "Stimulus") %>%
  dplyr::mutate(
    Audiofile = NA_character_,
    Seconds   = NA_real_,
    Beats     = 1
  ) %>%
  dplyr::select(
    OriginalStimulusId, Audiofile, Instrument, Seconds, Beats,
    BeatPositionSixteenth, Stimulus, Complexity, ComplexityHalves,
    Stage, PatternName, PatternSources
  ) %>%
  dplyr::arrange(Complexity, Stimulus, Instrument, BeatPositionSixteenth)

print(
  kids_drum_matrix %>%
    dplyr::distinct(Stimulus, Stage, Complexity, ComplexityHalves) %>%
    as.data.frame()
)

usethis::use_data(kids_drum_matrix, overwrite = TRUE)
