# Pilot study with children: 6 main trials from the children's item bank
# (kids_drum_matrix, needs DMT >= 0.3.0), German, with ID.
# Strata are the four complexity quarters of the children's patterns
# (easy_easy = easiest quarter ... normal_hard = hardest quarter).

library(DMT)

DMT_standalone(
  tempo = 100,
  num_trials = 6L,
  custom_stratified_sampling_allocation = list(
    easy_easy   = 2,
    easy_hard   = 2,
    normal_easy = 1,
    normal_hard = 1
  ),
  with_feedback = TRUE,
  trial_timeout = 90,
  language = "de",
  with_id = TRUE,
  item_bank = "kids"
)
