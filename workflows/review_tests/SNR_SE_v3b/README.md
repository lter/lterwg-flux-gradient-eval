# Review tests (v3b)

Tests behind decisions in the revision of essd-2026-413: SE-based vs SD-based SNR (`run_snrse_v3b.sh`), the ensemble under both rules (`run_ensemble_v3b.sh`), and the CH4 pair rule (`run_ch4method_v3b.sh`).

`calc.ensemble.R` and `calc.filter_FG.R` in this folder are frozen copies of the functions as they were when these tests ran. They differ from the current versions in `functions/` and are kept so the tests reproduce. Do not use them for the main workflow.
