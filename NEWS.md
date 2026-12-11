# dhsTFGBV 0.1.1

* First CRAN submission.
* `fit_tfgbv_lca()` now restores the caller's random-number state when `seed`
  is supplied. Model results are unchanged.
* Faster examples.

# dhsTFGBV 0.1.0

* First public release (GitHub and Zenodo, <doi:10.5281/zenodo.25105651>).
* Presets for the Kenya 2025-26 Mini DHS (`KE_2025`) and the Nigeria 2024 DHS
  (`NG_2024`) mapped onto a canonical vocabulary of ten TFGBV domains.
* `harmonize_tfgbv()`, `shared_tfgbv_domains()`, `compare_tfgbv()`,
  `fit_tfgbv_lca()`, `plot_tfgbv_profiles()` and a local Shiny app.
