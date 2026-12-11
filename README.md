# dhsTFGBV

<!-- badges: start -->
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25105650.svg)](https://doi.org/10.5281/zenodo.25105650)
<!-- badges: end -->

**dhsTFGBV** reads, harmonizes, and models the technology-facilitated
gender-based violence (TFGBV) items collected in Demographic and Health Survey
(DHS) women's (individual) recode files, and fits survey-weighted latent class
models to the harmonized indicators.

DHS surveys that carry a domestic-violence / TFGBV module do not use a common
set of variable names or a common item structure. The 2025-26 Kenya Mini DHS,
for example, records TFGBV form-by-perpetrator (`stv07*` for the current or most
recent partner, `stv09*` for non-partners), whereas the 2024 Nigeria DHS records
four summary TFGBV forms (`SD21A`-`SD21D`) plus a separate single-perpetrator
roster. `dhsTFGBV` maps these survey-specific layouts onto a shared panel of
TFGBV domains so that estimates can be compared across surveys on a like-for-like
basis.

## Important: data stay local

The DHS Program data-use agreement does **not** permit redistributing DHS
microdata or uploading it to third-party servers. `dhsTFGBV` is built so that
**every step runs on your own machine** — reading, harmonizing, modelling, and
the optional Shiny app. The package never transmits data anywhere. You supply
your own DHS recode files, downloaded under your own registered DHS account.

A small **synthetic** dataset (`tfgbv_synthetic`) is bundled so the whole
pipeline can be demonstrated and tested without any DHS credentials. It is
simulated data and must not be interpreted as DHS results.

## Installation

```r
# install.packages("remotes")
remotes::install_github("samuelafolabi/dhsTFGBV")
```

The modelling functions require `poLCA`. Harmonized data carry the survey
design columns (`.weight`, `.psu`, `.strata`), so they can be passed to the
`survey` package for design-based standard errors. The optional app requires
`shiny`. Multigroup / bootstrap-LRT class enumeration uses `glca` when it is
installed.

## Quick start (synthetic data)

```r
library(dhsTFGBV)

# 1. Bundled synthetic women's recode (stands in for a DHS IR file)
data(tfgbv_synthetic)

# 2. Harmonize to the shared TFGBV domains using the Kenya preset
h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")

# 3. Fit survey-weighted latent class models for 1-5 classes
fits <- fit_tfgbv_lca(h, classes = 1:5, weights = TRUE)

# 4. Plot the class item-response profiles
plot_tfgbv_profiles(fits$models[["4"]])

# Or launch the point-and-click app
# run_tfgbv_app()
```

## Working with your own DHS file

```r
# Kenya 2025-26 Mini DHS women's recode
ke <- load_dhs_tfgbv("KEIR91FL.DTA", country_preset = "KE_2025")
ke_h <- harmonize_tfgbv(ke, country_preset = "KE_2025")

# Nigeria 2024 DHS women's recode
ng <- load_dhs_tfgbv("NGIR8BFL.DTA", country_preset = "NG_2024")
ng_h <- harmonize_tfgbv(ng, country_preset = "NG_2024")
```

## Canonical domains and cross-country comparison

Every survey preset maps that survey's own items onto a shared **canonical
domain vocabulary** (`tfgbv_domains_canonical`), by meaning rather than by
variable name. Each preset declares the *full* set of domains its survey
measures — so a single rich survey is analysed in full — and a cross-country
comparison is built by **intersecting** the domains the chosen surveys share
(`shared_tfgbv_domains()`), never by pre-trimming each survey.

Verified mappings for the two built-in presets:

| Canonical domain     | Kenya 2025-26 (`stv*` / `d101*`) | Nigeria 2024 (`sd21*`) |
|----------------------|----------------------------------|------------------------|
| image_based_abuse    | stv07a, stv09a                   | sd21c                  |
| threats              | stv07f, stv09b                   | sd21b                  |
| unwanted_sexual      | stv09h                           | sd21d                  |
| humiliation          | —                                | sd21a                  |
| doxxing              | stv07b, stv09c                   | —                      |
| sextortion           | stv07c, stv09d                   | —                      |
| hacking              | stv07d, stv09e                   | —                      |
| defamation           | stv07e, stv09f                   | —                      |
| harassment           | stv07g, stv09g                   | —                      |
| monitoring_control   | d101g, d101h, d101i              | —                      |

So Kenya alone is modelled on nine domains; Nigeria on four; and a Kenya–Nigeria
comparison uses only the three they share (`image_based_abuse`, `threats`,
`unwanted_sexual`). Note Nigeria's `humiliation` has no clean Kenya counterpart
(Kenya measures `defamation`, a distinct construct), so the two are **not**
pooled by default. The perpetrator-resolved detail in the Kenya module likewise
has no counterpart in Nigeria, so a perpetrator typology cannot be reproduced
there.

Kenya's `stv08` asks, in one question, whether any *previous* partner shared
sexual images, shared personal information, spread false information or gained
access to devices. Because it spans four domains it is not pooled into any of
them; the preset keeps it as a survey-only item, read and reported by
`harmonize_tfgbv()` but excluded from the domain panel. Domain prevalences from
the two presets match the national figures in the Kenya Mini DHS report
(Table 14.2) and the Nigeria DHS report (Table 17.19).

### Comparing surveys

```r
# Domains common to both surveys
shared_tfgbv_domains("KE_2025", "NG_2024")
#> "image_based_abuse" "threats" "unwanted_sexual"

# Side-by-side weighted prevalence on the shared panel
compare_tfgbv(
  datasets = list("Kenya 2025" = "KEIR91FL.DTA",
                  "Nigeria 2024" = "NGIR8BFL.DTA"),
  presets  = c("KE_2025", "NG_2024")
)
```

### Missing data (partner-only items)

Some TFGBV items are asked only of ever-partnered women (for example the
`monitoring_control` items), so they are missing by design for never-partnered
women. By default `fit_tfgbv_lca()` uses complete cases, which drops those
women. To instead follow the common DHS convention of coding such structurally
missing items as 0 ("not experienced"), pass `na_to_zero` to
`harmonize_tfgbv()`:

```r
h <- harmonize_tfgbv(ke, country_preset = "KE_2025",
                     na_to_zero = "monitoring_control")
```

`na_to_zero = TRUE` applies this to all domains.

By default `harmonize_tfgbv()` already restricts to the survey's TFGBV
**subsample** (`subsample = TRUE`): it keeps only women with a positive survey
weight, i.e. those actually administered the module. This matches the published
analytic sample and ensures `na_to_zero` never turns a non-respondent into an
apparent "experienced nothing" case. Pass `subsample = FALSE` to keep all rows
(for example when using the all-women weight `v005`).

### Adding a country

Any DHS survey with a TFGBV module can be added: write a preset mapping its
variables to the canonical keys (adding a new key to `tfgbv_domains_canonical`
first only if the survey measures something genuinely new), then pass it via
`country_preset = "custom", var_map = <your preset>` or contribute it to the
package. No modelling code changes are needed.

## Citation

If you use `dhsTFGBV`, please cite the archived software:

> Afolabi ST. dhsTFGBV: Harmonize and Analyse Technology-Facilitated
> Gender-Based Violence Items in Demographic and Health Surveys. Version 0.1.0.
> Zenodo; 2026. https://doi.org/10.5281/zenodo.25105651

The DOI above is for version 0.1.0. To cite whichever version is latest, use the
all-versions DOI https://doi.org/10.5281/zenodo.25105650. A software note describing the package is
in preparation.

## License

MIT (c) 2026 Samuel Timileyin Afolabi. DHS data are subject to the DHS Program
terms of use and are not included in this package.
