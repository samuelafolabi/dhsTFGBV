test_that("dhs_dv codes DHS DV items correctly", {
  expect_equal(dhs_dv(c(0, 1, 2, 3, 4, 8, 9, NA)),
               c(0L, 1L, 1L, 1L, 1L, NA, NA, NA))
})

test_that("preset domain keys are all canonical", {
  for (p in c("KE_2025", "NG_2024")) {
    d <- names(tfgbv_presets[[p]]$domains)
    expect_true(all(d %in% names(tfgbv_domains_canonical)))
  }
})

test_that("presets declare their full per-survey domain sets", {
  expect_length(tfgbv_presets$KE_2025$domains, 9)
  expect_length(tfgbv_presets$NG_2024$domains, 4)
  expect_true("monitoring_control" %in% names(tfgbv_presets$KE_2025$domains))
  expect_true("humiliation" %in% names(tfgbv_presets$NG_2024$domains))
})

test_that("shared_tfgbv_domains returns the intersection", {
  sh <- shared_tfgbv_domains("KE_2025", "NG_2024")
  expect_setequal(sh, c("image_based_abuse", "threats", "unwanted_sexual"))
  # humiliation is Nigeria-only; monitoring_control is Kenya-only.
  expect_false("humiliation" %in% sh)
  expect_false("monitoring_control" %in% sh)
})

test_that("harmonize_tfgbv returns binary domains and design columns", {
  data(tfgbv_synthetic)
  h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")
  dom <- attr(h, "tfgbv_domains")
  expect_length(dom, 9)
  vals <- unlist(h[, dom], use.names = FALSE)
  expect_true(all(vals %in% c(0L, 1L, NA)))
  expect_true(all(c(".weight", ".psu", ".strata") %in% names(h)))
  # DHS weight stored x 1e6 should be rescaled to ~1.
  expect_lt(abs(mean(h$.weight, na.rm = TRUE) - 1), 0.5)
})

test_that("restrict_to narrows to a comparison panel", {
  data(tfgbv_synthetic)
  sh <- shared_tfgbv_domains("KE_2025", "NG_2024")
  h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025",
                       restrict_to = sh)
  expect_setequal(attr(h, "tfgbv_domains"), sh)
})

test_that("na_to_zero removes NA on targeted domains only", {
  data(tfgbv_synthetic)
  h0 <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025",
                        drop_all_missing = FALSE)
  # pick a domain that has some NA
  dom <- attr(h0, "tfgbv_domains")
  na_before <- colSums(is.na(h0[, dom]))
  target <- names(na_before[na_before > 0])[1]
  skip_if(is.na(target))
  hz <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025",
                        na_to_zero = target, drop_all_missing = FALSE)
  expect_equal(sum(is.na(hz[[target]])), 0)
  # a non-targeted domain keeps its NA
  other <- setdiff(names(na_before[na_before > 0]), target)
  if (length(other)) expect_gt(sum(is.na(hz[[other[1]]])), 0)
})

test_that("subsample filter drops zero-weight women", {
  data(tfgbv_synthetic)
  d <- tfgbv_synthetic
  d$d005[1:500] <- 0                     # 500 women not in the module subsample
  h_sub <- harmonize_tfgbv(d, country_preset = "KE_2025",
                           subsample = TRUE, drop_all_missing = FALSE)
  h_all <- harmonize_tfgbv(d, country_preset = "KE_2025",
                           subsample = FALSE, drop_all_missing = FALSE)
  expect_equal(nrow(h_all), nrow(tfgbv_synthetic))
  expect_equal(nrow(h_sub), nrow(tfgbv_synthetic) - 500)
  expect_true(all(h_sub$.weight > 0))
})

test_that("na_to_zero = TRUE clears all domain NA", {
  data(tfgbv_synthetic)
  hz <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025",
                        na_to_zero = TRUE, drop_all_missing = FALSE)
  dom <- attr(hz, "tfgbv_domains")
  expect_equal(sum(is.na(hz[, dom])), 0)
})

test_that("fit_tfgbv_lca enumerates and reports weighted prevalence", {
  skip_if_not_installed("poLCA")
  data(tfgbv_synthetic)
  h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")
  fits <- fit_tfgbv_lca(h, classes = 1:3, nrep = 2, seed = 1)
  expect_s3_class(fits, "tfgbv_lca")
  expect_equal(nrow(fits$fit), 3)
  expect_true(all(c("AIC", "BIC", "entropy") %in% names(fits$fit)))
  expect_true(fits$weighted)
  w3 <- fits$prevalence[["3"]]$weighted
  expect_equal(sum(w3), 1, tolerance = 1e-6)
})

test_that("plot_tfgbv_profiles returns a ggplot", {
  skip_if_not_installed("poLCA")
  skip_if_not_installed("ggplot2")
  data(tfgbv_synthetic)
  h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")
  fits <- fit_tfgbv_lca(h, classes = 1:3, nrep = 2, seed = 1)
  p <- plot_tfgbv_profiles(fits, k = 3)
  expect_s3_class(p, "ggplot")
})

test_that("Kenya previous-partner item is survey-only, never pooled into a domain", {
  ke <- tfgbv_presets$KE_2025
  expect_true("stv08" %in% ke$survey_only)
  expect_false("stv08" %in% unlist(ke$domains, use.names = FALSE))
})

test_that("survey-only rates are survey-weighted and report their base", {
  df <- data.frame(a1 = c(0, 1, 0, 0), so1 = c(1, 0, 0, NA),
                   d005 = c(3e6, 1e6, 1e6, 1e6), v021 = 1:4, v022 = 1)
  p <- list(domains = list(threats = "a1"), coding = "dhs_dv",
            weight = "d005", psu = "v021", strata = "v022", survey_only = "so1")
  h <- harmonize_tfgbv(df, country_preset = "custom", var_map = p)
  so <- attr(h, "tfgbv_survey_only")
  expect_equal(so$n_answered, 3)
  expect_equal(so$prevalence, 0.6)   # 3 / (3 + 1 + 1); unweighted would be 1/3
})

test_that("fit_tfgbv_lca(seed = ) leaves the caller's RNG state untouched", {
  h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")
  set.seed(99); before <- .Random.seed
  f1 <- fit_tfgbv_lca(h, classes = 1:2, nrep = 1, seed = 1)
  expect_identical(.Random.seed, before)
  f2 <- fit_tfgbv_lca(h, classes = 1:2, nrep = 1, seed = 1)
  expect_equal(f1$fit, f2$fit)
})
