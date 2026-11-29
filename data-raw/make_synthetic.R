# Generate the bundled synthetic DHS-style women's recode (tfgbv_synthetic).
# Structured like the Kenya 2025-26 Mini DHS women's recode: partner items
# stv07*, non-partner items stv09*, digital-control items d101g-i, and survey
# design variables. Values follow DHS DV coding (0 = never, 1:4 = experienced).
# Drawn from a known 3-class latent structure over the nine canonical TFGBV
# domains so that the full pipeline (and a multi-class model) can be
# demonstrated and tested without real DHS microdata. NOT real data.
#
# Run from the package root with:  source("data-raw/make_synthetic.R")

set.seed(2026)
n <- 2000

# Three latent classes with population shares, echoing the parent study:
# minimal / none, a "harassment & control" group, and a small poly-victim group.
class_share <- c(none = 0.89, harass_control = 0.09, poly = 0.02)
cls <- sample(names(class_share), n, replace = TRUE, prob = class_share)

# P(experience) for each canonical domain, by class.
domains <- c("image_based_abuse", "doxxing", "sextortion", "hacking",
             "defamation", "threats", "harassment", "unwanted_sexual",
             "monitoring_control")
p <- rbind(
  none           = c(0.01, 0.01, 0.01, 0.02, 0.02, 0.02, 0.03, 0.02, 0.04),
  harass_control = c(0.10, 0.12, 0.08, 0.23, 0.20, 0.30, 0.45, 0.15, 0.55),
  poly           = c(0.29, 0.58, 0.54, 0.53, 0.45, 0.67, 0.70, 0.40, 0.69)
)
colnames(p) <- domains

# Draw a 0/1 domain experience for each woman.
dom <- t(vapply(cls, function(cl) stats::rbinom(length(domains), 1, p[cl, ]),
                numeric(length(domains))))
colnames(dom) <- domains

# Convert a 0/1 experience to a DHS value (0 = never, else 1:4).
to_dhs <- function(x) ifelse(x == 1, sample(1:4, length(x), replace = TRUE), 0L)

# Split each any-perpetrator domain across its partner (stv07*) and
# non-partner (stv09*) items so the OR reproduces the domain (roughly).
split2 <- function(d, p_partner = 0.5, p_nonpartner = 0.6) {
  list(partner    = to_dhs(d * stats::rbinom(length(d), 1, p_partner)),
       nonpartner = to_dhs(d * stats::rbinom(length(d), 1, p_nonpartner)))
}
s_image  <- split2(dom[, "image_based_abuse"])
s_doxx   <- split2(dom[, "doxxing"])
s_sext   <- split2(dom[, "sextortion"])
s_hack   <- split2(dom[, "hacking"])
s_defam  <- split2(dom[, "defamation"])
s_threat <- split2(dom[, "threats"])
s_harass <- split2(dom[, "harassment"])

df <- data.frame(
  # Partner block (stv07*): a=image b=doxx c=sext d=hack e=defam f=threat g=harass
  stv07a = s_image$partner,  stv07b = s_doxx$partner,
  stv07c = s_sext$partner,   stv07d = s_hack$partner,
  stv07e = s_defam$partner,  stv07f = s_threat$partner,
  stv07g = s_harass$partner,
  # Non-partner block (stv09*): a=image b=threat c=doxx d=sext e=hack f=defam
  #                             g=harass h=unwanted sexual
  stv09a = s_image$nonpartner,  stv09b = s_threat$nonpartner,
  stv09c = s_doxx$nonpartner,   stv09d = s_sext$nonpartner,
  stv09e = s_hack$nonpartner,   stv09f = s_defam$nonpartner,
  stv09g = s_harass$nonpartner, stv09h = to_dhs(dom[, "unwanted_sexual"]),
  # Digital control (d101g-i): all three reflect the monitoring_control domain.
  d101g = to_dhs(dom[, "monitoring_control"] * stats::rbinom(n, 1, 0.8)),
  d101h = to_dhs(dom[, "monitoring_control"] * stats::rbinom(n, 1, 0.6)),
  d101i = to_dhs(dom[, "monitoring_control"] * stats::rbinom(n, 1, 0.3)),
  # Survey-design variables (DHS stores weights x 1e6).
  d005 = round(stats::rlnorm(n, log(1e6), 0.3)),
  v005 = round(stats::rlnorm(n, log(1e6), 0.3)),
  v021 = sample(1:400, n, replace = TRUE),
  v022 = sample(1:40, n, replace = TRUE),
  stringsAsFactors = FALSE
)

# Inject a little item missingness, as in real recodes.
inject_na <- function(x, p = 0.02) {
  x[sample(length(x), floor(p * length(x)))] <- NA
  x
}
item_cols <- grep("^stv|^d101", names(df), value = TRUE)
df[item_cols] <- lapply(df[item_cols], inject_na)

tfgbv_synthetic <- df

if (!dir.exists("data")) dir.create("data")
save(tfgbv_synthetic, file = "data/tfgbv_synthetic.rda",
     compress = "xz", version = 2)
message("Wrote data/tfgbv_synthetic.rda with ", nrow(tfgbv_synthetic),
        " rows and ", ncol(tfgbv_synthetic), " columns.")
