#' @srrstats {G5.2, G5.2a, G5.2b} Test out warnings for this *internal*
#'   function - these will be printed to the console when users supply specific
#'   data.
test_that("gigs_zscoring_lgls() produces expected values", {
  single_chr_gigs_zscoring_lgls <- function(gest_days, age_days, id) {
    gigs_lgls <- gigs_zscoring_lgls(gest_days = gest_days,
                                    age_days = age_days,
                                    id = as.factor(id)) |>
      unlist()
    if (sum(gigs_lgls) == 0) {
      return("none")
    }
    c("ig_nbs", "ig_png", "who_gs")[gigs_lgls[2:4]]
  }

  # Should issue a warning if an 'at birth' obs is older than 12hrs --> choosing
  # not to let the user silence this
  expect_warning(
    gigs_zscoring_lgls(2, 279, as.factor("TEST1")),
    class = "gigs_zscoring_old_birth_obs"
  )

  # Should issue a warning if an 'at birth' obs has a GA so old it is out of
  # range of the IG-21st NBS --> choosing not to let the user silence this
  expect_warning(
    gigs_zscoring_lgls(0, 301, as.factor("TEST2")),
    class = "gigs_zscoring_birth_w_large_ga"
  )

  # Now get both warnings at once
  warnings <- capture_warnings(
    gigs_zscoring_lgls(age_days = c(2, 0),
                       gest_days = c(279, 301),
                       id = as.factor(c("TEST1", "TEST2")))
  )
})

#' @srrstats {G5.2, G5.2a, G5.2b} Test out warnings for this *internal*
#'   function - these will be printed to the console when users supply specific
#'   data.
test_that("gigs z-scoring functions produce expected values", {

  # Obs 1 and 4 use INTERGROWTH-21st NB standards
  # Obs 2 and 5 use the INTERGROWTH-21st PNG standards
  # Obs 3 and 6 use the WHO GS
  gest_days <- c(rep(35 * 7, 3), rep(35 * 7, 3))
  age_days <- c(0, 100, 500, 2, 100, 500)
  pma_wks <- (gest_days + age_days) / 7
  sex <- rep.int(c("M", "F"), c(3, 3))
  wt_kg <- c(3, 6, 9, 3, 6, 9)
  len_cm <- rep.int(c(52.2, 60.4, 75), 2)
  head_cm <- rep.int(c(30, 40, 49), 2)
  ids <- factor(rep.int(c("A", "B"), c(3, 3)))

  calc_ig_nbs <- function(acronym, sex, x, y) {
    value2zscore("ig_nbs", acronym = acronym, sex = sex[c(1, 4)],
                 x = x[c(1, 4)], y = y[c(1, 4)])
  }

  calc_ig_png <- function(acronym, sex, x, y) {
    value2zscore("ig_png", acronym = acronym, sex = sex[c(2, 5)],
                 x = x[c(2, 5)], y = y[c(2, 5)])
  }

  calc_who_gs <- function(acronym, sex, x, y) {
    value2zscore("who_gs", acronym = acronym, sex = sex[c(3, 6)],
                 x = x[c(3, 6)], y = y[c(3, 6)])
  }

  # Compare for weight-for-age z-score (WAZ)
  waz <- gigs_waz(weight_kg = wt_kg,
                  age_days = age_days,
                  gest_days = gest_days,
                  sex = sex,
                  id = ids)

  waz_ig_nbs <- calc_ig_nbs("wfga", sex, gest_days, wt_kg)
  expect_equal(waz[c(1, 4)], waz_ig_nbs)

  waz_ig_png <- calc_ig_png("wfa", sex, pma_wks, wt_kg)
  expect_equal(waz[c(2, 5)], waz_ig_png)

  waz_who_gs <- calc_who_gs("wfa", sex, age_days, wt_kg)
  expect_equal(waz[c(3, 6)], waz_who_gs)

  # Compare for length/height-for-age z-score (LHAZ)
  lhaz <- gigs_lhaz(lenht_cm = len_cm,
                    age_days = age_days,
                    gest_days = gest_days,
                    sex = sex,
                    id = ids)

  lhaz_ig_nbs <- calc_ig_nbs("lfga", sex, gest_days, len_cm)
  expect_equal(lhaz[c(1, 4)], lhaz_ig_nbs)

  lhaz_ig_png <- calc_ig_png("lfa", sex, pma_wks, len_cm)
  expect_equal(lhaz[c(2, 5)], lhaz_ig_png)

  lhaz_who_gs <- calc_who_gs("lhfa", sex, age_days, len_cm)
  expect_equal(lhaz[c(3, 6)], lhaz_who_gs)

  # Weight-for-length/height z-score (WLZ)
  #   Note: There's no at-birth standards for weight-for-length, so elements 1
  #   and 4 have `NA` values
  wlz <- gigs_wlz(weight_kg = wt_kg,
                  lenht_cm = len_cm,
                  age_days = age_days,
                  gest_days = gest_days,
                  sex = sex,
                  id = ids)
  expect_equal(wlz[c(1, 4)], c(NA_real_, NA_real_))

  wlz_ig_png <- calc_ig_png("wfl", sex, len_cm, wt_kg)
  expect_equal(wlz[c(2, 5)], wlz_ig_png)

  wlz_who_gs <- calc_who_gs("wfl", sex, len_cm, wt_kg)
  expect_equal(wlz[c(3, 6)], wlz_who_gs)

  # Head circumference-for-age z-score (HCAZ)
  hcaz <- gigs_hcaz(headcirc_cm = head_cm,
                    age_days = age_days,
                    gest_days = gest_days,
                    sex = sex,
                    id = ids)

  hcaz_ig_nbs <- calc_ig_nbs("hcfga", sex, gest_days, head_cm)
  expect_equal(hcaz[c(1, 4)], hcaz_ig_nbs)

  hcaz_ig_png <- calc_ig_png("hcfa", sex, pma_wks, head_cm)
  expect_equal(hcaz[c(2, 5)], hcaz_ig_png)

  hcaz_who_gs <- calc_who_gs("hcfa", sex, age_days, head_cm)
  expect_equal(hcaz[c(3, 6)], hcaz_who_gs)
})

#' @srrstats {G5.2, G5.2a, G5.2b} Test out error behaviour for
#'   gigs_zscoring_lgls() - to ensure it functions correctly, even if the user
#'   should never see the error.
test_that("gigs_zscoring_lgls() throws errors", {
  for (seed in seq(1000, 5000, 1000)) {
    withr::with_seed(seed, code = {
      n_age_days <- sample.int(n = 1000, size = 1)
      age_days <- sample.int(n = 1000, size = n_age_days, replace = TRUE)
      n_gest_days <- sample.int(n = 1000, size = 1)
      gest_days <- sample(x = 250:280, size = n_gest_days, replace = TRUE)
    })

    expect_error(
      gigs_zscoring_lgls(gest_days = gest_days, age_days = age_days),
      regexp = paste0("`age_days` had length ", n_age_days,
                      "; `gest_days` had length ", n_gest_days, "."),
      class = "gigs_zscoring_inconsistent_lengths"
    )
  }

  expect_error(
    gigs_zscoring_lgls(277, 2, "TEST1"),
    class = "gigs_zscoring_id_not_factor"
  )
})
