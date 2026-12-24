# Correctness tests ------------------------------------------------------------

who_roundto <- function() 3

who_tolerance <- function() 10e-4

#' @srrstats {G5.4, G5.4c} Tests ensure that `gigs` functions can be used to
#'   replicate published growth charts, within a tolerance.
test_that(desc = "Conversion of z-scores/centiles to values works", {
  for (acronym in names(gigs::who_gs)) {
    for (chr_sex in c("male", "female")) {
      for (chr_z_or_p in c("zscore", "centile")) {
        ref_tbl <- gigs::who_gs[[acronym]][[chr_sex]][[paste0(chr_z_or_p, "s")]]
        if (is.null(ref_tbl)) {
          ref_tbl <- gigs::who_gs[[acronym]][[chr_sex]][[1]]
        }
        dbl_z_or_p <- switch(chr_z_or_p,
                             centile = c(0.001, 0.01, 0.03, 0.05, 0.1, 0.15,
                                         0.25, 0.5, 0.75, 0.85, 0.9, 0.95, 0.97,
                                         0.99, 0.999),
                             zscore = -4:4)
        xvar <- ref_tbl[[1]]
        sexvar <- if (chr_sex != "female") "M" else "F"
        conv_fn <- getFromNamespace(paste0(chr_z_or_p, "2value"), ns = "gigs")
        pkg_tbl <- lapply(X = dbl_z_or_p,
                          FUN = \(zp) {
                            conv_fn(zp, xvar, sexvar, "who_gs", acronym) |>
                              round(digits = who_roundto())
                          }) |>
        do.call(what = cbind) |>
        as.data.frame() |>
        setNames(names(ref_tbl)[-1])
        ref_tbl <- ref_tbl[-1]

        if (chr_z_or_p == "centile") {
          # Centiles go past +3/-3 z-score bounds, at which the published WHO
          # tables fail to account for the WHO constraining procedure. Without
          # these lines, expect_true() fails for P01 and P999.
          ref_tbl <- ref_tbl[c(-1, -15)]
          pkg_tbl <- pkg_tbl[c(-1, -15)]
        }

        differences <- round(abs(pkg_tbl - ref_tbl), who_roundto())
        tolerance <- who_tolerance()
        maxdiff <- max(differences, na.rm = TRUE)
        expect_true(max(differences, na.rm = TRUE) <= tolerance)
      }
    }
  }
})

#' @srrstats {G5.5, G5.6, G5.6a, G5.6b, G5.9b} Checks that conversion
#'   functionality works when converting values to z-scores/centiles AND vice
#'   versa. Uses multiple fixed seeds to generate random inputs, which do not
#'   affect the functions' results.
test_that(desc = "Conversion of values to z-scores works", {
  for (acronym in names(gigs::who_gs)) {
    for (chr_z_or_p in c("zscore", "centile")) {
      xvar <- gigs::who_gs[[acronym]][[1]][[1]][[1]]
      for (seed in seq(450, 550, 30)) {
        withr::with_seed(seed, {
          dbl_z_or_p <- rnorm(n = length(xvar))
          sexvar <- sample(c("M", "F"), size = length(xvar), replace = TRUE)
        })
        if (chr_z_or_p == "centile") dbl_z_or_p <- pnorm(dbl_z_or_p)

        fn_zp2val <- getFromNamespace(paste0(chr_z_or_p, "2value"), ns = "gigs")
        y_gigs <- fn_zp2val(dbl_z_or_p, xvar, sexvar, "who_gs", acronym)

        fn_val2zp <- getFromNamespace(paste0("value2", chr_z_or_p),
                                      ns = "gigs")
        gigs_z_or_p <- fn_val2zp(y_gigs, xvar, sexvar, "who_gs", acronym)

        expect_equal(gigs_z_or_p, expected = dbl_z_or_p, tolerance = 10e-10)
      }
    }
  }
})

#' @srrstats {G5.9, G5.9a} Trivial noise does not meaningfully alter results.
test_that(
  desc = "Conversion of values to z-scores works with trivial noise",
  code = {
    for (acronym in names(gigs::who_gs)) {
      for (chr_z_or_p in c("zscore", "centile")) {
        xvar <- who_gs[[acronym]][[1]][[1]][[1]]
        xrange <- range(xvar)
        withr::with_seed(50, code = {
          xvar <- jitter(xvar, 1)
          xvar[xvar < xrange[1]] <- xrange[1]
          xvar[xvar > xrange[2]] <- xrange[2]
          dbl_z_or_p <- rnorm(n = length(xvar))
          sexvar <- sample(c("M", "F"), size = length(xvar), replace = TRUE)
        })
        if (chr_z_or_p == "centile") dbl_z_or_p <- pnorm(dbl_z_or_p)

        fn_zp2val <- getFromNamespace(paste0(chr_z_or_p, "2value"), ns = "gigs")
        y_gigs <- fn_zp2val(dbl_z_or_p, xvar, sexvar, "who_gs", acronym)

        fn_val2zp <- getFromNamespace(paste0("value2", chr_z_or_p),
                                      ns = "gigs")
        gigs_z_or_p <- fn_val2zp(y_gigs + .Machine$double.eps,
                                 xvar, sexvar, "who_gs", acronym)

        expect_equal(gigs_z_or_p, expected = dbl_z_or_p,
                     tolerance = sqrt(.Machine$double.eps))
      }
    }
  }
)

# Additional tests for fractional ages near 24mo when using "lhfa" standard ----

test_that(
  desc = "Length/height-for-age: Handle 730/731-day boundary properly ",
  {
    expect_equal(
      object = split_age_at_two_years(
        c(730, 730.49, 730.4999, 730.5, 730.50001, 730.51, 731)
      ),
      expected = c(730, 730, 730, 731, 731, 731, 731)
    )
})

test_that(
  desc = "BMI-for-age: Use the correct reference at the two-year boundary",
  {
    ages <- c(730, 730.49, 730.5, 730.51, 731)
    expected_ages <- c(730, 730, 731, 731, 731)
    bmi <- 9.9 / 0.85^2

    expect_equal(
      value2zscore(bmi, ages, sex = "M", family = "who_gs", acronym = "bfa"),
      value2zscore(bmi, expected_ages, sex = "M", family = "who_gs",
                   acronym = "bfa")
    )
    expect_equal(
      zscore2value(-2, ages, sex = "M", family = "who_gs", acronym = "bfa"),
      zscore2value(-2, expected_ages, sex = "M", family = "who_gs",
                   acronym = "bfa")
    )
  }
)
