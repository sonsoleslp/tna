coarsen <- function(x, keep) {
  d <- as.data.frame(x)
  d[] <- lapply(d, function(col) ifelse(col %in% keep, "a", "b"))
  d
}

test_that("maat can be applied", {
  fine <- tna(engagement)
  coarse <- tna(coarsen(engagement, "Active"))
  expect_error(maat(fine, coarse, iter = 20), NA)
})

test_that("maat refuses a single alphabet", {
  model <- tna(engagement)
  expect_error(maat(model, iter = 20), "at least two models")
})

test_that("maat refuses alphabets of the same size", {
  model <- tna(engagement)
  expect_error(maat(model, model, iter = 20), "differ in their number")
})

test_that("maat refuses retention fractions above 0.4", {
  fine <- tna(engagement)
  coarse <- tna(coarsen(engagement, "Active"))
  expect_error(
    maat(fine, coarse, fractions = c(0.4, 0.8), iter = 20),
    "0, 0.4"
  )
})

test_that("effective alphabet size matches its definition", {
  # internals, so reached explicitly: this must pass against the installed
  # package as well as against the sources
  maat_d <- tna:::maat_d
  maat_unit_counts <- tna:::maat_unit_counts
  # D = sqrt(K(K-1)) for a uniform, fully connected matrix
  for (k in c(2L, 5L, 10L)) {
    expect_equal(maat_d(matrix(1, k, k)), sqrt(k * (k - 1)))
  }
  # and never exceeds K
  fine <- tna(engagement)
  cn <- maat_unit_counts(fine, seq_len(nrow(fine$data)))
  d <- maat_d(matrix(colSums(cn$units), cn$k, cn$k))
  expect_lte(d, cn$k)
})

test_that("the correction is the derived one", {
  # q95_true = q95_obs / sqrt(1 - n/N), with nothing fitted
  f <- c(0.1, 0.25, 0.4)
  expect_equal(tna:::maat_decontaminate(rep(1, 3), f * 100, 100),
               1 / sqrt(1 - f))
  expect_equal(tna:::maat_decontaminate(0.2, 0, 100), 0.2)
})

test_that("maat returns a usable table", {
  fine <- tna(engagement)
  coarse <- tna(coarsen(engagement, "Active"))
  a <- maat(fine, coarse, iter = 30)
  expect_s3_class(a, "tna_maat")
  expect_true(all(c("k", "d", "units_needed", "adequate") %in% names(a$table)))
  expect_true(all(a$table$units_lower <= a$table$units_needed))
  expect_true(all(a$table$units_needed <= a$table$units_upper))
  expect_equal(nrow(a$table), 2L)
})

test_that("maat reports the spread of realised data per resample", {
  r <- maat(tna(engagement), tna(coarsen(engagement, "Active")), iter = 30)
  expect_true(is.numeric(r$mass_cv) && length(r$mass_cv) == 1L)
  expect_gte(r$mass_cv, 0)
  # engagement's sequences are all the same length, so there is no spread
  expect_lt(r$mass_cv, 0.4)
})

test_that("maat warns when the units carry very unequal amounts of data", {
  set.seed(5)
  # 60 sequences whose usable lengths differ by orders of magnitude: the
  # shortest contribute one transition, the longest the full row
  w <- as.data.frame(matrix(sample(c("a", "b", "c"), 60 * 40, TRUE), 60, 40))
  keep <- pmax(2L, round(stats::rgamma(60, shape = 0.35, scale = 60)))
  for (i in seq_len(60)) {
    if (keep[i] < ncol(w)) w[i, (keep[i] + 1L):ncol(w)] <- NA
  }
  coarse <- w
  coarse[] <- lapply(coarse, function(x) ifelse(is.na(x), NA, ifelse(x == "a", "a", "bc")))
  expect_warning(
    maat(tna(w), tna(coarse), iter = 60),
    "vary too much in length"
  )
})
