# tests of the input checks and their error messages

set.seed(20261210)
n <- 500
z1 <- rbinom(n, 2, 0.3)
z2 <- rbinom(n, 2, 0.4)
w <- rnorm(n)
u <- rnorm(n)
x <- 0.5 * z1 + 0.4 * z2 + u + rnorm(n)
x2 <- 0.3 * z1 - 0.2 * z2 + u + rnorm(n)
y <- rbinom(n, 1, plogis(-1 + 0.3 * x + u))
dat <- data.frame(y, x, x2, w, z1, z2)
dat$f <- factor(sample(c("a", "b"), n, TRUE))
dat$ch <- as.character(dat$y)

estimators <- list(msmm = msmm, lsmm = lsmm, tsps = tsps, tsri = tsri)

test_that("The fitting functions check their inputs", {
  for (est in estimators) {
    expect_error(est(y ~ x, data = dat), "must specify the instruments")
    expect_error(est("y ~ x | z1", data = dat), "formula must be a formula")
    expect_error(est(y ~ x, x ~ z1, data = dat), "one-sided formula")
    expect_error(est(y ~ x | z1, data = as.list(dat)), "data must be a data frame")
    expect_error(est(y ~ x | zz, data = dat), "not found in data: zz")
    expect_error(est(y ~ x + x2 | z1, data = dat), "at least as many instruments")
    expect_error(est(y ~ x | x, data = dat), "At least one exposure")
    expect_error(est(ch ~ x | z1, data = dat), "outcome must be numeric")
    expect_error(est(y ~ f | z1, data = dat), "exposure f must be numeric")
    expect_error(est(y ~ x | z1, data = dat, t0 = c("a", "b")), "t0 must be a numeric vector")
    expect_error(est(y ~ x | z1, data = dat[0, ]), "no observations")
    dat2 <- dat
    dat2$y <- NA
    expect_error(est(y ~ x | z1, data = dat2), "no observations")
  }
})

test_that("Instruments can be given in the instruments argument", {
  expect_s3_class(msmm(y ~ x, ~ z1 + z2, data = dat), "msmm")
})

test_that("ivxtile() and ivmw() check their inputs", {
  expect_error(ivxtile(y ~ x | z1), "data must be specified")
  expect_error(ivxtile(y ~ x, data = dat), "must specify the instruments")
  expect_error(
    ivxtile(y ~ x | z1, data = dat, estimator = "msmm"),
    "estimator must be a function"
  )
  expect_error(ivxtile(y ~ x | z1, data = dat, nq = 1), "nq must be")
  expect_error(ivxtile(y ~ x | z1, data = dat, nq = 2.5), "nq must be")
  expect_error(ivxtile(y ~ x | z1, data = dat[1:10, ], nq = 20), "nq must not")
  expect_error(ivxtile(y ~ x + x2 | z1 + z2, data = dat), "Only 1 exposure")
  expect_error(ivmw(y ~ x | z1, data = dat), "window, the number")
  expect_error(ivmw(y ~ x | z1, data = dat, window = 0), "window must be")
  expect_error(ivmw(y ~ x | z1, data = dat, window = "a"), "window must be")
  expect_error(ivmw(y ~ x | z1, data = dat, window = n + 1), "window must not")
  expect_error(ivmw(y ~ x | z1, data = dat, window = 400, step = 0), "step must be")
})

test_that("ivxtile() warns when the estimator fails in some groups", {
  failing <- function(formula, data, ...) {
    if (min(data$x) > 0) stop("deliberate failure")
    ivreg::ivreg(formula, data = data)
  }
  expect_warning(
    res <- ivxtile(y ~ x | z1, data = dat, estimator = failing, nq = 5),
    "failed in .* of the 5 quantile groups.*deliberate failure"
  )
  expect_true(anyNA(res$beta))
})

test_that("fsw() gives a clear error for unsupported models", {
  expect_error(fsw(lm(y ~ x, data = dat)), "requires an IV model")
})
