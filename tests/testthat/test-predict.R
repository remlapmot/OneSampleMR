# tests for fitted(), residuals(), and predict() for tsps and tsri

set.seed(20261210)
n <- 1000
z1 <- rbinom(n, 2, 0.3)
z2 <- rbinom(n, 2, 0.4)
w <- rnorm(n)
u <- rnorm(n)
x <- 0.5 * z1 + 0.4 * z2 + 0.3 * w + u + rnorm(n)
y <- rbinom(n, 1, plogis(-1 + 0.3 * x + 0.2 * w + u))
dat <- data.frame(y, x, w, z1, z2)
f <- y ~ x + w | z1 + z2 + w

test_that("fitted(), residuals(), and predict() are consistent", {
  skip_on_cran()
  for (l in c("identity", "logadd", "logmult", "logit")) {
    for (est in list(tsps, tsri)) {
      fit <- est(f, data = dat, link = l)
      expect_length(fitted(fit), n)
      expect_equal(residuals(fit), dat$y - fitted(fit))
      expect_equal(predict(fit), fitted(fit))
      expect_equal(predict(fit, newdata = dat), fitted(fit))
      expect_equal(
        predict(fit, newdata = dat, type = "link"),
        predict(fit, type = "link")
      )
    }
  }
})

test_that("Predictions agree with a direct computation", {
  skip_on_cran()
  stage1 <- lm(x ~ z1 + z2 + w, data = dat)
  fit <- tsps(f, data = dat, link = "logit")
  b <- coef(fit)
  eta <- drop(cbind(1, fitted(stage1), dat$w) %*% b[5:7])
  expect_equal(predict(fit, type = "link"), unname(eta), tolerance = 1e-6)
  expect_equal(fitted(fit), plogis(unname(eta)), tolerance = 1e-6)

  fit <- tsri(f, data = dat, link = "logadd")
  b <- coef(fit)
  eta <- drop(cbind(1, dat$x, residuals(stage1), dat$w) %*% b[5:8])
  expect_equal(predict(fit, type = "link"), unname(eta), tolerance = 1e-6)
  expect_equal(fitted(fit), exp(unname(eta)), tolerance = 1e-6)
})

test_that("predict() with newdata needs the right variables", {
  skip_on_cran()
  nd <- data.frame(z1 = 0:2, z2 = 0, w = 0)
  expect_length(predict(tsps(f, data = dat), newdata = nd), 3)
  expect_error(
    predict(tsri(f, data = dat), newdata = nd),
    "must contain the exposure"
  )
  expect_error(
    predict(tsps(f, data = dat), newdata = data.frame(z1 = 1)),
    "not found in newdata: z2, w"
  )
  expect_error(predict(tsps(f, data = dat), newdata = list(z1 = 1)), "data frame")
})
