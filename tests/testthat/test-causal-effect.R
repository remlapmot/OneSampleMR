# tests for causal_effect()

set.seed(123456)
n <- 1000
G1 <- rbinom(n, 2, 0.5)
G2 <- rbinom(n, 2, 0.3)
G3 <- rbinom(n, 2, 0.4)
U <- runif(n)
C <- runif(n)
X <- rbinom(n, 1, plogis(0.7 * G1 + G2 - G3 + U + C))
Y <- rbinom(n, 1, plogis(-2 + 0.5 * X + U + C))
X2 <- G1 - G3 + U + rnorm(n)
dat <- data.frame(G1, G2, G3, X, X2, Y, C)
f <- Y ~ X + C | G1 + G2 + G3 + C

values <- function(ce) as.vector(unclass(ce)[1, ])

test_that("causal_effect() agrees with the printed causal effect estimates", {
  skip_on_cran()
  for (m in c("gmm", "gmmalt")) {
    fit <- msmm(f, data = dat, estmethod = m)
    ce <- causal_effect(fit)
    expect_s3_class(ce, "causal_effect")
    expect_identical(rownames(ce), "X")
    expect_identical(attr(ce, "measure"), "Causal risk ratio")
    expect_equal(values(ce), as.vector(fit$crrci[1, ]))
  }
  for (m in c("tsls", "tslsalt")) {
    fit <- msmm(Y ~ X | G1 + G2 + G3, data = dat, estmethod = m)
    expect_equal(values(causal_effect(fit)), as.vector(fit$crrci[1, ]))
  }
  fit <- lsmm(f, data = dat)
  expect_identical(attr(causal_effect(fit), "measure"), "Causal odds ratio")
  expect_equal(values(causal_effect(fit)), as.vector(fit$corci[1, ]))
  for (l in c("identity", "logadd", "logmult", "logit")) {
    for (est in list(tsps, tsri)) {
      fit <- est(f, data = dat, link = l)
      expected <- fit$estci["X", ]
      if (l != "identity") {
        expected <- exp(expected)
      }
      expect_equal(values(causal_effect(fit)), as.vector(expected))
    }
  }
})

test_that("causal_effect() level and output", {
  skip_on_cran()
  fit <- tsps(f, data = dat, link = "logadd")
  ce90 <- causal_effect(fit, level = 0.9)
  ce95 <- causal_effect(fit)
  expect_identical(colnames(ce90), c("Estimate", "5 %", "95 %"))
  expect_true(ce90[1, 2] > ce95[1, 2] && ce90[1, 3] < ce95[1, 3])
  expect_equal(
    log(values(ce90)[2:3]),
    unname(confint(fit, "X", level = 0.9)[1, ])
  )
  expect_identical(attr(causal_effect(tsps(f, data = dat)), "measure"), "Causal effect")
  expect_output(print(ce95), "Causal risk ratio with 95% confidence interval")
  expect_error(causal_effect(fit, level = 95), "level must be")
  fit2 <- msmm(Y ~ X + X2 | G1 + G2 + G3, data = dat)
  expect_identical(rownames(causal_effect(fit2)), c("X", "X2"))
})
