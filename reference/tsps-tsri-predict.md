# Fitted Values, Residuals, and Predictions from TSPS and TSRI Fits

[`fitted()`](https://rdrr.io/r/stats/fitted.values.html),
[`residuals()`](https://rdrr.io/r/stats/residuals.html), and
[`predict()`](https://rdrr.io/r/stats/predict.html) methods for the
two-stage predictor substitution and two-stage residual inclusion models
fitted by
[`tsps()`](https://remlapmot.github.io/OneSampleMR/reference/tsps.md)
and
[`tsri()`](https://remlapmot.github.io/OneSampleMR/reference/tsri.md).

## Usage

``` r
# S3 method for class 'tsps'
fitted(object, ...)

# S3 method for class 'tsri'
fitted(object, ...)

# S3 method for class 'tsps'
residuals(object, ...)

# S3 method for class 'tsri'
residuals(object, ...)

# S3 method for class 'tsps'
predict(object, newdata, type = c("response", "link"), ...)

# S3 method for class 'tsri'
predict(object, newdata, type = c("response", "link"), ...)
```

## Arguments

- object:

  a fitted model object of class `"tsps"` or `"tsri"`.

- ...:

  further arguments passed to or from other methods.

- newdata:

  an optional data frame in which to look for the instruments,
  covariates, and, for
  [`tsri()`](https://remlapmot.github.io/OneSampleMR/reference/tsri.md),
  the exposure. If omitted, the fitted values or linear predictors of
  the fitted model are returned.

- type:

  the type of prediction: `"response"` (the default) for the mean of the
  outcome, or `"link"` for the linear predictor of the second stage
  model.

## Value

A numeric vector.

## Details

The fitted values are those of the second stage model, evaluated at the
final GMM estimates of the first and second stage parameters. For
[`tsps()`](https://remlapmot.github.io/OneSampleMR/reference/tsps.md)
they are the fitted mean of the outcome given the predicted exposure
(and any covariates), and for
[`tsri()`](https://remlapmot.github.io/OneSampleMR/reference/tsri.md)
the fitted mean of the outcome given the exposure and the first stage
residual (and any covariates). The residuals are the outcome minus the
fitted values.

[`predict()`](https://rdrr.io/r/stats/predict.html) with `newdata`
applies the first stage coefficients to the instruments and covariates
in `newdata` to obtain the predicted exposure (for
[`tsps()`](https://remlapmot.github.io/OneSampleMR/reference/tsps.md))
or the first stage residual (for
[`tsri()`](https://remlapmot.github.io/OneSampleMR/reference/tsri.md),
which also requires the exposure in `newdata`), and then the second
stage model.

## Examples

``` r
set.seed(9)
n   <- 1000
Z   <- rbinom(n, 1, 0.5)
X   <- rbinom(n, 1, 0.7*Z + 0.2*(1 - Z))
m0  <- plogis(1 + 0.8*X - 0.39*Z)
Y   <- rbinom(n, 1, plogis(0.5*X + log(m0/(1 - m0))))
dat <- data.frame(Z, X, Y)
fit <- tsps(Y ~ X | Z, data = dat, link = "logit")
head(fitted(fit))
#> [1] 0.7464503 0.7464503 0.7464503 0.7464503 0.7464503 0.7464503
head(residuals(fit))
#> [1] 0.2535497 0.2535497 0.2535497 0.2535497 0.2535497 0.2535497
predict(fit, newdata = data.frame(Z = c(0, 1)))
#> [1] 0.7464503 0.8047337
predict(fit, newdata = data.frame(Z = c(0, 1)), type = "link")
#> [1] 1.079769 1.416147
```
