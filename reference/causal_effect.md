# Causal Effect Estimates

Extract the estimated causal effect of each exposure, with its
confidence interval, from models fitted by
[`msmm()`](https://remlapmot.github.io/OneSampleMR/reference/msmm.md),
[`lsmm()`](https://remlapmot.github.io/OneSampleMR/reference/lsmm.md),
[`tsps()`](https://remlapmot.github.io/OneSampleMR/reference/tsps.md),
and
[`tsri()`](https://remlapmot.github.io/OneSampleMR/reference/tsri.md),
on the scale on which it is interpreted.

## Usage

``` r
causal_effect(object, level = 0.95, ...)

# S3 method for class 'msmm'
causal_effect(object, level = 0.95, ...)

# S3 method for class 'lsmm'
causal_effect(object, level = 0.95, ...)

# S3 method for class 'tsps'
causal_effect(object, level = 0.95, ...)

# S3 method for class 'tsri'
causal_effect(object, level = 0.95, ...)

# S3 method for class 'causal_effect'
print(x, digits = max(3, getOption("digits") - 3), ...)
```

## Arguments

- object:

  a fitted model object of class `"msmm"`, `"lsmm"`, `"tsps"`, or
  `"tsri"`.

- level:

  the confidence level required.

- ...:

  further arguments passed to or from other methods.

- x:

  an object of class `"causal_effect"`.

- digits:

  the number of significant digits to use when printing.

## Value

An object of class `"causal_effect"`, a matrix with one row for each
exposure and columns for the estimate and the lower and upper confidence
limits, with an attribute `"measure"` describing the causal effect (e.g.
`"Causal risk ratio"`). It has a
[`print()`](https://rdrr.io/r/base/print.html) method.

## Details

For
[`msmm()`](https://remlapmot.github.io/OneSampleMR/reference/msmm.md)
the causal effect is a causal risk ratio, for
[`lsmm()`](https://remlapmot.github.io/OneSampleMR/reference/lsmm.md) a
causal odds ratio, and for
[`tsps()`](https://remlapmot.github.io/OneSampleMR/reference/tsps.md)
and
[`tsri()`](https://remlapmot.github.io/OneSampleMR/reference/tsri.md) a
causal risk ratio with the `"logadd"` and `"logmult"` links, a causal
odds ratio with the `"logit"` link, and the causal effect on the scale
of the outcome (a causal risk difference for a binary outcome) with the
`"identity"` link. The ratios and their confidence limits are the
exponentiated estimates and Wald confidence limits of the corresponding
parameters, which are returned by
[`coef()`](https://rdrr.io/r/stats/coef.html) and
[`confint()`](https://rdrr.io/r/stats/confint.html). For the `"tsls"`
and `"tslsalt"` methods of
[`msmm()`](https://remlapmot.github.io/OneSampleMR/reference/msmm.md)
the confidence interval of the causal risk ratio is obtained from the
delta method standard error of the log causal risk ratio, as described
by Clarke et al. (2015).

## References

Clarke PS, Palmer TM, Windmeijer F. Estimating structural mean models
with multiple instrumental variables using the Generalised Method of
Moments. Statistical Science, 2015, 30, 1, 96-117.
[doi:10.1214/14-STS503](https://doi.org/10.1214/14-STS503)

## Examples

``` r
set.seed(123456)
n    <- 1000
G1   <- rbinom(n, 2, 0.5)
G2   <- rbinom(n, 2, 0.3)
G3   <- rbinom(n, 2, 0.4)
U    <- runif(n)
X    <- rbinom(n, 1, plogis(0.7*G1 + G2 - G3 + U))
Y    <- rbinom(n, 1, plogis(-2 + 0.5*X + U))
dat  <- data.frame(G1, G2, G3, X, Y)
causal_effect(msmm(Y ~ X | G1 + G2 + G3, data = dat))
#> 
#> Causal risk ratio with 95% confidence interval:
#>   Estimate  2.5 % 97.5 %
#> X    1.569 0.6913   3.56
#> 
causal_effect(lsmm(Y ~ X | G1 + G2 + G3, data = dat), level = 0.9)
#> 
#> Causal odds ratio with 90% confidence interval:
#>   Estimate    5 %  95 %
#> X    1.478 0.7885 2.771
#> 
causal_effect(tsri(Y ~ X | G1 + G2 + G3, data = dat, link = "logit"))
#> 
#> Causal odds ratio with 95% confidence interval:
#>   Estimate  2.5 % 97.5 %
#> X    1.471 0.6974  3.104
#> 
```
