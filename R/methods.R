#' Methods for Fitted Models
#'
#' Extract the estimated parameters, their variance-covariance matrix, Wald
#' confidence intervals, the number of observations, and the model formula
#' from models fitted by [msmm()], [lsmm()], [tsps()], and [tsri()].
#'
#' The parameters are those of the underlying GMM (or, for the `"tsls"` and
#' `"tslsalt"` methods of [msmm()], two-stage least squares) fit, on the
#' scale on which they are estimated. For example, the causal effect
#' parameter of [msmm()] is a log causal risk ratio and that of [lsmm()] a
#' log causal odds ratio. The exponentiated causal effect estimates are
#' available in the `crrci` (MSMM), `corci` (LSMM), and `estci` (TSPS and
#' TSRI) elements of the fitted objects, and are printed by their `print()`
#' and `summary()` methods.
#'
#' @param object a fitted model object of class `"msmm"`, `"lsmm"`,
#' `"tsps"`, or `"tsri"`.
#' @param parm a specification of which parameters are to be given
#' confidence intervals, either a vector of numbers or a vector of names. If
#' missing, all parameters are considered.
#' @param level the confidence level required.
#' @param ... further arguments passed to or from other methods.
#' @return `coef()` returns a named vector of the parameter estimates,
#' `vcov()` their variance-covariance matrix, `confint()` a matrix of Wald
#' confidence limits, `nobs()` the number of observations, and `formula()`
#' the model formula.
#' @examples
#' set.seed(123456)
#' n    <- 1000
#' G1   <- rbinom(n, 2, 0.5)
#' G2   <- rbinom(n, 2, 0.3)
#' G3   <- rbinom(n, 2, 0.4)
#' U    <- runif(n)
#' X    <- rbinom(n, 1, plogis(0.7*G1 + G2 - G3 + U))
#' Y    <- rbinom(n, 1, plogis(-2 + 0.5*X + U))
#' dat  <- data.frame(G1, G2, G3, X, Y)
#' fit  <- msmm(Y ~ X | G1 + G2 + G3, data = dat)
#' coef(fit)
#' vcov(fit)
#' confint(fit)
#' nobs(fit)
#' formula(fit)
#' @name OneSampleMR-methods
NULL

coef_fit <- function(object, ...) {
  stats::coef(object$fit)
}

vcov_fit <- function(object, ...) {
  v <- stats::vcov(object$fit)
  dimnames(v) <- list(names(stats::coef(object)), names(stats::coef(object)))
  v
}

nobs_fit <- function(object, ...) {
  if (inherits(object$fit, "gmm")) {
    object$fit$n
  } else {
    stats::nobs(object$fit)
  }
}

#' @rdname OneSampleMR-methods
#' @export
coef.msmm <- function(object, ...) coef_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
coef.lsmm <- function(object, ...) coef_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
coef.tsps <- function(object, ...) coef_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
coef.tsri <- function(object, ...) coef_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
vcov.msmm <- function(object, ...) vcov_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
vcov.lsmm <- function(object, ...) vcov_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
vcov.tsps <- function(object, ...) vcov_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
vcov.tsri <- function(object, ...) vcov_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
confint.msmm <- function(object, parm, level = 0.95, ...) {
  stats::confint.default(object, parm, level, ...)
}

#' @rdname OneSampleMR-methods
#' @export
confint.lsmm <- function(object, parm, level = 0.95, ...) {
  stats::confint.default(object, parm, level, ...)
}

#' @rdname OneSampleMR-methods
#' @export
confint.tsps <- function(object, parm, level = 0.95, ...) {
  stats::confint.default(object, parm, level, ...)
}

#' @rdname OneSampleMR-methods
#' @export
confint.tsri <- function(object, parm, level = 0.95, ...) {
  stats::confint.default(object, parm, level, ...)
}

#' @rdname OneSampleMR-methods
#' @export
nobs.msmm <- function(object, ...) nobs_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
nobs.lsmm <- function(object, ...) nobs_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
nobs.tsps <- function(object, ...) nobs_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @export
nobs.tsri <- function(object, ...) nobs_fit(object, ...)

#' @rdname OneSampleMR-methods
#' @param x a fitted model object of class `"msmm"`, `"lsmm"`, `"tsps"`,
#' or `"tsri"`.
#' @export
formula.msmm <- function(x, ...) x$formula

#' @rdname OneSampleMR-methods
#' @export
formula.lsmm <- function(x, ...) x$formula

#' @rdname OneSampleMR-methods
#' @export
formula.tsps <- function(x, ...) x$formula

#' @rdname OneSampleMR-methods
#' @export
formula.tsri <- function(x, ...) x$formula

#' Causal Effect Estimates
#'
#' Extract the estimated causal effect of each exposure, with its confidence
#' interval, from models fitted by [msmm()], [lsmm()], [tsps()], and
#' [tsri()], on the scale on which it is interpreted.
#'
#' For [msmm()] the causal effect is a causal risk ratio, for [lsmm()] a
#' causal odds ratio, and for [tsps()] and [tsri()] a causal risk ratio with
#' the `"logadd"` and `"logmult"` links, a causal odds ratio with the
#' `"logit"` link, and the causal effect on the scale of the outcome (a
#' causal risk difference for a binary outcome) with the `"identity"` link.
#' The ratios and their confidence limits are the exponentiated estimates and
#' Wald confidence limits of the corresponding parameters, which are
#' returned by [coef()] and [confint()]. For the `"tsls"` and `"tslsalt"`
#' methods of [msmm()] the confidence interval of the causal risk ratio is
#' obtained from the delta method standard error of the log causal risk
#' ratio, as described by Clarke et al. (2015).
#'
#' @param object a fitted model object of class `"msmm"`, `"lsmm"`,
#' `"tsps"`, or `"tsri"`.
#' @param level the confidence level required.
#' @param ... further arguments passed to or from other methods.
#' @return An object of class `"causal_effect"`, a matrix with one row for
#' each exposure and columns for the estimate and the lower and upper
#' confidence limits, with an attribute `"measure"` describing the causal
#' effect (e.g. `"Causal risk ratio"`). It has a `print()` method.
#' @references
#' Clarke PS, Palmer TM, Windmeijer F. Estimating structural
#' mean models with multiple instrumental variables using the
#' Generalised Method of Moments. Statistical Science, 2015, 30, 1,
#' 96-117. \doi{10.1214/14-STS503}
#' @examples
#' set.seed(123456)
#' n    <- 1000
#' G1   <- rbinom(n, 2, 0.5)
#' G2   <- rbinom(n, 2, 0.3)
#' G3   <- rbinom(n, 2, 0.4)
#' U    <- runif(n)
#' X    <- rbinom(n, 1, plogis(0.7*G1 + G2 - G3 + U))
#' Y    <- rbinom(n, 1, plogis(-2 + 0.5*X + U))
#' dat  <- data.frame(G1, G2, G3, X, Y)
#' causal_effect(msmm(Y ~ X | G1 + G2 + G3, data = dat))
#' causal_effect(lsmm(Y ~ X | G1 + G2 + G3, data = dat), level = 0.9)
#' causal_effect(tsri(Y ~ X | G1 + G2 + G3, data = dat, link = "logit"))
#' @export
causal_effect <- function(object, level = 0.95, ...) {
  UseMethod("causal_effect")
}

#' @rdname causal_effect
#' @export
causal_effect.msmm <- function(object, level = 0.95, ...) {
  if (object$estmethod %in% c("tsls", "tslsalt")) {
    # delta method for the log causal risk ratio from the coefficient of the
    # transformed exposure
    b <- stats::coef(object)[["exposure"]]
    se <- sqrt(stats::vcov(object)["exposure", "exposure"]) / abs(b)
    logcrr <- if (object$estmethod == "tsls") log(-1 / b) else log(-b)
    names(logcrr) <- rownames(object$crrci)
    causal_effect_table(logcrr, se, level, TRUE, "Causal risk ratio")
  } else {
    exposures <- rownames(object$crrci)
    causal_effect_from_coef(object, exposures, level, TRUE, "Causal risk ratio")
  }
}

#' @rdname causal_effect
#' @export
causal_effect.lsmm <- function(object, level = 0.95, ...) {
  exposures <- rownames(object$corci)
  causal_effect_from_coef(object, exposures, level, TRUE, "Causal odds ratio")
}

#' @rdname causal_effect
#' @export
causal_effect.tsps <- function(object, level = 0.95, ...) {
  causal_effect_twostage(object, level)
}

#' @rdname causal_effect
#' @export
causal_effect.tsri <- function(object, level = 0.95, ...) {
  causal_effect_twostage(object, level)
}

causal_effect_twostage <- function(object, level) {
  exposure <- object$model_info$exposure
  measure <- switch(
    object$link,
    identity = "Causal effect",
    logadd = "Causal risk ratio",
    logmult = "Causal risk ratio",
    logit = "Causal odds ratio"
  )
  causal_effect_from_coef(
    object,
    exposure,
    level,
    object$link != "identity",
    measure
  )
}

causal_effect_from_coef <- function(object, pars, level, eform, measure) {
  est <- stats::coef(object)[pars]
  se <- sqrt(diag(stats::vcov(object))[pars])
  causal_effect_table(est, se, level, eform, measure)
}

causal_effect_table <- function(est, se, level, eform, measure) {
  if (!is.numeric(level) || length(level) != 1 || level <= 0 || level >= 1) {
    stop("level must be a single number between 0 and 1.", call. = FALSE)
  }
  z <- stats::qnorm(1 - (1 - level) / 2)
  out <- cbind(est, est - z * se, est + z * se)
  if (eform) {
    out <- exp(out)
  }
  pct <- paste(format(100 * c((1 - level) / 2, 1 - (1 - level) / 2), trim = TRUE, digits = 3), "%")
  dimnames(out) <- list(names(est), c("Estimate", pct))
  structure(out, class = "causal_effect", measure = measure, level = level)
}

#' @rdname causal_effect
#' @param x an object of class `"causal_effect"`.
#' @param digits the number of significant digits to use when printing.
#' @export
print.causal_effect <- function(x, digits = max(3, getOption("digits") - 3), ...) {
  cat(
    "\n", attr(x, "measure"), " with ", 100 * attr(x, "level"),
    "% confidence interval:\n",
    sep = ""
  )
  print(unclass(x)[, , drop = FALSE], digits = digits, ...)
  cat("\n")
  invisible(x)
}
