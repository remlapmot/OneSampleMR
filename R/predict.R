#' Fitted Values, Residuals, and Predictions from TSPS and TSRI Fits
#'
#' `fitted()`, `residuals()`, and `predict()` methods for the two-stage
#' predictor substitution and two-stage residual inclusion models fitted by
#' [tsps()] and [tsri()].
#'
#' The fitted values are those of the second stage model, evaluated at the
#' final GMM estimates of the first and second stage parameters. For
#' [tsps()] they are the fitted mean of the outcome given the predicted
#' exposure (and any covariates), and for [tsri()] the fitted mean of the
#' outcome given the exposure and the first stage residual (and any
#' covariates). The residuals are the outcome minus the fitted values.
#'
#' `predict()` with `newdata` applies the first stage coefficients to the
#' instruments and covariates in `newdata` to obtain the predicted exposure
#' (for [tsps()]) or the first stage residual (for [tsri()], which also
#' requires the exposure in `newdata`), and then the second stage model.
#'
#' @param object a fitted model object of class `"tsps"` or `"tsri"`.
#' @param newdata an optional data frame in which to look for the
#' instruments, covariates, and, for [tsri()], the exposure. If omitted, the
#' fitted values or linear predictors of the fitted model are returned.
#' @param type the type of prediction: `"response"` (the default) for the
#' mean of the outcome, or `"link"` for the linear predictor of the second
#' stage model.
#' @param ... further arguments passed to or from other methods.
#' @return A numeric vector.
#' @examples
#' set.seed(9)
#' n   <- 1000
#' Z   <- rbinom(n, 1, 0.5)
#' X   <- rbinom(n, 1, 0.7*Z + 0.2*(1 - Z))
#' m0  <- plogis(1 + 0.8*X - 0.39*Z)
#' Y   <- rbinom(n, 1, plogis(0.5*X + log(m0/(1 - m0))))
#' dat <- data.frame(Z, X, Y)
#' fit <- tsps(Y ~ X | Z, data = dat, link = "logit")
#' head(fitted(fit))
#' head(residuals(fit))
#' predict(fit, newdata = data.frame(Z = c(0, 1)))
#' predict(fit, newdata = data.frame(Z = c(0, 1)), type = "link")
#' @name tsps-tsri-predict
NULL

#' @rdname tsps-tsri-predict
#' @export
fitted.tsps <- function(object, ...) object$fitted.values

#' @rdname tsps-tsri-predict
#' @export
fitted.tsri <- function(object, ...) object$fitted.values

#' @rdname tsps-tsri-predict
#' @export
residuals.tsps <- function(object, ...) object$residuals

#' @rdname tsps-tsri-predict
#' @export
residuals.tsri <- function(object, ...) object$residuals

#' @rdname tsps-tsri-predict
#' @export
predict.tsps <- function(
  object,
  newdata,
  type = c("response", "link"),
  ...
) {
  type <- match.arg(type)
  predict_twostage(object, newdata, type, "tsps")
}

#' @rdname tsps-tsri-predict
#' @export
predict.tsri <- function(
  object,
  newdata,
  type = c("response", "link"),
  ...
) {
  type <- match.arg(type)
  predict_twostage(object, newdata, type, "tsri")
}

# Linear predictor of the second stage model of tsps() or tsri() at the
# parameters theta (the first stage parameters followed by the second stage
# parameters).
twostage_eta <- function(theta, Zstage1, xvec, covs, method) {
  k1 <- ncol(Zstage1)
  linearpredictor <- drop(Zstage1 %*% theta[1:k1])
  theta2 <- theta[-(1:k1)]
  if (method == "tsps") {
    eta <- theta2[1] + theta2[2] * linearpredictor
    ncausal <- 2
  } else {
    eta <- theta2[1] +
      theta2[2] * xvec +
      theta2[3] * (xvec - linearpredictor)
    ncausal <- 3
  }
  if (ncol(covs) > 0) {
    eta <- eta + drop(covs %*% theta2[-seq_len(ncausal)])
  }
  unname(eta)
}

twostage_linkinv <- function(eta, link) {
  switch(
    link,
    identity = eta,
    logadd = exp(eta),
    logmult = exp(eta),
    logit = stats::plogis(eta)
  )
}

predict_twostage <- function(object, newdata, type, method) {
  if (missing(newdata) || is.null(newdata)) {
    eta <- object$linear.predictors
  } else {
    if (!is.data.frame(newdata)) {
      stop("newdata must be a data frame.", call. = FALSE)
    }
    info <- object$model_info
    needed <- all.vars(info$terms_z)
    if (method == "tsri") {
      needed <- c(needed, all.vars(info$terms_x))
    }
    absent <- setdiff(unique(needed), names(newdata))
    if (length(absent) > 0) {
      stop(
        "The following variables were not found in newdata: ",
        paste(absent, collapse = ", "),
        ".",
        if (method == "tsri") {
          " For tsri() newdata must contain the exposure as well as the instruments and any covariates."
        },
        call. = FALSE
      )
    }
    mfz <- stats::model.frame(
      info$terms_z,
      newdata,
      xlev = info$xlevels,
      na.action = stats::na.pass
    )
    Z <- stats::model.matrix(info$terms_z, mfz, info$contrasts)
    Zstage1 <- Z[,
      c("(Intercept)", info$instruments, info$covariates),
      drop = FALSE
    ]
    covs <- Z[, info$covariates, drop = FALSE]
    xvec <- NULL
    if (method == "tsri") {
      mfx <- stats::model.frame(
        info$terms_x,
        newdata,
        xlev = info$xlevels,
        na.action = stats::na.pass
      )
      xvec <- stats::model.matrix(info$terms_x, mfx, info$contrasts)[,
        info$exposure
      ]
    }
    eta <- twostage_eta(stats::coef(object), Zstage1, xvec, covs, method)
  }
  if (type == "link") {
    eta
  } else {
    twostage_linkinv(eta, object$link)
  }
}
