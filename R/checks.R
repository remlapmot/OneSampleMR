# Input checks shared by msmm(), lsmm(), tsps(), tsri(), ivxtile(), and
# ivmw(), so that users get informative error messages rather than errors
# from deep inside the estimation code.

# Checks of the arguments, run before the model frame is constructed.
check_iv_args <- function(formula, instruments = NULL, data = NULL, t0 = NULL) {
  if (!inherits(formula, "formula")) {
    stop(
      "formula must be a formula, e.g. y ~ x | z1 + z2.",
      call. = FALSE
    )
  }
  if (is.null(instruments)) {
    if (length(Formula::as.Formula(formula))[2L] < 2L) {
      stop(
        "formula must specify the instruments after a vertical bar, ",
        "e.g. y ~ x | z1 + z2, or the instruments must be given in the ",
        "instruments argument.",
        call. = FALSE
      )
    }
  } else if (!inherits(instruments, "formula") || length(instruments) != 2L) {
    stop(
      "instruments must be a one-sided formula, e.g. ~ z1 + z2.",
      call. = FALSE
    )
  }
  if (!is.null(data)) {
    if (!is.data.frame(data)) {
      stop("data must be a data frame.", call. = FALSE)
    }
    vars <- all.vars(formula)
    if (!is.null(instruments)) {
      vars <- c(vars, all.vars(instruments))
    }
    vars <- setdiff(unique(vars), ".")
    absent <- vars[
      !(vars %in% names(data)) &
        !vapply(vars, exists, logical(1), envir = environment(formula))
    ]
    if (length(absent) > 0) {
      stop(
        "The following variables in the formula were not found in data: ",
        paste(absent, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  if (!is.null(t0) && !is.numeric(t0)) {
    stop("t0 must be a numeric vector.", call. = FALSE)
  }
  invisible(NULL)
}

# Checks of the model frame and the exposures and instruments, run after the
# model frame and model matrices are constructed.
check_iv_data <- function(mf, formula, exposurenames, instrumentnames) {
  if (nrow(mf) == 0) {
    stop(
      "There are no observations with complete data on the variables in ",
      "the model.",
      call. = FALSE
    )
  }
  y <- stats::model.response(mf)
  if (!is.numeric(y) && !is.logical(y)) {
    stop("The outcome must be numeric.", call. = FALSE)
  }
  xterms <- attr(stats::terms(formula, rhs = 1), "term.labels")
  zterms <- attr(stats::terms(formula, lhs = 0, rhs = 2), "term.labels")
  for (v in setdiff(xterms, zterms)) {
    if (v %in% names(mf) && !is.numeric(mf[[v]]) && !is.logical(mf[[v]])) {
      stop(
        "The exposure ",
        v,
        " must be numeric; factor and character exposures are not ",
        "supported.",
        call. = FALSE
      )
    }
  }
  if (length(exposurenames) == 0) {
    stop(
      "At least one exposure (a variable in the exposure part but not ",
      "the instrument part of the formula) must be specified.",
      call. = FALSE
    )
  }
  if (length(instrumentnames) < length(exposurenames)) {
    stop(
      "There must be at least as many instruments as exposures.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

# Check that x is a single whole number of at least min.
check_count <- function(x, name, min) {
  if (
    !is.numeric(x) ||
      length(x) != 1 ||
      is.na(x) ||
      x != round(x) ||
      x < min
  ) {
    stop(
      name,
      " must be a single whole number of at least ",
      min,
      ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}
