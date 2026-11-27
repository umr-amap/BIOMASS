#' Define a height-diameter model from a published equation
#'
#' Creates a height-diameter model from a published equation, which can be
#' used in place of a model fitted with [modelHD()] in [retrieveH()],
#' [predictHeight()] and [AGBmonteCarlo()] (`HDmodel`).
#'
#' @param formula One-sided formula giving tree height (m) as a function of
#'   diameter `D` (cm) and the parameters, e.g. `~ a * D^b / (k + D^b)`
#' @param parameters Named numeric vector, or named list, of parameter values.
#'   Or a data frame or matrix with one named column per parameter and one row
#'   per set of parameter values, e.g. posterior draws, to propagate the
#'   uncertainty in the parameters
#' @param sigma Residual standard deviation of the model. On the log scale if
#'   `link = "log"`, otherwise in m. A single value, or one value per row of
#'   `parameters`
#' @param link `"log"` (default) if the residual error is log-normal, with
#'   `formula` giving the median height, or `"identity"` if the residual error
#'   is normal, with `formula` giving the mean height
#' @param name (optional) Name of the model, e.g. its reference
#'
#' @details
#' Predictions without error, from [retrieveH()] or
#' `predictHeight(err = FALSE)`, are the mean height. With `link = "log"`,
#' this is the median given by `formula` multiplied by `exp(sigma^2 / 2)`
#' (Baskerville correction), as for the log models of [modelHD()].
#'
#' With error propagation, `predictHeight(err = TRUE)` and [AGBmonteCarlo()],
#' heights are drawn from the residual error distribution around `formula`.
#' With one set of `parameters`, parameter uncertainty is not propagated.
#'
#' If `parameters` has several rows, each is a set of parameter values, e.g. a
#' posterior draw. With error propagation, each iteration uses one set for
#' all trees, so that the uncertainty in the parameters is propagated as well
#' as the residual error. If there are at least as many sets as iterations
#' the first sets are used, in order, otherwise sets are resampled.
#' Predictions without error are the mean over the sets.
#'
#' @return An object of class `"customHD"`: a list with `formula`,
#'   `parameters` (the mean of each parameter), `sigma` and `RSE` (the mean
#'   `sigma`), `link`, `name`, and `param_sets`, a data frame with one row per
#'   set of parameter values, including `sigma`
#'
#' @seealso [modelHD()], [retrieveH()]
#'
#' @export
#'
#' @examples
#' # Martinez-Cano et al. (2019), Barro Colorado Island, Panama
#' mod <- customHD(~ a * D^b / (k + D^b),
#'   parameters = c(a = 57.1, b = 0.73, k = 21.79),
#'   sigma = 0.181, link = "log", name = "Martinez-Cano et al. (2019)")
#' retrieveH(D = c(10, 50, 100), model = mod)
#'
#' # Several sets of parameter values, e.g. posterior draws
#' sets <- data.frame(a = c(56, 57.1, 58), b = c(0.72, 0.73, 0.74), k = 21.79)
#' mod_sets <- customHD(~ a * D^b / (k + D^b), parameters = sets, sigma = 0.181)
#' retrieveH(D = c(10, 50, 100), model = mod_sets)
customHD <- function(formula, parameters, sigma, link = c("log", "identity"),
  name = NULL) {
  link <- match.arg(link)
  if (!inherits(formula, "formula") || length(formula) != 2) {
    stop("`formula` must be a one-sided formula, e.g. ~ a * D^b")
  }
  # One row per set of parameter values
  if (is.matrix(parameters) || is.data.frame(parameters)) {
    sets <- as.data.frame(parameters)
  } else {
    parameters <- unlist(parameters)
    if (!is.numeric(parameters) || is.null(names(parameters)) ||
      any(names(parameters) == "")) {
      stop("`parameters` must be a named numeric vector or named list, or a data frame with one row per set of parameter values")
    }
    sets <- as.data.frame(as.list(parameters))
    names(sets) <- names(parameters)
  }
  if (nrow(sets) < 1 || is.null(names(sets)) || any(names(sets) == "") ||
    !all(vapply(sets, is.numeric, logical(1))) || anyNA(sets)) {
    stop("`parameters` must be a named numeric vector or named list, or a data frame with one row per set of parameter values")
  }
  sets$sigma <- NULL
  vars <- all.vars(formula)
  if (!"D" %in% vars) {
    stop("`formula` must include the diameter `D`")
  }
  if (!all(vars %in% c("D", names(sets)))) {
    stop("Variables in `formula` must be `D` or names of `parameters`: ",
      paste(setdiff(vars, c("D", names(sets))), collapse = ", "))
  }
  if (!is.numeric(sigma) || !length(sigma) %in% c(1, nrow(sets)) ||
    anyNA(sigma) || any(sigma < 0)) {
    stop("`sigma` must be a single number >= 0, or one for each set of parameter values")
  }
  rownames(sets) <- NULL
  param_sets <- cbind(sets, sigma = sigma)
  structure(
    list(formula = formula, parameters = colMeans(sets), sigma = mean(sigma),
      link = link, name = name, RSE = mean(sigma), param_sets = param_sets),
    class = "customHD")
}

# Sets of parameter values of a customHD model, one row per set, including
# `sigma`. Models created before `param_sets` was added have one set
customHDsets <- function(model) {
  if (!is.null(model$param_sets)) {
    return(model$param_sets)
  }
  cbind(as.data.frame(as.list(model$parameters)), sigma = model$sigma)
}

# Height from a customHD model for a vector or matrix of diameters `D`: the
# median (log link) or mean (identity link) height, without error. `sets` is
# one row of parameter values, or one row per column of the matrix `D`
customHDpred <- function(model, D, sets = customHDsets(model)[1, , drop = FALSE]) {
  par <- as.list(sets[, setdiff(names(sets), "sigma"), drop = FALSE])
  if (is.matrix(D) && nrow(sets) == ncol(D) && ncol(D) > 1) {
    par <- lapply(par, function(p) matrix(p, nrow = nrow(D), ncol = ncol(D), byrow = TRUE))
  } else if (nrow(sets) != 1) {
    stop("`sets` must have one row, or one row per column of `D`")
  }
  out <- eval(model$formula[[2]], c(list(D = D), par))
  if (is.matrix(D)) {
    out <- matrix(out, nrow = nrow(D), ncol = ncol(D), dimnames = dimnames(D))
  }
  out
}

#' @export
print.customHD <- function(x, ...) {
  cat("Custom height-diameter model",
    if (!is.null(x$name)) paste0(": ", x$name), "\n", sep = "")
  cat("  H =", deparse(x$formula[[2]]), "\n")
  n_set <- nrow(customHDsets(x))
  cat("  parameters:", paste(names(x$parameters), signif(x$parameters, 4),
    sep = " = ", collapse = ", "),
    if (n_set > 1) paste0("(mean of ", n_set, " sets of values)"), "\n")
  cat("  residual error:", if (x$link == "log") "log-normal" else "normal",
    "with sigma =", signif(x$sigma, 4), "\n")
  invisible(x)
}
