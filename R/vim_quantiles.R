#' Quantile predictions from a fitted TabICL 2.2 regressor
#'
#' `vim_predict_quantiles()` returns the raw predictive quantiles of a trained
#' `regr.tabicl2` learner. Predictors are encoded exactly as in
#' `learner$predict()`: the training-time factor schema and input type stored in
#' the fitted model are reused, and rows are kept in the order of `newdata`.
#' The fitted learner is not modified.
#'
#' TabICL reports its raw quantiles at the probability levels `j / (m + 1)` for
#' `j = 1, ..., m`, where `m` is the number of quantile columns. Use
#' [vim_quantile_draw()] to turn these quantiles into draws.
#'
#' @param learner A trained `regr.tabicl2` learner, for example from
#'   `make_vim_learner("tabicl2", "regr")`.
#' @param newdata A data.frame or data.table with the training predictors. Extra
#'   columns are ignored. Factor levels are matched against the training schema;
#'   unknown levels are encoded as missing, as during ordinary prediction.
#'
#' @return A numeric matrix with one row per row of `newdata` and one column per
#'   TabICL quantile level. A constant training response yields two identical columns.
#'
#' @seealso [vim_quantile_draw()], [tabiclImpute()]
#' @export
#' @examples
#' \dontrun{
#' learner <- make_vim_learner("tabicl2", "regr")
#' learner$train(mlr3::tsk("mtcars"))
#' quantiles <- vim_predict_quantiles(learner, mtcars[, setdiff(names(mtcars), "mpg")])
#' draws <- vim_quantile_draw(quantiles, stats::runif(nrow(quantiles)))
#' }
vim_predict_quantiles <- function(learner, newdata) {
  if (!inherits(learner, "LearnerRegr") || !identical(learner$id, "regr.tabicl2"))
    stop("learner must be a trained regr.tabicl2 learner")
  model <- learner$model
  if (is.null(model)) stop("learner must be trained before predicting quantiles")
  if (inherits(newdata, "Task")) {
    if (is.null(model$features))
      stop("learner must be a trained regr.tabicl2 learner")
    newdata <- as.data.frame(newdata$data(cols = model$features))
  } else if (!is.data.frame(newdata)) {
    stop("newdata must be a data.frame or data.table")
  }

  n <- nrow(newdata)
  if (!is.null(model$constant)) {
    return(matrix(as.numeric(model$constant), nrow = n, ncol = 2L))
  }
  if (is.null(model$estimator) || is.null(model$features))
    stop("learner must be a trained regr.tabicl2 learner")
  missing_features <- setdiff(model$features, names(newdata))
  if (length(missing_features))
    stop("newdata is missing required features: ",
         paste(missing_features, collapse = ", "))

  # Match .tabicl_predict(): same features, encoding, input type and row order.
  input_type <- if (is.null(model$input_type)) "matrix" else model$input_type
  x <- .tabicl_input(as.data.frame(newdata)[, model$features, drop = FALSE],
                     model$encoding, input_type, isTRUE(model$python_input))
  q <- model$estimator$predict(x, output_type = "raw_quantiles")

  # TabICL's sklearn wrapper returns (n_samples, n_quantiles); a single
  # ensemble member may still expose the upstream (1, n_samples, n_quantiles).
  if (is.list(q) && !is.data.frame(q) && length(q) == 1L) q <- q[[1L]]
  if (is.array(q) && length(dim(q)) == 3L) {
    if (dim(q)[1L] != 1L)
      stop("Invalid TabICL2 predictive quantiles: expected a numeric matrix")
    dim(q) <- dim(q)[-1L]
  }
  if (!is.array(q) || length(dim(q)) != 2L)
    stop("Invalid TabICL2 predictive quantiles: expected a numeric matrix")
  q <- as.matrix(q)
  if (!is.numeric(q) || nrow(q) != n || ncol(q) < 2L || any(!is.finite(q)))
    stop("Invalid TabICL2 predictive quantiles: expected one finite quantile ",
         "row per observation")
  storage.mode(q) <- "double"
  q
}

#' Draw from TabICL predictive quantiles
#'
#' Interpolates the inverse distribution function implied by raw TabICL
#' quantiles. The columns of `q` are assumed to lie on the probability grid
#' `j / (m + 1)`, `j = 1, ..., m`. Each draw is linearly interpolated between
#' neighbouring grid points; draws below the first or above the last grid point
#' are clamped to the first or last quantile, respectively.
#'
#' @param q A numeric matrix of predictive quantiles with one row per
#'   observation, as returned by [vim_predict_quantiles()]. A numeric vector is
#'   treated as a single row.
#' @param u A numeric vector of probabilities in `[0, 1]`, one value per row of `q`.
#'
#' @return A numeric vector with one draw per row of `q`.
#'
#' @seealso [vim_predict_quantiles()]
#' @export
#' @examples
#' q <- matrix(rep(c(0, 1, 2, 3), each = 3), nrow = 3)
#' vim_quantile_draw(q, c(0, 0.5, 1))
vim_quantile_draw <- function(q, u) {
  if (is.null(dim(q))) {
    if (!is.numeric(q) || !length(q))
      stop("q must be a numeric matrix of quantiles")
    q <- matrix(q, nrow = 1L)
  }
  if (!is.matrix(q) || !is.numeric(q) || ncol(q) < 2L)
    stop("q must be a numeric matrix of quantiles")
  if (any(!is.finite(q)))
    stop("q must contain only finite quantiles")
  if (!is.numeric(u) || anyNA(u) || any(!is.finite(u)) || any(u < 0 | u > 1))
    stop("u must contain probabilities in [0, 1]")

  n <- nrow(q)
  m <- ncol(q)
  if (length(u) != n)
    stop("Supply one value per row of quantiles")
  if (m > 1L && any(q[, -1L, drop = FALSE] < q[, -m, drop = FALSE]))
    stop("quantiles must be non-decreasing within each row")
  if (m < 2L) stop("At least two quantiles are required")

  # pos is in [1, m]; clamping implements the flat tails at both ends.
  pos <- pmin(pmax(u * (m + 1), 1), m)
  lo <- floor(pos)
  hi <- pmin(lo + 1L, m)
  frac <- pos - lo
  rows <- seq_len(n)
  as.numeric(q[cbind(rows, lo)] + frac * (q[cbind(rows, hi)] - q[cbind(rows, lo)]))
}
