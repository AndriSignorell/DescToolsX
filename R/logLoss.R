#' Log Loss
#'
#' Computes the logarithmic loss (cross-entropy loss) for binary
#' probabilistic predictions.
#'
#' @details
#' Log loss is defined as
#'
#' \deqn{LL = -\frac{1}{n}\sum_{i=1}^n
#'   \left[y_i \log(\hat p_i) + (1-y_i)\log(1-\hat p_i)\right],}{
#'   LL = -mean(y * log(p) + (1-y) * log(1-p))}
#'
#' where \eqn{y_i \in \{0,1\}} and \eqn{\hat p_i} is the predicted
#' probability of the positive class. Lower values indicate better
#' probabilistic predictions; a perfect model has log loss 0.
#'
#' Before taking logarithms the predictions are clipped into the closed
#' interval \eqn{[\epsilon, 1-\epsilon]}, so that a prediction of exactly 0
#' or 1 contributes a finite penalty of at most \eqn{-\log(\epsilon)}
#' (about 36.0 for the default `eps`) instead of `Inf`.
#'
#' Being the negative Bernoulli log-likelihood per observation, log loss
#' equals `deviance(fit) / (2 * n)` for a binomial `glm` fitted to
#' ungrouped data. Methods for fitted models are provided by the package
#' \pkg{alloy}.
#'
#' @param x a numeric vector containing predicted probabilities in
#'   \eqn{[0,1]}.
#' @param ref numeric or logical vector containing the observed binary
#'   outcomes (0/1), the reference the predictions are scored against.
#'   Factors are not accepted, as the choice of the positive level would
#'   have to be guessed.
#' @param ... further arguments passed to methods.
#' @param eps Numeric scalar in \eqn{(0, 0.5)} used to clip probabilities
#'   away from 0 and 1. Defaults to `.Machine$double.eps`.
#'
#' @return A numeric scalar containing the log loss.
#'
#' @examples
#' resp <- c(0, 0, 1, 1)
#' pred <- c(0.1, 0.4, 0.35, 0.8)
#' logLoss(pred, resp)
#'
#' # a confidently wrong prediction is capped by eps
#' logLoss(c(1, 0), c(0, 1), eps = 1e-6)
#'
#' @family model.metrics
#' @concept model-evaluation
#' @concept calibration
#' @concept classification
#' @export
logLoss <- function(x, ...) {
  UseMethod("logLoss")
}


#' @rdname logLoss
#' @export
logLoss.default <- function(x, ref, eps = .Machine$double.eps, ...) {

  if (missing(ref))
    stop("'ref' must be provided for the default method.", call. = FALSE)

  pred <- x
  resp <- ref

  # --- validate resp / pred --------------------------------------------
  nmResp <- "'ref'"
  nmPred <- "'x'"

  if (length(resp) != length(pred))
    stop(nmResp, " and ", nmPred, " must have the same length.")

  if (!length(resp))
    stop(nmResp, " and ", nmPred, " must not be empty.")

  if (!is.numeric(resp) && !is.logical(resp))
    stop(nmResp, " must be a numeric or logical vector of 0/1 values ",
         "(convert factors explicitly).")

  if (!is.numeric(pred))
    stop(nmPred, " must be numeric.")

  if (anyNA(resp) || anyNA(pred))
    stop(nmResp, " and ", nmPred, " must not contain missing values.")

  if (!all(resp %in% c(0L, 1L)))
    stop(nmResp, " must be binary (0/1).")

  if (any(!is.finite(pred)))
    stop(nmPred, " must contain finite values.")

  if (any(pred < 0 | pred > 1))
    stop(nmPred, " must contain probabilities in [0, 1].")

  if (!is.numeric(eps) || length(eps) != 1L || is.na(eps) ||
      eps <= 0 || eps >= 0.5)
    stop("'eps' must be a single numeric value in (0, 0.5).")

  # --- log loss ---------------------------------------------------------
  # Work on the log scale so 1 - eps need not be representable.
  ll <- ifelse(resp == 1, log(pred), log1p(-pred))
  -mean(pmin(pmax(ll, log(eps)), log1p(-eps)))
}
