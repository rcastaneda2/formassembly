#' Assembly targets
#'
#' `target_match()` keeps every form as close as possible to a target
#' information curve and, optionally, a target characteristic curve.
#' `target_maximin()` makes the lowest information across the chosen abilities as
#' high as possible. `target_classical()` matches a mean p-value.
#'
#' @param theta Ability points where the target applies.
#' @param info Target information at each point (or `NULL` to match only `tcc`).
#' @param tcc Target expected score at each point, or `NULL`.
#' @param tcc_weight Importance of the score curve relative to information.
#' @param shape Relative information wanted at each point.
#' @param p_mean Target mean p-value.
#' @return A list to use as `objective` in [form_spec()].
#' @name targets
NULL

#' @rdname targets
#' @export
target_match <- function(theta, info = NULL, tcc = NULL, tcc_weight = 1)
  list(type = "match", theta = theta, info = info, tcc = tcc, tcc_weight = tcc_weight)

#' @rdname targets
#' @export
target_maximin <- function(theta, shape = rep(1, length(theta)))
  list(type = "maximin", theta = theta, shape = shape)

#' @rdname targets
#' @export
target_classical <- function(p_mean) list(type = "classical", p_mean = p_mean)

#' Target values from a reference form, a precision goal or the pool
#'
#' @param pool Item pool.
#' @param theta Ability points.
#' @param items Item IDs of a reference form.
#' @param csem Wanted standard error at each point (gives information `1/csem^2`).
#' @param length Form length, to scale the pool average (or the reference form).
#' @param D IRT scaling constant.
#' @return Data frame with `theta`, `info` and `tcc` (`NA` for a precision goal).
#' @export
target_values <- function(pool, theta, items = NULL, csem = NULL, length = NULL, D = 1) {
  if (!is.null(csem)) return(data.frame(theta = theta, info = 1 / rep_len(csem, base::length(theta))^2, tcc = NA_real_))
  if (is.null(items)) {
    sub <- pool; if (is.null(length)) stop("Give a form length.", call. = FALSE)
  } else {
    miss <- setdiff(items, pool$item_id)
    if (base::length(miss)) stop("Reference items not in the pool: ", toString(miss), call. = FALSE)
    sub <- pool[match(items, pool$item_id), ]
  }
  cu <- item_curves(sub, theta, D)
  k <- if (is.null(length)) nrow(sub) else length
  if (all(is.na(cu$info))) stop("No calibrated items to build a target from.", call. = FALSE)
  data.frame(theta = theta, info = colMeans(cu$info, na.rm = TRUE) * k, tcc = colMeans(cu$score, na.rm = TRUE) * k)
}
