DICHO <- c("RASCH", "1PL", "2PL", "3PL", "4PL")
POLY <- c("PCM", "GPCM", "GRM")

step_cols <- function(pool) {
  s <- grep("^b[1-9][0-9]*$", names(pool), value = TRUE)
  s[order(as.integer(sub("b", "", s)))]
}

# Category probabilities for one item: length(theta) rows, K + 1 columns.
item_probs <- function(row, theta, D, steps) {
  m <- row$model
  if (m %in% DICHO) {
    p <- row$c + (row$d - row$c) * plogis(D * row$a * (theta - row$b))
    return(cbind(1 - p, p))
  }
  b <- unlist(row[steps], use.names = FALSE)
  b <- b[!is.na(b)]
  if (m == "GRM") {
    cum <- cbind(1, plogis(D * row$a * outer(theta, b, "-")), 0)
    return(cum[, seq_len(length(b) + 1), drop = FALSE] -
             cum[, seq_len(length(b) + 1) + 1, drop = FALSE])
  }
  z <- cbind(0, D * row$a * outer(theta, b, "-"))
  z <- t(apply(z, 1, cumsum))
  z <- exp(z - apply(z, 1, max))
  z / rowSums(z)
}

#' Item information and expected score curves
#'
#' @param pool An item pool from [as_pool()].
#' @param theta Ability values.
#' @param D Scaling constant, 1 or 1.702.
#' @return A list with matrices `info` and `score`, items in rows and theta in
#'   columns. Uncalibrated items are `NA`.
#' @export
item_curves <- function(pool, theta, D = 1) {
  n <- nrow(pool); q <- length(theta)
  info <- score <- matrix(NA_real_, n, q, dimnames = list(pool$item_id, NULL))
  if (!"model" %in% names(pool)) return(list(info = info, score = score))
  g <- which(pool$model %in% DICHO)
  if (length(g)) {
    a <- pool$a[g]; b <- pool$b[g]; c <- pool$c[g]; d <- pool$d[g]
    P <- c + (d - c) * plogis(D * a * (-outer(b, theta, "-")))
    dP <- D * a * (P - c) * (d - P) / (d - c)
    info[g, ] <- dP^2 / pmax(P * (1 - P), 1e-300)
    score[g, ] <- P * pool$max_points[g]
  }
  steps <- step_cols(pool)
  for (i in which(pool$model %in% POLY)) {
    row <- as.list(pool[i, ])
    pr <- item_probs(row, theta, D, steps)
    k <- seq_len(ncol(pr)) - 1
    ex <- drop(pr %*% k)
    score[i, ] <- ex * pool$max_points[i] / max(k)
    if (row$model == "GRM") {
      b <- unlist(row[steps]); b <- b[!is.na(b)]
      s <- plogis(D * row$a * outer(theta, b, "-"))
      ds <- cbind(0, D * row$a * s * (1 - s), 0)
      dp <- ds[, seq_len(ncol(pr)), drop = FALSE] - ds[, seq_len(ncol(pr)) + 1, drop = FALSE]
      info[i, ] <- rowSums(dp^2 / pmax(pr, 1e-300))
    } else {
      info[i, ] <- (D * row$a)^2 * (drop(pr %*% k^2) - ex^2)
    }
  }
  list(info = info, score = score)
}

# Distribution of the summed score at each theta (Lord-Wingersky recursion).
score_distribution <- function(items, theta, D = 1) {
  steps <- step_cols(items)
  dist <- matrix(1, length(theta), 1)
  for (i in seq_len(nrow(items))) {
    pr <- item_probs(as.list(items[i, ]), theta, D, steps)
    w <- round(items$max_points[i] / (ncol(pr) - 1))
    new <- matrix(0, length(theta), ncol(dist) + w * (ncol(pr) - 1))
    for (k in seq_len(ncol(pr))) {
      j <- seq_len(ncol(dist)) + w * (k - 1)
      new[, j] <- new[, j] + dist * pr[, k]
    }
    dist <- new
  }
  dist
}
