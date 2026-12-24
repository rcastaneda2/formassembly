#' Predicted statistics for assembled forms
#'
#' @param pool,spec Item pool and specification.
#' @param forms Data frame with `form` and `item_id`.
#' @param theta Grid for the curves.
#' @return A list with `curves` (form, theta, info, csem, tcc), `summary` (one
#'   row per form) and `scores` (form, score, probability). Predicted means, SDs
#'   and reliabilities assume normally distributed ability with the
#'   specification's population mean and SD.
#' @export
evaluate_forms <- function(pool, spec, forms, theta = seq(-4, 4, .1)) {
  z <- seq(-5, 5, length.out = 61); w <- dnorm(z); w <- w / sum(w)
  th <- spec$population$mean + spec$population$sd * z
  irt <- "model" %in% names(pool)
  res <- lapply(sort(unique(forms$form)), function(f) {
    it <- pool[match(forms$item_id[forms$form == f], pool$item_id), ]
    cal <- irt && !anyNA(it$model)
    s <- data.frame(form = f, items = nrow(it), points = sum(it$max_points),
      mean_b = NA_real_, sd_b = NA_real_, predicted_mean = NA_real_, predicted_sd = NA_real_, reliability = NA_real_,
      mean_p = if (is.numeric(it$p_value)) mean(it$p_value) else NA_real_, alpha_estimate = ctt_alpha(it),
      minutes = if (is.numeric(it$time_sec)) sum(it$time_sec) / 60 else NA_real_)
    if (!cal) return(list(summary = s))
    b <- ifelse(is.na(it$b), rowMeans(it[step_cols(it)], na.rm = TRUE), it$b)
    s$mean_b <- mean(b); s$sd_b <- if (length(b) > 1) sd(b) else NA_real_
    cu <- item_curves(it, theta, spec$D); info <- colSums(cu$info)
    dist <- score_distribution(it, th, spec$D); x <- seq_len(ncol(dist)) - 1
    pr <- drop(w %*% dist); true <- drop(dist %*% x)
    m <- sum(pr * x); v <- sum(pr * x^2) - m^2
    s$predicted_mean <- m; s$predicted_sd <- sqrt(v); s$reliability <- (sum(w * true^2) - m^2) / v
    list(summary = s, curves = data.frame(form = f, theta = theta, info = info, csem = 1 / sqrt(info), tcc = colSums(cu$score)),
         scores = data.frame(form = f, score = x, probability = pr))
  })
  pick <- function(n) do.call(rbind, lapply(res, `[[`, n))
  list(curves = pick("curves"), summary = pick("summary"), scores = pick("scores"))
}

# Alpha implied by item difficulties and item-total correlations (dichotomous items).
ctt_alpha <- function(it) {
  if (!all(c("p_value", "pbis") %in% names(it)) || anyNA(it$p_value) || anyNA(it$pbis) || any(it$max_points != 1)) return(NA_real_)
  s <- sqrt(it$p_value * (1 - it$p_value)); k <- nrow(it)
  if (k < 2) return(NA_real_)
  k / (k - 1) * (1 - sum(s^2) / sum(s * it$pbis)^2)
}

#' Compare what the blueprint needs with what the pool has
#'
#' @param pool,spec Item pool and specification.
#' @return A list with `cells` (for each count, supply, demand over all forms
#'   and the number of forms the pool could support on that row alone) and
#'   `information` (target against the best mean information per form the pool
#'   could reach at each ability, ignoring every other requirement).
#' @export
pool_supply <- function(pool, spec) {
  P <- pool[eligible_items(pool, spec), ]
  k <- spec$constraints[spec$constraints$enabled & spec$constraints$type %in% c("count", "passages"), ]
  Fm <- spec$n_forms; n_anchor <- if (spec$anchor$mode == "none") 0 else spec$anchor$n
  row <- function(label, supply, min, share) {
    need <- if (is.na(min)) 0 else min
    # an internal anchor is common, so its share is needed only once
    common <- if (spec$anchor$mode %in% c("choose", "fixed")) floor(need * share) else 0
    demand <- if (spec$max_use > 1) ceiling(need * Fm / spec$max_use) else need * Fm - common * (Fm - 1)
    data.frame(requirement = label, supply = supply, per_form = need, demand = demand,
               forms_possible = if (need - common > 0) floor((supply - common) / (need - common)) * spec$max_use else NA_real_,
               status = if (supply < demand) "short" else if (supply < 1.5 * demand) "tight" else "ok")
  }
  L <- spec$length; sh <- n_anchor / L[2]
  cells <- list(row("Form length", nrow(P), L[1], sh))
  for (r in split(k, seq_len(nrow(k)))) {
    m <- eval_condition(r$condition, P)
    cells[[length(cells) + 1]] <- if (r$type == "passages") row(r$label, length(unique(stats::na.omit(P$passage_id[m]))), r$min, sh)
      else row(r$label, if (r$unit == "points") sum(P$max_points[m]) else sum(m), if (r$unit == "percent") ceiling(r$min / 100 * L[1]) else r$min, sh)
  }
  info <- NULL; o <- spec$objective
  if (o$type %in% c("match", "maximin")) {
    I <- item_curves(P, o$theta, spec$D)$info; N <- min(nrow(P), L[2] * ceiling(Fm / spec$max_use))
    best <- apply(I, 2, function(v) sum(sort(v, decreasing = TRUE)[seq_len(N)])) / N * L[2]
    info <- data.frame(theta = o$theta, target = if (is.null(o$info)) NA_real_ else o$info,
                       pool_average = colMeans(I) * L[2], best_possible = best)
  }
  list(cells = do.call(rbind, cells), information = info)
}

#' Ranked replacements for an item
#'
#' @param pool,spec,forms Item pool, specification and current forms.
#' @param form Form number.
#' @param item_id Item to replace.
#' @param n Number of suggestions.
#' @return Data frame of candidates: `violations` is the number of blueprint
#'   rows that would be out of limits, `shift` the largest change of the form's
#'   information curve in percent. An anchor item is replaced in every form, so
#'   the worst form counts. Items from a passage are only swapped within it.
#' @export
suggest_swaps <- function(pool, spec, forms, form, item_id, n = 10) {
  cur <- forms[forms$form == form & forms$item_id == item_id, ]
  if (!nrow(cur)) stop("That item is not in form ", form, ".", call. = FALSE)
  tf <- if (isTRUE(cur$anchor) && form > 0) unique(forms$form[forms$form > 0]) else form
  out <- match(item_id, pool$item_id)
  use <- table(factor(forms$item_id, pool$item_id))
  same <- if (is.na(pool$passage_id[out])) is.na(pool$passage_id) else pool$passage_id %in% pool$passage_id[out]
  common <- unique(forms$item_id[forms$anchor])
  excl <- spec$exclude$item_id[spec$exclude$form %in% c(0, tf)]
  room <- if (isTRUE(cur$anchor) || form == 0) use == 0 else use < spec$max_use
  ok <- eligible_items(pool, spec) & same & as.vector(room) & !pool$item_id %in% c(common, excl)
  for (f in tf) ok <- ok & !pool$item_id %in% forms$item_id[forms$form == f]
  if (spec$enemies) {
    en <- enemy_pairs(pool)
    with <- setdiff(forms$item_id[forms$form %in% c(tf, if (spec$anchor$mode == "external") 0:spec$n_forms)], item_id)
    if (form > 0 && spec$anchor$mode == "external") with <- setdiff(forms$item_id[forms$form %in% c(tf, 0)], item_id)
    ok <- ok & !pool$item_id %in% c(en$item[en$enemy %in% with], en$enemy[en$item %in% with])
  }
  cand <- which(ok)
  empty <- data.frame(item_id = character(), violations = integer(), shift = numeric())
  if (!length(cand)) return(empty)
  k <- spec$constraints[spec$constraints$enabled & spec$constraints$type %in% c("count", "sum", "mean"), ]
  viol <- numeric(length(cand)); shift <- numeric(length(cand))
  th <- if (length(spec$objective$theta)) spec$objective$theta else seq(-2, 2, .5)
  I <- item_curves(pool, th, spec$D)$info
  for (f in tf) {
    at <- match(forms$item_id[forms$form == f], pool$item_id)
    if (f > 0) { v <- 0
      for (r in split(k, seq_len(nrow(k)))) {
        g <- contributions(pool, r)
        val <- sum(g$num[at]) - g$num[out] + g$num[cand]
        if (!is.null(g$den)) val <- val / (sum(g$den[at]) - g$den[out] + g$den[cand])
        v <- v + ((!is.na(r$min) & val < r$min - 1e-6) | (!is.na(r$max) & val > r$max + 1e-6)) %in% TRUE
      }
      viol <- pmax(viol, v)
    }
    base <- colSums(I[at, , drop = FALSE])
    d <- abs(sweep(I[cand, , drop = FALSE], 2, I[out, ])) / rep(base, each = length(cand)) * 100
    shift <- pmax(shift, apply(d, 1, max))
  }
  o <- utils::head(order(viol, shift, pool$item_id[cand]), n)
  data.frame(item_id = pool$item_id[cand[o]], violations = viol[o], shift = round(shift[o], 2))
}

#' Replace or remove an item
#' @param pool,forms Item pool and forms.
#' @param form Form number.
#' @param old Item to take out.
#' @param new Item to put in, or `NULL` to only remove.
#' @return The changed forms. Common anchor items change in every form.
#' @export
swap_item <- function(pool, forms, form, old, new = NULL) {
  hit <- forms$item_id == old & forms$form == form
  if (!any(hit)) stop("That item is not in form ", form, ".", call. = FALSE)
  if (isTRUE(forms$anchor[hit][1]) && form > 0) hit <- forms$item_id == old
  if (is.null(new)) return(renumber(forms[!hit, ]))
  if (!new %in% pool$item_id) stop("Item not in the pool: ", new, call. = FALSE)
  if (any(forms$item_id == new & forms$form %in% forms$form[hit])) stop(new, " is already in the form.", call. = FALSE)
  forms$item_id[hit] <- new
  forms
}

renumber <- function(d) { d$position <- stats::ave(seq_len(nrow(d)), d$form, FUN = seq_along); rownames(d) <- NULL; d }
