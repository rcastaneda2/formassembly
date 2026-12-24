# Objective of a finished set of forms, recomputed from the item list.
# Units match the solver objective: percentage points plus soft penalties.
objective_value <- function(pool, spec, forms) {
  o <- spec$objective; fs <- seq_len(spec$n_forms); v <- 0
  at <- lapply(fs, function(f) match(forms$item_id[forms$form == f], pool$item_id))
  if (o$type != "none") v <- combine_parts(sapply(at, target_parts(pool, spec)), o)
  k <- spec$constraints[spec$constraints$enabled & spec$constraints$soft, ]
  attr(v, "complete") <- !nrow(k)
  v
}

# For one form: c(information part, score part), both to be minimized.
target_parts <- function(pool, spec) {
  o <- spec$objective
  if (o$type == "classical") return(function(at) c(100 / mean(spec$length) * abs(sum(pool$p_value[at] - o$p_mean)), 0))
  cu <- item_curves(pool, o$theta, spec$D)
  if (o$type == "maximin") {
    e <- eligible_items(pool, spec); sh <- maximin_scale(pool, spec, cu$info[e, , drop = FALSE])
    return(function(at) c(-100 * min(colSums(cu$info[at, , drop = FALSE]) / sh), 0))
  }
  function(at) c(if (is.null(o$info)) 0 else 100 * max(abs(colSums(cu$info[at, , drop = FALSE]) - o$info) / o$info),
                 if (is.null(o$tcc)) 0 else 100 * o$tcc_weight * max(abs(colSums(cu$score[at, , drop = FALSE]) - o$tcc)) / max(o$tcc))
}
combine_parts <- function(parts, o) { parts <- matrix(parts, 2); max(parts[1, ]) + max(parts[2, ]) }

# Improves the target fit by exchanging single items with unused ones. An
# exchange is allowed only when no blueprint row gets worse and no enemy,
# reuse, passage, anchor or required-item rule is touched. Candidates are ranked
# by a smooth version of the objective, because the objective itself (a maximum)
# has large flat areas. After reaching a local best, two random exchanges are
# made and the search repeats, keeping the best forms seen. Stops at `goal`.
polish_forms <- function(pool, spec, forms, goal = 0, rounds = 60) {
  o <- spec$objective
  if (o$type == "none") return(forms)
  had <- exists(".Random.seed", globalenv()); if (had) old <- get(".Random.seed", globalenv())
  on.exit(if (had) assign(".Random.seed", old, globalenv()))
  set.seed(spec$solver$seed)
  n <- nrow(pool); fs <- seq_len(spec$n_forms)
  at <- lapply(fs, function(f) match(forms$item_id[forms$form == f], pool$item_id))
  elig <- eligible_items(pool, spec)
  free <- elig & is.na(pool$passage_id) &
    !pool$item_id %in% c(spec$include$item_id, spec$exclude$item_id, forms$item_id[forms$anchor])
  k <- spec$constraints[spec$constraints$enabled & spec$constraints$type %in% c("count", "sum", "mean"), ]
  con <- lapply(split(k, seq_len(nrow(k))), function(r) c(contributions(pool, r), min = r$min, max = r$max))
  en <- if (spec$enemies) enemy_pairs(pool) else enemy_pairs(pool)[0, ]
  ei <- match(en$item, pool$item_id); ej <- match(en$enemy, pool$item_id)
  ext <- match(forms$item_id[forms$form == 0], pool$item_id)

  ## C: one column per thing to match; a form's deviations are (sum - target) * scale
  if (o$type == "classical") {
    C <- matrix(pool$p_value - o$p_mean); target <- 0; scale <- 100 / mean(spec$length)
  } else {
    cu <- item_curves(pool, o$theta, spec$D)
    if (o$type == "maximin") {
      C <- cu$info; target <- rep(0, ncol(C)); scale <- 100 / maximin_scale(pool, spec, cu$info[elig, , drop = FALSE])
    } else {
      C <- cbind(if (!is.null(o$info)) cu$info, if (!is.null(o$tcc)) cu$score); target <- c(o$info, o$tcc)
      scale <- c(if (!is.null(o$info)) 100 / o$info, if (!is.null(o$tcc)) rep(100 * o$tcc_weight / max(o$tcc), length(o$tcc)))
    }
  }
  C <- t(C) * scale; target <- target * scale     # columns are items from here on
  smooth <- if (o$type == "maximin") function(d) colSums(exp(-d / 5)) else function(d) colSums(d^6)
  parts <- target_parts(pool, spec)
  total <- function(at) combine_parts(vapply(at, parts, numeric(2)), o)

  allowed <- function(a, u, cand) {
    ok <- rep(TRUE, length(cand))
    for (r in con) {
      x0 <- sum(r$num[a]); x1 <- x0 - r$num[u] + r$num[cand]
      if (!is.null(r$den)) { d0 <- sum(r$den[a]); x1 <- x1 / (d0 - r$den[u] + r$den[cand]); x0 <- x0 / d0 }
      hi <- if (is.na(r$max)) Inf else max(r$max, x0); lo <- if (is.na(r$min)) -Inf else min(r$min, x0)
      ok <- ok & (x1 <= hi + 1e-9 & x1 >= lo - 1e-9) %in% TRUE
    }
    cand[ok]
  }
  candidates <- function(at, f) {
    a <- at[[f]]; use <- tabulate(unlist(at), n)
    room <- if (!is.na(spec$max_overlap)) use == 0 else use < spec$max_use
    setdiff(which(free & room), c(a, ej[ei %in% c(a, ext)], ei[ej %in% c(a, ext)]))
  }
  descend <- function(at, todo = fs) {
    for (f in todo) repeat {
      a <- at[[f]]; cand <- candidates(at, f); if (!length(cand)) break
      dev <- rowSums(C[, a, drop = FALSE]) - target
      now <- smooth(matrix(dev)); best <- NULL
      # every miss is under 0.01 points: rounding noise would make it cycle
      if (o$type != "maximin" && now < 1e-12) break
      for (u in a[free[a]]) {
        cc <- allowed(a, u, cand); if (!length(cc)) next
        q <- smooth(dev - C[, u] + C[, cc, drop = FALSE]); w <- which.min(q)
        if (q[w] < now * (1 - 1e-6)) { now <- q[w]; best <- c(u, cc[w]) }
      }
      if (is.null(best)) break
      at[[f]][match(best[1], a)] <- best[2]
    }
    at
  }
  shake <- function(at, f) {
    for (s in 1:2) {
      a <- at[[f]]; outs <- a[free[a]]; if (!length(outs)) next
      u <- outs[sample.int(length(outs), 1)]; cc <- allowed(a, u, candidates(at, f))
      if (length(cc)) at[[f]][match(u, a)] <- cc[sample.int(length(cc), 1)]
    }
    at
  }
  best <- at; best_v <- total(at)
  cur <- descend(at)
  for (r in 0:rounds) {
    if (r > 0) { f <- which.max(colSums(vapply(best, parts, numeric(2)))); cur <- descend(shake(best, f), f) }
    v <- total(cur); if (v < best_v - 1e-9) { best <- cur; best_v <- v }
    if (best_v <= goal) break
  }
  for (f in fs) forms$item_id[forms$form == f] <- pool$item_id[best[[f]]]
  order_forms(forms, pool)
}
