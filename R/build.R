# Turns a pool and a specification into a mixed-integer program, stored as an
# "mstATA_model" so the solver wrappers taken from mstATA can run it.
#
# Binary variables:  x[f,i] item i in form f (f = F + 1 is an external anchor)
#                    p[f,k] passage k in form f
#                    a[i], q[k] item / passage is a common anchor (mode "choose")
# keep:      group names to include (NULL = all); used to find conflicts
# elastic:   give every relaxable requirement a slack and minimize total slack
# objective: include the target?
build_model <- function(pool, spec, keep = NULL, elastic = FALSE, objective = TRUE) {
  el <- eligible_items(pool, spec)
  P <- pool[el, , drop = FALSE]; n <- nrow(P)
  if (!n) stop("No eligible items in the pool.", call. = FALSE)
  Fm <- spec$n_forms; mode <- spec$anchor$mode; ext <- mode == "external"
  FT <- Fm + ext; forms <- seq_len(Fm); L <- spec$length
  pid <- P$passage_id; pk <- unique(pid[!is.na(pid)]); K <- length(pk)
  members <- lapply(pk, function(k) which(pid %in% k)); itp <- match(pid, pk)
  choose <- mode == "choose"
  fixed <- if (mode == "fixed") match(spec$anchor$items, P$item_id) else integer()

  nx <- FT * n; np <- FT * K
  x <- function(f, i) (f - 1L) * n + i
  p <- function(f, k) nx + (f - 1L) * K + k
  a <- function(i) nx + np + i
  q <- function(k) nx + np + n + k
  nb <- nx + np + if (choose) n + K else 0L

  ## accumulators
  tr <- list(); blocks <- list(); op <- list(); rhs <- list(); nr <- 0L
  cst <- numeric(); lbc <- numeric(); ubc <- numeric(); cname <- character()
  cont <- function(k, name, cost = 0, lb = 0, ub = Inf) {
    s <- length(cst)
    cst <<- c(cst, rep_len(cost, k)); lbc <<- c(lbc, rep_len(lb, k)); ubc <<- c(ubc, rep_len(ub, k))
    cname <<- c(cname, paste0(name, "[", s + seq_len(k), "]"))
    nb + s + seq_len(k)
  }
  # i: row number within the block, j: variable, v: coefficient
  add <- function(group, i, j, v, o, r, relax = NA, soft = FALSE, weight = 0, scale = 1) {
    m <- length(r); if (!m) return(invisible())
    if (!is.null(keep) && !is.na(relax) && !group %in% keep) return(invisible())
    o <- rep_len(o, m)
    if (soft || (elastic && !is.na(relax))) {
      w <- if (elastic) relax else weight
      for (side in c("<=", ">=")) {
        rows <- which(o == side | o == "=")
        if (length(rows)) {
          e <- cont(length(rows), "e", cost = w / scale)
          i <- c(i, rows); j <- c(j, e); v <- c(v, rep(if (side == "<=") -1 else 1, length(rows)))
        }
      }
    }
    tr[[length(tr) + 1]] <<- cbind(nr + i, j, v)
    op[[length(op) + 1]] <<- o; rhs[[length(rhs) + 1]] <<- r
    blocks[[length(blocks) + 1]] <<- data.frame(Requirement = group, Relaxable = !is.na(relax),
      Soft = soft, "Num of Constraints" = m, Row_Start = nr + 1L, Row_End = nr + m, check.names = FALSE)
    nr <<- nr + m
  }
  # one row per block of variables: sum(coef * var) within limits
  range_rows <- function(group, vars, coef, lo, hi, ...) {
    nz <- which(coef != 0)
    for (f in seq_along(vars)) {
      if (!is.na(lo)) add(group, rep(1L, length(nz)), vars[[f]][nz], coef[nz], ">=", lo, ...)
      if (!is.na(hi)) add(group, rep(1L, length(nz)), vars[[f]][nz], coef[nz], "<=", hi, ...)
    }
  }
  xf <- lapply(forms, function(f) x(f, seq_len(n)))
  pf <- lapply(forms, function(f) p(f, seq_len(K)))

  ## form length
  range_rows("Form length", xf, rep(1, n), L[1], L[2], relax = 3)

  ## passages
  if (K) for (f in seq_len(FT)) {
    i <- which(!is.na(itp)); m <- length(i)
    if (spec$passages$rule == "all") {
      # in an anchored passage only the anchor items count
      part <- if (length(fixed) && f <= Fm) i %in% setdiff(unlist(members[unique(itp[fixed])]), fixed) else rep(FALSE, m)
      j <- i[!part]
      add("Passages kept whole", rep(seq_along(j), 2), c(x(f, j), p(f, itp[j])), rep(c(1, -1), each = length(j)), "=", rep(0, length(j)))
      j <- i[part]
      if (length(j)) add("Passages kept whole", seq_along(j), x(f, j), rep(1, length(j)), "=", rep(0, length(j)))
    } else {
      add("Passage link", rep(seq_len(m), 2), c(x(f, i), p(f, itp[i])), rep(c(1, -1), each = m), "<=", rep(0, m))
      for (s in c("min", "max")) add("Items per passage", c(itp[i], seq_len(K)), c(x(f, i), p(f, seq_len(K))),
        c(rep(1, m), rep(-spec$passages[[s]], K)), if (s == "min") ">=" else "<=", rep(0, K), relax = 2)
    }
  }

  ## anchors
  if (choose) {
    add("Anchor", rep(seq_len(n * Fm), 2), c(unlist(xf), rep(a(seq_len(n)), Fm)), rep(c(1, -1), each = n * Fm), ">=", rep(0, n * Fm))
    range_rows("Anchor length", list(a(seq_len(n))), rep(1, n), spec$anchor$n, spec$anchor$n, relax = 3)
    if (K) {
      i <- which(!is.na(itp)); m <- length(i)
      add("Anchor", rep(seq_len(m), 2), c(a(i), q(itp[i])), rep(c(1, -1), each = m),
          if (spec$passages$rule == "all") "=" else "<=", rep(0, m))
      if (spec$passages$rule != "all") {
        add("Anchor", c(itp[i], seq_len(K)), c(a(i), q(seq_len(K))), c(rep(1, m), rep(-1, K)), ">=", rep(0, K))
        for (f in forms) add("Anchor", rep(seq_len(m), 3), c(x(f, i), a(i), q(itp[i])), rep(c(1, -1, 1), each = m), "<=", rep(1, m))
      }
    }
  }
  if (length(fixed)) add("Anchor", seq_len(Fm * length(fixed)), as.vector(outer(fixed, forms, function(i, f) x(f, i))),
                         rep(1, Fm * length(fixed)), "=", rep(1, Fm * length(fixed)))
  if (ext) range_rows("Anchor length", list(x(FT, seq_len(n))), rep(1, n), spec$anchor$n, spec$anchor$n, relax = 3)

  ## required and excluded items
  put <- function(d, val, group) for (r in seq_len(nrow(d))) {
    i <- match(d$item_id[r], P$item_id); if (is.na(i)) next
    f <- d$form[r]
    v <- if (f == 0 && ext && val == 1) x(FT, i) else if (f == 0) x(if (val == 1) forms else seq_len(FT), i) else x(f, i)
    add(group, seq_along(v), v, rep(1, length(v)), "=", rep(val, length(v)))
  }
  put(spec$include, 1, "Required items"); put(spec$exclude, 0, "Excluded items")

  ## reuse across forms
  if (FT > 1) {
    cap <- rep(spec$max_use, n)
    inc <- spec$include; if (choose || ext) inc <- inc[inc$form != 0, ]
    uses <- vapply(P$item_id, function(id) { s <- inc$form[inc$item_id == id]; if (any(s == 0)) Fm else length(unique(s)) }, 0)
    cap <- pmax(cap, uses); cap[fixed] <- Fm
    pcap <- if (K) vapply(members, function(m) max(cap[m]), 0) else numeric()
    reuse <- function(var, k, cap, av, group) {
      i <- rep(seq_len(k), FT); j <- unlist(lapply(seq_len(FT), function(f) var(f, seq_len(k)))); v <- rep(1, length(j))
      if (ext) v[(length(v) - k + 1):length(v)] <- pmax(cap, 1)   # external anchor items are not reused
      if (choose) { i <- c(i, seq_len(k)); j <- c(j, av(seq_len(k))); v <- c(v, -(Fm - cap)) }
      add(group, i, j, v, "<=", cap, relax = 3)
    }
    reuse(x, n, cap, a, "Item reuse across forms")
    if (K) reuse(p, K, pcap, q, "Passage reuse across forms")
    if (!is.na(spec$max_overlap) && Fm > 1 && any(cap[setdiff(seq_len(n), fixed)] > 1)) {
      pr <- utils::combn(Fm, 2)
      for (c in seq_len(ncol(pr))) {
        z <- cont(n, "z", ub = 1); s <- seq_len(n)
        add("Shared items (link)", rep(s, 3), c(x(pr[1, c], s), x(pr[2, c], s), z), rep(c(1, 1, -1), each = n), "<=", rep(1, n))
        add("Shared items between forms", rep(1, n), z, rep(1, n), "<=", spec$max_overlap, relax = 3)
      }
    }
  }

  ## enemies
  if (spec$enemies) {
    en <- enemy_pairs(P)
    if (nrow(en)) {
      i <- match(en$item, P$item_id); j <- match(en$enemy, P$item_id); m <- length(i)
      for (f in seq_len(FT)) add("Enemy items", rep(seq_len(m), 2), c(x(f, i), x(f, j)), rep(1, 2 * m), "<=", rep(1, m), relax = 3)
      if (ext) for (f in forms) for (s in list(list(i, j), list(j, i)))
        add("Enemy items", rep(seq_len(m), 2), c(x(f, s[[1]]), x(FT, s[[2]])), rep(1, 2 * m), "<=", rep(1, m), relax = 3)
    }
  }

  ## blueprint
  k <- spec$constraints[spec$constraints$enabled, ]
  first <- vapply(members, `[`, 1L, 1L)
  for (r in split(k, seq_len(nrow(k)))) {
    m <- eval_condition(r$condition, P)
    pass <- r$type %in% c("passages", "passage_sum")
    vars <- if (pass) pf else xf
    lin <- function(lo, hi, coef, scale = 1)
      range_rows(r$label, vars, coef, lo, hi, relax = 1, soft = r$soft, weight = r$weight, scale = scale)
    pm <- if (K) vapply(members, function(s) any(m[s]), NA) else logical()
    if (r$type == "count" && r$unit == "percent") {
      if (!is.na(r$min)) lin(0, NA, m - r$min / 100)
      if (!is.na(r$max)) lin(NA, 0, m - r$max / 100)
    } else if (r$type == "count") {
      lin(r$min, r$max, if (r$unit == "points") m * P$max_points else m * 1)
    } else if (r$type == "passages") {
      if (K) lin(r$min, r$max, pm * 1) else if (r$min %in% 1:1e6) stop(r$label, ": the pool has no passages.", call. = FALSE)
    } else {
      v <- if (pass) P[[r$attribute]][first] else P[[r$attribute]]
      sel <- if (pass) pm else m
      v[!sel] <- 0; v[is.na(v)] <- 0
      sc <- max(stats::sd(v[sel]), abs(mean(v[sel])) / 10, 1e-6, na.rm = TRUE)
      if (r$type == "mean") {
        if (!is.na(r$min)) lin(0, NA, (v - r$min) * sel, sc)
        if (!is.na(r$max)) lin(NA, 0, (v - r$max) * sel, sc)
      } else lin(r$min, r$max, v, sc)
    }
    ## anchor mirrors the blueprint
    if (spec$anchor_represent && (choose || ext) && r$type == "count" && r$unit != "points") {
      b <- anchor_limits(r, spec)
      range_rows(paste("Anchor:", r$label), list(if (choose) a(seq_len(n)) else x(FT, seq_len(n))), m * 1,
                 b[1], b[2], relax = 1, soft = r$soft, weight = r$weight)
    }
  }

  ## target
  o <- spec$objective
  if (objective && !elastic && o$type %in% c("match", "maximin")) {
    cu <- item_curves(P, o$theta, spec$D); J <- length(o$theta)
    dev_rows <- function(M, target, scale, y, group) for (f in forms) {
      i <- rep(seq_len(J), each = n); j <- rep(x(f, seq_len(n)), J)
      for (s in c("<=", ">=")) add(group, c(i, seq_len(J)), c(j, rep(y, J)),
        c(as.vector(M), if (s == "<=") -scale else scale), s, target)
    }
    if (o$type == "match") {
      if (!is.null(o$info)) dev_rows(cu$info, o$info, o$info, cont(1, "y", 100), "Target information")
      if (!is.null(o$tcc)) dev_rows(cu$score, o$tcc, rep(max(o$tcc), J), cont(1, "yt", 100 * o$tcc_weight), "Target score curve")
    } else {
      sh <- maximin_scale(P, spec, cu$info)
      y <- cont(1, "y", -100)
      for (f in forms) add("Target information", c(rep(seq_len(J), each = n), seq_len(J)),
        c(rep(x(f, seq_len(n)), J), rep(y, J)), c(as.vector(cu$info), -sh), ">=", rep(0, J))
    }
  }
  if (objective && !elastic && o$type == "classical") {
    y <- cont(1, "y", 100 / mean(L)); s <- P$p_value - o$p_mean
    for (f in forms) for (g in c("<=", ">=")) add("Target mean p-value", rep(1, n + 1), c(x(f, seq_len(n)), y),
      c(s, if (g == "<=") -1 else 1), g, 0)
  }

  tr <- do.call(rbind, tr); nc <- length(cst); spec_tab <- do.call(rbind, blocks)
  A <- Matrix::sparseMatrix(i = tr[, 1], j = tr[, 2], x = tr[, 3], dims = c(nr, nb + nc))
  vname <- c(as.vector(t(outer(seq_len(FT), seq_len(n), function(f, i) paste0("x[", f, ",1,", i, "]")))),
             if (np) as.vector(t(outer(seq_len(FT), seq_len(K), function(f, i) paste0("p[", f, ",", i, "]")))),
             if (choose) c(paste0("a[", seq_len(n), "]"), if (K) paste0("q[", seq_len(K), "]")), cname)
  m <- create_model(name = rep(spec_tab$Requirement, spec_tab$`Num of Constraints`), specification = spec_tab,
    A_binary = A[, seq_len(nb), drop = FALSE], A_real = if (nc) A[, nb + seq_len(nc), drop = FALSE],
    C_binary = numeric(nb), C_real = cst, operators = unlist(op), d = unlist(rhs),
    decisionvar_name = vname, decisionvar_type = rep(c("B", "C"), c(nb, nc)), sense = "min",
    lb_bound = lbc, ub_bound = ubc)
  m$fa <- list(ids = P$item_id, n = n, FT = FT, Fm = Fm, nx = nx, a_at = if (choose) nx + np + seq_len(n),
               fixed = fixed, ext = ext)
  m
}

# Limits for the anchor in proportion to its length, rounded outwards.
anchor_limits <- function(r, spec) {
  n <- spec$anchor$n
  share <- function(v, L) if (r$unit == "percent") v / 100 * n else v * n / L
  c(if (is.na(r$min)) NA else floor(share(r$min, spec$length[2]) + 1e-9),
    if (is.na(r$max)) NA else ceiling(share(r$max, spec$length[1]) - 1e-9))
}

# Puts the relative shape on the scale of an average form, so objective values
# read as percent of what an average form of this length would give.
maximin_scale <- function(P, spec, info) {
  sh <- spec$objective$shape
  sh / mean(sh) * mean(colMeans(info)) * mean(spec$length)
}
