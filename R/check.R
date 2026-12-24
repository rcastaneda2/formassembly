# Written independently of build.R: works only from the pool, the specification
# and the list of items, and never looks at the solver's matrix.

# value of a blueprint row = sum(num) / sum(den), or sum(num) when den is NULL
contributions <- function(pool, r) {
  m <- eval_condition(r$condition, pool)
  if (r$type == "count") return(switch(r$unit, items = list(num = m * 1), points = list(num = m * pool$max_points),
                                       percent = list(num = m * 100, den = rep(1, nrow(pool)))))
  v <- pool[[r$attribute]]; v <- ifelse(m, v, 0)
  if (r$type == "sum") list(num = v) else list(num = v, den = m * 1)
}

blueprint_value <- function(pool, r, ids) {
  at <- match(ids, pool$item_id)
  if (r$type %in% c("passages", "passage_sum")) {
    m <- eval_condition(r$condition, pool)
    ps <- unique(pool$passage_id[at]); ps <- ps[!is.na(ps)]
    ps <- ps[vapply(ps, function(p) any(m[pool$passage_id %in% p]), NA)]
    if (r$type == "passages") return(length(ps))
    return(sum(vapply(ps, function(p) pool[[r$attribute]][match(p, pool$passage_id)], 0)))
  }
  k <- contributions(pool, r)
  if (is.null(k$den)) sum(k$num[at]) else if (sum(k$den[at]) == 0) NA_real_ else sum(k$num[at]) / sum(k$den[at])
}

#' Check forms against every requirement
#'
#' Recomputes each requirement from the item list alone, independently of the
#' code that built the optimization model.
#'
#' @param pool,spec Item pool and specification.
#' @param forms Data frame with `form`, `item_id` and optionally `anchor`.
#'   Form 0 is an external anchor.
#' @return Data frame: `form`, `requirement`, `kind`, `value`, `min`, `max`,
#'   `margin` (distance to the nearest limit, negative when violated), `ok`,
#'   `soft`. Form 0 rows describe the anchor or all forms together.
#' @export
check_forms <- function(pool, spec, forms) {
  if (is.null(forms$anchor)) forms$anchor <- FALSE
  out <- list(); tol <- 1e-6
  put <- function(form, req, kind, value, min = NA, max = NA, soft = FALSE) {
    mg <- c(value - min, max - value); mg <- mg[!is.na(mg)]
    mg <- if (length(mg)) base::min(mg) else if (is.na(value) && !(is.na(min) && is.na(max))) NA else Inf
    out[[length(out) + 1]] <<- data.frame(form = form, requirement = req, kind = kind, value = value, min = min,
      max = max, margin = mg, ok = is.na(mg) || mg >= -tol, soft = soft)
  }
  F_ <- seq_len(spec$n_forms); ext <- spec$anchor$mode == "external"
  sets <- lapply(F_, function(f) forms$item_id[forms$form == f])
  anchor <- if (ext) forms$item_id[forms$form == 0] else unique(forms$item_id[forms$anchor])
  unknown <- setdiff(forms$item_id, pool$item_id)
  put(0, "Items found in the pool", "pool", length(unknown), max = 0)
  if (length(unknown)) return(do.call(rbind, out))
  el <- pool$item_id[eligible_items(pool, spec)]
  put(0, "Ineligible items used", "pool", length(setdiff(forms$item_id, el)), max = 0)
  k <- spec$constraints[spec$constraints$enabled, ]
  en <- enemy_pairs(pool); px <- stats::setNames(pool$passage_id, pool$item_id)
  psize <- table(pool$passage_id[pool$item_id %in% el])
  for (f in F_) {
    s <- sets[[f]]
    put(f, "Form length", "structure", length(s), spec$length[1], spec$length[2])
    put(f, "Repeated items in the form", "structure", sum(duplicated(s)), max = 0)
    for (i in seq_len(nrow(k))) put(f, k$label[i], "blueprint", blueprint_value(pool, k[i, ], s), k$min[i], k$max[i], k$soft[i])
  }
  blocks <- c(sets, if (ext) list(anchor)); names(blocks) <- c(F_, if (ext) 0)
  for (b in names(blocks)) {
    f <- as.integer(b); s <- blocks[[b]]
    if (spec$enemies) {
      with_a <- if (ext && f > 0) c(s, anchor) else s
      put(f, "Enemy items", "enemies", sum(en$item %in% with_a & en$enemy %in% with_a), max = 0)
    }
    ps <- table(px[s])
    if (length(psize)) {
      if (spec$passages$rule == "all") {
        need <- psize[names(ps)]
        if (spec$anchor$mode == "fixed") {
          af <- table(px[spec$anchor$items]); hit <- intersect(names(ps), names(af)); need[hit] <- af[hit]
        }
        put(f, "Passages kept whole", "passages", sum(ps != need), max = 0)
      } else put(f, "Items per passage", "passages", sum(ps < spec$passages$min | ps > spec$passages$max), max = 0)
    }
  }
  if (spec$anchor$mode != "none") {
    put(0, "Anchor length", "anchor", length(anchor), spec$anchor$n, spec$anchor$n)
    if (!ext) put(0, "Anchor items missing from a form", "anchor",
                  sum(vapply(sets, function(s) length(setdiff(anchor, s)), 0L)), max = 0)
    if (spec$anchor$mode == "fixed") put(0, "Fixed anchor items not used", "anchor", length(setdiff(spec$anchor$items, anchor)), max = 0)
    if (spec$anchor_represent && spec$anchor$mode != "fixed") for (i in which(k$type == "count" & k$unit != "points")) {
      lim <- anchor_limits(k[i, ], spec)
      put(0, paste("Anchor:", k$label[i]), "anchor", sum(eval_condition(k$condition[i], pool)[match(anchor, pool$item_id)]), lim[1], lim[2], k$soft[i])
    }
  }
  inc <- spec$include; exc <- spec$exclude
  in_form <- function(f, id) if (f == 0 && ext) id %in% anchor else if (f == 0) all(vapply(sets, function(s) id %in% s, NA)) else id %in% sets[[f]]
  if (nrow(inc)) put(0, "Required items missing", "items", sum(!mapply(in_form, inc$form, inc$item_id)), max = 0)
  if (nrow(exc)) put(0, "Excluded items used", "items",
    sum(mapply(function(f, id) if (f == 0) id %in% forms$item_id else id %in% sets[[f]], exc$form, exc$item_id)), max = 0)
  if (spec$n_forms > 1) {
    use <- table(unlist(lapply(sets, unique)))
    use <- use[!names(use) %in% c(if (!ext) anchor, inc$item_id)]
    put(0, "Item reuse across forms", "overlap", if (length(use)) max(use) else 0, max = spec$max_use)
    pu <- unlist(lapply(sets, function(s) unique(stats::na.omit(px[s]))))
    pu <- pu[!pu %in% px[c(if (!ext) anchor, inc$item_id)]]
    if (length(pu)) put(0, "Passage reuse across forms", "overlap", max(table(pu)), max = spec$max_use)
    if (!is.na(spec$max_overlap)) { o <- overlap_matrix(forms[forms$form > 0, ])
      put(0, "Shared items between forms", "overlap", max(o[upper.tri(o)]), max = spec$max_overlap) }
  }
  if (ext) put(0, "Anchor items also in a form", "overlap", length(intersect(anchor, unlist(sets))), max = 0)
  out <- do.call(rbind, out); rownames(out) <- NULL; out
}

#' Items shared by each pair of forms
#' @param forms Data frame with `form` and `item_id`.
#' @return Square matrix; the diagonal is the form length.
#' @export
overlap_matrix <- function(forms) {
  s <- split(forms$item_id, forms$form)
  o <- vapply(s, function(a) vapply(s, function(b) length(intersect(a, b)), 0L), integer(length(s)))
  matrix(o, length(s), dimnames = list(names(s), names(s)))
}
