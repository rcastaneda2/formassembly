# Conditions such as  content == "Algebra" & dok >= 2  are parsed and evaluated
# by hand, never with eval(), so text typed into the app cannot run code.
CMP <- c("==", "!=", "<", ">", "<=", ">=", "%in%")

eval_condition <- function(text, data) {
  n <- nrow(data)
  if (is.null(text) || is.na(text) || !nzchar(trimws(text))) return(rep(TRUE, n))
  ex <- tryCatch(parse(text = text, keep.source = FALSE),
                 error = function(e) stop("Cannot read the condition: ", text, call. = FALSE))
  if (length(ex) != 1) stop("Write one condition: ", text, call. = FALSE)
  walk <- function(e) {
    if (is.name(e)) {
      v <- as.character(e)
      if (v %in% c("T", "F") && !v %in% names(data)) return(v == "T")
      if (!v %in% names(data)) stop("Unknown column in condition: ", v, call. = FALSE)
      return(data[[v]])
    }
    if (is.atomic(e) && length(e) == 1) return(e)
    if (!is.call(e) || !is.name(e[[1]])) stop("Not allowed in a condition: ", deparse(e)[1], call. = FALSE)
    f <- as.character(e[[1]]); a <- lapply(as.list(e)[-1], walk)
    if (f == "(") return(a[[1]])
    if (f == "c") return(unlist(a))
    if (f == "-" && length(a) == 1) return(-a[[1]])
    if (f == "!") return(!a[[1]])
    if (f == "is.na" && length(a) == 1) return(is.na(a[[1]]))
    if (f %in% c(CMP, "&", "|") && length(a) == 2) return(switch(f, "%in%" = a[[1]] %in% a[[2]],
      "==" = a[[1]] == a[[2]], "!=" = a[[1]] != a[[2]], "<" = a[[1]] < a[[2]], ">" = a[[1]] > a[[2]],
      "<=" = a[[1]] <= a[[2]], ">=" = a[[1]] >= a[[2]], "&" = a[[1]] & a[[2]], "|" = a[[1]] | a[[2]]))
    stop("Not allowed in a condition: ", f, call. = FALSE)
  }
  r <- walk(ex[[1]])
  if (!is.logical(r)) stop("The condition must be true or false for each item: ", text, call. = FALSE)
  r <- rep_len(r, n); r[is.na(r)] <- FALSE; r
}

#' One blueprint constraint
#'
#' Each constraint applies to every form.
#'
#' @param label Name shown in tables and reports.
#' @param type `"count"` (items, points or percent of items that meet
#'   `condition`), `"sum"` or `"mean"` (of a numeric `attribute` over items that
#'   meet `condition`), `"passages"` (number of passages) or `"passage_sum"`
#'   (`attribute` counted once per passage).
#' @param min,max Limits; `NA` for none.
#' @param condition Text such as `content == "Algebra" & dok >= 2`. Empty means
#'   all items.
#' @param unit For counts: `"items"`, `"points"` or `"percent"`.
#' @param attribute Numeric pool column for sum and mean types.
#' @param soft If `TRUE` the solver may violate it at a cost of `weight` per unit.
#' @param weight Cost per item, point or passage, in the same units as a one
#'   percentage point deviation from the target.
#' @param enabled Set to `FALSE` to keep but ignore the constraint.
#' @return A one-row data frame.
#' @export
constraint <- function(label, type = c("count", "sum", "mean", "passages", "passage_sum"),
                       min = NA, max = NA, condition = "", unit = c("items", "points", "percent"),
                       attribute = "", soft = FALSE, weight = 10, enabled = TRUE) {
  data.frame(label = label, type = match.arg(type), condition = condition, attribute = attribute,
             min = as.numeric(min), max = as.numeric(max), unit = match.arg(unit), soft = soft,
             weight = weight, enabled = enabled, stringsAsFactors = FALSE)
}

empty_constraints <- function() constraint("x")[0, ]

#' Describe the forms to build
#'
#' @param n_forms Number of parallel forms.
#' @param length Items per form: one number or `c(min, max)`. An external anchor
#'   is not included.
#' @param constraints Rows from [constraint()], combined with `rbind()`.
#' @param objective From [target_match()], [target_maximin()],
#'   [target_classical()] or `list(type = "none")`.
#' @param anchor List with `mode`: `"none"`, `"choose"` (solver picks `n` common
#'   items inside the forms), `"fixed"` (common items in `items`) or
#'   `"external"` (a separate common block of `n` items).
#' @param anchor_represent If `TRUE`, item-count and percent constraints are also
#'   applied to the anchor in proportion to its length.
#' @param passages List with `rule` (`"all"` uses every eligible item of a chosen
#'   passage, `"some"` takes `min` to `max` of them).
#' @param max_use Most forms a non-anchor item may appear in.
#' @param max_overlap Most items any two forms may share, or `NA`.
#' @param eligible List with `status` (allowed values, `NULL` for all) and
#'   `max_exposure` (items used this many times or more are excluded).
#' @param enemies Keep enemy items apart?
#' @param include,exclude Data frames with `form` (0 = every form) and `item_id`.
#' @param D IRT scaling constant.
#' @param population List with `mean` and `sd` of ability, for predicted scores.
#' @param solver List with `name` (`"HiGHS"`, `"GLPK"`, `"lpsolve"`,
#'   `"Symphony"`, `"gurobi"`), `time_limit` seconds, `gap` (stop when within
#'   this many percentage points of the best possible), `seed` and `threads`.
#' @return A list of class `fa_spec`.
#' @export
form_spec <- function(n_forms = 1, length = 40, constraints = empty_constraints(),
                      objective = list(type = "none"), anchor = list(mode = "none"),
                      anchor_represent = TRUE,
                      passages = list(rule = "all"), max_use = 1, max_overlap = NA,
                      eligible = list(status = "operational", max_exposure = NA),
                      enemies = TRUE, include = NULL, exclude = NULL, D = 1,
                      population = list(mean = 0, sd = 1), solver = list()) {
  none <- data.frame(form = integer(), item_id = character())
  a <- utils::modifyList(list(mode = "none", n = 0, items = character()), anchor)
  if (a$mode == "fixed") a$n <- base::length(a$items)
  structure(list(n_forms = as.integer(n_forms), length = rep_len(as.numeric(length), 2),
    constraints = constraints, objective = objective, anchor = a, anchor_represent = anchor_represent,
    passages = utils::modifyList(list(rule = "all", min = 1, max = 99), passages),
    max_use = max_use, max_overlap = max_overlap,
    eligible = utils::modifyList(list(status = NULL, max_exposure = NA), eligible),
    enemies = enemies, include = include %||% none, exclude = exclude %||% none, D = D,
    population = population,
    solver = utils::modifyList(list(name = "HiGHS", time_limit = 60, gap = 1, seed = 200, threads = 2), solver)),
    class = "fa_spec")
}

#' Check a specification against a pool
#' @param pool,spec Item pool and specification.
#' @return Character vector of problems, empty when none.
#' @export
check_spec <- function(pool, spec) {
  p <- character(); add <- function(...) p <<- c(p, paste0(...))
  tol <- 1e-9
  if (is.na(spec$n_forms) || spec$n_forms < 1) add("Number of forms must be at least 1.")
  if (anyNA(spec$length) || any(spec$length < 1) || spec$length[1] > spec$length[2]) add("Form length is not valid.")
  k <- spec$constraints[spec$constraints$enabled, ]
  for (i in seq_len(nrow(k))) {
    r <- k[i, ]
    ok <- tryCatch({ eval_condition(r$condition, pool); TRUE }, error = function(e) { add(r$label, ": ", conditionMessage(e)); FALSE })
    if (is.na(r$min) && is.na(r$max)) add(r$label, ": give a minimum or a maximum.")
    if (!is.na(r$min) && !is.na(r$max) && r$min > r$max + tol) add(r$label, ": minimum is above maximum.")
    if (r$type %in% c("sum", "mean", "passage_sum")) {
      if (!r$attribute %in% names(pool)) add(r$label, ": column ", r$attribute, " is not in the pool.")
      else if (!is.numeric(pool[[r$attribute]])) add(r$label, ": column ", r$attribute, " is not numeric.")
      else if (ok && r$type != "passage_sum" &&
               anyNA(pool[[r$attribute]][eligible_items(pool, spec) & eval_condition(r$condition, pool)]))
        add(r$label, ": column ", r$attribute, " has missing values among eligible items.")
    }
  }
  if (anyDuplicated(k$label)) add("Constraint names must be unique: ", toString(unique(k$label[duplicated(k$label)])))
  ids <- c(spec$include$item_id, spec$exclude$item_id, spec$anchor$items)
  if (length(setdiff(ids, pool$item_id))) add("Items not in the pool: ", toString(setdiff(ids, pool$item_id)))
  frozen <- c(spec$include$item_id, spec$anchor$items)
  inel <- intersect(frozen, pool$item_id[!eligible_items(pool, spec)])
  if (length(inel)) add("Required items that are not eligible (status or exposure): ", toString(inel))
  ex <- spec$exclude
  both <- merge(spec$include, ex, by = "item_id", suffixes = c(".i", ".e"))
  both <- both[both$form.i == both$form.e | both$form.i == 0 | both$form.e == 0, ]
  if (nrow(both)) add("Items both required and excluded: ", toString(unique(both$item_id)))
  if (spec$anchor$mode %in% c("choose", "external") && (is.na(spec$anchor$n) || spec$anchor$n < 1)) add("Anchor length must be at least 1.")
  if (spec$anchor$mode %in% c("choose", "fixed") && spec$anchor$n > spec$length[2]) add("The anchor is longer than the form.")
  o <- spec$objective
  if (o$type %in% c("match", "maximin")) {
    if (!length(o$theta)) add("The target has no ability points.")
    if (!"model" %in% names(pool) || all(is.na(pool$model))) add("The pool has no IRT parameters; use a classical target.")
    else if (o$type == "match" && !is.null(o$info) && any(!is.finite(o$info) | o$info <= 0)) add("Target information must be positive.")
  }
  if (o$type == "classical" && !"p_value" %in% names(pool)) add("A classical target needs a p_value column.")
  p
}

# Items the solver may use. Items without the statistics the objective needs are out.
eligible_items <- function(pool, spec) {
  e <- rep(TRUE, nrow(pool))
  if (length(spec$eligible$status)) e <- e & pool$status %in% spec$eligible$status
  if (!is.na(spec$eligible$max_exposure)) e <- e & pool$exposure < spec$eligible$max_exposure
  if (spec$objective$type %in% c("match", "maximin")) e <- e & !is.na(pool$model)
  if (spec$objective$type == "classical") e <- e & !is.na(pool$p_value)
  e
}
