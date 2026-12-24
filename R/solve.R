#' Solvers that are installed on this computer
#' @return Character vector of solver names for [form_spec()].
#' @export
available_solvers <- function() {
  pk <- c(HiGHS = "highs", GLPK = "Rglpk", lpsolve = "lpSolveAPI", Symphony = "Rsymphony", gurobi = "gurobi")
  names(pk)[vapply(pk, requireNamespace, NA, quietly = TRUE)]
}

# On Windows, HiGHS crashes R when the number of threads changes between solves in
# one session, so the first number used is kept until R restarts.
session <- new.env(parent = emptyenv())
steady_threads <- function(params, windows = .Platform$OS.type == "windows") {
  k <- params$threads; if (!windows || is.null(k)) return(params)
  if (is.null(session$threads)) session$threads <- k
  if (k != session$threads) message("Using ", session$threads, " threads: on Windows the number cannot change until R restarts.")
  params$threads <- session$threads; params
}

run_solver <- function(m, s, time_limit = s$time_limit, gap = s$gap, log = FALSE) {
  if (!s$name %in% available_solvers()) stop("Solver not installed: ", s$name, call. = FALSE)
  f <- function() solve_model(m, solver = s$name, time_limit = time_limit, mip_gap = 1e-6,
                              mip_abs_gap = gap, seed = s$seed, threads = s$threads, show_progress = log)
  if (log) f()$solution else suppressMessages(f()$solution)
}

extract_forms <- function(m, sol, pool) {
  g <- m$fa; x <- matrix(sol[seq_len(g$nx)] > .5, g$n, g$FT)
  w <- which(x, arr.ind = TRUE)
  d <- data.frame(form = as.integer(w[, 2]), item_id = g$ids[w[, 1]])
  common <- if (!is.null(g$a_at)) g$ids[sol[g$a_at] > .5] else g$ids[g$fixed]
  d$anchor <- d$item_id %in% common
  if (g$ext) { e <- d$form == g$FT; d$form[e] <- 0L; d$anchor[e] <- TRUE }
  order_forms(d, pool)
}

order_forms <- function(d, pool) {
  d <- d[order(d$form, match(d$item_id, pool$item_id)), ]
  d$position <- stats::ave(seq_len(nrow(d)), d$form, FUN = seq_along)
  rownames(d) <- NULL; d[c("form", "position", "item_id", "anchor")]
}

#' Assemble test forms
#'
#' @param pool Item pool from [as_pool()] or [read_pool()].
#' @param spec Specification from [form_spec()].
#' @param log Print the solver log?
#' @return A list of class `fa_result`: `status` (`"optimal"` within the gap,
#'   `"feasible"` when time ran out with a usable solution, `"infeasible"`,
#'   `"time limit"` or `"failed"`), `forms` (form, position, item_id, anchor;
#'   form 0 is an external anchor), `check` (see [check_forms()]), `objective`,
#'   `bound`, `runtime` and `provenance`.
#' @export
assemble_forms <- function(pool, spec, log = FALSE) {
  pr <- check_spec(pool, spec)
  if (length(pr)) stop(paste(pr, collapse = "\n"), call. = FALSE)
  t0 <- Sys.time(); left <- function() spec$solver$time_limit - as.numeric(Sys.time() - t0, units = "secs")
  m <- build_model(pool, spec); aim <- spec$objective$type != "none"
  ## Rough solves (each a second or two) followed by a polish; a full solve only
  ## if none of them comes close enough. Only HiGHS and gurobi can stop early.
  rough <- aim && spec$solver$name %in% c("HiGHS", "gurobi") && spec$solver$gap < 5
  plan <- if (rough) data.frame(gap = c(rep(5, 5), spec$solver$gap), seed = spec$solver$seed + c(0:4, 0)) else data.frame(gap = spec$solver$gap, seed = spec$solver$seed)
  gap <- spec$solver$gap; bound <- NA_real_; forms <- NULL; obj <- Inf; st <- "failed"
  hard_ok <- function(f) { k <- check_forms(pool, spec, f); all(k$ok | k$soft) }
  for (step in seq_len(nrow(plan))) {
    g <- plan$gap[step]; sv <- spec$solver; sv$seed <- plan$seed[step]
    if (!is.null(forms) && left() < 2) break
    s <- run_solver(m, sv, max(2, left()), g, log)
    if (is.null(s)) stop("The solver returned nothing.", call. = FALSE)
    st1 <- switch(s$solution_found, OPTIMAL = "optimal", FEASIBLE = "feasible", INFEASIBLE = "infeasible",
                  TIME_LIMIT = "time limit", "failed")
    if (!is.null(s$bound) && is.finite(s$bound)) bound <- max(bound, s$bound, na.rm = TRUE)
    else if (st1 == "optimal" && is.null(s$bound)) bound <- s$objval
    if (is.null(s$best_solution)) { if (is.null(forms)) st <- st1; break }
    new <- extract_forms(m, s$best_solution, pool); val <- s$objval
    if (aim && hard_ok(new)) {
      better <- polish_forms(pool, spec, new, goal = (if (is.na(bound)) -Inf else bound) + gap / 4)
      # polishing never makes a soft row worse, so the target gain is a lower bound
      gain <- as.numeric(objective_value(pool, spec, new)) - as.numeric(objective_value(pool, spec, better))
      if (gain > 0 && hard_ok(better)) { new <- better; val <- val - gain }
    }
    if (val < obj) { forms <- new; obj <- val }
    st <- if (st1 == "optimal" && g <= gap || (!is.na(bound) && obj - bound <= gap + 1e-9)) "optimal" else "feasible"
    if (st == "optimal") break
  }
  out <- list(status = st, spec = spec, runtime = as.numeric(Sys.time() - t0, units = "secs"),
              objective = if (is.finite(obj)) obj else NA_real_, bound = bound,
              exposure = stats::setNames(pool$exposure, pool$item_id),
              size = c(items = m$fa$n, variables = ncol(m$A), constraints = nrow(m$A)),
              provenance = provenance(pool, spec))
  if (!is.null(forms)) { out$forms <- forms; out$check <- check_forms(pool, spec, forms) }
  structure(out, class = "fa_result")
}

# The pool with the exposure counts it had when the run was made. Approving forms
# raises the counts, which must not make those same forms look ineligible.
run_pool <- function(pool, run) {
  if (!is.null(run$exposure)) { i <- match(pool$item_id, names(run$exposure)); pool$exposure[!is.na(i)] <- unname(run$exposure[i[!is.na(i)]]) }
  pool
}

provenance <- function(pool, spec) {
  pk <- c(HiGHS = "highs", GLPK = "Rglpk", lpsolve = "lpSolveAPI", Symphony = "Rsymphony", gurobi = "gurobi")[[spec$solver$name]]
  list(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), pool_md5 = md5_of(as.data.frame(pool)),
       R = R.version.string, formassembly = as.character(utils::packageVersion("formassembly")),
       solver = paste(spec$solver$name, "via", pk, utils::packageVersion(pk)), platform = R.version$platform)
}

# md5 of the CSV text, so it can be reproduced outside R
md5_of <- function(d) {
  f <- tempfile(fileext = ".csv"); on.exit(unlink(f))
  con <- file(f, "wb"); utils::write.csv(d, con, row.names = FALSE, eol = "\n", na = ""); close(con)
  unname(tools::md5sum(f))
}

#' @export
print.fa_result <- function(x, ...) {
  cat("Form assembly:", x$status, "in", format(round(x$runtime, 1)), "s\n")
  if (!is.null(x$forms)) {
    cat("Items per form:", toString(table(x$forms$form)), "\n")
    cat("Requirements met:", sum(x$check$ok), "of", nrow(x$check), "\n")
  }
  invisible(x)
}

#' Explain why no form exists
#'
#' Finds the smallest total loosening that makes the specification solvable, and
#' a set of requirements that conflict with each other: drop any one of them and
#' that conflict is gone. Other conflicts may exist beside the one reported.
#'
#' @param pool,spec Item pool and specification.
#' @param time_limit Seconds for the loosening step; each conflict test gets a
#'   sixth of it.
#' @param progress Function called with a message, or `NULL`.
#' @return A list with `relax` (requirement, form, limits, achieved value and a
#'   suggested change), `conflict` (requirement names), `conflict_proven`,
#'   `forms` (the nearest forms) and `message`.
#' @export
explain_infeasible <- function(pool, spec, time_limit = 60, progress = NULL) {
  say <- function(...) if (!is.null(progress)) progress(paste0(...))
  sp <- spec; sp$constraints$soft <- FALSE; sp$objective <- list(type = "none")
  # keep the item eligibility implied by the original objective
  pool2 <- pool[eligible_items(pool, spec), , drop = FALSE]
  s <- spec$solver; if (!"HiGHS" %in% available_solvers()) stop("Needs HiGHS.", call. = FALSE)
  s$name <- "HiGHS"
  # soft constraints cannot cause infeasibility
  sp$constraints <- sp$constraints[!spec$constraints$soft, , drop = FALSE]
  say("Looking for the smallest change that works")
  m <- build_model(pool2, sp, elastic = TRUE)
  e <- run_solver(m, s, time_limit, gap = 0.01)
  out <- list(relax = NULL, conflict = character(), conflict_proven = FALSE, forms = NULL)
  if (!is.null(e$best_solution)) {
    out$forms <- extract_forms(m, e$best_solution, pool2)
    ck <- check_forms(pool2, sp, out$forms); bad <- ck[!ck$ok, ]
    out$relax <- suggest_relaxation(bad, sp)
    out$relax_optimal <- e$solution_found == "OPTIMAL"
    if (!nrow(bad)) { out$message <- "All requirements can be met; the solver needed more time."; return(out) }
  } else out$message <- "Even with loosened limits no form exists. Check required, excluded and passage rules."

  g <- unique(m$specification$Requirement[m$specification$Relaxable])
  lim <- max(2, time_limit / 6)
  infeasible <- function(keep) identical(run_solver(build_model(pool2, sp, keep = keep, objective = FALSE), s, lim)$solution_found, "INFEASIBLE")
  if (infeasible(g)) {
    # try to drop likely innocent requirements first, in large chunks
    guilty <- unique(out$relax$requirement)
    g <- g[order(!startsWith(g, "Anchor:"), g %in% guilty)]
    size <- ceiling(length(g) / 2)
    repeat {
      at <- 1
      while (at <= length(g)) {
        drop <- g[at:min(at + size - 1, length(g))]
        say("Narrowing the conflict: ", length(g), " requirements left")
        if (infeasible(setdiff(g, drop))) g <- setdiff(g, drop) else at <- at + size
      }
      if (size == 1) break
      size <- ceiling(size / 2)
    }
    out$conflict <- g; out$conflict_proven <- TRUE
  }
  if (is.null(out$message)) out$message <- if (length(out$conflict))
    "These requirements cannot all hold at once." else "The conflict could not be proven in the time allowed."
  out
}

suggest_relaxation <- function(bad, spec) {
  if (!nrow(bad)) return(bad)
  parts <- lapply(split(bad, factor(bad$requirement, unique(bad$requirement))), function(d) {
    lo <- !is.na(d$min) & d$value < d$min; hi <- !is.na(d$max) & d$value > d$max
    r <- function(v) format(round(v, 2), trim = TRUE)
    s <- c(if (any(lo)) paste("lower the minimum from", r(d$min[1]), "to", r(floor(min(d$value[lo]) * 100) / 100)),
           if (any(hi)) paste("raise the maximum from", r(d$max[1]), "to", r(ceiling(max(d$value[hi]) * 100) / 100)))
    if (d$requirement[1] == "Enemy items") s <- paste("allow", sum(d$value), "enemy pair(s) together")
    data.frame(requirement = d$requirement[1], forms = toString(ifelse(d$form == 0, "all", d$form)),
               min = d$min[1], max = d$max[1], suggestion = paste(s, collapse = " and "),
               new_min = if (any(lo)) floor(min(d$value[lo]) * 100) / 100 else d$min[1],
               new_max = if (any(hi)) ceiling(max(d$value[hi]) * 100) / 100 else d$max[1])
  })
  out <- do.call(rbind, parts); rownames(out) <- NULL; out
}

#' Apply suggested loosening to a specification
#' @param spec Specification.
#' @param relax The `relax` table from [explain_infeasible()].
#' @return The specification with new limits for blueprint rows and form length.
#'   Other suggestions (enemies, anchors, reuse) are left for you to decide.
#' @export
apply_relaxation <- function(spec, relax) {
  for (i in seq_len(NROW(relax))) {
    r <- relax[i, ]; k <- which(spec$constraints$label == r$requirement)
    if (length(k)) { spec$constraints$min[k] <- r$new_min; spec$constraints$max[k] <- r$new_max }
    else if (r$requirement == "Form length") spec$length <- c(r$new_min, r$new_max)
  }
  spec
}
