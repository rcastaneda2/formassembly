#' Projects: a pool, its scenarios and its approved forms
#'
#' A project is one `.rds` file. Approved versions are never overwritten, and
#' [verify_approvals()] shows whether a stored version still matches the checksum
#' taken when it was approved. This catches accidental change; it is not a
#' security control, since anyone who can write the file can change both.
#'
#' @param name Project name.
#' @param pool Item pool.
#' @return A list of class `fa_project`.
#' @export
new_project <- function(name, pool = NULL) structure(list(name = name, format = 1, created = Sys.time(), pool = pool, spec = NULL,
  runs = list(), approved = list(), log = data.frame(time = character(), action = character(), detail = character())), class = "fa_project")

#' @rdname new_project
#' @param project A project.
#' @param path File path.
#' @export
save_project <- function(project, path) { tmp <- paste0(path, ".tmp"); saveRDS(project, tmp); if (!file.rename(tmp, path)) stop("Could not write ", path, call. = FALSE); invisible(path) }

#' @rdname new_project
#' @export
load_project <- function(path) {
  p <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!inherits(p, "fa_project")) stop("This is not a form assembly project file.", call. = FALSE)
  p
}

#' @rdname new_project
#' @param run An `fa_result`, possibly with edited forms.
#' @param approver Name of the person approving.
#' @param note Reason or comment. Required when a hard requirement is not met.
#' @export
approve_run <- function(project, run, approver, note = "") {
  if (!nzchar(trimws(approver))) stop("Enter the name of the approver.", call. = FALSE)
  ck <- check_forms(project$pool, run$spec, run$forms); miss <- sum(!ck$ok & !ck$soft)
  if (miss && !nzchar(trimws(note))) stop(miss, " requirement check(s) are not met. Give a reason to approve anyway.", call. = FALSE)
  sum5 <- md5_of(run$forms)
  if (any(vapply(project$approved, function(a) a$md5 == sum5, NA))) stop("These exact forms are already approved.", call. = FALSE)
  v <- length(project$approved) + 1
  project$approved[[v]] <- list(version = v, approver = trimws(approver), note = trimws(note), date = format(Sys.time(), "%Y-%m-%d %H:%M"),
    unmet = miss, md5 = sum5, run = run, pool = run_pool(project$pool, run))
  # every form counts as one use of its items
  hit <- table(run$forms$item_id[run$forms$form > 0]); at <- match(names(hit), project$pool$item_id)
  project$pool$exposure[at] <- project$pool$exposure[at] + as.vector(hit)
  ext <- match(run$forms$item_id[run$forms$form == 0], project$pool$item_id)
  project$pool$exposure[ext] <- project$pool$exposure[ext] + run$spec$n_forms
  project
}

#' @rdname new_project
#' @export
verify_approvals <- function(project) {
  a <- project$approved
  if (!length(a)) return(data.frame(version = integer(), approver = character(), date = character(), forms = integer(), unmet = integer(), note = character(), intact = logical()))
  do.call(rbind, lapply(a, function(z) data.frame(version = z$version, approver = z$approver, date = z$date, forms = z$run$spec$n_forms, unmet = z$unmet, note = z$note, intact = md5_of(z$run$forms) == z$md5)))
}
