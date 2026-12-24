form_label <- function(f) ifelse(f == 0, "Anchor", paste("Form", f))
form_colors <- function(k) grDevices::hcl.colors(max(k, 2), "Dark 3")[seq_len(k)]

#' Plot form curves
#' @param ev Result of [evaluate_forms()].
#' @param spec Specification; its target is drawn as points.
#' @param what `"info"`, `"csem"`, `"tcc"` or `"scores"`.
#' @return `NULL`. Draws a plot.
#' @export
plot_forms <- function(ev, spec, what = c("info", "csem", "tcc", "scores")) {
  what <- match.arg(what); o <- spec$objective
  d <- if (what == "scores") ev$scores else ev$curves
  if (is.null(d) || !nrow(d)) { graphics::plot.new(); graphics::text(.5, .5, "These forms have uncalibrated items."); return(invisible()) }
  x <- if (what == "scores") "score" else "theta"; y <- if (what == "scores") "probability" else what
  if (what %in% c("info", "csem")) d <- d[abs(d$theta) <= 3.05, ]
  d <- d[d$form > 0, ]; fs <- unique(d$form); col <- form_colors(length(fs))
  pts <- if (what == "info" && !is.null(o$info)) o$info else if (what == "tcc" && !is.null(o$tcc)) o$tcc else
    if (what == "csem" && !is.null(o$info)) 1 / sqrt(o$info)
  top <- if (what == "csem") min(max(d$csem), 1.5) else max(d[[y]], pts) * 1.05
  op <- graphics::par(mar = c(4, 4.2, 1, 1), las = 1); on.exit(graphics::par(op))
  graphics::plot(range(d[[x]]), c(0, top), type = "n", bty = "l", xlab = if (x == "theta") "Ability (theta)" else "Score",
    ylab = c(info = "Information", csem = "Standard error", tcc = "Expected score", scores = "Predicted proportion")[[what]])
  graphics::grid(col = "#e6e9ed", lty = 1)
  for (i in seq_along(fs)) graphics::lines(d[[x]][d$form == fs[i]], d[[y]][d$form == fs[i]], col = col[i], lwd = 2.2, lty = (i - 1) %% 4 + 1)
  if (length(pts)) graphics::points(o$theta, pts, pch = 4, lwd = 2.2, cex = 1.3)
  graphics::legend(if (what %in% c("tcc")) "topleft" else "topright", c(form_label(fs), if (length(pts)) "Target"), bty = "n",
    col = c(col, if (length(pts)) "black"), lwd = c(rep(2.2, length(fs)), if (length(pts)) NA), lty = c((seq_along(fs) - 1) %% 4 + 1, if (length(pts)) NA),
    pch = c(rep(NA, length(fs)), if (length(pts)) 4))
  invisible()
}

form_map <- function(pool, forms) {
  at <- match(forms$item_id, pool$item_id); drop <- c("item_id", "enemies")
  k <- as.data.frame(pool)[at, setdiff(names(pool), drop), drop = FALSE]
  k <- k[, vapply(k, function(v) !all(is.na(v)), NA), drop = FALSE]
  out <- cbind(form = form_label(forms$form), forms[c("position", "item_id")], anchor = ifelse(forms$anchor, "yes", ""), k)
  rownames(out) <- NULL; out
}
check_table <- function(ck) data.frame(form = ifelse(ck$form == 0, "All / anchor", form_label(ck$form)), requirement = ck$requirement, value = round(ck$value, 3),
  min = ck$min, max = ck$max, result = ifelse(ck$ok, "met", ifelse(ck$soft, "missed (soft)", "NOT MET")))
overlap_table <- function(forms) { o <- overlap_matrix(forms); d <- data.frame(form = form_label(as.integer(rownames(o))), o, check.names = FALSE); names(d)[-1] <- d$form; rownames(d) <- NULL; d }

#' Export forms to Excel
#'
#' Sheets: form map with all item metadata, answer keys, requirement checks,
#' predicted statistics, curves and overlap.
#' @param path Output `.xlsx` file.
#' @param pool,spec,forms Item pool, specification and forms.
#' @return `path`, invisibly.
#' @export
export_excel <- function(path, pool, spec, forms) {
  ev <- evaluate_forms(pool, spec, forms); at <- match(forms$item_id, pool$item_id)
  s <- list(`Form map` = form_map(pool, forms))
  if ("key" %in% names(pool)) s$`Answer keys` <- data.frame(form = form_label(forms$form), position = forms$position, item_id = forms$item_id, key = pool$key[at], points = pool$max_points[at])
  s$Requirements <- check_table(check_forms(pool, spec, forms)); s$Statistics <- ev$summary
  if (!is.null(ev$curves)) s$Curves <- ev$curves
  s$Overlap <- overlap_table(forms)
  write_xlsx(path, s)
}

#' Write the assembly report as a Word document
#' @param path Output `.docx` file.
#' @param pool,result Item pool and an `fa_result`.
#' @param title Report title.
#' @param log Data frame of manual changes, or `NULL`.
#' @param approval List with `version`, `approver`, `date`, `note` and `md5`, or `NULL`.
#' @return `path`, invisibly.
#' @export
export_report <- function(path, pool, result, title = "Form assembly report", log = NULL, approval = NULL) {
  pool <- run_pool(pool, result); spec <- result$spec; forms <- result$forms; ev <- evaluate_forms(pool, spec, forms); ck <- check_forms(pool, spec, forms)
  img <- list(); fig <- function(w) { f <- tempfile(fileext = ".png"); grDevices::png(f, 1500, 750, res = 150); plot_forms(ev, spec, w); grDevices::dev.off(); b <- readBin(f, "raw", file.size(f)); unlink(f); b }
  kv <- function(...) { v <- list(...); data.frame(Setting = names(v), Value = vapply(v, function(z) paste(z, collapse = ", "), ""), row.names = NULL) }
  o <- spec$objective; pv <- result$provenance; hard <- !ck$ok & !ck$soft
  range_txt <- function(a, b) ifelse(is.na(a), paste("at most", b), ifelse(is.na(b), paste("at least", a), ifelse(a == b, as.character(a), paste(a, "to", b))))
  ks <- spec$constraints[spec$constraints$enabled, ]
  obj <- switch(o$type, none = "Meet the requirements only", match = paste("Match target", paste(c(if (!is.null(o$info)) "information", if (!is.null(o$tcc)) "expected score"), collapse = " and ")),
                maximin = "Maximize the lowest information across the chosen abilities", classical = paste("Mean p-value of", o$p_mean))
  b <- c(w_p(title, "Title"),
    if (!is.null(approval)) w_p(paste0("Approved version ", approval$version, " by ", approval$approver, " on ", approval$date, ". ", approval$note)) else w_p("Draft. These forms have not been approved."),
    w_p(if (any(hard)) paste(sum(hard), "requirement checks are not met; see the requirement table.") else paste("All", sum(!ck$soft), "hard requirement checks are met.")),
    w_p("Design", "Heading1"),
    w_table(kv(Forms = spec$n_forms, `Items per form` = range_txt(spec$length[1], spec$length[2]),
      Anchor = switch(spec$anchor$mode, none = "None", choose = paste(spec$anchor$n, "common items chosen by the solver"), fixed = paste(spec$anchor$n, "fixed common items"), external = paste(spec$anchor$n, "items in a separate block")),
      Passages = if (spec$passages$rule == "all") "All eligible items of a chosen passage" else paste(spec$passages$min, "to", spec$passages$max, "items per passage"),
      `Most forms per non-anchor item` = spec$max_use, `Eligible status` = if (length(spec$eligible$status)) spec$eligible$status else "Any",
      `Exposure limit` = if (is.na(spec$eligible$max_exposure)) "None" else paste("used fewer than", spec$eligible$max_exposure, "times"),
      `Eligible items` = result$size[["items"]], Objective = obj, `IRT scaling constant D` = spec$D)),
    w_p("Blueprint", "Heading1"),
    w_table(data.frame(Requirement = ks$label, Applies.to = ifelse(nzchar(ks$condition), ks$condition, "All items"), Measure = ifelse(ks$type == "count", ks$unit, paste(gsub("_", " ", ks$type), ks$attribute)),
      Limits = range_txt(ks$min, ks$max), Kind = ifelse(ks$soft, "soft", "hard"))),
    if (length(o$theta)) c(w_p("Target", "Heading2"), w_table(data.frame(Ability = o$theta, Information = if (o$type == "match") o$info %||% NA_real_ else NA_real_, Expected.score = o$tcc %||% NA_real_)[, c(TRUE, o$type == "match" && !is.null(o$info), !is.null(o$tcc)), drop = FALSE])),
    w_p("Results", "Heading1"),
    w_table(with(ev$summary, data.frame(Form = form_label(form), Items = items, Points = points, Mean.b = mean_b, SD.b = sd_b, Mean.score = predicted_mean, SD.score = predicted_sd, Reliability = reliability, Mean.p = mean_p))),
    w_p(paste0("Mean score, SD and reliability are predictions for normally distributed ability with mean ", spec$population$mean, " and SD ", spec$population$sd, ".")))
  if (!is.null(ev$curves)) {
    for (w in c("info", "csem", "tcc")) img[[length(img) + 1]] <- fig(w)
    b <- c(b, w_p("Test information", "Heading2"), w_image(1, "Test information by form"), w_p("Standard error of ability", "Heading2"), w_image(2, "Standard error by form"), w_p("Expected score", "Heading2"), w_image(3, "Expected score by form"))
  }
  b <- c(b, w_p("Items shared between forms", "Heading2"), w_table(overlap_table(forms)), w_p("Requirement checks", "Heading1"),
    w_p("Recomputed from the item lists, independently of the optimization model."), w_table(stats::setNames(check_table(ck), c("Form", "Requirement", "Value", "Min", "Max", "Result"))),
    w_p("Item lists", "Heading1"))
  for (f in sort(unique(forms$form))) { i <- forms[forms$form == f, ]; at <- match(i$item_id, pool$item_id)
    b <- c(b, w_p(form_label(f), "Heading2"), w_table(data.frame(Position = i$position, Item = i$item_id, Passage = pool$passage_id[at], Points = pool$max_points[at], Anchor = ifelse(i$anchor, "yes", ""))[, c(TRUE, TRUE, any(!is.na(pool$passage_id[at])), TRUE, any(i$anchor))])) }
  b <- c(b, w_p("Manual changes", "Heading1"), if (NROW(log)) w_table(log) else w_p("None."), w_p("How this was produced", "Heading1"),
    w_table(kv(`Assembled` = pv$time, Solver = pv$solver, Outcome = if (result$status == "optimal") paste0("Within ", spec$solver$gap, " percentage point(s) of the best possible") else result$status,
      `Random seed` = spec$solver$seed, `Pool checksum (MD5)` = pv$pool_md5, `Forms checksum (MD5)` = md5_of(forms), Software = paste("formassembly", pv$formassembly, "on", pv$R))))
  write_docx(path, b, img)
}

#' Save everything needed to repeat a run
#'
#' A zip with the pool, the specification, the forms and `run.R`, which
#' assembles again and compares.
#' @param path Output `.zip` file.
#' @param pool,result Item pool and an `fa_result`.
#' @return `path`, invisibly.
#' @export
export_script <- function(path, pool, result) {
  csv <- function(d) { f <- tempfile(); on.exit(unlink(f)); con <- file(f, "wb"); utils::write.csv(d, con, row.names = FALSE, na = "", eol = "\n", fileEncoding = "UTF-8"); close(con); readBin(f, "raw", file.size(f)) }
  # 17 digits so parameters survive the trip through text exactly
  p <- as.data.frame(run_pool(pool, result)); for (v in names(p)) if (is.double(p[[v]])) p[[v]] <- ifelse(is.na(p[[v]]), NA, vapply(p[[v]], function(z) { s <- format(z, digits = 15); if (is.na(z) || as.numeric(s) == z) s else sprintf("%.17g", z) }, ""))
  spec <- c("# The specification used for this run", paste0("spec <- ", paste(deparse(unclass(result$spec), control = c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17"), width.cutoff = 100), collapse = "\n")), "class(spec) <- \"fa_spec\"")
  run <- c("# Repeats the assembly and compares it with the saved forms.", paste0("# Original run: ", result$provenance$time, ", ", result$provenance$solver, ", ", result$provenance$R),
    "library(formassembly)", "pool <- read_pool(\"pool.csv\")", "source(\"spec.R\")", "result <- assemble_forms(pool, spec)", "print(result)",
    "saved <- read.csv(\"forms.csv\", colClasses = c(item_id = \"character\"))",
    "same <- nrow(saved) == nrow(result$forms) && all(saved$form == result$forms$form & saved$item_id == result$forms$item_id)",
    "cat(if (same) \"The saved forms were reproduced exactly.\\n\" else \"The forms differ from the saved ones (manual edits, a time limit, or another solver version).\\n\")",
    "print(subset(check_forms(pool, spec, saved), !ok))")
  write_zip(path, list(`run.R` = run, `spec.R` = spec, `pool.csv` = csv(p), `forms.csv` = csv(result$forms)))
}
