# Long solves run in a second R process, so the app stays usable and a run can
# be stopped. The two processes talk through files in a temporary folder.

job_start <- function(pool, spec, kind = c("assemble", "explain")) {
  kind <- match.arg(kind); dir <- tempfile("fa_job"); dir.create(dir)
  saveRDS(list(pool = pool, spec = spec, kind = kind), file.path(dir, "input.rds"))
  writeLines(c(paste0(".libPaths(", paste(deparse(.libPaths()), collapse = ""), ")"),
               paste0("getNamespace(\"formassembly\")$job_main(", deparse(normalizePath(dir, "/")), ")")), file.path(dir, "run.R"))
  exe <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  system2(exe, c("--vanilla", shQuote(file.path(dir, "run.R"))), stdout = file.path(dir, "log.txt"), stderr = file.path(dir, "err.txt"), wait = FALSE)
  list(dir = dir, kind = kind, started = Sys.time(), limit = spec$solver$time_limit * (if (kind == "assemble") 1 else 8) + 120)
}

job_main <- function(dir) {
  writeLines(as.character(Sys.getpid()), file.path(dir, "pid"))
  j <- readRDS(file.path(dir, "input.rds"))
  say <- function(m) writeLines(m, file.path(dir, "message.txt"))
  r <- tryCatch(if (j$kind == "assemble") assemble_forms(j$pool, j$spec, log = TRUE)
                else explain_infeasible(j$pool, j$spec, j$spec$solver$time_limit, say),
                error = function(e) structure(list(error = conditionMessage(e)), class = "job_error"))
  tmp <- file.path(dir, "result.tmp"); saveRDS(r, tmp); file.rename(tmp, file.path(dir, "result.rds"))
}

# list(state = "running" | "done" | "error", ...)
job_poll <- function(job) {
  f <- file.path(job$dir, "result.rds"); sec <- as.numeric(Sys.time() - job$started, units = "secs")
  if (file.exists(f)) {
    r <- readRDS(f)
    return(if (inherits(r, "job_error")) list(state = "error", message = r$error) else list(state = "done", result = r))
  }
  err <- file.path(job$dir, "err.txt"); e <- if (file.exists(err)) readLines(err, warn = FALSE)
  if (any(grepl("^Error|Execution halted", e))) return(list(state = "error", message = paste(utils::tail(e, 3), collapse = " ")))
  if (sec > job$limit) { job_stop(job); return(list(state = "error", message = "The solver process stopped responding.")) }
  list(state = "running", seconds = sec, message = job_message(job))
}

job_message <- function(job) {
  m <- file.path(job$dir, "message.txt"); if (file.exists(m)) return(paste(readLines(m, warn = FALSE), collapse = " "))
  l <- file.path(job$dir, "log.txt"); if (!file.exists(l)) return("Starting")
  x <- readLines(l, warn = FALSE); x <- x[grepl("%\\s|inf\\s", x) & grepl("s$", trimws(x))]
  if (!length(x)) return("Building the model")
  p <- strsplit(trimws(utils::tail(x, 1)), "\\s+")[[1]]; k <- grep("%$|^inf$|^Large$", p)
  k <- utils::tail(k, 1); if (!length(k) || k < 3) return("Solving")
  v <- suppressWarnings(as.numeric(p[c(k - 2, k - 1)]))
  if (is.na(v[2])) "Looking for a first solution" else paste0("Best so far ", format(round(v[2], 2)), ", proven limit ", format(round(v[1], 2)))
}

job_stop <- function(job) {
  p <- file.path(job$dir, "pid")
  if (file.exists(p) && !file.exists(file.path(job$dir, "result.rds"))) tools::pskill(as.integer(readLines(p, warn = FALSE)[1]))
  invisible()
}
