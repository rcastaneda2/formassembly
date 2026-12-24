follow <- function(job, until = function(s) s$state != "running", limit = 90) {
  seen <- character(); end <- Sys.time() + limit
  repeat { s <- job_poll(job); if (until(s) || Sys.time() > end) return(list(last = s, seen = unique(seen))); seen <- c(seen, s$message); Sys.sleep(.1) }
}
target <- function(p) { t <- target_values(p, -2:2, length = 40); target_match(-2:2, t$info, t$tcc) }

test_that("a background run reports progress and gives the same forms", {
  p <- demo_pool(); s <- form_spec(2, 40, objective = target(p)); f <- follow(job_start(p, s))
  expect_equal(f$last$state, "done"); expect_gt(length(f$seen), 0); expect_identical(f$last$result$forms, assemble_forms(p, s)$forms)
})
test_that("a background run can be stopped", {
  p <- demo_pool(); s <- form_spec(4, 40, objective = target(p), anchor = list(mode = "choose", n = 12), solver = list(gap = 1e-6, time_limit = 60)); j <- job_start(p, s)
  follow(j, function(s) s$state != "running" || grepl("Best so far", s$message), 40); expect_equal(job_poll(j)$state, "running"); job_stop(j); Sys.sleep(2)
  size <- file.size(file.path(j$dir, "log.txt")); Sys.sleep(3); expect_equal(file.size(file.path(j$dir, "log.txt")), size); expect_false(file.exists(file.path(j$dir, "result.rds")))
})
test_that("problems in a background run reach the app", {
  p <- demo_pool(); f <- follow(job_start(p, form_spec(1, 40, constraint("x", min = 1, condition = "nothing == 1")))); expect_equal(f$last$state, "error"); expect_match(f$last$message, "Unknown column")
})
