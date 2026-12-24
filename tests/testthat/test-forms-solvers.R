small <- function() { p <- demo_pool(3); p <- p[which(is.na(p$passage_id))[1:24], ]; p$status <- "operational"; p$enemies <- NA; p$enemies[1] <- p$item_id[2]; p }
others <- setdiff(available_solvers(), "HiGHS")

test_that("every installed solver finds the same optimum", {
  skip_if(!length(others), "only HiGHS is installed"); p <- small(); al <- constraint("Algebra", min = 2, max = 3, condition = "content == \"Algebra\""); t <- target_values(p, -1:1, length = 6)
  for (o in list(target_match(-1:1, t$info, t$tcc), target_maximin(-1:1), target_classical(.6))) { a <- vapply(c("HiGHS", others), function(s) { r <- assemble_forms(p, form_spec(1, 6, al, o, solver = list(name = s, gap = 1e-4, time_limit = 30))); expect_true(all(r$check$ok), info = s); r$objective }, 0)
    expect_lt(diff(range(a)), .01) }
  for (s in others) expect_equal(assemble_forms(p, form_spec(1, 6, constraint("CR", min = 30, condition = "item_type == \"CR\""), solver = list(name = s, time_limit = 30)))$status, "infeasible", info = s)
})
test_that("SYMPHONY keeps a usable solution when time runs out", {
  skip_if_not_installed("Rsymphony"); p <- demo_pool(); t <- target_values(p, -2:2, length = 40)
  r <- assemble_forms(p, form_spec(1, 40, objective = target_match(-2:2, t$info, t$tcc), solver = list(name = "Symphony", gap = 1e-6, time_limit = 8)))
  expect_true(r$status %in% c("optimal", "feasible")); expect_true(all(r$check$ok))
})
test_that("a meaningless solution is recognized", {
  A <- Matrix::Matrix(matrix(1, 1, 3), sparse = TRUE); h <- function(x) solution_holds(x, A, "==", 2, rep(0, 3), rep(1, 3), rep("B", 3))
  expect_true(h(c(1, 1, 0))); expect_false(h(c(1, 0, 0))); expect_false(h(c(.5, .5, 1))); expect_false(h(c(2, 0, 0))); expect_false(h(c(NaN, 1, 1)))
})
