small <- function(n = 14, seed = 3) { p <- demo_pool(seed); p <- p[which(is.na(p$passage_id))[1:n], ]; p$status <- "operational"; p$enemies <- NA; p$enemies[1] <- p$item_id[2]; p }
solve1 <- list(gap = 1e-4, time_limit = 60)

test_that("the optimum equals brute force", {
  p <- small(); th <- c(-1, 0, 1); t <- target_values(p, th, length = 6); k <- constraint("Algebra", min = 2, max = 3, condition = "content == \"Algebra\"")
  sets <- combn(14, 6); alg <- p$content == "Algebra"
  sets <- sets[, colSums(matrix(alg[sets], 6)) %in% 2:3 & !apply(sets, 2, function(s) all(1:2 %in% s))]
  I <- item_curves(p, th); inf <- apply(sets, 2, function(s) colSums(I$info[s, ])); sc <- apply(sets, 2, function(s) colSums(I$score[s, ]))
  best <- min(100 * apply(abs(inf - t$info) / t$info, 2, max) + 100 * apply(abs(sc - t$tcc), 2, max) / max(t$tcc))
  r <- assemble_forms(p, form_spec(1, 6, k, target_match(th, t$info, t$tcc), solver = solve1))
  expect_equal(r$status, "optimal"); expect_true(all(r$check$ok)); expect_equal(r$objective, best, tolerance = 1e-4)
  r <- assemble_forms(p, form_spec(1, 6, k, target_maximin(th), solver = solve1))
  expect_equal(min(colSums(I$info[match(r$forms$item_id, p$item_id), ])), max(apply(inf, 2, min)), tolerance = 1e-5)
  r <- assemble_forms(p, form_spec(1, 6, k, target_classical(.6), solver = solve1))
  expect_equal(abs(mean(p$p_value[match(r$forms$item_id, p$item_id)]) - .6), min(abs(apply(sets, 2, function(s) mean(p$p_value[s])) - .6)), tolerance = 1e-5)
})

full <- function(mode = "choose", ...) { p <- demo_pool(); t <- target_values(p, -1:1, length = 24)
  list(p = p, s = form_spec(2, 24, rbind(constraint("Algebra", min = 4, max = 7, condition = "content == \"Algebra\""), constraint("Passages", "passages", 1, 1), constraint("DOK 3", min = 10, max = 40, unit = "percent", condition = "dok == 3")),
    target_match(-1:1, t$info, t$tcc), anchor = list(mode = mode, n = 6, items = p$item_id[3:8]), eligible = list(status = NULL), solver = list(time_limit = 30), ...)) }

test_that("every anchor design passes the independent check", {
  for (m in c("none", "choose", "fixed", "external")) { x <- full(m); r <- assemble_forms(x$p, x$s); expect_true(all(r$check$ok), info = m)
    o <- overlap_matrix(r$forms[r$forms$form > 0, ]); expect_equal(o[1, 2], if (m %in% c("choose", "fixed")) 6 else 0) }
})

test_that("solvers agree", {
  skip_if_not_installed("Rglpk"); p <- small(20); t <- target_values(p, 0, length = 5)
  a <- lapply(c("HiGHS", "GLPK"), function(n) assemble_forms(p, form_spec(2, 5, objective = target_match(0, t$info), solver = c(solve1, name = n)))$objective)
  expect_equal(a[[1]], a[[2]], tolerance = .01)
})

test_that("the checker notices each kind of damage", {
  x <- full(); r <- assemble_forms(x$p, x$s); f <- r$forms; p <- x$p
  fails <- function(forms, spec = x$s) unique(check_forms(p, spec, forms)$requirement[!check_forms(p, spec, forms)$ok])
  expect_length(fails(f), 0)
  expect_true("Form length" %in% fails(f[-which(f$form == 1 & !f$anchor)[1], ]))
  a <- f$item_id[f$anchor][1]; g <- f[!(f$form == 2 & f$item_id == a), ]; expect_true("Anchor items missing from a form" %in% fails(g))
  g <- f; g$item_id[which(!g$anchor & g$form == 1)[1]] <- "nope"; expect_true("Items found in the pool" %in% fails(g))
  g <- f; g$item_id[which(!g$anchor & g$form == 2)[1]] <- g$item_id[which(!g$anchor & g$form == 1)[1]]; expect_true("Item reuse across forms" %in% fails(g))
  ps <- which(!is.na(p$passage_id[match(f$item_id, p$item_id)]) & !f$anchor)[1]
  if (!is.na(ps)) expect_true("Passages kept whole" %in% fails(f[-ps, ]))
  p$enemies[match(f$item_id[1], p$item_id)] <- f$item_id[2]; expect_true("Enemy items" %in% fails(f))
  s <- x$s; s$exclude <- data.frame(form = 0, item_id = f$item_id[1]); expect_true("Excluded items used" %in% fails(f, s))
})

test_that("a contradiction is explained and the suggestion works", {
  x <- full("none"); x$s$constraints <- rbind(x$s$constraints, constraint("Few CR", max = 2, condition = "item_type == \"CR\""), constraint("CR algebra", min = 5, condition = "item_type == \"CR\" & content == \"Algebra\""))
  expect_equal(assemble_forms(x$p, x$s)$status, "infeasible"); w <- explain_infeasible(x$p, x$s, 30)
  expect_setequal(w$conflict, c("Few CR", "CR algebra")); expect_true(all(assemble_forms(x$p, apply_relaxation(x$s, w$relax))$check$ok))
})

test_that("swaps keep locked rules and undo cleanly", {
  x <- full(); r <- assemble_forms(x$p, x$s); id <- r$forms$item_id[!r$forms$anchor & is.na(x$p$passage_id[match(r$forms$item_id, x$p$item_id)]) & r$forms$form == 1][1]
  s <- suggest_swaps(x$p, x$s, r$forms, 1, id); expect_equal(s$violations[1], 0)
  g <- swap_item(x$p, r$forms, 1, id, s$item_id[1]); expect_true(all(check_forms(x$p, x$s, g)$ok))
  expect_identical(swap_item(x$p, g, 1, s$item_id[1], id), r$forms)
})

test_that("problems in a specification are reported before solving", {
  p <- small(); s <- form_spec(1, 5, constraint("A", min = 1, condition = "nothing == 1"), include = data.frame(form = 0, item_id = "zz"))
  expect_match(check_spec(p, s), "Unknown column", all = FALSE); expect_match(check_spec(p, s), "zz", all = FALSE)
  expect_error(assemble_forms(p, s))
})

test_that("conditions cannot run code", {
  p <- small()
  for (b in c("system('ls') == 1", "{dok == 1}", "(function() TRUE)()", "p_value[1] == 1", "get('dok') == 1", "dok == 1; dok == 2")) expect_error(eval_condition(b, p), info = b)
  expect_equal(eval_condition("content %in% c(\"Algebra\", \"Data\") & !(dok >= 2)", p), p$content %in% c("Algebra", "Data") & p$dok < 2)
})
