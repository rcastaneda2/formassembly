one <- function(...) as_pool(data.frame(item_id = "x", ...))
items <- list(one(model = "3PL", a = 1.3, b = .4, c = .2), one(model = "2PL", a = .8, b = -1), one(model = "Rasch", b = .3),
  one(model = "GPCM", a = 1.1, b1 = -.7, b2 = .2, b3 = .9), one(model = "PCM", b1 = .5, b2 = -.2), one(model = "GRM", a = 1.4, b1 = -1, b2 = 0, b3 = 1.2))
th <- seq(-3, 3, .75)

test_that("information equals sum of P'^2 / P by numerical derivative", {
  for (D in c(1, 1.702)) for (it in items) {
    f <- function(t) item_probs(as.list(it[1, ]), t, D, step_cols(it)); h <- 1e-5
    want <- rowSums(((f(th + h) - f(th - h)) / (2 * h))^2 / f(th))
    expect_equal(item_curves(it, th, D)$info[1, ], want, tolerance = 1e-6)
    P <- f(th); expect_equal(rowSums(P), rep(1, length(th)))
    expect_equal(item_curves(it, th, D)$score[1, ], drop(P %*% (seq_len(ncol(P)) - 1)))
  }
})

test_that("curves agree with the functions taken from mstATA", {
  g <- items[[4]]; p <- unlist(g[c("a", "b1", "b2", "b3")])
  for (t in th) {
    expect_equal(unname(Pi_internal(t, rbind(p), "GPCM", D = 1.702)$Pi[1, ]), item_probs(as.list(g[1, ]), t, 1.702, step_cols(g))[1, ])
    if (requireNamespace("mstR", quietly = TRUE)) expect_equal(unname(mstR::Pi(t, rbind(p), "GPCM", D = 1.702)$Pi[1, ]), item_probs(as.list(g[1, ]), t, 1.702, step_cols(g))[1, ])
  }
})

test_that("score distribution matches full enumeration", {
  p <- as_pool(data.frame(item_id = 1:4, model = c("2PL", "3PL", "GPCM", "2PL"), a = c(1, .7, 1.2, 1.5), b = c(0, 1, NA, -.5), c = c(0, .2, NA, 0),
                          b1 = c(NA, NA, -.4, NA), b2 = c(NA, NA, .6, NA), max_points = c(1, 1, 2, 2)))
  pr <- lapply(1:4, function(i) item_probs(as.list(p[i, ]), .3, 1, step_cols(p))[1, ]); w <- c(1, 1, 1, 2)
  g <- expand.grid(lapply(pr, function(v) seq_along(v) - 1))
  prob <- apply(g, 1, function(r) prod(mapply(function(v, k) v[k + 1], pr, r))); s <- as.matrix(g) %*% w
  expect_equal(score_distribution(p, .3)[1, ], as.vector(tapply(prob, factor(s, 0:6), sum, default = 0)))
})
