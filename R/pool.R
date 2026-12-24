NUMERIC_COLS <- c("a", "b", "c", "d", "max_points", "exposure", "p_value", "pbis", "time_sec")

#' Column names the pool understands
#' @return A named character vector of canonical columns and what they hold.
#' @export
pool_columns <- function() c(
  item_id = "Unique item ID (required)", status = "Item status, e.g. operational",
  model = "IRT model: Rasch, 1PL, 2PL, 3PL, 4PL, PCM, GPCM, GRM",
  a = "Discrimination", b = "Difficulty", c = "Lower asymptote", d = "Upper asymptote",
  b1 = "Step/threshold 1", b2 = "Step/threshold 2", b3 = "Step/threshold 3",
  b4 = "Step/threshold 4", b5 = "Step/threshold 5",
  max_points = "Maximum points", passage_id = "Passage or stimulus ID",
  key = "Answer key", enemies = "Enemy item IDs, separated by ;",
  exposure = "Times used so far", p_value = "Classical p-value (0-1)",
  pbis = "Item-total correlation", time_sec = "Expected time in seconds")

#' Turn a data frame into an item pool
#'
#' Renames mapped columns, fills defaults and normalizes types. Columns that are
#' not mapped are kept and can be used in constraints.
#'
#' @param x A data frame, one row per item.
#' @param mapping Named character vector: canonical name = column in `x`.
#' @return A data frame of class `fa_pool`.
#' @export
as_pool <- function(x, mapping = NULL) {
  x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  if (length(mapping)) {
    mapping <- mapping[nzchar(mapping)]
    miss <- setdiff(mapping, names(x))
    if (length(miss)) stop("Mapped columns not in the file: ", toString(miss), call. = FALSE)
    if (anyDuplicated(mapping)) stop("A file column is mapped twice.", call. = FALSE)
    pos <- match(mapping, names(x))
    clash <- setdiff(which(names(x) %in% names(mapping)), pos)
    names(x)[clash] <- paste0(names(x)[clash], "_original")
    names(x)[pos] <- names(mapping)
  }
  names(x) <- make.names(names(x), unique = TRUE)
  if (!"item_id" %in% names(x)) stop("The pool needs an item_id column.", call. = FALSE)
  for (v in names(x)) if (is.factor(x[[v]]) || is.character(x[[v]])) {
    s <- trimws(as.character(x[[v]])); s[s %in% c("", "NA")] <- NA; x[[v]] <- s
  }
  bad <- character()
  keep_text <- c("item_id", "passage_id", "enemies", "key", "status", "model", NUMERIC_COLS, step_cols(x))
  for (v in setdiff(names(x), keep_text)) if (is.character(x[[v]])) x[[v]] <- text_to_number(x[[v]])
  for (v in intersect(c(NUMERIC_COLS, grep("^b[1-9][0-9]*$", names(x), value = TRUE)), names(x))) {
    num <- suppressWarnings(as.numeric(x[[v]]))
    if (any(is.na(num) & !is.na(x[[v]]))) bad <- c(bad, v)
    x[[v]] <- num
  }
  x$item_id <- id_text(x$item_id)
  if ("passage_id" %in% names(x)) x$passage_id <- id_text(x$passage_id)
  else x$passage_id <- NA_character_
  if (!"status" %in% names(x)) x$status <- "operational"
  if (!"exposure" %in% names(x)) x$exposure <- 0
  x$exposure[is.na(x$exposure)] <- 0
  if (!"enemies" %in% names(x)) x$enemies <- NA_character_
  steps <- step_cols(x)
  if ("model" %in% names(x) || "b" %in% names(x)) {
    if (!"model" %in% names(x)) x$model <- NA_character_
    x$model <- toupper(gsub("[^A-Za-z0-9]", "", x$model)); x$model[x$model %in% ""] <- NA
    for (v in c("a", "b", "c", "d")) if (!v %in% names(x)) x[[v]] <- NA_real_
    guess <- is.na(x$model) & !is.na(x$b)
    x$model[guess] <- ifelse(!is.na(x$c[guess]) & x$c[guess] > 0, "3PL",
                             ifelse(!is.na(x$a[guess]), "2PL", "RASCH"))
    x$a[is.na(x$a) & x$model %in% c("RASCH", "1PL", "PCM")] <- 1
    dic <- x$model %in% DICHO
    x$c[is.na(x$c) & dic & x$model != "3PL" & x$model != "4PL"] <- 0
    x$d[is.na(x$d) & dic & x$model != "4PL"] <- 1
  }
  if (!"max_points" %in% names(x)) x$max_points <- NA_real_
  k <- if (length(steps)) rowSums(!is.na(x[steps])) else rep(0, nrow(x))
  poly <- if ("model" %in% names(x)) x$model %in% POLY else rep(FALSE, nrow(x))
  x$max_points <- ifelse(is.na(x$max_points), ifelse(poly, k, 1), x$max_points)
  structure(x, class = c("fa_pool", "data.frame"), nonnumeric = bad)
}

#' Read an item pool from CSV or Excel
#' @param path A `.csv`, `.txt` (tab separated) or `.xlsx` file.
#' @param mapping Optional column mapping, see [as_pool()].
#' @param sheet Worksheet number for Excel files.
#' @return An item pool.
#' @export
read_pool <- function(path, mapping = NULL, sheet = 1) as_pool(read_table_file(path, sheet), mapping)

read_table_file <- function(path, sheet = 1) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "xlsx") return(read_xlsx(path, sheet))
  if (!ext %in% c("csv", "txt", "tsv")) stop("Use a .csv, .txt, .tsv or .xlsx file.", call. = FALSE)
  # everything is read as text; as_pool() decides what is a number
  utils::read.table(path, header = TRUE, sep = if (ext == "csv") "," else "\t", quote = "\"",
                    comment.char = "", stringsAsFactors = FALSE, check.names = FALSE,
                    fill = TRUE, colClasses = "character", fileEncoding = "UTF-8-BOM", na.strings = character())
}

# Text columns become numbers only when nothing is lost: codes such as "007", or
# "1.1" next to "1.10", stay text.
text_to_number <- function(s) {
  v <- s[!is.na(s)]
  if (!length(v) || any(grepl("^[-+]?0[0-9]", v))) return(s)
  num <- suppressWarnings(as.numeric(v))
  if (anyNA(num) || length(unique(num)) != length(unique(v))) return(s)
  suppressWarnings(as.numeric(s))
}
id_text <- function(v) if (is.numeric(v)) ifelse(is.na(v), NA, format(v, scientific = FALSE, trim = TRUE, digits = 15)) else as.character(v)

#' Suggest a column mapping from common names
#' @param cols Column names in the file.
#' @return Named character vector, canonical = file column.
#' @export
guess_mapping <- function(cols) {
  alias <- list(item_id = c("itemid", "item", "id", "uin", "accnum", "accession", "itemname"),
    status = c("itemstatus", "usestatus"), model = c("irtmodel"), a = c("apar", "aparam", "disc", "discrimination", "slope"),
    b = c("bpar", "bparam", "diff", "difficulty", "measure"), c = c("cpar", "cparam", "guessing"), d = "dpar",
    b1 = c("step1", "d1", "threshold1"), b2 = c("step2", "d2", "threshold2"),
    b3 = c("step3", "d3", "threshold3"), b4 = c("step4", "d4", "threshold4"), b5 = c("step5", "d5", "threshold5"),
    max_points = c("points", "maxscore", "maxpts", "score"), passage_id = c("passage", "stimulus", "stimulusid", "setid", "passageid"),
    key = c("answerkey", "answer", "correct"), enemies = c("enemy", "enemyitems", "enemyitem", "foes"),
    exposure = c("usage", "uses", "timesused", "exposurecount"), p_value = c("pval", "p", "pplus", "pvalue"),
    pbis = c("rpbis", "ptbis", "itemtotal", "rit"), time_sec = c("time", "seconds", "responsetime"))
  key <- function(s) tolower(gsub("[^A-Za-z0-9]", "", s))
  out <- character()
  for (n in names(alias)) {
    hit <- which(key(cols) == key(n))
    if (!length(hit)) hit <- which(key(cols) %in% alias[[n]])
    hit <- hit[!cols[hit] %in% out]
    if (length(hit)) out[n] <- cols[hit[1]]
  }
  out
}

#' Check an item pool for problems
#' @param pool An item pool.
#' @return Data frame with `severity` (error or warning), `problem`, `items`
#'   (count) and `examples`. Errors must be fixed before assembly.
#' @export
validate_pool <- function(pool) {
  out <- list()
  add <- function(sev, problem, bad) {
    bad <- which(bad)
    if (length(bad)) out[[length(out) + 1]] <<- data.frame(
      severity = sev, problem = problem, items = length(bad),
      examples = toString(utils::head(pool$item_id[bad], 5)))
  }
  n <- nrow(pool); has <- function(v) v %in% names(pool)
  add("error", "Missing item ID", is.na(pool$item_id))
  add("error", "Duplicate item ID", duplicated(pool$item_id) & !is.na(pool$item_id))
  for (v in attr(pool, "nonnumeric")) add("error", paste0("Text in numeric column ", v, " (read as missing)"), is.na(pool[[v]]))
  add("error", "Points must be whole numbers of at least 1", is.na(pool$max_points) | pool$max_points < 1 | pool$max_points %% 1 != 0)
  if (has("model")) {
    m <- pool$model; dic <- m %in% DICHO; poly <- m %in% POLY
    add("error", "Unknown IRT model", !is.na(m) & !dic & !poly)
    add("error", "Missing parameters for the stated model",
        (dic & (is.na(pool$a) | is.na(pool$b) | is.na(pool$c) | is.na(pool$d))) |
          (poly & (is.na(pool$a) | (if (length(step_cols(pool))) rowSums(!is.na(pool[step_cols(pool)])) else 0) < 1)))
    add("error", "Discrimination is zero or negative", !is.na(pool$a) & pool$a <= 0 & (dic | poly))
    add("error", "Asymptotes out of range", dic & (pool$c < 0 | pool$d > 1 | pool$c >= pool$d) %in% TRUE)
    if (length(step_cols(pool)) && any(poly)) {
      S <- as.matrix(pool[step_cols(pool)]); k <- rowSums(!is.na(S))
      add("error", "Gap in the step parameters",
          poly & vapply(seq_len(n), function(i) any(is.na(S[i, seq_len(k[i])])), NA))
      add("error", "GRM thresholds are not increasing",
          m %in% "GRM" & vapply(seq_len(n), function(i) is.unsorted(S[i, !is.na(S[i, ])], strictly = TRUE), NA))
      add("error", "Points are not a multiple of the number of steps", poly & k > 0 & (pool$max_points %% pmax(k, 1)) != 0)
    }
    add("warning", "Implausible discrimination (below 0.2 or above 4)", !is.na(pool$a) & pool$a > 0 & (pool$a < .2 | pool$a > 4))
    add("warning", "Extreme difficulty (beyond +/-5)", !is.na(pool$b) & abs(pool$b) > 5)
    add("warning", "High lower asymptote (above 0.5)", dic & (pool$c > .5) %in% TRUE)
    add("warning", "Not calibrated", is.na(m))
  }
  if (has("key")) add("warning", "Missing answer key", is.na(pool$key) & pool$max_points == 1)
  if (has("p_value")) add("error", "p-value outside 0-1", (pool$p_value < 0 | pool$p_value > 1) %in% TRUE)
  if (has("pbis")) add("warning", "Negative item-total correlation", (pool$pbis < 0) %in% TRUE)
  en <- enemy_pairs(pool, drop_unknown = FALSE)
  add("warning", "Enemy list names an item that is not in the pool", pool$item_id %in% en$item[!en$enemy %in% pool$item_id])
  ps <- table(pool$passage_id)
  add("warning", "Passage with a single item", pool$passage_id %in% names(ps)[ps == 1])
  if (!length(out)) return(data.frame(severity = character(), problem = character(), items = integer(), examples = character()))
  out <- do.call(rbind, out); out[order(out$severity), ]
}

enemy_pairs <- function(pool, drop_unknown = TRUE) {
  l <- strsplit(ifelse(is.na(pool$enemies), "", as.character(pool$enemies)), "[;|, ]+")
  d <- data.frame(item = rep(pool$item_id, lengths(l)), enemy = unlist(l) %||% character())
  d <- d[nzchar(d$enemy) & d$item != d$enemy, , drop = FALSE]
  if (drop_unknown) d <- d[d$enemy %in% pool$item_id, , drop = FALSE]
  if (drop_unknown && nrow(d)) {
    d <- data.frame(item = pmin(d$item, d$enemy), enemy = pmax(d$item, d$enemy))
    d <- unique(d)
  }
  d
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' A synthetic item pool for trying things out
#'
#' All parameters are simulated. 480 items: 2PL/3PL multiple choice, some
#' two-point GPCM items, and reading passages.
#' @param seed Random seed.
#' @return An item pool.
#' @export
demo_pool <- function(seed = 1) {
  had <- exists(".Random.seed", globalenv()); if (had) old <- get(".Random.seed", globalenv())
  on.exit(if (had) assign(".Random.seed", old, globalenv()))
  set.seed(seed)
  n_disc <- 300; n_pass <- 30; per <- 6; n <- n_disc + n_pass * per
  passage <- c(rep(NA, n_disc), rep(sprintf("P%02d", 1:n_pass), each = per))
  content <- c(sample(c("Algebra", "Geometry", "Number", "Data"), n_disc, TRUE, c(.35, .25, .2, .2)),
               sample(c("Key Ideas", "Craft", "Integration"), n - n_disc, TRUE))
  poly <- seq_len(n) %in% sample(n_disc, 40)
  a <- round(exp(stats::rnorm(n, 0, .25)), 3); b <- round(stats::rnorm(n, 0, 1), 3)
  gap <- round(stats::runif(n, .3, .8), 3)
  ids <- sprintf("I%04d", seq_len(n))
  en <- rep(NA_character_, n); pr <- matrix(sample(n_disc, 60), 30)
  en[pr[, 1]] <- ids[pr[, 2]]
  p <- data.frame(item_id = ids, status = sample(c("operational", "field test"), n, TRUE, c(.94, .06)),
    subject = ifelse(is.na(passage), "Math", "Reading"), content = content,
    dok = sample(1:3, n, TRUE, c(.3, .5, .2)), item_type = ifelse(poly, "CR", "MC"),
    model = ifelse(poly, "GPCM", "3PL"), a = a, b = ifelse(poly, NA, b),
    c = ifelse(poly, NA, round(stats::runif(n, .08, .25), 3)),
    b1 = ifelse(poly, b - gap, NA), b2 = ifelse(poly, b + gap, NA),
    max_points = ifelse(poly, 2, 1), passage_id = passage,
    passage_type = c(rep(NA, n_disc), rep(rep(c("Literary", "Informational"), n_pass / 2), each = per)),
    passage_words = c(rep(NA, n_disc), rep(round(stats::runif(n_pass, 350, 800)), each = per)),
    key = ifelse(poly, NA, sample(LETTERS[1:4], n, TRUE)), enemies = en,
    word_count = round(stats::runif(n, 20, 90)), time_sec = round(ifelse(poly, 150, 70) + stats::rnorm(n, 0, 10)),
    exposure = stats::rpois(n, .6))
  p$p_value <- round(rowMeans(item_curves(as_pool(p), stats::qnorm((1:41 - .5) / 41))$score) / p$max_points, 3)
  p$pbis <- round(pmin(.75, .22 + .25 * a + stats::rnorm(n, 0, .04)), 3)
  as_pool(p)
}
