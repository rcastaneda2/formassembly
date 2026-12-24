#' Start the form assembly app
#'
#' @param project A project from [load_project()] to open, or `NULL`.
#' @param ... Passed to [shiny::runApp()], for example `port`.
#' @return Runs until stopped.
#' @export
run_app <- function(project = NULL, ...) {
  old <- options(shiny.maxRequestSize = 200 * 1024^2); on.exit(options(old))
  shiny::runApp(fa_app(project), ...)
}

fa_app <- function(project = NULL) {
  addResourcePath("fa", system.file("app/www", package = "formassembly"))
  shinyApp(app_ui(), function(input, output, session) app_server(input, output, session, project))
}

# ---- small HTML helpers ------------------------------------------------------
card <- function(title, ...) div(class = "card", if (!is.null(title)) h3(title), ...)
hint <- function(...) p(class = "hint", ...)
tag_ <- function(s, kind) sprintf("<span class=\"tag %s\">%s</span>", kind, htmltools_escape(s))
htmltools_escape <- function(s) xml_esc(ifelse(is.na(s), "", s))
note <- function(kind, ...) div(class = paste("note", kind), role = if (kind == "bad") "alert" else "status", ...)

# Table with optional clickable rows. Columns named in `html` are not escaped.
ft <- function(d, input = NULL, key = NULL, selected = NULL, html = character(), digits = 2, off = NULL, max_rows = 500, empty = "Nothing here yet.") {
  if (!NROW(d)) return(hint(empty))
  total <- nrow(d); d <- utils::head(d, max_rows); num <- vapply(d, is.numeric, NA)
  cell <- lapply(names(d), function(n) { v <- d[[n]]
    s <- if (is.numeric(v)) ifelse(is.na(v) | !is.finite(v), "", ifelse(v == round(v), format(round(v), trim = TRUE, scientific = FALSE), format(round(v, digits), nsmall = digits, trim = TRUE))) else if (n %in% html) v else htmltools_escape(v)
    paste0("<td", if (is.numeric(v)) " class=\"n\"", ">", s, "</td>") })
  body <- do.call(paste0, cell); k <- if (!is.null(key)) as.character(key)[seq_len(nrow(d))]
  cls <- trimws(paste(if (!is.null(input)) "pick" else "", if (!is.null(k)) ifelse(k %in% selected, "sel", "") else "", if (!is.null(off)) ifelse(off[seq_len(nrow(d))], "off", "") else ""))
  rows <- paste0("<tr class=\"", cls, "\"", if (!is.null(input)) paste0(" tabindex=\"0\" data-key=\"", htmltools_escape(k), "\""), ">", body, "</tr>")
  head <- paste0("<th", ifelse(num, " class=\"n\"", ""), ">", htmltools_escape(gsub("_", " ", names(d))), "</th>", collapse = "")
  tagList(div(class = "tw", HTML(paste0("<table class=\"ft\"", if (!is.null(input)) paste0(" data-input=\"", input, "\""), "><thead><tr>", head, "</tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>"))),
          if (total > max_rows) hint(sprintf("Showing the first %d of %d rows.", max_rows, total)))
}
nums <- function(...) { v <- list(...); div(class = "nums", lapply(names(v), function(n) div(tags$b(v[[n]]), span(n)))) }
parse_ids <- function(s) { v <- trimws(strsplit(s %||% "", "[,;\n\t ]+")[[1]]); unique(v[nzchar(v)]) }
parse_nums <- function(s) { v <- trimws(strsplit(s %||% "", "[,;\n\t ]+")[[1]]); v <- v[nzchar(v)]; n <- suppressWarnings(as.numeric(v)); if (anyNA(n)) stop("Some values are not numbers: ", s, call. = FALSE); n }
na0 <- function(v) if (is.null(v) || !length(v)) NA_real_ else as.numeric(v)

# ---- UI ----------------------------------------------------------------------
app_ui <- function() navbarPage("Form assembly", id = "nav", windowTitle = "Form assembly", collapsible = TRUE,
  header = tagList(tags$head(tags$link(rel = "icon", href = "data:,"), tags$link(rel = "stylesheet", href = "fa/style.css"), tags$script(src = "fa/app.js"))),
  tabPanel("Pool", value = "pool", fluidRow(
    column(4, card("Project", textInput("proj_name", "Project name", "Untitled"),
        fileInput("proj_open", "Open a project file", accept = ".rds"), hint("Open only project files you trust."), downloadButton("proj_save", "Save project")),
      card("Item pool", fileInput("pool_file", "CSV or Excel, one row per item", accept = c(".csv", ".txt", ".tsv", ".xlsx")),
        actionButton("pool_demo", "Use the demo pool"), hint("The demo pool is simulated: 480 items with passages, enemies and two-point items.")),
      uiOutput("map_ui")),
    column(8, uiOutput("pool_summary"), card("Items", uiOutput("pool_table"))))),
  tabPanel("Blueprint", value = "blue", fluidRow(
    column(4, card("Forms", fluidRow(column(6, numericInput("n_forms", "Number of forms", 1, 1, 20)), column(6, selectInput("D", "Scaling constant D", c("1", "1.702")))),
        fluidRow(column(6, numericInput("len_min", "Fewest items", 40, 1)), column(6, numericInput("len_max", "Most items", 40, 1))),
        fluidRow(column(6, numericInput("max_use", "Forms per item, most", 1, 1)), column(6, numericInput("max_overlap", "Shared items per pair, most", NA, 0))),
        selectInput("status_ok", "Statuses that may be used", NULL, multiple = TRUE), numericInput("max_exp", "Leave out items used this many times or more", NA, 1),
        checkboxInput("enemies", "Keep enemy items apart", TRUE)),
      card("Anchor", selectInput("anchor_mode", "Common items", c("None" = "none", "Solver chooses them" = "choose", "Fixed list" = "fixed", "Separate block (external)" = "external")),
        conditionalPanel("input.anchor_mode=='choose'||input.anchor_mode=='external'", numericInput("anchor_n", "Anchor items", 10, 1), checkboxInput("anchor_rep", "Mirror the blueprint in proportion", TRUE)),
        conditionalPanel("input.anchor_mode=='fixed'", textAreaInput("anchor_items", "Item IDs", rows = 3))),
      card("Passages", radioButtons("pass_rule", NULL, c("Use every eligible item of a chosen passage" = "all", "Use some of its items" = "some")),
        conditionalPanel("input.pass_rule=='some'", fluidRow(column(6, numericInput("pass_min", "Fewest", 4, 1)), column(6, numericInput("pass_max", "Most", 6, 1))))),
      card("Required and excluded items", textAreaInput("inc_all", "In every form", rows = 2), textAreaInput("exc_all", "In no form", rows = 2))),
    column(8, card("Requirements for each form", hint("Select a row to change it."), uiOutput("con_table"),
        div(class = "acts", style = "margin-top:10px", downloadButton("con_down", "Download as CSV")), fileInput("con_up", "Load requirements from CSV", accept = ".csv")),
      card(textOutput("con_title", inline = TRUE), fluidRow(column(6, textInput("c_label", "Name")), column(6, selectInput("c_type", "What is limited", c("Number of items" = "count:items", "Points" = "count:points", "Percent of items" = "count:percent", "Total of a column" = "sum:items", "Average of a column" = "mean:items", "Number of passages" = "passages:items", "Total over passages" = "passage_sum:items")))),
        conditionalPanel("['sum:items','mean:items','passage_sum:items'].indexOf(input.c_type)>=0", selectInput("c_attr", "Column", NULL)),
        fluidRow(column(3, numericInput("c_min", "Minimum", NA)), column(3, numericInput("c_max", "Maximum", NA)), column(3, selectInput("c_soft", "Strength", c("Must hold" = "hard", "Prefer" = "soft"))),
          column(3, conditionalPanel("input.c_soft=='soft'", numericInput("c_weight", "Cost per unit missed", 10, 0)))),
        h4("Which items it counts"), fluidRow(column(4, selectInput("q_col", "Column", NULL)), column(6, selectInput("q_val", "Values", NULL, multiple = TRUE)), column(2, div(style = "margin-top:25px", actionButton("q_add", "Add")))),
        textInput("c_cond", "Condition", width = "100%", placeholder = "Empty means every item"), hint("Example: content == \"Algebra\" & dok >= 2. Use & for and, | for or."), uiOutput("c_preview"),
        div(class = "acts", actionButton("c_save", "Add requirement", class = "btn-primary"), actionButton("c_new", "Start a new one"), actionButton("c_toggle", "Turn on or off"), actionButton("c_del", "Delete")))))),
  tabPanel("Targets", value = "target", fluidRow(
    column(4, card("Goal", radioButtons("t_type", NULL, c("Match a target curve" = "match", "Raise the lowest information" = "maximin", "Match a mean p-value (no IRT)" = "classical", "Only meet the requirements" = "none"))),
      conditionalPanel("input.t_type=='match'", card("Fill in target values", textInput("t_theta", "Ability points", "-2, -1, 0, 1, 2"),
        selectInput("t_src", "Based on", c("An average form from this pool" = "pool", "A reference form" = "ref", "A wanted standard error" = "csem")),
        conditionalPanel("input.t_src=='pool'", numericInput("t_mult", "Information, as a multiple of average", 1, .1, 3, .1)), conditionalPanel("input.t_src=='ref'", textAreaInput("t_items", "Item IDs of the reference form", rows = 4)),
        conditionalPanel("input.t_src=='csem'", textInput("t_csem", "Standard error at each point", "0.40")), actionButton("t_fill", "Fill in", class = "btn-primary"))),
      conditionalPanel("input.t_type=='maximin'", card("Where information matters", textInput("m_theta", "Ability points", "-1, 0, 1"), textInput("m_shape", "Relative importance", "1, 1, 1"))),
      conditionalPanel("input.t_type=='classical'", card(NULL, numericInput("p_mean", "Mean p-value", .6, .05, .95, .01))),
      card("Test takers", hint("Used only for predicted scores and reliability."), fluidRow(column(6, numericInput("pop_m", "Ability mean", 0)), column(6, numericInput("pop_s", "Ability SD", 1, .01))))),
    column(8, conditionalPanel("input.t_type=='match'", card("Target values", hint("One line per ability point: ability, information, expected score. Leave expected score out to match information only."),
        textAreaInput("t_table", NULL, rows = 7, width = "100%"), numericInput("t_w", "Weight of expected score relative to information", 1, 0, 10, .5))), card("Target against the pool", uiOutput("t_msg"), plotOutput("t_plot", height = 330))))),
  tabPanel("Solve", value = "solve", fluidRow(
    column(4, card("Run", textInput("run_name", "Scenario name", "Scenario 1"), selectInput("solver", "Solver", available_solvers()), fluidRow(column(6, numericInput("tlim", "Time limit, seconds", 60, 5)), column(6, numericInput("gap", "Stop within", 1, 0.01, step = .5))),
        hint("Stop within: how many percentage points from the best possible is close enough."), numericInput("seed", "Random seed", 200), div(class = "acts", actionButton("go", "Assemble forms", class = "btn-primary"), actionButton("stop", "Stop")), uiOutput("run_msg")),
      card("Scenarios", uiOutput("runs_table"))),
    column(8, uiOutput("explain_ui"), uiOutput("run_ui"), card("What the pool can support", hint("Each row on its own. A row can be fine here and still conflict with others."), uiOutput("supply"))))),
  tabPanel("Review", value = "review", uiOutput("review_top"), fluidRow(
    column(7, card("Items", fluidRow(column(5, selectInput("rv_form", "Form", NULL)), column(7, div(class = "acts", style = "margin-top:25px", actionButton("rv_undo", "Undo"), actionButton("rv_resolve", "Re-solve around locked items")))), uiOutput("rv_items")), card("Requirement checks", uiOutput("rv_check"))),
    column(5, card("Selected item", uiOutput("rv_sel")), card("Curves", radioButtons("rv_plot", NULL, c("Information" = "info", "Standard error" = "csem", "Expected score" = "tcc", "Score distribution" = "scores"), inline = TRUE), plotOutput("rv_curve", height = 300)), card("Predicted statistics", uiOutput("rv_stats"), h4("Shared items"), uiOutput("rv_overlap"))))),
  tabPanel("Report", value = "report", fluidRow(
    column(5, card("Download", uiOutput("rp_which"), div(class = "acts", downloadButton("d_xlsx", "Form map (Excel)"), downloadButton("d_docx", "Report (Word)"), downloadButton("d_zip", "Reproducible run (R)"))),
      card("Approve", hint("Approving stores a locked copy and adds one use to each item's exposure count."), textInput("ap_name", "Your name"), textAreaInput("ap_note", "Note, required if any requirement is not met", rows = 2), actionButton("ap_go", "Approve these forms", class = "btn-primary"), uiOutput("ap_msg"))),
    column(7, card("Approved versions", uiOutput("ap_table")), card("Manual changes in this scenario", uiOutput("rp_log"))))))

# ---- server ------------------------------------------------------------------
app_server <- function(input, output, session, project = NULL) {
  rv <- reactiveValues(raw = NULL, pool = NULL, cons = empty_constraints(), csel = NULL, runs = list(), cur = NULL, job = NULL, why = NULL, approved = list(), item = NULL, msg = NULL, asked = NULL)
  oops <- function(e) showNotification(conditionMessage(e), type = "error", duration = 10)
  try_ <- function(x) tryCatch(x, error = function(e) { oops(e); NULL })
  session$onSessionEnded(function() { j <- isolate(rv$job); if (!is.null(j)) job_stop(j$job) })

  ## pool
  set_pool <- function(p) {
    rv$pool <- p; st <- sort(unique(stats::na.omit(p$status))); keep <- intersect(isolate(input$status_ok), st)
    updateSelectInput(session, "status_ok", choices = st, selected = if (length(keep)) keep else if ("operational" %in% st) "operational" else st)
    nm <- setdiff(names(p), c("item_id", "enemies")); updateSelectInput(session, "q_col", choices = nm, selected = intersect(c("content", nm), nm)[1])
    updateSelectInput(session, "c_attr", choices = nm[vapply(nm, function(v) is.numeric(p[[v]]), NA)])
  }
  # a new pool makes earlier runs meaningless
  fresh_pool <- function(p) { if (!is.null(rv$job)) job_stop(rv$job$job); rv$job <- NULL; rv$runs <- list(); rv$cur <- NULL; rv$why <- NULL; rv$msg <- NULL; rv$item <- NULL; set_pool(p) }
  observeEvent(input$pool_demo, { rv$raw <- NULL; fresh_pool(demo_pool()); demo_setup() })
  observeEvent(input$pool_file, { d <- try_(read_table_file(input$pool_file$datapath)); if (!is.null(d)) { rv$raw <- d; m <- guess_mapping(names(d)); if ("item_id" %in% names(m)) { p <- try_(as_pool(d, m)); if (!is.null(p)) fresh_pool(p) } } })
  output$map_ui <- renderUI({ req(rv$raw); g <- guess_mapping(names(rv$raw)); pc <- pool_columns()
    card("Match columns", hint("Columns you leave unmatched stay available for requirements."), div(style = "max-height:340px;overflow:auto;padding-right:8px", lapply(names(pc), function(n) selectInput(paste0("map_", n), pc[[n]], c("Not in file" = "", names(rv$raw)), selected = if (n %in% names(g)) g[[n]] else ""))),
      div(class = "acts", actionButton("map_go", "Apply", class = "btn-primary"), downloadButton("map_down", "Save matching")), fileInput("map_up", "Load a saved matching", accept = ".csv")) })
  mapping <- function() { v <- vapply(names(pool_columns()), function(n) input[[paste0("map_", n)]] %||% "", ""); v[nzchar(v)] }
  observeEvent(input$map_go, { p <- try_(as_pool(rv$raw, mapping())); if (!is.null(p)) { fresh_pool(p); showNotification("Column matching applied.") } })
  output$map_down <- downloadHandler("column-matching.csv", function(f) { m <- mapping(); write.csv(data.frame(field = names(m), column = unname(m)), f, row.names = FALSE) })
  observeEvent(input$map_up, try_({ m <- read.csv(input$map_up$datapath, colClasses = "character"); if (!all(c("field", "column") %in% names(m))) stop("This is not a saved matching.")
    for (i in seq_len(nrow(m))) if (m$field[i] %in% names(pool_columns()) && m$column[i] %in% names(rv$raw)) updateSelectInput(session, paste0("map_", m$field[i]), selected = m$column[i]) }))
  issues <- reactive({ req(rv$pool); validate_pool(rv$pool) })
  output$pool_summary <- renderUI({
    if (is.null(rv$pool)) return(card("Start here", p("Load an item pool, or use the demo pool to try the whole process. Then go through the tabs from left to right.")))
    p <- rv$pool; i <- issues(); i2 <- i; i2$severity <- tag_(i$severity, ifelse(i$severity == "error", "bad", "warn"))
    card("Pool check", nums(items = nrow(p), passages = length(unique(stats::na.omit(p$passage_id))), calibrated = if ("model" %in% names(p)) sum(!is.na(p$model)) else 0, `enemy pairs` = nrow(enemy_pairs(p))), br(),
      if (!nrow(i)) note("ok", "No problems found.") else tagList(if (any(i$severity == "error")) note("bad", "Fix the errors in your file and load it again before assembling."), ft(i2, html = "severity"))) })
  output$pool_table <- renderUI(ft(as.data.frame(rv$pool), digits = 3, max_rows = 200, empty = "No pool loaded."))

  ## blueprint
  cond_ok <- function(txt) tryCatch({ m <- eval_condition(txt, rv$pool); list(ok = TRUE, n = sum(m)) }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
  observeEvent(input$q_col, { v <- rv$pool[[input$q_col]]; req(!is.null(v)); u <- sort(unique(stats::na.omit(v))); updateSelectInput(session, "q_val", choices = utils::head(as.character(u), 500), selected = character()) })
  observeEvent(input$q_add, { req(input$q_col, input$q_val); v <- input$q_val; if (!is.numeric(rv$pool[[input$q_col]])) v <- vapply(v, function(s) encodeString(s, quote = "\""), "")
    s <- if (length(v) == 1) paste(input$q_col, "==", v) else paste0(input$q_col, " %in% c(", toString(v), ")")
    updateTextInput(session, "c_cond", value = if (nzchar(input$c_cond)) paste(input$c_cond, "&", s) else s) })
  output$c_preview <- renderUI({ req(rv$pool); r <- cond_ok(input$c_cond); if (r$ok) hint(r$n, " items in the pool meet this condition.") else note("bad", r$msg) })
  output$con_title <- renderText(if (is.null(rv$csel)) "New requirement" else paste("Change:", rv$csel))
  output$con_table <- renderUI({ k <- rv$cons
    ft(data.frame(requirement = k$label, counts = ifelse(k$type == "count", k$unit, trimws(paste(gsub("_", " ", k$type), k$attribute))), condition = ifelse(nzchar(k$condition), k$condition, "every item"), min = k$min, max = k$max,
      strength = ifelse(!k$enabled, "off", ifelse(k$soft, paste("prefer, cost", k$weight), "must hold"))), "con_pick", k$label, rv$csel, off = !k$enabled, empty = "No requirements yet. Add one below.") })
  clear_con <- function() { rv$csel <- NULL; updateTextInput(session, "c_label", value = ""); updateTextInput(session, "c_cond", value = ""); updateNumericInput(session, "c_min", value = NA); updateNumericInput(session, "c_max", value = NA); updateSelectInput(session, "c_soft", selected = "hard"); updateActionButton(session, "c_save", "Add requirement") }
  observeEvent(input$con_pick, { r <- rv$cons[rv$cons$label == input$con_pick, ]; req(nrow(r) == 1); rv$csel <- r$label
    updateTextInput(session, "c_label", value = r$label); updateSelectInput(session, "c_type", selected = paste0(r$type, ":", if (r$type == "count") r$unit else "items")); updateSelectInput(session, "c_attr", selected = r$attribute); updateTextInput(session, "c_cond", value = r$condition)
    updateNumericInput(session, "c_min", value = r$min); updateNumericInput(session, "c_max", value = r$max); updateSelectInput(session, "c_soft", selected = if (r$soft) "soft" else "hard"); updateNumericInput(session, "c_weight", value = r$weight); updateActionButton(session, "c_save", "Save changes") })
  observeEvent(input$c_new, clear_con())
  observeEvent(input$c_save, try_({ req(rv$pool); ty <- strsplit(input$c_type, ":")[[1]]; lab <- trimws(input$c_label); if (!nzchar(lab)) stop("Give the requirement a name.")
    other <- rv$cons[!rv$cons$label %in% rv$csel, ]; if (lab %in% other$label) stop("Another requirement already has that name.")
    r <- constraint(lab, ty[1], na0(input$c_min), na0(input$c_max), trimws(input$c_cond), ty[2], if (ty[1] %in% c("sum", "mean", "passage_sum")) input$c_attr else "", input$c_soft == "soft", na0(input$c_weight))
    bad <- check_spec(rv$pool, form_spec(1, 1, r, eligible = list(status = input$status_ok))); if (length(bad)) stop(bad[1])
    if (is.null(rv$csel)) rv$cons <- rbind(rv$cons, r) else { r$enabled <- rv$cons$enabled[rv$cons$label == rv$csel]; rv$cons[rv$cons$label == rv$csel, ] <- r }
    clear_con() }))
  observeEvent(input$c_toggle, { req(rv$csel); i <- rv$cons$label == rv$csel; rv$cons$enabled[i] <- !rv$cons$enabled[i] })
  observeEvent(input$c_del, { req(rv$csel); rv$cons <- rv$cons[rv$cons$label != rv$csel, ]; clear_con() })
  output$con_down <- downloadHandler("requirements.csv", function(f) write.csv(rv$cons, f, row.names = FALSE, na = ""))
  observeEvent(input$con_up, try_({ d <- read.csv(input$con_up$datapath, stringsAsFactors = FALSE); need <- names(empty_constraints()); if (!all(need %in% names(d))) stop("The file needs the columns ", toString(need))
    d <- d[need]; for (v in c("label", "type", "condition", "attribute", "unit")) d[[v]] <- ifelse(is.na(d[[v]]), "", as.character(d[[v]])); d$min <- as.numeric(d$min); d$max <- as.numeric(d$max); d$soft <- as.logical(d$soft); d$enabled <- as.logical(d$enabled)
    if (!all(d$type %in% c("count", "sum", "mean", "passages", "passage_sum")) || !all(d$unit %in% c("items", "points", "percent")) || anyNA(d$soft) || anyNA(d$enabled)) stop("The file has values that are not recognized.")
    rv$cons <- d; clear_con() }))
  demo_setup <- function() {
    rv$cons <- rbind(constraint("Algebra", min = 8, max = 10, condition = "content == \"Algebra\""), constraint("Geometry", min = 5, max = 7, condition = "content == \"Geometry\""), constraint("Reading passages", "passages", min = 2, max = 2), constraint("Informational passage", "passages", min = 1, condition = "passage_type == \"Informational\""),
      constraint("Constructed response", min = 3, max = 4, condition = "item_type == \"CR\""), constraint("Points", min = 42, max = 46, unit = "points"), constraint("DOK 3", min = 15, max = 30, unit = "percent", condition = "dok == 3"), constraint("Testing time (seconds)", "sum", attribute = "time_sec", max = 3300), constraint("Key A", max = 12, condition = "key == \"A\"", soft = TRUE, weight = 2))
    updateNumericInput(session, "n_forms", value = 3); updateSelectInput(session, "anchor_mode", selected = "choose")
    p <- rv$pool; t <- target_values(p[p$status == "operational", ], -2:2, length = 40); updateTextAreaInput(session, "t_table", value = target_text(t)); clear_con() }

  ## targets
  target_text <- function(t) paste(ifelse(is.na(t$tcc), sprintf("%g, %.2f", t$theta, t$info), sprintf("%g, %.2f, %.2f", t$theta, t$info, t$tcc)), collapse = "\n")
  observeEvent(input$t_fill, try_({ req(rv$pool); th <- parse_nums(input$t_theta); L <- mean(c(input$len_min, input$len_max)); D <- as.numeric(input$D)
    el <- rv$pool[rv$pool$status %in% input$status_ok, ]
    t <- switch(input$t_src, pool = { t <- target_values(el, th, length = L, D = D); t$info <- t$info * input$t_mult; t }, ref = target_values(rv$pool, th, items = parse_ids(input$t_items), D = D), csem = { s <- parse_nums(input$t_csem); if (!length(s) %in% c(1, length(th))) stop("Give one standard error, or one per ability point."); target_values(rv$pool, th, csem = s) })
    updateTextAreaInput(session, "t_table", value = target_text(t)) }))
  objective <- reactive(switch(input$t_type, none = list(type = "none"), classical = target_classical(input$p_mean),
    maximin = { th <- parse_nums(input$m_theta); w <- parse_nums(input$m_shape); if (length(w) == 1) w <- rep(w, length(th)); if (length(w) != length(th) || any(w <= 0)) stop("Give one positive importance value per ability point.", call. = FALSE); target_maximin(th, w) },
    match = { l <- trimws(strsplit(input$t_table %||% "", "\n")[[1]]); l <- l[nzchar(l)]; if (!length(l)) stop("Fill in target values on the Targets tab.", call. = FALSE); v <- lapply(l, parse_nums); k <- lengths(v); if (length(unique(k)) != 1 || !k[1] %in% 2:3) stop("Each target line needs 2 or 3 numbers, the same on every line.", call. = FALSE)
      m <- do.call(rbind, v); if (anyDuplicated(m[, 1])) stop("An ability point appears twice in the target.", call. = FALSE); target_match(m[, 1], m[, 2], if (k[1] == 3 && input$t_w > 0) m[, 3], input$t_w) }))
  output$t_msg <- renderUI(tryCatch({ objective(); NULL }, error = function(e) note("warn", conditionMessage(e))))
  output$t_plot <- renderPlot({ req(rv$pool, "model" %in% names(rv$pool)); o <- tryCatch(objective(), error = function(e) list(type = "none")); p <- rv$pool[rv$pool$status %in% input$status_ok & !is.na(rv$pool$model), ]; req(nrow(p))
    L <- input$len_max; N <- min(nrow(p), L * input$n_forms); req(L, N); th <- seq(-3, 3, .1); I <- item_curves(p, th, as.numeric(input$D))$info; av <- colMeans(I) * L; best <- apply(I, 2, function(v) mean(sort(v, decreasing = TRUE)[seq_len(N)])) * L
    graphics::par(mar = c(4, 4.2, 1, 1), las = 1); graphics::plot(range(th), c(0, max(best, o$info) * 1.05), type = "n", bty = "l", xlab = "Ability (theta)", ylab = "Information"); graphics::grid(col = "#e6e9ed", lty = 1)
    graphics::lines(th, best, col = "#9aa7b4", lwd = 2, lty = 2); graphics::lines(th, av, col = "#1f5f8b", lwd = 2.4); if (!is.null(o$info)) graphics::points(o$theta, o$info, pch = 4, lwd = 2.4, cex = 1.4)
    graphics::legend("topright", c("Best the pool could reach", "Average form", if (!is.null(o$info)) "Target"), col = c("#9aa7b4", "#1f5f8b", "black"), lty = c(2, 1, NA), lwd = 2.2, pch = c(NA, NA, 4), bty = "n") }, res = 96)

  ## the specification
  items_df <- function(txt) { i <- parse_ids(txt); data.frame(form = rep(0, length(i)), item_id = i) }
  the_spec <- reactive(form_spec(na0(input$n_forms), c(na0(input$len_min), na0(input$len_max)), rv$cons, objective(), anchor = list(mode = input$anchor_mode, n = na0(input$anchor_n), items = parse_ids(input$anchor_items)), anchor_represent = isTRUE(input$anchor_rep), passages = list(rule = input$pass_rule, min = na0(input$pass_min), max = na0(input$pass_max)),
    max_use = na0(input$max_use), max_overlap = na0(input$max_overlap), eligible = list(status = input$status_ok, max_exposure = na0(input$max_exp)), enemies = input$enemies, include = items_df(input$inc_all), exclude = items_df(input$exc_all), D = as.numeric(input$D), population = list(mean = input$pop_m, sd = input$pop_s), solver = list(name = input$solver, time_limit = na0(input$tlim), gap = na0(input$gap), seed = na0(input$seed))))
  output$supply <- renderUI({ req(rv$pool); s <- tryCatch({ sp <- the_spec(); b <- check_spec(rv$pool, sp); if (length(b)) stop(paste(b, collapse = " "), call. = FALSE); pool_supply(rv$pool, sp) }, error = function(e) conditionMessage(e))
    if (is.character(s)) return(note("warn", s)); d <- s$cells; d$status <- tag_(d$status, c(ok = "ok", tight = "warn", short = "bad")[d$status]); tagList(ft(d, html = "status"), if (!is.null(s$information)) tagList(h4("Information per form"), ft(s$information))) })

  ## solving
  start <- function(sp, name, from = NULL) {
    if (!is.null(rv$job)) stop("A run is already going.", call. = FALSE)
    if (any(issues()$severity == "error")) stop("The pool has errors. See the Pool tab.", call. = FALSE)
    b <- check_spec(rv$pool, sp); if (length(b)) stop(paste(b, collapse = " "), call. = FALSE)
    rv$why <- NULL; rv$msg <- NULL; rv$asked <- list(spec = sp, name = name, from = from); rv$job <- list(job = job_start(rv$pool, sp), kind = "assemble") }
  observeEvent(input$go, try_(start(the_spec(), trimws(input$run_name))))
  observeEvent(input$stop, { req(rv$job); job_stop(rv$job$job); rv$job <- NULL; rv$msg <- note("warn", "Stopped.") })
  tick <- reactiveVal(NULL)
  add_run <- function(r, name, log = NULL) { nm <- make.unique(c(names(rv$runs), if (nzchar(name)) name else "Scenario"))[length(rv$runs) + 1]
    rv$runs[[nm]] <- list(result = r, locks = NULL, history = list(), log = log %||% data.frame(time = character(), change = character(), reason = character())); rv$cur <- nm; rv$item <- NULL; nm }
  observe({ req(rv$job); invalidateLater(500); j <- isolate(rv$job); s <- job_poll(j$job)
    isolate({ if (s$state == "running") return(tick(s)); tick(NULL); rv$job <- NULL
      if (s$state == "error") { rv$msg <- note("bad", s$message); return() }
      if (j$kind == "explain") { rv$why <- s$result; rv$msg <- note("bad", "No set of forms can meet every requirement. See the explanation."); return() }
      r <- s$result; if (!is.null(r$forms)) { a <- rv$asked; old <- if (!is.null(a$from)) rv$runs[[a$from]]
          nm <- add_run(r, a$name, old$log); if (!is.null(old)) { rv$runs[[nm]]$locks <- old$locks; rv$runs[[nm]]$base <- old$base %||% old$result$spec }
          rv$msg <- note(if (r$status == "optimal") "ok" else "warn", if (r$status == "optimal") "Done." else "Time ran out. These forms meet the requirements but could be closer to the target.")
          updateTextInput(session, "run_name", value = paste("Scenario", length(rv$runs) + 1)) }
      else if (r$status == "infeasible") { rv$msg <- note("bad", "No set of forms can meet every requirement. Finding out why."); rv$job <- list(job = job_start(rv$pool, rv$asked$spec, "explain"), kind = "explain") }
      else rv$msg <- note("bad", if (r$status == "time limit") "No forms were found in the time allowed. Raise the time limit or loosen a requirement." else "The solver failed on this problem.") }) })
  output$run_msg <- renderUI({ s <- tick(); if (!is.null(rv$job)) note("", if (is.null(s)) "Starting" else sprintf("%s (%.0f s)", s$message, s$seconds)) else rv$msg })
  output$explain_ui <- renderUI({ w <- rv$why; req(w); card("Why there is no solution", note("bad", w$message),
      if (length(w$conflict)) tagList(h4("Requirements in conflict"), hint("Removing or loosening any one of these resolves this conflict. There may be others."), tags$ul(lapply(w$conflict, tags$li))),
      if (NROW(w$relax)) tagList(h4("Smallest change that works"), ft(w$relax[c("requirement", "forms", "suggestion")]), if (!isTRUE(w$relax_optimal)) hint("Time ran out, so a smaller change may exist."), br(), if (any(w$relax$requirement %in% c(rv$cons$label, "Form length"))) actionButton("relax_go", "Apply to the blueprint", class = "btn-primary"))) })
  observeEvent(input$relax_go, { w <- rv$why$relax; s <- the_spec(); s <- apply_relaxation(s, w); rv$cons <- s$constraints; updateNumericInput(session, "len_min", value = s$length[1]); updateNumericInput(session, "len_max", value = s$length[2])
    rest <- setdiff(w$requirement, c(rv$cons$label, "Form length", paste("Anchor:", rv$cons$label))); rv$why <- NULL; rv$msg <- note("", "New limits are on the Blueprint tab. Assemble again.", if (length(rest)) paste("Still to change by hand:", toString(rest))) })
  run <- reactive({ req(rv$cur); rv$runs[[rv$cur]] })
  output$runs_table <- renderUI({ if (!length(rv$runs)) return(hint("Finished runs appear here.")); d <- do.call(rbind, lapply(names(rv$runs), function(n) { r <- rv$runs[[n]]; k <- r$result$check; data.frame(scenario = n, off_target = if (r$result$spec$objective$type %in% c("match", "classical")) as.numeric(objective_value(run_pool(rv$pool, r$result), r$result$spec, r$result$forms)) else NA_real_, unmet = sum(!k$ok & !k$soft), edits = length(r$history)) })); ft(d, "run_pick", d$scenario, rv$cur) })
  observeEvent(input$run_pick, { rv$cur <- input$run_pick; rv$item <- NULL })
  output$run_ui <- renderUI({ r <- run()$result; k <- r$check; hard <- sum(!k$ok & !k$soft); soft <- sum(!k$ok & k$soft); o <- r$spec$objective$type
    card(paste("Result:", rv$cur), if (hard) note("bad", hard, " requirement checks are not met. See the Review tab.") else note("ok", "Every hard requirement is met, confirmed by a separate check of the item lists.", if (soft) paste(soft, "preference(s) missed.")),
      do.call(nums, c(list(forms = r$spec$n_forms, `items per form` = paste(unique(range(table(r$forms$form[r$forms$form > 0]))), collapse = "-"), seconds = format(round(r$runtime, 1))), if (o %in% c("match", "classical")) list(`points off target` = format(round(as.numeric(objective_value(run_pool(rv$pool, r), r$spec, r$forms)), 2))))),
      if (o != "none") hint(if (r$status == "optimal") sprintf("As first solved: within %g percentage point(s) of the best possible.", r$spec$solver$gap) else "Stopped by the time limit."), actionButton("to_review", "Review these forms", class = "btn-primary")) })
  observeEvent(input$to_review, updateNavbarPage(session, "nav", "review"))

  ## review
  rpool <- reactive(run_pool(rv$pool, run()$result))
  forms <- reactive(run()$result$forms); rspec <- reactive(run()$result$spec); chk <- reactive(run()$result$check)
  ev <- reactive(evaluate_forms(rpool(), rspec(), forms()))
  observe({ f <- sort(unique(forms()$form)); updateSelectInput(session, "rv_form", choices = stats::setNames(f, form_label(f)), selected = if (isTRUE(isolate(input$rv_form) %in% f)) isolate(input$rv_form) else max(1, min(f))) })
  observeEvent(input$rv_form, rv$item <- NULL)
  fno <- reactive({ req(input$rv_form); as.integer(input$rv_form) })
  change <- function(new, what, reason = "") { n <- rv$cur; r <- rv$runs[[n]]; r$history <- c(r$history, list(list(forms = r$result$forms, log = r$log))); r$result$forms <- new; r$result$check <- check_forms(rpool(), r$result$spec, new)
    r$log <- rbind(r$log, data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M"), change = what, reason = reason)); rv$runs[[n]] <- r }
  output$review_top <- renderUI({ if (is.null(rv$cur)) return(note("", "Assemble forms first.")); k <- chk(); b <- k[!k$ok & !k$soft, ]; if (nrow(b)) note("bad", rv$cur, ": ", nrow(b), " requirement check(s) not met: ", toString(unique(b$requirement))) else note("ok", rv$cur, ": every hard requirement is met.") })
  lock_key <- function(f, id) paste(f, id)
  output$rv_items <- renderUI({ f <- forms(); f <- f[f$form == fno(), ]; p <- rpool(); at <- match(f$item_id, p$item_id); show <- intersect(c("passage_id", "content", "dok", "item_type", "model", "b", "p_value", "max_points", "key", "exposure"), names(p)); show <- show[vapply(show, function(v) !all(is.na(p[[v]][at])), NA)]
    lk <- lock_key(f$form, f$item_id) %in% run()$locks; d <- cbind(data.frame(`no.` = f$position, item = f$item_id, status = ifelse(lk, tag_("locked", "info"), ifelse(f$anchor, tag_("anchor", "warn"), ""))), as.data.frame(p)[at, show, drop = FALSE]); ft(d, "rv_pick", f$item_id, rv$item, html = "status") })
  observeEvent(input$rv_pick, rv$item <- input$rv_pick)
  sel <- reactive({ req(rv$item); f <- forms(); f <- f[f$form == fno() & f$item_id == rv$item, ]; req(nrow(f) == 1); f })
  output$rv_sel <- renderUI({ if (is.null(rv$item)) return(tagList(hint("Select an item to replace, lock or remove it."), adder())); s <- sel(); id <- s$item_id; lk <- lock_key(s$form, id) %in% run()$locks
    sw <- tryCatch(suggest_swaps(rpool(), rspec(), forms(), s$form, id, 8), error = function(e) NULL); p <- rpool(); psg <- p$passage_id[match(id, p$item_id)]; extra <- intersect(c("content", "dok", "b", "p_value"), names(p))
    tagList(tags$b(id), if (s$anchor && s$form > 0) hint("Anchor item: changes apply to every form."), if (!is.na(psg)) hint("Part of passage ", psg, ". Replacements come from the same passage."),
      textInput("rv_reason", "Reason for a change", placeholder = "Kept in the report"), div(class = "acts", actionButton("rv_lock", if (lk) "Unlock" else "Lock"), actionButton("rv_drop", "Remove"), actionButton("rv_ban", "Remove and never use")),
      h4("Replacements"), hint("Select one to swap it in. Breaks: requirements that would fail. Shift: largest change in information, percent."),
      if (NROW(sw)) ft(cbind(data.frame(item = sw$item_id, breaks = sw$violations, shift = sw$shift), as.data.frame(p)[match(sw$item_id, p$item_id), extra, drop = FALSE]), "rv_swap", sw$item_id) else hint("No eligible replacement."), adder()) })
  adder <- function() tagList(h4("Add an item"), fluidRow(column(8, textInput("rv_add_id", NULL, placeholder = "Item ID")), column(4, actionButton("rv_add", "Add"))))
  why <- function() trimws(input$rv_reason %||% "")
  observeEvent(input$rv_lock, { s <- sel(); k <- lock_key(s$form, s$item_id); l <- rv$runs[[rv$cur]]$locks; rv$runs[[rv$cur]]$locks <- if (k %in% l) setdiff(l, k) else c(l, k) })
  unlock <- function(id) { l <- rv$runs[[rv$cur]]$locks; rv$runs[[rv$cur]]$locks <- l[sub("^[0-9]+ ", "", l) != id] }
  observeEvent(input$rv_swap, try_({ s <- sel(); new <- input$rv_swap; change(swap_item(rpool(), forms(), s$form, s$item_id, new), sprintf("%s: %s replaced by %s", if (s$anchor) "Anchor" else form_label(s$form), s$item_id, new), why()); unlock(s$item_id); rv$item <- new }))
  take_out <- function(ban) try_({ s <- sel(); change(swap_item(rpool(), forms(), s$form, s$item_id), sprintf("%s: %s removed%s", if (s$anchor) "Anchor" else form_label(s$form), s$item_id, if (ban) " and excluded" else ""), why()); unlock(s$item_id); if (ban) updateTextAreaInput(session, "exc_all", value = paste(c(parse_ids(input$exc_all), s$item_id), collapse = ", "))
    if (ban) { n <- rv$cur; sp <- rv$runs[[n]]$result$spec; sp$exclude <- rbind(sp$exclude, data.frame(form = 0, item_id = s$item_id)); rv$runs[[n]]$result$spec <- sp; if (!is.null(rv$runs[[n]]$base)) rv$runs[[n]]$base$exclude <- sp$exclude; rv$runs[[n]]$result$check <- check_forms(rpool(), sp, rv$runs[[n]]$result$forms) }; rv$item <- NULL })
  observeEvent(input$rv_drop, take_out(FALSE)); observeEvent(input$rv_ban, take_out(TRUE))
  observeEvent(input$rv_add, try_({ id <- trimws(input$rv_add_id); f <- fno(); if (!id %in% rpool()$item_id) stop("Item not in the pool: ", id); d <- forms(); if (id %in% d$item_id[d$form == f]) stop(id, " is already in the form."); change(order_forms(rbind(d, data.frame(form = f, position = 0, item_id = id, anchor = f == 0)), rpool()), sprintf("%s: %s added", form_label(f), id), why()); rv$item <- id }))
  observeEvent(input$rv_undo, { n <- rv$cur; req(n); r <- rv$runs[[n]]; k <- length(r$history); if (!k) return(showNotification("Nothing to undo.")); h <- r$history[[k]]; r$history <- r$history[-k]; r$result$forms <- h$forms; r$log <- h$log; r$result$check <- check_forms(rpool(), r$result$spec, h$forms); rv$runs[[n]] <- r; rv$item <- NULL })
  observeEvent(input$rv_resolve, try_({ r <- run(); sp <- r$base %||% r$result$spec; l <- r$locks; if (length(l)) { fm <- as.integer(sub(" .*", "", l)); id <- sub("^[0-9]+ ", "", l); f <- r$result$forms; common <- id %in% f$item_id[f$anchor]; if (sp$anchor$mode == "fixed") { fm <- fm[!common]; id <- id[!common]; common <- common[!common] }; fm[common] <- 0; sp$include <- unique(rbind(sp$include, data.frame(form = fm, item_id = id))) }
    start(sp, paste(rv$cur, "revised"), rv$cur); updateNavbarPage(session, "nav", "solve") }))
  output$rv_check <- renderUI({ k <- chk(); k <- k[k$form %in% c(0, fno()), ]; k <- k[order(k$ok, k$soft), ]; d <- check_table(k); d$result <- tag_(ifelse(k$ok, "met", ifelse(k$soft, "missed", "not met")), ifelse(k$ok, "ok", ifelse(k$soft, "warn", "bad"))); d$margin <- ifelse(is.finite(k$margin), k$margin, NA); ft(d[c("form", "requirement", "value", "min", "max", "margin", "result")], html = "result") })
  output$rv_curve <- renderPlot(plot_forms(ev(), rspec(), input$rv_plot), res = 96)
  output$rv_stats <- renderUI({ s <- ev()$summary; s$form <- form_label(s$form); s <- s[, vapply(s, function(v) !all(is.na(v)), NA)]; tagList(ft(s), hint("Predicted for the ability mean and SD on the Targets tab when the forms were assembled.")) })
  output$rv_overlap <- renderUI(ft(overlap_table(forms())))

  ## report
  output$rp_which <- renderUI(if (is.null(rv$cur)) hint("Assemble forms first.") else p("Scenario: ", tags$b(rv$cur)))
  approval_of <- function(r) { m <- md5_of(r$forms); for (a in rv$approved) if (a$md5 == m) return(a); NULL }
  safe <- function(ext) function() paste0(gsub("[^A-Za-z0-9._ -]", "", paste(input$proj_name, rv$cur)), ext)
  output$d_xlsx <- downloadHandler(safe(".xlsx"), function(f) { req(rv$cur); r <- run()$result; export_excel(f, rpool(), r$spec, r$forms) })
  output$d_docx <- downloadHandler(safe(".docx"), function(f) { req(rv$cur); r <- run(); export_report(f, rpool(), r$result, paste(input$proj_name, "form assembly report"), r$log, approval_of(r$result)) })
  output$d_zip <- downloadHandler(safe(".zip"), function(f) { req(rv$cur); r <- run()$result; export_script(f, rpool(), r) })
  observeEvent(input$ap_go, try_({ if (is.null(rv$cur)) stop("Assemble forms first."); p <- new_project(input$proj_name, rv$pool); p$approved <- rv$approved; r <- run(); res <- r$result; res$log <- r$log; p <- approve_run(p, res, input$ap_name, input$ap_note); rv$approved <- p$approved; rv$pool <- p$pool; showNotification("Approved. Save the project to keep it.", type = "message") }))
  output$ap_table <- renderUI({ v <- verify_approvals(list(approved = rv$approved)); if (!nrow(v)) return(hint("None yet.")); v$intact <- tag_(ifelse(v$intact, "unchanged", "CHANGED"), ifelse(v$intact, "ok", "bad")); names(v)[7] <- "since approval"; ft(v, html = "since approval") })
  output$rp_log <- renderUI({ req(rv$cur); ft(run()$log, empty = "None.") })

  ## project files
  fields <- c("n_forms", "D", "len_min", "len_max", "max_use", "max_overlap", "max_exp", "enemies", "anchor_mode", "anchor_n", "anchor_rep", "anchor_items", "pass_rule", "pass_min", "pass_max", "inc_all", "exc_all", "t_type", "t_theta", "t_table", "t_w", "m_theta", "m_shape", "p_mean", "pop_m", "pop_s", "solver", "tlim", "gap", "seed", "run_name")
  output$proj_save <- downloadHandler(function() paste0(gsub("[^A-Za-z0-9._ -]", "", input$proj_name), ".rds"), function(f) { p <- new_project(input$proj_name, rv$pool); p$constraints <- rv$cons; p$inputs <- stats::setNames(lapply(fields, function(n) input[[n]]), fields); p$status_ok <- input$status_ok; p$runs <- rv$runs; p$cur <- rv$cur; p$approved <- rv$approved; save_project(p, f) })
  open_project <- function(p) { rv$raw <- NULL; if (!is.null(p$pool)) fresh_pool(p$pool); updateTextInput(session, "proj_name", value = p$name); rv$cons <- p$constraints %||% empty_constraints(); rv$runs <- p$runs; rv$cur <- p$cur; rv$approved <- p$approved
    if (length(p$status_ok)) updateSelectInput(session, "status_ok", selected = p$status_ok)
    for (n in names(p$inputs)) { v <- p$inputs[[n]]; if (is.null(v)) next; if (n %in% c("enemies", "anchor_rep")) updateCheckboxInput(session, n, value = v) else if (n %in% c("t_type", "pass_rule")) updateRadioButtons(session, n, selected = v) else if (n %in% c("D", "anchor_mode", "solver")) updateSelectInput(session, n, selected = v) else if (n %in% c("inc_all", "exc_all", "anchor_items", "t_table")) updateTextAreaInput(session, n, value = v) else if (is.numeric(v) || is.logical(v)) updateNumericInput(session, n, value = v) else updateTextInput(session, n, value = v) }
    clear_con() }
  observeEvent(input$proj_open, try_(open_project(load_project(input$proj_open$datapath))))
  if (!is.null(project)) session$onFlushed(function() isolate(open_project(project)), once = TRUE)
}
