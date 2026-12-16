# The Shiny Compare tab end to end through shiny::testServer(), with no
# database: signatures come in as .rds uploads of OmicSignature's bundled
# examples, so the real SigRepo::compareSignatures() runs on them.
load_compare_app()

test_that("a self-comparison of uploaded signatures runs compareSignatures() and keeps the result", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_signatures_example")[1:3]
  run_compare_module({
    session$setInputs(
      list1_upload = compare_upload_of(sigs), two_lists = FALSE, method = "overlap",
      score_cutoff = log2(1.025), adj_p_cutoff = 0.01, min_features = 10, max_feature = 500
    )
    session$setInputs(run = 1)
    state <- session$returned$run_state()
    expect_null(state$error)
    expect_equal(state$result$method, "overlap")
    expect_equal(rownames(state$result$comparisons$level1_vs_level1$jaccard), names(sigs))
    expect_false("conn_handler" %in% names(state$args))
    expect_equal(
      state$result$comparisons,
      SigRepo::compareSignatures(omic_signatures = sigs, method = "overlap", score_cutoff = log2(1.025),
                                 adj_p_cutoff = 0.01, min_features = 10)$comparisons
    )
  })
})

test_that("with the second list switched on, uploads go through omic_signatures2", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_signatures_example")
  run_compare_module({
    session$setInputs(
      list1_upload = compare_upload_of(sigs[1:2]), two_lists = TRUE, list2_upload = compare_upload_of(sigs[3:4]),
      method = "ks_rank", adj_p_cutoff = 0.01, min_features = 10
    )
    session$setInputs(run = 1)
    state <- session$returned$run_state()
    expect_null(state$error)
    expect_equal(names(state$args$omic_signatures2), names(sigs)[3:4])
    expect_equal(rownames(state$result$label_order$sig_list2), names(sigs)[3:4])
    expect_equal(colnames(state$result$comparisons$level1_vs_level1$score), names(sigs)[3:4])
  })
})

test_that("a ranking signature without p_value is ranked by pvalue or adj_p, and the fallback warning is shown", {
  skip_without_two_list_client()
  testthat::skip_if_not(
    exists("fillRankingPValues", envir = asNamespace("SigRepo"), inherits = FALSE),
    "installed SigRepo predates the p-value column fallback (montilab/SigRepo#212)"
  )
  sigs <- compare_example_data("compare_signatures_example")
  edit_difexp <- function(sig, edit) {
    copy <- sig$clone(deep = TRUE)
    copy$difexp <- edit(copy$difexp)
    copy
  }
  renamed <- edit_difexp(sigs[[3]], function(d) {
    names(d)[names(d) == "p_value"] <- "pvalue"
    d
  })
  adj_only <- edit_difexp(sigs[[4]], function(d) d[, names(d) != "p_value", drop = FALSE])
  list2 <- stats::setNames(list(renamed, adj_only), names(sigs)[3:4])

  run_compare_module({
    session$setInputs(
      list1_upload = compare_upload_of(sigs[1:2]), two_lists = TRUE, list2_upload = compare_upload_of(list2),
      method = "ks_rank", adj_p_cutoff = 0.01, min_features = 10
    )
    session$setInputs(run = 1)
    state <- session$returned$run_state()
    expect_null(state$error)
    expect_true(all(is.finite(state$result$comparisons$level1_vs_level1$score)))
    fallback <- state$warnings[grepl("adj_p", state$warnings)]
    expect_length(fallback, 1)
    expect_match(fallback, names(sigs)[4], fixed = TRUE)
    expect_no_match(fallback, names(sigs)[3], fixed = TRUE)
    expect_match(as.character(output$run_messages$html), "Ranking by &#39;adj_p&#39;|Ranking by 'adj_p'")
  })
})

test_that("output reads do not wait on callbacks other code left on later's global loop", {
  # The shape of the maintenance task an open pool::dbPool() keeps: it
  # reschedules itself, forever in a pool's case. testServer() reads an output
  # by running later's loop until it is empty, so on the global loop the read
  # below would wait out every tick. This one stops after ~20 s so a regression
  # fails on time instead of hanging the suite.
  ticks_left <- 100
  handle <- NULL
  tick <- function() {
    ticks_left <<- ticks_left - 1
    if (ticks_left > 0) handle <<- later::later(tick, 0.2)
  }
  tick()
  on.exit(if (ticks_left > 0) handle(), add = TRUE)

  started <- Sys.time()
  run_compare_module({
    session$setInputs(two_lists = FALSE, method = "overlap")
    expect_match(as.character(output$run_readiness$html), "at least two signatures")
  })
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 5)
})

test_that("a second list that is switched off is not sent even if it still holds uploads", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_signatures_example")
  run_compare_module({
    session$setInputs(
      list1_upload = compare_upload_of(sigs[1:2]), two_lists = FALSE, list2_upload = compare_upload_of(sigs[3:4]),
      method = "overlap", adj_p_cutoff = 0.01, min_features = 10
    )
    session$setInputs(run = 1)
    expect_false("omic_signatures2" %in% names(session$returned$run_state()$args))
  })
})

test_that("compareSignatures()'s own error is shown when a self-comparison has one signature", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_signatures_example")[1]
  run_compare_module({
    session$setInputs(list1_upload = compare_upload_of(sigs), two_lists = FALSE, method = "overlap")
    session$setInputs(run = 1)
    state <- session$returned$run_state()
    expect_null(state$result)
    expect_match(state$error, "At least two signatures are required")
  })
})

test_that("rows picked from the signature table are requested by id, with the user's connection", {
  run_compare_module({
    session$setInputs(two_lists = FALSE, method = "overlap")
    session$setInputs(list1_table_rows_selected = c(2, 1))
    session$setInputs(run = 1)
    args <- session$returned$run_state()$args
    expect_equal(args$signature_ids, c(12, 11))
    expect_false("signature_names" %in% names(args))
    expect_equal(args$conn_handler, "user-conn")
  })
})

test_that("a pick survives a facet that hides it, and deselecting in the filtered view drops only visible picks", {
  run_compare_module({
    session$setInputs(two_lists = FALSE, method = "overlap")
    session$setInputs(list1_table_rows_selected = c(1, 2))
    # has_difexp = yes leaves only "alpha" (id 11) in view, still selected.
    session$setInputs(list1_facet_has_difexp = "yes")
    expect_equal(session$returned$previews[[1]]()$name, c("alpha", "beta"))
    session$setInputs(list1_table_rows_selected = integer())
    expect_equal(session$returned$previews[[1]]()$name, "beta")
    session$setInputs(list1_clear = 1)
    expect_equal(nrow(session$returned$previews[[1]]()), 0)
  })
})

test_that("label pairing typed per signature reaches compareSignatures() and sets the label order", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_label_pairing_example")
  run_compare_module({
    session$setInputs(list1_upload = compare_upload_of(sigs), two_lists = FALSE, method = "overlap", min_features = 5)
    ids <- session$returned$pairing_input_ids(1)
    expect_equal(names(ids), names(sigs))
    inputs <- list()
    inputs[[ids[["signature_a"]][["level1"]]]] <- "control"
    inputs[[ids[["signature_a"]][["level2"]]]] <- "treated"
    do.call(session$setInputs, inputs)
    session$setInputs(run = 1)
    state <- session$returned$run_state()
    expect_equal(state$args$label_pairing, list(signature_a = c("control", "treated")))
    expect_equal(unname(state$result$label_order$sig_list1["signature_a", ]), c("control", "treated"))
  })
})

test_that("a half-filled label pairing stops the run before compareSignatures() is called", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_label_pairing_example")
  run_compare_module({
    session$setInputs(list1_upload = compare_upload_of(sigs), two_lists = FALSE, method = "overlap")
    ids <- session$returned$pairing_input_ids(1)
    inputs <- list()
    inputs[[ids[["signature_b"]][["level1"]]]] <- "up"
    do.call(session$setInputs, inputs)
    session$setInputs(run = 1)
    state <- session$returned$run_state()
    expect_null(state$result)
    expect_null(state$args)
    expect_match(state$error, "'signature_b'")
  })
})

test_that("an unreadable upload is reported and nothing is run", {
  path <- tempfile(fileext = ".rds")
  saveRDS(list(1, 2), path)
  bad <- data.frame(name = "junk.rds", size = 1, type = "", datapath = path, stringsAsFactors = FALSE)
  run_compare_module({
    session$setInputs(list1_upload = bad, two_lists = FALSE, method = "overlap")
    session$setInputs(run = 1)
    state <- session$returned$run_state()
    expect_null(state$args)
    expect_match(state$error, "junk.rds")
  })
})

test_that("the heatmap and tables render from a finished comparison", {
  skip_without_two_list_client()
  testthat::skip_if_not_installed("ComplexHeatmap")
  testthat::skip_if_not_installed("circlize")
  sigs <- compare_example_data("compare_signatures_example")[1:3]
  run_compare_module({
    session$setInputs(
      list1_upload = compare_upload_of(sigs), two_lists = FALSE, method = "overlap",
      score_cutoff = log2(1.025), adj_p_cutoff = 0.01, min_features = 10
    )
    session$setInputs(run = 1)
    session$setInputs(heatmap_measure = "jaccard", heatmap_mode = "combined", heatmap_triangle = "upper",
                      heatmap_cluster = "ward.D", heatmap_na_style = "grey",
                      table_comparison = "level1_vs_level1", table_matrix = "counts")
    expect_type(output$heatmap, "list")
    expect_match(output$pairs_table, "e7386_cal27")
    expect_match(output$matrix_table, "\"S3\"")
    expect_match(output$matrix_key, "e7386_hsc3")
    expect_match(output$r_call, "SigRepo::compareSignatures(", fixed = TRUE)
  })
})

# ---- collapsing steps ----------------------------------------------------------

test_that("the tab is two step cards and a run bar, with every input still on the page", {
  html <- as.character(htmltools::renderTags(compare_module_ui("c"))$html)
  has_id <- function(id) grepl(sprintf('id="c-%s"', id), html, fixed = TRUE)
  for (id in c("step1", "step2", "step2_reset", "lists", "results")) expect_true(has_id(id), info = id)
  expect_false(has_id("step3"))
  expect_match(html, 'id="c-step1" class="card sr-step-card is-open"', fixed = TRUE)
  expect_match(html, 'id="c-lists" class="sr-single-list"', fixed = TRUE)
  expect_match(html, "sr-runbar", fixed = TRUE)
  expect_false(grepl("sr-columns", html, fixed = TRUE))
  inputs <- c(
    "list1_table", "list1_upload", "list1_clear", "list2_table", "list2_upload", "list2_clear", "two_lists",
    "method", "score_cutoff", "adj_p_cutoff", "min_features", "max_feature", "alternative", "p_adjust_method",
    "adjust", "gsea_score", "min_size", "max_size", "background", "feature_col", "score_col", "adj_p_col",
    "p_value_col", "group_col", "pairing1_ui", "pairing2_ui", "method_help", "run", "run_readiness"
  )
  for (id in inputs) expect_true(has_id(id), info = id)
})

test_that("each step's summary line follows its inputs, and an unreadable upload shows on the closed step", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_signatures_example")[1:3]
  run_compare_module({
    session$setInputs(two_lists = FALSE, method = "overlap")
    expect_match(output$step1_summary$html, "Add at least two signatures to List 1")
    expect_match(output$step1_summary$html, "is-warn")
    expect_match(output$step2_summary$html, "Overlap, score 0, adj. p 0.05")
    expect_false(grepl("changed", output$step2_summary$html))

    session$setInputs(list1_upload = compare_upload_of(sigs))
    expect_match(output$step1_summary$html, "3 signatures, compared with each other")
    expect_false(grepl("is-warn", output$step1_summary$html))

    session$setInputs(min_features = 10)
    expect_match(output$step2_summary$html, "1 option changed")
    session$setInputs(method = "gsea", max_size = 20)
    expect_match(output$step2_summary$html, "GSEA, score 0, adj. p 0.05, 2 options changed")
  })

  path <- tempfile(fileext = ".rds")
  saveRDS(list(1, 2), path)
  bad <- data.frame(name = "junk.rds", size = 1, type = "", datapath = path, stringsAsFactors = FALSE)
  run_compare_module({
    session$setInputs(list1_upload = bad, two_lists = FALSE, method = "overlap")
    expect_match(output$step1_summary$html, "junk.rds")
    expect_match(output$step1_summary$html, "is-warn")
  })
})

test_that("a run closes the steps, works from closed steps, and goes stale when a setting changes", {
  skip_without_two_list_client()
  sigs <- compare_example_data("compare_signatures_example")[1:3]
  run_compare_module({
    steps <- session$returned$steps
    session$setInputs(
      list1_upload = compare_upload_of(sigs), two_lists = FALSE, method = "overlap",
      score_cutoff = log2(1.025), adj_p_cutoff = 0.01, min_features = 10, max_feature = 500
    )
    expect_identical(steps$open(), 1L)
    session$setInputs(step1_continue = 1)
    expect_identical(steps$open(), 2L)
    session$setInputs(step2_continue = 1)
    expect_null(steps$open())
    session$setInputs(goto_step = 1)
    expect_identical(steps$open(), 1L)

    session$setInputs(run = 1)
    expect_null(steps$open())
    state <- session$returned$run_state()
    expect_null(state$error)
    expect_equal(rownames(state$result$comparisons$level1_vs_level1$jaccard), names(sigs))
    expect_false(grepl("settings have changed", output$run_messages$html))

    session$setInputs(adj_p_cutoff = 0.05)
    expect_match(output$run_messages$html, "settings have changed since this run")
    session$setInputs(run = 2)
    expect_false(grepl("settings have changed", output$run_messages$html))
  })
})

test_that("Reset to defaults asks the browser to restore every hidden setting", {
  sent <- list()
  record <- function(session, inputId, ..., value = NULL, selected = NULL) {
    sent[[inputId]] <<- if (is.null(selected)) value else selected
  }
  testthat::local_mocked_bindings(
    updateNumericInput = record, updateSelectInput = record, updateCheckboxInput = record,
    updateTextInput = record, updateTextAreaInput = record, .package = "shiny"
  )
  run_compare_module({
    session$setInputs(two_lists = FALSE, method = "gsea", max_size = 20, min_features = 10, background = "TP53")
    session$setInputs(step2_reset = 1)
  })
  expect_equal(sent$min_features, COMPARE_DEFAULTS$min_features)
  expect_equal(sent$max_feature, COMPARE_DEFAULTS$max_feature)
  expect_true(is.na(sent$max_size))
  expect_equal(sent$min_size, COMPARE_DEFAULTS$minSize)
  expect_equal(sent$background, "")
  expect_equal(sent$alternative, COMPARE_DEFAULTS$alternative)
  expect_equal(sent$p_adjust_method, COMPARE_DEFAULTS$p_adjust_method)
  expect_equal(sent$adjust, COMPARE_DEFAULTS$adjust)
  expect_equal(sent$gsea_score, COMPARE_DEFAULTS$gsea_score)
  expect_equal(sent[c("feature_col", "score_col", "adj_p_col", "p_value_col", "group_col")],
               COMPARE_DEFAULTS[c("feature_col", "score_col", "adj_p_col", "p_value_col", "group_col")])
})
