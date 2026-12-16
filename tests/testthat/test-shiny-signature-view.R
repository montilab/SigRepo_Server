# The signature page (legacy_app/modules/signature_view_module.R): one
# signature on a page of its own, reached at ?signature=<id> and opened in a
# new browser tab by the Signatures tab's View link (issue #169).
#
# The page is a whole Shiny session for one signature, so it fetches that
# signature's row and feature set and nothing else, and the differential
# expression table only when asked. Its layout leads with what a reader
# judges a signature by: the description, chips, the feature count and its
# up and down split, then grouped metadata beside the features.
load_signature_app()

view_row <- cbind(
  signature_db_rows[1, , drop = FALSE],
  data.frame(
    keywords = "aging; liver", num_up_regulated = 2L, num_down_regulated = 1L,
    num_of_difexp = 2L, signature_hashkey = "1200e26aaf2bc77a", stringsAsFactors = FALSE
  )
)
view_features <- data.frame(
  feature_id = c(11, 12, 13),
  probe_id = c("probe_a", "probe_b", "probe_c"),
  score = c(0.5, -1.25, 2.5),
  group_label = c("old", "young", "old"),
  stringsAsFactors = FALSE
)
view_symbols <- c("11" = "AAA", "12" = "BBB", "13" = "CCC")
view_difexp <- data.frame(
  feature_name = c("ENSG01", "ENSG02"),
  score = c(2.5, -1.25),
  p_value = c(0.001, 0.02),
  stringsAsFactors = FALSE
)

# A fake that records every call and returns a canned value.
view_recorder <- function(value) {
  calls <- list()
  list(
    calls = function() calls,
    fn = function(...) {
      calls[[length(calls) + 1]] <<- list(...)
      if (is.function(value)) value(...) else value
    }
  )
}

run_signature_view <- function(expr,
                               signature_id = 275L,
                               user_conn = "user-conn",
                               search_fn = function(...) view_row,
                               feature_set_fn = function(...) view_features,
                               signature_fn = function(...) list(alpha = list(difexp = view_difexp)),
                               symbol_fn = function(...) view_symbols) {
  later::with_temp_loop(eval(bquote(testServer(
    signature_view_server,
    args = list(
      signature_id = .(signature_id),
      user_conn_handler = reactive(.(user_conn)),
      search_fn = .(search_fn),
      feature_set_fn = .(feature_set_fn),
      signature_fn = .(signature_fn),
      symbol_fn = .(symbol_fn)
    ),
    .(substitute(expr))
  )), envir = parent.frame()))
}

detail_html <- function(output) as.character(output$detail$html)

# ---- what the page shows ----------------------------------------------------

test_that("the title bar names the signature, with its organism and assay beneath", {
  run_signature_view({
    expect_match(as.character(output$title$html), "alpha", fixed = TRUE)
    expect_match(as.character(output$subtitle$html), "Mus musculus · transcriptomics", fixed = TRUE)
  })
})

test_that("the overview leads with the description, the hashkey and the chips", {
  run_signature_view({
    html <- detail_html(output)

    expect_match(html, '<p class="sig-lead">a long description</p>', fixed = TRUE)
    expect_match(html, "1200e26aaf2bc77a", fixed = TRUE)
    expect_match(html, '<span class="sig-chip-label">Phenotype</span>', fixed = TRUE)
    expect_match(html, '<span class="sig-chip-value">old vs young</span>', fixed = TRUE)
    expect_lt(regexpr("sig-lead", html, fixed = TRUE), regexpr("sig-chips", html, fixed = TRUE))
    expect_lt(regexpr("sig-chips", html, fixed = TRUE), regexpr("sig-section-title", html, fixed = TRUE))
  })
})

test_that("the feature count is shown with its up and down split", {
  run_signature_view({
    html <- detail_html(output)

    expect_match(html, '<span class="sig-stat-value">3</span>', fixed = TRUE)
    expect_match(html, "2 up", fixed = TRUE)
    expect_match(html, "1 down", fixed = TRUE)
    expect_match(html, 'class="sig-split-bar-up" style="width:66.7%', fixed = TRUE)
  })
})

test_that("a one-direction signature shows its feature count without a split", {
  uni <- transform(view_row, type = "uni-directional", num_up_regulated = 3L, num_down_regulated = 0L)
  run_signature_view(search_fn = function(...) uni, {
    html <- detail_html(output)

    expect_match(html, '<span class="sig-stat-value">3</span>', fixed = TRUE)
    expect_no_match(html, "sig-split-bar", fixed = TRUE)
  })
})

test_that("a signature with no recorded counts takes its feature count from the feature set", {
  bare <- transform(view_row, num_up_regulated = NA_integer_, num_down_regulated = NA_integer_)
  run_signature_view(search_fn = function(...) bare, {
    expect_match(detail_html(output), '<span class="sig-stat-value">3</span>', fixed = TRUE)
  })
})

test_that("metadata sits under headings, with badges and pills, and no empty fields", {
  run_signature_view({
    html <- detail_html(output)
    titles <- regmatches(html, gregexpr('<h4 class="sig-section-title">[^<]+</h4>', html))[[1]]

    expect_identical(
      gsub("<[^>]+>", "", titles),
      c("Cutoffs and thresholds", "Differential expression", "Details", "Provenance", "Features")
    )
    expect_match(html, '<span class="sr-badge sr-badge-ok">Public</span>', fixed = TRUE)
    expect_match(html, '<span class="sr-pill">aging</span>', fixed = TRUE)
    expect_match(html, '<span class="sr-pill">liver</span>', fixed = TRUE)
    expect_match(html, "<dt>Owner</dt>", fixed = TRUE)
    expect_no_match(html, "<dt>PMID</dt>", fixed = TRUE)
    expect_no_match(html, "<dd>1</dd>", fixed = TRUE)
  })
})

test_that("Signature and Differential expression are the page's two views", {
  run_signature_view({
    html <- detail_html(output)
    views <- regmatches(html, gregexpr('data-value="[^"]+"', html))[[1]]

    expect_identical(views[1:2], c('data-value="Signature"', 'data-value="Differential expression"'))
    expect_match(html, "nav-pills", fixed = TRUE)
  })
})

# ---- what it fetches --------------------------------------------------------

test_that("the row and the feature set are fetched for the id in the address, as the user", {
  search <- view_recorder(view_row)
  features <- view_recorder(view_features)
  run_signature_view(search_fn = search$fn, feature_set_fn = features$fn, {
    output$detail
    session$returned$features()

    expect_equal(search$calls()[[1]]$signature_id, 275L)
    expect_equal(search$calls()[[1]]$conn_handler, "user-conn")
    expect_equal(features$calls()[[1]]$signature_id, 275L)
    expect_equal(features$calls()[[1]]$conn_handler, "user-conn")
  })
})

test_that("the features are listed strongest first, with their gene symbols", {
  symbols <- view_recorder(view_symbols)
  run_signature_view(symbol_fn = symbols$fn, {
    shown <- session$returned$features()

    expect_identical(shown$symbol, c("CCC", "BBB", "AAA"))
    expect_identical(shown$score, c(2.5, -1.25, 0.5))
    expect_identical(as.character(shown$direction), c("Up", "Down", "Up"))
    expect_equal(symbols$calls()[[1]]$assay_type, "transcriptomics")
    expect_equal(symbols$calls()[[1]]$feature_ids, c(11, 12, 13))
    expect_equal(symbols$calls()[[1]]$conn_handler, "user-conn")
  })
})

test_that("features whose symbols cannot be read are still listed, without the column", {
  run_signature_view(symbol_fn = function(...) stop("SELECT command denied"), {
    shown <- session$returned$features()

    expect_identical(names(shown), c("probe_id", "score", "direction", "group_label"))
    expect_equal(nrow(shown), 3)
  })
})

test_that("a feature set that comes back as a one-element list is unwrapped", {
  run_signature_view(feature_set_fn = function(...) list(alpha = view_features), {
    expect_equal(nrow(session$returned$features()), 3)
  })
})

test_that("the features table renders", {
  run_signature_view({
    widget <- jsonlite::fromJSON(as.character(output$signature_table))
    expect_match(widget$x$container, "Symbol", fixed = TRUE)
    expect_match(widget$x$container, "Direction", fixed = TRUE)
  })
})

# ---- when there is nothing to show ------------------------------------------

test_that("a signature the user cannot read, or that does not exist, gets a message", {
  features <- view_recorder(view_features)
  run_signature_view(search_fn = function(...) data.frame(), feature_set_fn = features$fn, {
    expect_match(detail_html(output), "Signature 275 was not found", fixed = TRUE)
    expect_match(as.character(output$title$html), "Signature not found", fixed = TRUE)
    expect_length(features$calls(), 0)
  })
})

test_that("a lookup that fails gets the same message, not an error", {
  run_signature_view(search_fn = function(...) stop("Access denied"), {
    expect_match(detail_html(output), "Signature 275 was not found", fixed = TRUE)
  })
})

test_that("an address that names no valid signature gets a message and no lookup", {
  search <- view_recorder(view_row)
  run_signature_view(signature_id = NA_integer_, search_fn = search$fn, {
    expect_match(detail_html(output), "does not name a signature", fixed = TRUE)
    expect_match(as.character(output$title$html), "Signature not found", fixed = TRUE)
    expect_length(search$calls(), 0)
  })
})

test_that("nothing is fetched on a page that names no signature", {
  # The module is in every session; only an address with ?signature= uses it.
  search <- view_recorder(view_row)
  run_signature_view(signature_id = NULL, search_fn = search$fn, {
    expect_error(output$detail)
    expect_length(search$calls(), 0)
  })
})

test_that("nothing is fetched before the user is signed in", {
  search <- view_recorder(view_row)
  run_signature_view(user_conn = NULL, search_fn = search$fn, {
    expect_error(output$detail)
    expect_length(search$calls(), 0)
  })
})

# ---- differential expression ------------------------------------------------

test_that("differential expression is fetched only when asked for", {
  signature <- view_recorder(list(alpha = list(difexp = view_difexp)))
  run_signature_view(signature_fn = signature$fn, {
    output$detail
    expect_length(signature$calls(), 0)
    expect_match(as.character(output$difexp_panel$html), "has not been loaded", fixed = TRUE)

    session$setInputs(load_difexp_btn = 1)

    expect_equal(signature$calls()[[1]]$signature_id, 275L)
    expect_equal(session$returned$difexp(), view_difexp)
    expect_match(as.character(output$difexp_panel$html), "difexp_table", fixed = TRUE)
  })
})

test_that("a signature with no differential expression says so", {
  run_signature_view(signature_fn = function(...) list(alpha = list(difexp = NULL)), {
    session$setInputs(load_difexp_btn = 1)

    expect_null(session$returned$difexp())
    expect_match(as.character(output$difexp_panel$html), "No differential expression", fixed = TRUE)
  })
})

test_that("a signature recorded as having no differential expression offers no button", {
  none <- transform(view_row, has_difexp = 0L, num_of_difexp = 0L)
  run_signature_view(search_fn = function(...) none, {
    html <- detail_html(output)

    expect_no_match(html, "load_difexp_btn", fixed = TRUE)
    expect_match(html, "No differential expression table is stored", fixed = TRUE)
  })
})

# ---- markup -----------------------------------------------------------------

test_that("the page's markup carries the ids the stylesheet and shell rely on", {
  markup <- as.character(signature_view_ui("signature_view"))

  expect_match(markup, 'id="signature_view-title"', fixed = TRUE)
  expect_match(markup, 'id="signature_view-subtitle"', fixed = TRUE)
  expect_match(markup, 'id="signature_view-detail"', fixed = TRUE)
  expect_match(markup, 'id="signature_view-download_btn"', fixed = TRUE)
  expect_no_match(markup, "<style", fixed = TRUE)
})
