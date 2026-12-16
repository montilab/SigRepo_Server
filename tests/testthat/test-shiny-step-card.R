# The collapsing step cards the Annotate and Compare tabs are built from
# (legacy_app/utils/utils.R): the card's markup and which step is open.

for (pkg in c("shinyjs", "shiny", "DT", "jsonlite")) {
  suppressWarnings(suppressPackageStartupMessages(library(pkg, character.only = TRUE)))
}
source(testthat::test_path("../../legacy_app/utils/utils.R"), local = globalenv())

html_of <- function(tag) as.character(htmltools::renderTags(tag)$html)

test_that("a step card carries its ids, and the optional blocks only when given", {
  html <- html_of(sr_step_card(shiny::NS("m"), 2, "Genesets", "body", more = "x", reset = TRUE, about = "y"))
  for (id in c("m-step2", "m-step2_open", "m-step2_summary", "m-step2_continue", "m-step2_reset")) {
    expect_true(grepl(sprintf('id="%s"', id), html, fixed = TRUE), info = id)
  }
  expect_true(grepl("More options", html, fixed = TRUE))
  expect_true(grepl("About this step", html, fixed = TRUE))
  expect_false(grepl("is-open", html, fixed = TRUE))

  plain <- html_of(sr_step_card(shiny::NS("m"), 1, "Signatures", "body", open = TRUE))
  expect_true(grepl("is-open", plain, fixed = TRUE))
  expect_false(grepl("More options", plain, fixed = TRUE))
  expect_false(grepl("About this step", plain, fixed = TRUE))
  expect_false(grepl("step1_reset", plain, fixed = TRUE))
})

test_that("a summary line is marked when it warns", {
  expect_true(grepl("is-warn", html_of(sr_step_summary_ui(list(text = "a", warn = TRUE))), fixed = TRUE))
  expect_false(grepl("is-warn", html_of(sr_step_summary_ui(list(text = "a", warn = FALSE))), fixed = TRUE))
})

test_that("long name lists are cut to three and counted", {
  expect_equal(sr_name_list(c("a", "b")), "a, b")
  expect_equal(sr_name_list(letters[1:10]), "a, b, c and 7 more")
  expect_equal(sr_name_list(character()), "")
})

test_that("the step script names the cards and the open step", {
  js <- sr_step_js(c("m-step1", "m-step2"), 2L)
  expect_true(grepl('["m-step1","m-step2"], 2);', js, fixed = TRUE))
  expect_true(grepl("null);", sr_step_js("m-step1", NULL), fixed = TRUE))
})

test_that("one step is open at a time: headers toggle, Continue moves on, the last Continue closes", {
  module <- function(id) shiny::moduleServer(id, function(input, output, session) {
    steps <- sr_step_server(input, session, 3)
    list(steps = steps)
  })
  testthat::local_mocked_bindings(runjs = function(...) invisible(NULL), .package = "shinyjs")
  later::with_temp_loop({
    shiny::testServer(module, {
      steps <- session$getReturned()$steps
      expect_equal(steps$open(), 1L)
      session$setInputs(step2_open = 1)
      expect_equal(steps$open(), 2L)
      session$setInputs(step2_open = 2)
      expect_null(steps$open())
      session$setInputs(step1_continue = 1)
      expect_equal(steps$open(), 2L)
      session$setInputs(step3_continue = 1)
      expect_null(steps$open())
      steps$set(3)
      expect_equal(steps$open(), 3L)
      steps$set(9)
      expect_null(steps$open())
    })
  })
})
