# The sign-in token store (legacy_app/utils/session_store.R).
#
# Every browser tab is its own Shiny session, so a signed-in state kept only
# in a session's reactives sends a new tab, or a reload, back to the sign-in
# form (issue #169). The store lives in the R process and maps a random token,
# the only thing the browser keeps, to the user's connection handler and row.
source(testthat::test_path("../../legacy_app/utils/session_store.R"), local = globalenv())

# A clock the test moves by hand.
manual_clock <- function(start = as.POSIXct("2026-01-01 00:00:00", tz = "UTC")) {
  now <- start
  list(
    fn = function() now,
    advance = function(seconds) now <<- now + seconds
  )
}

ann_conn <- list(user = "ann", password = "secret")
ann_row <- data.frame(user_name = "ann", user_email = "ann@example.org", stringsAsFactors = FALSE)

test_that("an issued token gives back the handler and the user row", {
  store <- new_session_store()
  token <- store$issue(ann_conn, ann_row)

  found <- store$lookup(token)
  expect_equal(found$user_conn, ann_conn)
  expect_equal(found$user_tbl, ann_row)
})

test_that("a token is 64 hex characters and no two sign-ins share one", {
  store <- new_session_store()
  tokens <- vapply(1:20, function(i) store$issue(ann_conn, ann_row), character(1))

  expect_true(all(grepl("^[0-9a-f]{64}$", tokens)))
  expect_equal(anyDuplicated(tokens), 0L)
})

test_that("anything that is not an issued token finds nothing", {
  store <- new_session_store()
  store$issue(ann_conn, ann_row)

  for (bad in list(NULL, "", NA_character_, "not-a-token", 42, c("a", "b"), list("a"))) {
    expect_null(store$lookup(bad))
  }
})

test_that("a revoked token finds nothing, and revoking it twice is harmless", {
  store <- new_session_store()
  token <- store$issue(ann_conn, ann_row)
  other <- store$issue(ann_conn, ann_row)

  store$revoke(token)
  store$revoke(token)
  store$revoke(NULL)

  expect_null(store$lookup(token))
  expect_equal(store$lookup(other)$user_conn, ann_conn)
})

test_that("a token left unused past the idle period expires and is dropped", {
  clock <- manual_clock()
  store <- new_session_store(ttl_seconds = 60, now_fn = clock$fn)
  token <- store$issue(ann_conn, ann_row)

  clock$advance(61)

  expect_null(store$lookup(token))
  expect_equal(store$size(), 0L)
})

test_that("each use of a token restarts its idle period", {
  clock <- manual_clock()
  store <- new_session_store(ttl_seconds = 60, now_fn = clock$fn)
  token <- store$issue(ann_conn, ann_row)

  clock$advance(50)
  expect_false(is.null(store$lookup(token)))
  clock$advance(50)
  expect_false(is.null(store$lookup(token)))
})

test_that("issuing a token clears out the expired ones", {
  clock <- manual_clock()
  store <- new_session_store(ttl_seconds = 60, now_fn = clock$fn)
  store$issue(ann_conn, ann_row)
  store$issue(ann_conn, ann_row)

  clock$advance(61)
  store$issue(ann_conn, ann_row)

  expect_equal(store$size(), 1L)
})

test_that("an update changes what the token restores", {
  store <- new_session_store()
  token <- store$issue(ann_conn, ann_row)

  new_conn <- modifyList(ann_conn, list(password = "changed"))
  new_row <- transform(ann_row, user_email = "new@example.org")
  expect_true(store$update(token, new_conn, new_row))

  found <- store$lookup(token)
  expect_equal(found$user_conn$password, "changed")
  expect_equal(found$user_tbl$user_email, "new@example.org")
})

test_that("an update cannot bring a token into existence", {
  store <- new_session_store()

  expect_false(store$update("0000", ann_conn, ann_row))
  expect_false(store$update(NULL, ann_conn, ann_row))
  expect_equal(store$size(), 0L)
})
