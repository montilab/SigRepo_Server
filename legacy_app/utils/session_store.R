# The sign-in token store.
#
# Every browser tab is its own Shiny session, so a signed-in state kept only
# in a session's reactives sends a new tab, or a reload, back to the sign-in
# form (issue #169). This store lives in the R process, outside any session:
# it maps a random token to the user's connection handler and users row. The
# browser keeps the token and nothing else, and a new tab hands it back to be
# signed in (modules/auth_module.R).
#
# The app runs as one R process (run_sigrepo_shiny.R), so one store built in
# bootstrap.R serves every session. It is memory only: a restart signs
# everyone out.

# 32 bytes from the operating system's generator, as 64 hex characters.
new_session_token <- function() {
  paste(as.character(openssl::rand_bytes(32)), collapse = "")
}

# `ttl_seconds` is the idle period: a token unused for longer is gone. Each
# lookup, which is each tab opened or reloaded, restarts it.
new_session_store <- function(ttl_seconds = 12 * 60 * 60, now_fn = Sys.time) {
  entries <- new.env(parent = emptyenv())

  is_token <- function(token) {
    is.character(token) && length(token) == 1 && !is.na(token) && nzchar(token)
  }

  expired <- function(entry) {
    as.numeric(difftime(now_fn(), entry$last_used, units = "secs")) > ttl_seconds
  }

  drop_expired <- function() {
    for (token in ls(entries, all.names = TRUE)) {
      if (expired(entries[[token]])) rm(list = token, envir = entries)
    }
  }

  # The live entry for a token, or NULL. An expired one is removed on sight.
  live_entry <- function(token) {
    if (!is_token(token) || !exists(token, envir = entries, inherits = FALSE)) {
      return(NULL)
    }
    entry <- entries[[token]]
    if (expired(entry)) {
      rm(list = token, envir = entries)
      return(NULL)
    }
    entry
  }

  list(
    issue = function(user_conn, user_tbl) {
      drop_expired()
      token <- new_session_token()
      entries[[token]] <- list(user_conn = user_conn, user_tbl = user_tbl, last_used = now_fn())
      token
    },

    lookup = function(token) {
      entry <- live_entry(token)
      if (is.null(entry)) {
        return(NULL)
      }
      entry$last_used <- now_fn()
      entries[[token]] <- entry
      entry[c("user_conn", "user_tbl")]
    },

    # After a password or email change, so the next tab restores the new one.
    update = function(token, user_conn, user_tbl) {
      entry <- live_entry(token)
      if (is.null(entry)) {
        return(FALSE)
      }
      entries[[token]] <- list(user_conn = user_conn, user_tbl = user_tbl, last_used = entry$last_used)
      TRUE
    },

    revoke = function(token) {
      if (is_token(token) && exists(token, envir = entries, inherits = FALSE)) {
        rm(list = token, envir = entries)
      }
      invisible(NULL)
    },

    size = function() length(ls(entries, all.names = TRUE))
  )
}
