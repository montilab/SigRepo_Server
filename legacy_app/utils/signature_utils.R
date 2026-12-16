# Helpers for the Signature tab (modules/signature_module.R) and its Manage
# Access modal (modals/manage_users_modal.R). Kept out of the module so they can
# be exercised without Shiny or a database -- see
# tests/testthat/test-shiny-signature-helpers.R.

# Identifiers, not quantities. searchSignature() returns them as numerics, and
# DT picks its filter widget from the column type, so they arrived as range
# sliders (issue #95). Rendering them as text gets a search box instead;
# SIGNATURE_NUMERIC_SORT_COLUMNS then tells DataTables to keep sorting them
# numerically so "9" still comes before "275".
SIGNATURE_TEXT_FILTER_COLUMNS <- c("signature_id", "PMID", "year")

# Shown on demand through the table's column-visibility button rather than by
# default: free text too long for a cell, and cutoffs that are rarely the reason
# someone is scanning the table.
SIGNATURE_HIDDEN_COLUMNS <- c(
  "description",
  "covariates",
  "cutoff_description",
  "others",
  "keywords",
  "signature_hashkey",
  "score_cutoff",
  "logfc_cutoff",
  "p_value_cutoff",
  "adj_p_cutoff"
)

# The access levels SigRepo::addUserToSignature() will accept. Kept in step with
# its match.arg() defaults by a test rather than by memory.
SIGNATURE_ACCESS_TYPES <- c("owner", "editor", "viewer")

# 1/0 columns that read as flags, not numbers. Both labels are always offered
# as filter options, even when the data happens to hold only one of them.
SIGNATURE_FLAG_LABELS <- list(
  visibility = c(yes = "Public", no = "Private"),
  has_difexp = c(yes = "Yes", no = "No")
)

# Columns drawn from a controlled vocabulary. DT picks its filter widget from
# the column type, so rendering these as factors turns their search boxes into
# dropdowns of the available options. Deliberately excluded: phenotype (256
# distinct values in the repository), keywords, description, signature_name and
# cutoff_description -- all free text, where typing beats a list. covariates is
# free text too, despite being short.
SIGNATURE_VOCABULARY_COLUMNS <- c(
  "organism",
  "type",
  "assay_type",
  "platform",
  "sample_type",
  "user_name",
  # Signature feature set and difexp columns.
  "direction",
  "group_label",
  "assay",
  "nomenclature_type",
  "match_status",
  "feature_database"
)

# A dropdown of hundreds of options is worse than a search box, so a vocabulary
# that grows past this stays a text filter.
SIGNATURE_VOCABULARY_MAX_LEVELS <- 50L

#' Render a 1/0 database flag as its two labels.
#'
#' @return A character vector as long as `x`; NA stays NA.
label_binary_column <- function(x, yes, no) {
  out <- rep(NA_character_, length(x))
  known <- !is.na(x)
  out[known & x == 1] <- yes
  out[known & x == 0] <- no
  out
}

#' What the main signature table shows, as opposed to what the database returns.
#'
#' Row order and row count are deliberately untouched: row selection indexes
#' signature_db() by position, so reordering here would load the wrong
#' signature.
#'
#' @param df A data.frame from SigRepo::searchSignature().
#'
#' @return `df` with flags and identifier columns rewritten for display.
#' @export
signature_display_frame <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) {
    return(df)
  }

  for (column in names(SIGNATURE_FLAG_LABELS)) {
    if (column %in% names(df)) {
      labels <- SIGNATURE_FLAG_LABELS[[column]]
      df[[column]] <- factor(
        label_binary_column(df[[column]], labels[["yes"]], labels[["no"]]),
        levels = c(labels[["yes"]], labels[["no"]])
      )
    }
  }

  for (column in SIGNATURE_VOCABULARY_COLUMNS) {
    if (column %in% names(df)) {
      df[[column]] <- as_vocabulary_column(df[[column]])
    }
  }

  for (column in SIGNATURE_TEXT_FILTER_COLUMNS) {
    if (column %in% names(df)) {
      df[[column]] <- as.character(df[[column]])
    }
  }

  df
}

#' Render a controlled-vocabulary column as a factor, so DT filters it with a
#' dropdown of its values rather than a search box.
#'
#' Falls back to text when the vocabulary is too large to pick from.
as_vocabulary_column <- function(x) {
  values <- as.character(x)
  levels <- sort(unique(values[!is.na(values) & nzchar(values)]))

  if (length(levels) > SIGNATURE_VOCABULARY_MAX_LEVELS) {
    return(values)
  }

  factor(values, levels = levels)
}

#' Which columns get a plain dropdown filter, and what it offers.
#'
#' A factor alone only buys DT's selectize widget, which is still a box you
#' type into. This says which columns to replace with a plain <select>, and
#' carries the options along: the Signature tab's tables render server side, so
#' the browser only ever holds one page of rows and cannot collect them itself.
#'
#' @param df A data.frame already through signature_display_frame().
#'
#' @return A list of `list(column = <zero-based position>, options = <character>)`,
#'   one entry per dropdown column, in column order. Empty when there are none.
#' @export
vocabulary_filter_spec <- function(df) {
  spec <- list()

  for (position in seq_along(df)) {
    column <- df[[position]]
    if (!is.factor(column) || length(levels(column)) == 0) next

    spec[[length(spec) + 1L]] <- list(
      # DT numbers columns from zero.
      column = as.integer(position - 1L),
      options = levels(column)
    )
  }

  spec
}

#' The Field/Value table shown for the selected signature.
#'
#' Values are read column by column: unlist() on a one-row frame would turn the
#' vocabulary factors into their integer codes, printing visibility as 1.
#'
#' @param sig A one-row data.frame from SigRepo::searchSignature().
#'
#' @return A data.frame of Field and Value.
#' @export
signature_metadata_frame <- function(sig) {
  shown <- signature_display_frame(sig)

  data.frame(
    Field = prettify_colnames(names(shown)),
    Value = vapply(shown, function(column) as.character(column[[1]]), character(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
}

#' Zero-based positions of the columns the signature table hides by default.
#'
#' @param df The data.frame being rendered.
#'
#' @return An integer vector for DT's `columnDefs` targets.
#' @export
signature_hidden_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) {
    return(integer(0))
  }

  positions <- match(SIGNATURE_HIDDEN_COLUMNS, names(df))
  as.integer(positions[!is.na(positions)] - 1L)
}

#' Zero-based positions of columns rendered as text but sorted as numbers.
#'
#' @param df The data.frame being rendered.
#'
#' @return An integer vector for DT's `columnDefs` targets.
#' @export
signature_numeric_sort_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) {
    return(integer(0))
  }

  positions <- match(SIGNATURE_TEXT_FILTER_COLUMNS, names(df))
  as.integer(positions[!is.na(positions)] - 1L)
}

#' Build the Signature tab's main table.
#'
#' Everything the table does differently from a bare DatatableFX lives here so
#' it can be asserted on without Shiny.
#'
#' @param df A data.frame from SigRepo::searchSignature().
#'
#' @return A DT::datatable object.
#' @export
signature_table_widget <- function(df) {
  shown <- signature_display_frame(df)

  if (is.null(shown) || !is.data.frame(shown) || nrow(shown) == 0) {
    return(DatatableFX(
      shown,
      hidden_columns = integer(0),
      scrollY = "500px",
      row_selection = "multiple",
      escape = FALSE
    ))
  }

  DatatableFX(
    shown,
    hidden_columns = signature_hidden_columns(shown),
    numeric_sort_columns = signature_numeric_sort_columns(shown),
    column_labels = prettify_colnames(names(shown)),
    vocabulary_filters = vocabulary_filter_spec(shown),
    scrollY = "500px",
    row_selection = "multiple",
    escape = FALSE
  )
}

#' Build one of the tables below the main one: the feature set, or difexp.
#'
#' Both carry per-signature columns that cannot be enumerated ahead of time, so
#' the headers come from the fallback in prettify_colnames() and the dropdowns
#' are decided by column type rather than by name.
#'
#' @param df A data.frame from SigRepo::getSignature() or getDifexp().
#'
#' @return A DT::datatable object.
#' @export
signature_detail_table_widget <- function(df) {
  shown <- signature_display_frame(df)

  DatatableFX(
    shown,
    hidden_columns = integer(0),
    column_labels = prettify_colnames(names(shown)),
    vocabulary_filters = vocabulary_filter_spec(shown),
    scrollY = "500px"
  )
}

#' Grant one or more users access to a signature.
#'
#' SigRepo::addUserToSignature() takes a single user and a single access_type
#' per call (match.arg(several.ok = FALSE)), so granting to several users means
#' looping and collecting the outcomes. One user failing -- most often because
#' they already have access -- must not stop the rest.
#'
#' @param conn_handler A SigRepo connection handler.
#' @param signature_id The signature being shared.
#' @param user_names Character vector of user names; duplicates are collapsed.
#' @param access_type One of "owner", "editor", "viewer".
#' @param add_fn The granting function, injected so tests need no database.
#'
#' @return A data.frame of user_name, success, message -- one row per user.
#' @export
grant_signature_access <- function(conn_handler,
                                   signature_id,
                                   user_names,
                                   access_type,
                                   add_fn = SigRepo::addUserToSignature) {
  user_names <- unique(trimws(as.character(user_names)))
  user_names <- user_names[!is.na(user_names) & nzchar(user_names)]

  if (length(user_names) == 0) {
    stop("Select at least one user to grant access to.")
  }

  results <- lapply(user_names, function(user_name) {
    tryCatch({
      add_fn(
        conn_handler = conn_handler,
        signature_id = signature_id,
        user_name = user_name,
        access_type = access_type
      )
      data.frame(user_name = user_name, success = TRUE, message = "", stringsAsFactors = FALSE)
    }, error = function(e) {
      data.frame(
        user_name = user_name,
        success = FALSE,
        message = conditionMessage(e),
        stringsAsFactors = FALSE
      )
    })
  })

  do.call(rbind, results)
}

#' Who currently has access to a signature.
#'
#' There is no exported client function for this, so it reads the
#' `signature_access` table through the exported lookup_table_sql(). Failure is
#' reported as NULL rather than raised: not being able to list existing access
#' should not stop someone granting new access.
#'
#' @param conn_handler A SigRepo connection handler.
#' @param signature_id The signature to look up.
#'
#' @return A data.frame of user_name and access_type, or NULL if unavailable.
#' @export
fetch_signature_access <- function(conn_handler, signature_id) {
  tryCatch({
    conn <- SigRepo::conn_init(conn_handler)
    on.exit(base::suppressWarnings(base::try(DBI::dbDisconnect(conn), silent = TRUE)), add = TRUE)

    access <- SigRepo::lookup_table_sql(
      conn = conn,
      db_table_name = "signature_access",
      return_var = c("user_name", "access_type"),
      filter_coln_var = "signature_id",
      filter_coln_val = base::list("signature_id" = signature_id),
      check_db_table = FALSE
    )

    if (is.null(access) || !is.data.frame(access)) {
      return(NULL)
    }

    access[order(access$access_type, access$user_name), , drop = FALSE]
  }, error = function(e) NULL)
}

#' Turn grant_signature_access()'s results into one notification.
#'
#' Partial failures used to vanish silently. They are surfaced by name so the
#' user can tell which grants landed.
#'
#' @param results The data.frame from grant_signature_access().
#'
#' @return A list of `type` (for showNotification) and `text`.
#' @export
grant_summary <- function(results) {
  granted <- results$user_name[results$success]
  failed <- results[!results$success, , drop = FALSE]

  if (nrow(failed) == 0) {
    return(list(
      type = "message",
      text = sprintf(
        "Added %d user(s) to the signature: %s.",
        length(granted),
        paste(granted, collapse = ", ")
      )
    ))
  }

  reasons <- paste(
    sprintf("%s (%s)", failed$user_name, trimws(failed$message)),
    collapse = "; "
  )

  if (length(granted) == 0) {
    return(list(type = "error", text = sprintf("Could not add %s.", reasons)))
  }

  list(
    type = "warning",
    text = sprintf(
      "Added %s. Could not add %s.",
      paste(granted, collapse = ", "),
      reasons
    )
  )
}

#' The address of a signature's own page, relative to the app.
#'
#' Relative, so it holds wherever the app is served from.
#'
#' @param signature_id A signature id.
#'
#' @return A query string such as "?signature=35979".
#' @export
signature_view_url <- function(signature_id) {
  paste0("?signature=", format(as.integer(signature_id), scientific = FALSE))
}

#' The signature id named by the page's query string, if any.
#'
#' The id goes into a database lookup, so only a positive whole number is
#' accepted. An address that names a signature any other way reads as NA, not
#' NULL: the visitor asked for a signature page and gets its not-found message.
#'
#' @param search The query string, session$clientData$url_search.
#'
#' @return An integer id; NA when the address names one that is not usable;
#'   NULL when it names none.
#' @export
signature_id_from_query <- function(search) {
  if (!is.character(search) || length(search) != 1 || is.na(search)) {
    return(NULL)
  }

  value <- shiny::parseQueryString(search)[["signature"]]
  if (is.null(value)) {
    return(NULL)
  }
  if (!grepl("^[0-9]{1,9}$", value) || as.integer(value) < 1L) {
    return(NA_integer_)
  }

  as.integer(value)
}

# ---- the signature page's layout (modules/signature_view_module.R) ----------

#' Whether a metadata value holds something worth showing.
#'
#' NA, blanks and the strings "NA" and "NULL" the database has been known to
#' hold all read as empty. "none", "unknown" and zero are answers, and stay.
#'
#' @param x A single value from a signature row.
#'
#' @return TRUE or FALSE.
#' @export
has_display_value <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) {
    return(FALSE)
  }
  text <- trimws(as.character(x[1]))
  nzchar(text) && !text %in% c("NA", "NULL")
}

#' Split a list held in one field ("aging; LLFS, blood") into its items.
#'
#' @param x A single string.
#'
#' @return A character vector, empty when there is nothing to show.
#' @export
split_pills <- function(x) {
  if (!has_display_value(x)) {
    return(character(0))
  }
  items <- trimws(strsplit(as.character(x[1]), "[,;]")[[1]])
  items[nzchar(items)]
}

#' The pairs held in a signature's `others` field.
#'
#' SigRepo stores `others` as one string, "key: <value>;key: <value>". This
#' reads it back into its pairs so the page can show a row for each.
#'
#' @param x A single string.
#'
#' @return A named character vector, key to value, in stored order with empty
#'   values left out; NULL when `x` is empty or is not wholly in that form
#'   (free text, which is then shown as it is).
#' @export
split_others_pairs <- function(x) {
  if (!has_display_value(x)) {
    return(NULL)
  }
  text <- trimws(as.character(x[1]))
  pair <- "[^:;<>]+:\\s*<[^<>]*>"
  found <- regmatches(text, gregexpr(pair, text))[[1]]
  if (length(found) == 0 || nzchar(gsub("[;[:space:]]", "", gsub(pair, "", text)))) {
    return(NULL)
  }
  keys <- trimws(sub(":\\s*<[^<>]*>$", "", found))
  values <- trimws(sub("^[^<>]*<([^<>]*)>$", "\\1", found))
  filled <- vapply(values, has_display_value, logical(1))
  stats::setNames(values, keys)[filled]
}

# A whole number with thousands separators, or a cutoff without the
# scientific notation as.character() gives small values.
format_display_number <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
}

#' The categorical facts shown as chips at the top of the signature page.
#'
#' @param sig A one-row data.frame from SigRepo::searchSignature().
#'
#' @return A named character vector, label to value, of the filled fields.
#' @export
signature_chips <- function(sig) {
  fields <- c(
    Organism = "organism", Phenotype = "phenotype", Sample = "sample_type",
    Platform = "platform", Direction = "type", Year = "year"
  )
  filled <- Filter(function(field) field %in% names(sig) && has_display_value(sig[[field]]), fields)
  vapply(filled, function(field) trimws(as.character(sig[[field]][1])), character(1))
}

# The signature page's metadata, as headed sections of fields. `kind` says how
# a field is drawn: plain text, a count, a list of pills, a yes/no badge
# reading SIGNATURE_FLAG_LABELS, or pairs: one stored string of
# "key: <value>" pairs that becomes a text row per pair (split_others_pairs()).
SIGNATURE_METADATA_SECTIONS <- list(
  list(title = "Cutoffs and thresholds", fields = list(
    list(key = "score_cutoff", label = "Score cutoff", kind = "text"),
    list(key = "logfc_cutoff", label = "LogFC cutoff", kind = "text"),
    list(key = "p_value_cutoff", label = "P value cutoff", kind = "text"),
    list(key = "adj_p_cutoff", label = "Adj. P cutoff", kind = "text"),
    list(key = "cutoff_description", label = "Cutoff description", kind = "text")
  )),
  list(title = "Differential expression", fields = list(
    list(key = "has_difexp", label = "Has difexp", kind = "badge"),
    list(key = "num_of_difexp", label = "Difexp rows", kind = "count")
  )),
  list(title = "Details", fields = list(
    list(key = "covariates", label = "Covariates", kind = "pills"),
    list(key = "keywords", label = "Keywords", kind = "pills"),
    list(key = "PMID", label = "PMID", kind = "text")
  )),
  list(title = "Other details", fields = list(
    list(key = "others", label = "Others", kind = "pairs")
  )),
  list(title = "Provenance", fields = list(
    list(key = "user_name", label = "Owner", kind = "text"),
    list(key = "date_created", label = "Created", kind = "text"),
    list(key = "visibility", label = "Visibility", kind = "badge")
  ))
)

#' A signature's metadata grouped under headings, empty fields left out.
#'
#' @param sig A one-row data.frame from SigRepo::searchSignature().
#'
#' @return A list of sections, each a `title` and its `fields`; a field is a
#'   `label`, a `kind` ("text", "pills" or "badge"), a `value` and, for a
#'   badge, a `tone` ("ok" or "neutral"). A section with no filled field is
#'   dropped.
#' @export
signature_metadata_sections <- function(sig) {
  shown_field <- function(field) {
    if (!field$key %in% names(sig)) {
      return(NULL)
    }
    raw <- sig[[field$key]][1]
    if (!has_display_value(raw)) {
      return(NULL)
    }

    if (identical(field$kind, "badge")) {
      labels <- SIGNATURE_FLAG_LABELS[[field$key]]
      on <- isTRUE(as.integer(raw) == 1L)
      return(list(
        label = field$label, kind = "badge",
        value = labels[[if (on) "yes" else "no"]], tone = if (on) "ok" else "neutral"
      ))
    }
    if (identical(field$kind, "pills")) {
      return(list(label = field$label, kind = "pills", value = split_pills(raw)))
    }
    if (identical(field$kind, "count")) {
      if (!isTRUE(as.numeric(raw) > 0)) {
        return(NULL)
      }
      return(list(label = field$label, kind = "text", value = format_display_number(as.numeric(raw))))
    }

    value <- if (is.numeric(raw) && !field$key %in% SIGNATURE_TEXT_FILTER_COLUMNS) {
      format_display_number(raw)
    } else {
      trimws(as.character(raw))
    }
    list(label = field$label, kind = "text", value = value)
  }

  # A pairs field becomes one text row per pair, labelled by its key. A value
  # that is not in the pair form stays a single row under the field's label.
  shown_fields <- function(field) {
    if (identical(field$kind, "pairs") && field$key %in% names(sig)) {
      pairs <- split_others_pairs(sig[[field$key]][1])
      if (!is.null(pairs)) {
        return(unname(Map(
          function(key, value) list(label = gsub("_", " ", key, fixed = TRUE), kind = "text", value = value),
          names(pairs), pairs
        )))
      }
    }
    one <- shown_field(field)
    if (is.null(one)) list() else list(one)
  }

  sections <- lapply(SIGNATURE_METADATA_SECTIONS, function(section) {
    list(title = section$title, fields = do.call(c, c(list(list()), lapply(section$fields, shown_fields))))
  })
  Filter(function(section) length(section$fields) > 0, sections)
}

#' The feature count and its up and down split.
#'
#' The split is drawn only for a bi-directional signature with both counts
#' recorded: a one-direction gene set is all "up" by construction.
#'
#' @param sig A one-row data.frame from SigRepo::searchSignature().
#' @param feature_rows The number of rows in the feature set, when it has
#'   been fetched.
#'
#' @return A list of `total`, `up`, `down`, `split` and, when `split`, the
#'   two percentages `up_pct` and `down_pct`.
#' @export
signature_feature_counts <- function(sig, feature_rows = NULL) {
  count <- function(field) {
    if (!field %in% names(sig) || is.na(sig[[field]][1])) NA_integer_ else as.integer(sig[[field]][1])
  }
  up <- count("num_up_regulated")
  down <- count("num_down_regulated")
  known <- !is.na(up) && !is.na(down)

  total <- if (!is.null(feature_rows)) {
    as.integer(feature_rows)
  } else if (known) {
    up + down
  } else {
    NA_integer_
  }

  split <- known && (up + down) > 0L && identical(trimws(as.character(sig$type[1])), "bi-directional")
  counts <- list(total = total, up = up, down = down, split = split)
  if (split) {
    counts$up_pct <- 100 * up / (up + down)
    counts$down_pct <- 100 * down / (up + down)
  }
  counts
}

#' The feature table of the signature page: strongest scores first.
#'
#' probe_id is an opaque key, so it is shown as itself and never in a symbol's
#' place; the symbol column appears only when symbols could be resolved.
#'
#' @param features A data.frame from SigRepo::getSignatureFeatureSet().
#' @param symbols A character vector of gene symbols named by feature_id, as
#'   lookup_gene_symbols() returns, or NULL.
#'
#' @return A data.frame of symbol (when resolved), probe_id, score, direction
#'   and group_label, for the columns `features` has.
#' @export
signature_feature_frame <- function(features, symbols = NULL) {
  shown <- features

  if ("score" %in% names(shown)) {
    shown <- shown[order(-abs(shown$score), na.last = TRUE), , drop = FALSE]
    shown$direction <- factor(
      ifelse(is.na(shown$score), NA, ifelse(shown$score >= 0, "Up", "Down")),
      levels = c("Up", "Down")
    )
  }

  if (length(symbols) > 0 && "feature_id" %in% names(shown)) {
    symbol <- unname(symbols[as.character(shown$feature_id)])
    symbol[!is.na(symbol) & !nzchar(trimws(symbol))] <- NA
    if (any(!is.na(symbol))) {
      shown$symbol <- symbol
    }
  }

  shown <- shown[, intersect(c("symbol", "probe_id", "score", "direction", "group_label"), names(shown)), drop = FALSE]
  rownames(shown) <- NULL
  shown
}

#' Gene symbols for a signature's features, by feature_id.
#'
#' Reads the assay's reference table through the user's own connection
#' (api/lib/symbols.R). An assay with no symbol table, or a lookup that
#' fails, gives no symbols; the feature table then goes without the column.
#'
#' @param conn_handler The signed-in user's connection handler.
#' @param assay_type The signature's assay type.
#' @param feature_ids The feature ids to resolve.
#'
#' @return A character vector named by feature_id, possibly empty.
#' @export
fetch_feature_symbols <- function(conn_handler, assay_type, feature_ids) {
  ref_table <- if (has_display_value(assay_type)) enrichment_reference_table(as.character(assay_type)[1]) else NULL
  feature_ids <- suppressWarnings(as.numeric(feature_ids))
  feature_ids <- feature_ids[!is.na(feature_ids)]
  if (is.null(ref_table) || length(feature_ids) == 0) {
    return(character(0))
  }

  tryCatch({
    conn <- SigRepo::conn_init(conn_handler = conn_handler)
    on.exit(suppressWarnings(DBI::dbDisconnect(conn)), add = TRUE)
    lookup_gene_symbols(conn, ref_table, format(feature_ids, scientific = FALSE, trim = TRUE))
  }, error = function(e) {
    message("Signature page: gene symbols could not be read: ", conditionMessage(e))
    character(0)
  })
}
