# Table helpers shared by every tab: the column labeller and DatatableFX().

# Raw database column names shown to users as-is until issue #95. Tables built
# from a fixed query (the signature table) could hard-code their headers, but
# difexp tables carry whatever columns the uploader supplied, so anything
# unmapped falls back to title case rather than showing snake_case.
COLUMN_LABELS <- c(
  signature_id = "Signature ID",
  signature_name = "Signature",
  signature_hashkey = "Hash key",
  collection_id = "Collection ID",
  collection_name = "Collection",
  organism = "Organism",
  type = "Direction",
  assay_type = "Assay",
  phenotype = "Phenotype",
  platform = "Platform",
  sample_type = "Sample type",
  covariates = "Covariates",
  description = "Description",
  keywords = "Keywords",
  others = "Other metadata",
  score_cutoff = "Score cutoff",
  logfc_cutoff = "logFC cutoff",
  p_value_cutoff = "p-value cutoff",
  adj_p_cutoff = "Adj. p cutoff",
  cutoff_description = "Cutoff description",
  PMID = "PMID",
  year = "Year",
  has_difexp = "Has difexp",
  num_of_difexp = "Difexp rows",
  num_up_regulated = "Up",
  num_down_regulated = "Down",
  user_name = "Owner",
  access_type = "Access",
  date_created = "Created",
  visibility = "Visibility",
  # Signature feature set and difexp columns.
  feature_name = "Feature",
  probe_id = "Probe ID",
  symbol = "Symbol",
  score = "Score",
  direction = "Direction",
  group_label = "Group",
  logfc = "logFC",
  p_value = "p-value",
  adj_p = "Adj. p",
  aveexpr = "Avg. expression",
  feature_id = "Feature ID",
  feature_database = "Feature database",
  nomenclature_type = "Nomenclature",
  match_status = "Match status",
  sig_feature_hashkey = "Feature hash key",
  access_sig_hashkey = "Access hash key"
)

#' Human-readable headers for raw database column names.
#'
#' @param columns Character vector of column names.
#'
#' @return A character vector the same length and order as `columns`.
#' @export
prettify_colnames <- function(columns) {
  if (length(columns) == 0) {
    return(character(0))
  }

  columns <- as.character(columns)
  labels <- unname(COLUMN_LABELS[columns])

  # Anything not in the curated map: split on underscores and title case, so
  # "some_new_column" reads as "Some New Column".
  unmapped <- is.na(labels)
  if (any(unmapped)) {
    labels[unmapped] <- vapply(columns[unmapped], function(column) {
      # A single camelCase word is already a name people know -- lfcSE and
      # baseMean come straight from DESeq2 -- so leave it be rather than
      # rewriting it as "LfcSE".
      if (!grepl("[_.]", column) && grepl("[a-z][A-Z]", column)) {
        return(column)
      }

      words <- strsplit(column, "[_.]+")[[1]]
      words <- words[nzchar(words)]
      if (length(words) == 0) {
        return(column)
      }

      words <- paste0(toupper(substring(words, 1, 1)), substring(words, 2))
      # "feature_id" reads as an identifier, not as the word "Id".
      words[tolower(words) == "id"] <- "ID"
      paste(words, collapse = " ")
    }, character(1), USE.NAMES = FALSE)
  }

  labels
}

#' One display value from a one-row frame, with a default for anything missing.
#'
#' The Signature, Collection and Browsing tabs show the selected row's fields
#' in summary tiles; a NULL frame, a missing column, NA or "" all read as the
#' default rather than as an empty tile.
#'
#' @param df A one-row data.frame, or NULL.
#' @param field The column to read.
#' @param default What to show when there is nothing to show.
#'
#' @return A string.
field_value <- function(df, field, default = "Not available") {
  if (is.null(df) || !field %in% names(df)) {
    return(default)
  }

  value <- df[[field]][1]
  if (is.null(value) || is.na(value) || identical(as.character(value), "")) {
    return(default)
  }

  as.character(value)
}

#' DatatableFX: A Customizable DT Wrapper
#'
#' @param df A data frame to render in a DataTable.
#' @param hidden_columns Integer vector of 0-based column indices to hide.
#' @param scrollY Vertical scroll height (default: "500px").
#' @param paging Logical, whether to enable pagination (default: FALSE).
#' @param row_selection Selection mode: "none", "single", or "multiple".
#' @param column_labels Character vector of display headers, one per column of
#'   `df`. NULL keeps the raw database column names.
#' @param numeric_sort_columns Integer vector of 0-based indices of columns that
#'   are rendered as text -- so DT filters them with a search box rather than a
#'   range slider -- but should still sort numerically.
#'
#' @return A DT::datatable object.
#' @export
#' The script that turns a column's filter into a plain dropdown.
#'
#' DT builds every filter cell the same way: a visible `<input type="search">`
#' over a hidden `<select>` that selectize takes over when clicked. Even for a
#' factor that leaves a box you type into, so the dropdown has to replace the
#' input rather than be asked for. The options come from
#' `options$vocabularyFilters` rather than off the page because these tables
#' render server side, where the browser holds one page of rows at a time.
#'
#' Selecting writes DT's own factor search value -- a JSON array of the chosen
#' values, read identically by its client-side filter and its server-side
#' doColumnSearch() -- into DT's input and fires the event DT already listens
#' for. Nothing here filters anything; DT still does that.
#'
#' @return A DT::JS callback.
vocabulary_filter_js <- function() {
  # DT wraps this in function(table) { ... }, so it is a body, not a function.
  DT::JS(
    "  var spec = table.settings()[0].oInit.vocabularyFilters;",
    "  if (!spec) return table;",
    "  var cells = $(table.table().header()).find('tr:last td');",
    "  [].concat(spec).forEach(function(entry) {",
    # DataTables drops a hidden column from the DOM, so the filter row holds a
    # cell per VISIBLE column while the spec counts them all. Asking for the
    # visible position keeps each dropdown on its own column; without it every
    # column after a hidden one gets the previous column's options, silently.
    # The cell is then held as an element, so a later colvis toggle moves it
    # along with its column. A column hidden at render has no cell, and is
    # skipped rather than landing on its neighbour.
    "    var visible = table.column(entry.column).index('visible');",
    "    if (visible === null || visible === undefined) return;",
    "    var $td = $(cells[visible]);",
    "    if ($td.length === 0) return;",
    "    var $input = $td.children('div').first().children('input');",
    "    $input.parent().hide();",
    "    var $select = $('<select/>', {",
    "      'class': 'form-control input-sm',",
    "      css: {width: '100%'}",
    "    });",
    "    $select.append($('<option/>', {value: '', text: 'All'}));",
    "    [].concat(entry.options || []).forEach(function(option) {",
    "      $select.append($('<option/>', {value: option, text: option}));",
    "    });",
    "    $select.on('change', function() {",
    "      var value = $select.val();",
    "      $input.val(value === '' ? '' : JSON.stringify([value])).trigger('input');",
    "    });",
    "    $td.prepend($select);",
    "  });",
    "  return table;"
  )
}

DatatableFX <- function(df,
                        hidden_columns = c(0, 6, 7, 8, 11, 14, 15, 16, 19, 24, 25, 26),
                        scrollY = "500px",
                        row_selection = "single",
                        rownames = FALSE,
                        escape = TRUE,
                        column_labels = NULL,
                        numeric_sort_columns = integer(0),
                        vocabulary_filters = NULL,
                        picker = FALSE) {

  # Check if df is valid
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(DT::datatable(
      data.frame(Message = "No data available."),
      class = "compact stripe hover nowrap",
      options = list(dom = 't'),  # minimal table
      rownames = FALSE
    ))
  }
  
  # Ensure hidden columns are within bounds
  max_index <- ncol(df) - 1  # 0-based indexing
  valid_hidden_columns <- hidden_columns[hidden_columns >= 0 & hidden_columns <= max_index]
  valid_numeric_sort <- numeric_sort_columns[
    numeric_sort_columns >= 0 & numeric_sort_columns <= max_index
  ]

  column_defs <- list(list(targets = valid_hidden_columns, visible = FALSE))

  # Identifier columns are handed to DT as text so its filter row offers a
  # search box instead of a range slider; telling DataTables to treat them as
  # numbers keeps "9" sorting before "275" (issue #95).
  if (length(valid_numeric_sort) > 0) {
    column_defs <- c(
      column_defs,
      list(list(targets = valid_numeric_sort, type = "num"))
    )
  }

  if (is.null(column_labels)) {
    column_labels <- base::colnames(df)
  }

  # A controlled vocabulary reads better as a dropdown than as a box you type
  # into. Only the tables that ask for it are affected: with no spec there is
  # no callback and no extra option, so every other table renders as before.
  # DT tests callback with missing(), so it has to be left out, not set to NULL.
  dropdown_options <- list()
  dropdown_callback <- list()
  if (length(vocabulary_filters) > 0) {
    dropdown_options <- list(vocabularyFilters = vocabulary_filters)
    dropdown_callback <- list(callback = vocabulary_filter_js())
  }

  # A picker is a table rows are chosen from inside a form (Annotate, Compare):
  # it keeps the search box and paging, and drops the per column filter row and
  # the export and column buttons, which belong to tables that are read.
  if (base::isTRUE(picker)) {
    return(do.call(DT::datatable, c(dropdown_callback, list(
      data = df,
      filter = "none",
      colnames = column_labels,
      options = c(dropdown_options, list(
        pageLength = 50,
        lengthMenu = c(10, 25, 50, 100, 500, -1),
        scrollY = scrollY,
        scrollX = TRUE,
        paging = TRUE,
        ordering = TRUE,
        order = list(),
        dom = "frtip",
        columnDefs = column_defs
      )),
      class = "compact stripe hover nowrap",
      selection = row_selection,
      rownames = rownames,
      escape = escape
    ))))
  }

  # Render the datatable
  do.call(DT::datatable, c(dropdown_callback, list(
    data = df,
    extensions = "Buttons",
    filter = "top",
    colnames = column_labels,
    options = c(dropdown_options, list(
      pageLength = 50,
      lengthMenu = c(10,25, 50, 100, 500, -1),
      scrollY = scrollY,
      scrollX = TRUE,
      paging = TRUE,
      # Sorting was switched off for every table in the app (issue #95). `order`
      # stays empty so rows keep the order the server sent them: row selection
      # indexes the source data frame by position.
      ordering = TRUE,
      order = list(),
      fixedHeader = TRUE,
      dom = 'frtipB',
      # colvis lets users bring back columns hidden by default. It opens as a
      # titled panel laid out in columns rather than a one-column dropdown, so
      # a table with twenty-odd columns can be read at a glance; the
      # stylesheet draws a check mark beside each shown column.
      buttons = list(
        'copy', 'csv', 'excel',
        list(
          extend = 'colvis',
          text = 'Columns',
          popoverTitle = 'Columns to show',
          collectionLayout = 'fixed columns'
        )
      ),
      columnDefs = column_defs
    )),
    class = "compact stripe hover nowrap",
    selection = row_selection,
    rownames = rownames,
    escape = escape
  )))
}


# ---- collapsing step cards (Annotate and Compare) ---------------------------
#
# A page of numbered steps where one step is open at a time. sr_step_card()
# builds a step: a header that is one link (number, title, a live summary line
# and "Edit") and a body that shows only while the card carries `is-open`.
# sr_step_server() owns which step is open. Inputs inside a closed step keep
# their values, so a run never depends on what is on screen.

#' @param ns The module's namespace function.
#' @param n Step number; the card is `ns("step<n>")`.
#' @param title Step title.
#' @param ... The step's main controls.
#' @param more Rarely changed controls, shown behind "More options".
#' @param reset Whether "More options" ends with a "Reset to defaults" link
#'   (`ns("step<n>_reset")`).
#' @param about Help text, shown behind "About this step".
#' @param open Whether the step starts open.
sr_step_card <- function(ns, n, title, ..., more = NULL, reset = FALSE, about = NULL, open = FALSE) {
  step_id <- function(suffix = "") ns(base::paste0("step", n, suffix))
  shiny::div(
    id = step_id(),
    class = base::paste(c("card sr-step-card", if (base::isTRUE(open)) "is-open"), collapse = " "),
    shiny::actionLink(
      step_id("_open"),
      label = shiny::tagList(
        shiny::span(class = "sr-step-num", n),
        shiny::span(class = "sr-step-title", title),
        shiny::uiOutput(step_id("_summary"), inline = TRUE),
        shiny::span(class = "sr-step-edit", "Edit")
      ),
      class = "sr-step-head"
    ),
    shiny::div(
      class = "sr-step-body",
      ...,
      if (!base::is.null(more)) {
        shiny::tags$details(
          class = "sr-more",
          shiny::tags$summary("More options"),
          more,
          if (base::isTRUE(reset)) {
            shiny::div(class = "sr-actions", shiny::actionLink(step_id("_reset"), "Reset to defaults", icon = shiny::icon("rotate-left")))
          }
        )
      },
      if (!base::is.null(about)) {
        shiny::tags$details(class = "sr-about", shiny::tags$summary("About this step"), about)
      },
      shiny::div(class = "sr-actions sr-step-foot", shiny::actionButton(step_id("_continue"), "Continue"))
    )
  )
}

# A step's summary line: list(text, warn). `warn` marks a step that still
# blocks the run or holds an error, so a closed step cannot hide a problem.
sr_step_summary_ui <- function(summary) {
  shiny::span(
    class = base::paste(c("sr-step-summary", if (base::isTRUE(summary$warn)) "is-warn"), collapse = " "),
    summary$text
  )
}

# "a, b, c and 7 more".
sr_name_list <- function(names, max = 3) {
  names <- base::as.character(names)
  if (base::length(names) <= max) return(base::paste(names, collapse = ", "))
  base::sprintf("%s and %d more", base::paste(utils::head(names, max), collapse = ", "), base::length(names) - max)
}

# The script that shows one step and hides the rest. Shiny is told through the
# `shown`/`hidden` events so outputs in the opened step render, and DataTables
# drawn while hidden get their header widths recomputed.
sr_step_js <- function(ids, open) {
  base::sprintf(
    base::paste(
      "(function(ids, open) {",
      "  ids.forEach(function(id, i) {",
      "    var card = document.getElementById(id);",
      "    if (!card) return;",
      "    var isOpen = (i + 1) === open;",
      "    card.classList.toggle('is-open', isOpen);",
      "    $(card).find('.sr-step-body').trigger(isOpen ? 'shown' : 'hidden');",
      "  });",
      "  if (open && $.fn.dataTable) {",
      "    setTimeout(function() { $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust(); }, 0);",
      "  }",
      "})(%s, %s);",
      sep = "\n"
    ),
    jsonlite::toJSON(base::as.character(ids)),
    if (base::is.null(open)) "null" else base::as.integer(open)
  )
}

#' @return list(open = reactiveVal holding the open step or NULL, set = function(n)).
sr_step_server <- function(input, session, n_steps, initial = 1L) {
  open <- shiny::reactiveVal(initial)
  set <- function(n) {
    open(if (base::is.null(n) || base::is.na(n) || n < 1 || n > n_steps) NULL else base::as.integer(n))
  }

  base::lapply(base::seq_len(n_steps), function(k) {
    shiny::observeEvent(input[[base::paste0("step", k, "_open")]], {
      set(if (base::identical(open(), k)) NULL else k)
    })
    shiny::observeEvent(input[[base::paste0("step", k, "_continue")]], {
      set(if (k < n_steps) k + 1L else NULL)
    })
  })

  shiny::observeEvent(open(), {
    shinyjs::runjs(sr_step_js(session$ns(base::paste0("step", base::seq_len(n_steps))), open()))
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  base::list(open = open, set = set)
}
