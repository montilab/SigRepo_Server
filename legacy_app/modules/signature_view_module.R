# The signature page: one signature on a page of its own.
#
# The Signatures tab's View link opens ?signature=<id> in a new browser tab
# (issue #169). That tab is a new Shiny session, signed in by the token the
# browser kept (modules/auth_module.R), and the stylesheet shows this page in
# place of the tabs. Because every open signature is a whole session, the page
# fetches that signature's row and feature set and nothing else, and its
# differential expression only when asked.
#
# The layout follows the retired React app's signature page: the description,
# chips and the feature count with its up and down split lead; the metadata
# sits under headings beside the features; differential expression is the
# page's second view. The pieces are computed in utils/signature_utils.R.

signature_view_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "sr-page sr-page-standalone",
    div(
      class = "sr-page-inner",

      tags$header(
        class = "page-titlebar",
        div(
          class = "page-titlebar-text",
          tags$h1(uiOutput(ns("title"), inline = TRUE)),
          uiOutput(ns("subtitle"), inline = TRUE, class = "page-titlebar-sub")
        ),
        div(
          class = "page-titlebar-actions",
          downloadButton(ns("download_btn"), "Download")
        )
      ),

      uiOutput(ns("detail"))
    )
  )
}

# The hashkey as a pill that copies itself when clicked (copy_hashkey() in
# www/assets/js/app.js).
signature_hashline_ui <- function(hashkey) {
  tags$button(
    type = "button",
    class = "sig-hashline",
    title = "Copy hashkey",
    `data-hashkey` = hashkey,
    onclick = "copy_hashkey(this)",
    icon("copy"),
    tags$span(hashkey)
  )
}

signature_chips_ui <- function(chips) {
  div(
    class = "sig-chips",
    lapply(names(chips), function(label) {
      tags$span(
        class = "sig-chip",
        tags$span(class = "sig-chip-label", label),
        tags$span(class = "sig-chip-value", chips[[label]])
      )
    })
  )
}

# The feature count, and beside it the up and down split when there is one.
signature_split_ui <- function(counts) {
  if (is.na(counts$total)) {
    return(NULL)
  }

  div(
    class = if (counts$split) "sig-splitcard" else "sig-splitcard sig-splitcard-plain",
    div(
      class = "sig-stat-big",
      tags$span(class = "sig-stat-value", format_display_number(counts$total)),
      tags$span(class = "sig-stat-label", "Features")
    ),
    if (counts$split) {
      div(
        class = "sig-split",
        div(
          class = "sig-split-legend",
          tags$span(class = "sig-split-up", paste("▲", format_display_number(counts$up), "up")),
          tags$span(class = "sig-split-down", paste(format_display_number(counts$down), "down", "▼"))
        ),
        div(
          class = "sig-split-bar",
          tags$span(class = "sig-split-bar-up", style = sprintf("width:%.1f%%;", counts$up_pct)),
          tags$span(class = "sig-split-bar-down", style = sprintf("width:%.1f%%;", counts$down_pct))
        )
      )
    }
  )
}

signature_metadata_ui <- function(sections) {
  field_value_ui <- function(field) {
    switch(field$kind,
      badge = tags$span(class = paste0("sr-badge sr-badge-", field$tone), field$value),
      pills = div(class = "sr-pills", lapply(field$value, function(item) tags$span(class = "sr-pill", item))),
      field$value
    )
  }

  lapply(sections, function(section) {
    div(
      class = "sig-section",
      tags$h4(class = "sig-section-title", section$title),
      tags$dl(
        class = "sig-list",
        lapply(section$fields, function(field) {
          div(tags$dt(field$label), tags$dd(field_value_ui(field)))
        })
      )
    )
  })
}

# `signature_id` is the id from the page's address (signature_id_from_query()),
# a plain value fixed for the session: NULL on the ordinary app page, where
# this module stays idle, and NA for an address that names no usable id.
# The fetchers are injected so the page can be tested without a database
# (tests/testthat/test-shiny-signature-view.R).
signature_view_server <- function(id,
                                  signature_id,
                                  user_conn_handler,
                                  search_fn = SigRepo::searchSignature,
                                  feature_set_fn = SigRepo::getSignatureFeatureSet,
                                  signature_fn = SigRepo::getSignature,
                                  symbol_fn = fetch_feature_symbols) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    requested <- !is.null(signature_id)
    usable <- requested && !is.na(signature_id)

    # NULL until asked for; FALSE when the signature turned out to have none.
    difexp <- reactiveVal(NULL)

    # The signature's searchSignature() row, or NULL when there is no such
    # signature for this user. A missing signature and one the user may not
    # read look the same, on purpose.
    sig_row <- reactive({
      req(usable, user_conn_handler())

      row <- tryCatch(
        search_fn(conn_handler = user_conn_handler(), signature_id = signature_id, verbose = FALSE),
        error = function(e) {
          message("Signature page: looking up signature ", signature_id, " failed: ", conditionMessage(e))
          NULL
        }
      )
      if (!is.data.frame(row) || nrow(row) == 0) {
        return(NULL)
      }
      row[1, , drop = FALSE]
    })

    feature_set <- reactive({
      req(sig_row())

      features <- feature_set_fn(conn_handler = user_conn_handler(), signature_id = signature_id, verbose = FALSE)
      if (is.list(features) && !is.data.frame(features) && length(features) == 1 && is.data.frame(features[[1]])) {
        return(features[[1]])
      }
      features
    })

    # What the features table shows: strongest first, with gene symbols where
    # the assay has them. Symbols are a courtesy; the table does without them
    # when they cannot be read.
    feature_frame <- reactive({
      features <- feature_set()
      req(is.data.frame(features))

      symbols <- tryCatch(
        symbol_fn(
          conn_handler = user_conn_handler(),
          assay_type = sig_row()$assay_type[1],
          feature_ids = features$feature_id
        ),
        error = function(e) {
          message("Signature page: gene symbols could not be read: ", conditionMessage(e))
          NULL
        }
      )
      signature_feature_frame(features, symbols)
    })

    # getSignature() returns a list of signature objects named by signature.
    fetch_signature_object <- function() {
      fetched <- signature_fn(conn_handler = user_conn_handler(), signature_id = signature_id, verbose = FALSE)
      if (is.list(fetched) && length(fetched) >= 1 && is.null(fetched$difexp) && !is.data.frame(fetched[[1]])) {
        return(fetched[[1]])
      }
      fetched
    }

    output$title <- renderUI({
      req(requested, user_conn_handler())
      name <- if (!usable || is.null(sig_row())) "Signature not found" else field_value(sig_row(), "signature_name")
      session$sendCustomMessage("sigrepo-title", paste(name, "- SigRepo"))
      name
    })

    output$subtitle <- renderUI({
      req(usable, sig_row())
      facts <- Filter(has_display_value, list(sig_row()$organism, sig_row()$assay_type))
      paste(vapply(facts, function(fact) as.character(fact[1]), character(1)), collapse = " · ")
    })

    output$detail <- renderUI({
      req(requested, user_conn_handler())

      if (!usable) {
        return(div(class = "card", div(class = "sr-empty", "This address does not name a signature.")))
      }

      sig <- sig_row()

      if (is.null(sig)) {
        return(div(class = "card", div(
          class = "sr-empty",
          sprintf("Signature %s was not found, or your account cannot read it.", signature_id)
        )))
      }

      # The row usually records the counts; the feature set is only waited on
      # for a signature whose row does not.
      counts <- signature_feature_counts(sig)
      if (is.na(counts$total)) {
        counts <- signature_feature_counts(sig, feature_rows = NROW(feature_set()))
      }
      has_difexp <- !identical(as.integer(sig$has_difexp[1]), 0L)

      div(
        class = "sr-segmented",
        tabsetPanel(
          id = ns("view"),
          type = "pills",

          tabPanel(
            "Signature",
            div(
              class = "card sig-overview",
              if (has_display_value(sig$signature_hashkey)) signature_hashline_ui(as.character(sig$signature_hashkey[1])),
              if (has_display_value(sig$description)) tags$p(class = "sig-lead", as.character(sig$description[1])),
              signature_chips_ui(signature_chips(sig)),
              signature_split_ui(counts)
            ),
            div(
              class = "sig-grid",
              div(class = "sig-grid-side", signature_metadata_ui(signature_metadata_sections(sig))),
              div(
                class = "sig-section sig-section-table",
                tags$h4(class = "sig-section-title", "Features"),
                DT::DTOutput(ns("signature_table"))
              )
            )
          ),

          tabPanel(
            "Differential expression",
            div(
              class = "card",
              if (has_difexp) {
                tagList(
                  div(
                    class = "sr-helper",
                    "Differential expression is loaded separately to keep the signature page responsive."
                  ),
                  div(class = "sr-actions", actionButton(ns("load_difexp_btn"), "Load differential expression")),
                  uiOutput(ns("difexp_panel"))
                )
              } else {
                div(class = "sr-empty", "No differential expression table is stored for this signature.")
              }
            )
          )
        )
      )
    })

    output$signature_table <- DT::renderDataTable({
      shown <- feature_frame()

      widget <- DatatableFX(
        shown,
        hidden_columns = integer(0),
        column_labels = prettify_colnames(names(shown)),
        vocabulary_filters = vocabulary_filter_spec(shown),
        row_selection = "none",
        scrollY = "520px"
      )
      if (nrow(shown) > 0 && "score" %in% names(shown)) {
        widget <- DT::formatSignif(widget, "score", digits = 3)
      }
      widget
    }, server = TRUE)

    observeEvent(input$load_difexp_btn, {
      req(sig_row())

      tryCatch({
        table <- fetch_signature_object()$difexp
        difexp(if (is.data.frame(table) && nrow(table) > 0) table else FALSE)
      }, error = function(e) {
        showNotification(
          paste("Failed to load differential expression:", conditionMessage(e)),
          type = "error",
          duration = 8
        )
      })
    })

    output$difexp_panel <- renderUI({
      if (is.null(difexp())) {
        return(div(class = "sr-empty", "Differential expression has not been loaded yet."))
      }
      if (isFALSE(difexp())) {
        return(div(class = "sr-empty", "No differential expression table is stored for this signature."))
      }
      DT::DTOutput(ns("difexp_table"))
    })

    output$difexp_table <- DT::renderDataTable({
      req(is.data.frame(difexp()))
      signature_detail_table_widget(difexp())
    }, server = TRUE)

    output$download_btn <- downloadHandler(
      filename = function() {
        req(sig_row())
        paste0("signature_", sig_row()$signature_name[[1]], ".rds")
      },
      content = function(file) {
        req(sig_row())
        saveRDS(
          signature_fn(conn_handler = user_conn_handler(), signature_id = signature_id, verbose = FALSE),
          file
        )
      }
    )

    list(
      signature = sig_row,
      features = feature_frame,
      difexp = reactive(if (is.data.frame(difexp())) difexp() else NULL)
    )
  })
}
