# Run with tempest::tempest_app(demo = TRUE).
library(shiny)
library(bslib)

ui <- page_sidebar(
  title = tempest:::tempest_page_sidebar_title("Research that remembers"),
  window_title = "Tempest · Research that remembers",
  class = "bslib-page-dashboard",
  theme = tempest:::tempest_bs_theme(paste(
    c(
      ".demo-sidebar-step { padding-top: 0.75rem; border-top: 1px solid var(--bs-border-color-translucent); }",
      ".demo-sidebar-step h4 { font-size: 0.95rem; font-weight: 650; margin: 0 0 0.45rem; }",
      ".demo-sidebar .btn { width: 100%; text-align: left; white-space: normal; }",
      ".demo-status { border-left: 4px solid var(--bs-primary); padding: 0.85rem 1.1rem; background: var(--bs-body-bg); border-top: 1px solid var(--bs-border-color-translucent); border-right: 1px solid var(--bs-border-color-translucent); border-bottom: 1px solid var(--bs-border-color-translucent); border-radius: var(--bs-border-radius); }",
      ".demo-status pre { white-space: pre-wrap; margin: 0; }",
      ".demo-code-block pre { background: var(--bs-tertiary-bg); border: 1px solid var(--bs-border-color); border-radius: var(--bs-border-radius); padding: 0.85rem 1rem; white-space: pre-wrap; margin-bottom: 0; }"
    ),
    collapse = "\n"
  )),
  fillable = FALSE,
  sidebar = sidebar(
    width = 340,
    div(
      class = "demo-sidebar d-grid gap-3",
      div(
        span(
          class = "badge rounded-pill bg-primary-subtle text-primary-emphasis border border-primary-subtle",
          icon("flask", class = "me-1"),
          "Offline demo · no API keys"
        ),
        p(
          class = "small text-body-secondary mt-2 mb-0",
          "Synthetic evidence and scripted responses exercising real Tempest, Deputy, dsprrr, shinymcp, and Graft execution."
        )
      ),
      div(
        class = "demo-sidebar-step d-grid gap-2",
        h4("1. Research"),
        p(
          class = "small text-body-secondary mb-1",
          "The first pilot note reports 82% recovery. A corrected note reports 74%."
        ),
        actionButton(
          "correction",
          "Research the corrected note",
          icon = icon("magnifying-glass"),
          class = "btn-outline-primary btn-sm"
        )
      ),
      div(
        class = "demo-sidebar-step d-grid gap-2",
        h4("2. Review and retain"),
        p(
          class = "small text-body-secondary mb-1",
          "Read the claim and its exact source quote in the research card."
        ),
        input_switch(
          "reviewed",
          "I reviewed this candidate and its evidence",
          value = FALSE
        ),
        textAreaInput(
          "reason",
          "Review reason",
          "Reviewed the synthetic pilot source and its exact evidence quote.",
          rows = 3,
          width = "100%"
        ),
        actionButton(
          "accept",
          "Accept reviewed research",
          icon = icon("check"),
          class = "btn-primary btn-sm"
        )
      ),
      div(
        class = "demo-sidebar-step d-grid gap-2",
        h4("3. Reuse"),
        actionButton(
          "reopen",
          "Reopen in a fresh R process",
          icon = icon("rotate"),
          class = "btn-outline-primary btn-sm"
        ),
        actionButton(
          "withdraw",
          "Withdraw retained research",
          icon = icon("ban"),
          class = "btn-outline-secondary btn-sm"
        ),
        actionButton(
          "refresh",
          "Refresh review basis",
          icon = icon("arrows-rotate"),
          class = "btn-link btn-sm px-0"
        ),
        tags$small(
          class = "text-body-secondary",
          "Acceptance is a host action. Models can inspect the card; they cannot accept or withdraw research."
        )
      )
    )
  ),
  tags$head(
    tempest:::tempest_favicon_head(),
    tags$script(HTML(
      "$(function() { Shiny.addCustomMessageHandler('tempest-demo-busy', function(busy) {
        ['correction', 'reviewed', 'accept', 'reopen', 'withdraw', 'refresh'].forEach(function(id) {
          var el = document.getElementById(id);
          if (el) el.disabled = busy;
        });
      }); });"
    ))
  ),
  div(
    class = "demo-status mb-3",
    role = "status",
    `aria-live` = "polite",
    textOutput("status")
  ),
  navset_card_underline(
    full_screen = TRUE,
    nav_panel(
      "Research card",
      icon = icon("file-circle-check"),
      uiOutput("research_card")
    ),
    nav_panel(
      "Retained evidence",
      icon = icon("book-bookmark"),
      div(
        class = "d-grid gap-3",
        div(
          h4(
            class = "h6 text-body-secondary text-uppercase mb-1",
            "Current decision"
          ),
          p(class = "fw-medium mb-0", textOutput("decision"))
        ),
        div(
          class = "demo-code-block",
          h4(
            class = "h6 text-body-secondary text-uppercase mb-2",
            "Latest reviewed report (historical after withdrawal)"
          ),
          verbatimTextOutput("retained_report")
        ),
        div(
          h4(
            class = "h6 text-body-secondary text-uppercase mb-2",
            "Decision history"
          ),
          div(class = "table-responsive", tableOutput("history"))
        ),
        div(
          class = "demo-code-block",
          h4(
            class = "h6 text-body-secondary text-uppercase mb-2",
            "Fresh-process proof"
          ),
          verbatimTextOutput("restart")
        )
      )
    ),
    nav_panel(
      "How the packages work together",
      icon = icon("cubes"),
      div(
        class = "d-grid gap-3",
        div(
          class = "table-responsive",
          tags$table(
            class = "table table-hover align-middle mb-0",
            tags$thead(tags$tr(
              tags$th("Package"),
              tags$th("Role in this demonstration")
            )),
            tags$tbody(
              tags$tr(
                tags$td(tags$code("deputy")),
                tags$td(
                  "Runs the expert with bounded tools and records its execution identity."
                )
              ),
              tags$tr(
                tags$td(tags$code("dsprrr")),
                tags$td(
                  "Executes typed extraction, verification, outline, and writing programs."
                )
              ),
              tags$tr(
                tags$td(tags$code("shinymcp")),
                tags$td(
                  "Shows one exact research result as an interactive card and read-only tools."
                )
              ),
              tags$tr(
                tags$td(tags$code("graft")),
                tags$td(
                  "Retains exact report and evidence bytes, acceptance decisions, withdrawals, and bounded read-only recall tools (graft_tools() with @extra$graft provenance)."
                )
              ),
              tags$tr(
                tags$td(tags$code("mcptools & scans")),
                tags$td(
                  "Serve graft_tools() to external MCP clients (Claude Code, Positron, Posit Assistant) and inspect completed trajectories and memory consultations."
                )
              ),
              tags$tr(
                tags$td(tags$code("tempest")),
                tags$td(
                  "Owns the research workflow and validates evidence before publication and reuse."
                )
              )
            )
          )
        ),
        p(
          class = "small text-body-secondary mb-0",
          "The replay exercises the actual package code. Its scores and responses are scripted, so it demonstrates composition and evidence integrity, not model quality."
        ),
        accordion(
          open = FALSE,
          accordion_panel(
            "Demo files and verified package versions",
            icon = icon("circle-info"),
            div(class = "demo-code-block", verbatimTextOutput("versions"))
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  directory <- getOption(
    "tempest.demo_dir",
    file.path(tempdir(), "tempest-ecosystem-demo")
  )
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  directory <- normalizePath(directory, mustWork = TRUE)
  evidence_path <- file.path(directory, "evidence")
  store <- graft::graft_store(
    evidence_path,
    create = !dir.exists(evidence_path)
  )
  latest <- function() {
    events <- graft::graft_history(store, "synthetic-pilot")
    if (length(events)) tail(events, 1L)[[1L]] else NULL
  }
  worker <- new.env(parent = globalenv())
  sys.source(
    system.file("examples", "ellmerverse", "worker.R", package = "tempest"),
    worker
  )
  package_path <- if (
    requireNamespace("pkgload", quietly = TRUE) &&
      pkgload::is_dev_package("tempest")
  ) {
    pkgload::pkg_path()
  } else {
    NULL
  }
  process <- NULL
  task <- ExtendedTask$new(function(operation, ...) {
    process <<- callr::r_bg(
      worker$tempest_demo_worker,
      args = c(
        list(
          operation = operation,
          directory = directory,
          package_path = package_path
        ),
        list(...)
      ),
      libpath = .libPaths(),
      wd = directory
    )
    worker$tempest_demo_process_promise(process)
  })
  session$onSessionEnded(function() {
    if (!is.null(process) && process$is_alive()) process$kill()
  })
  candidate <- reactiveVal(NULL)
  card <- reactiveVal(NULL)
  review_id <- reactiveVal(NULL)
  basis <- reactiveVal(latest())
  status <- reactiveVal(
    "Preparing the initial research in a background process. The screen remains interactive."
  )
  restart <- reactiveVal("No fresh-process reuse attempted yet.")
  retained_report <- reactiveVal(
    "No report has been reviewed and accepted yet."
  )
  history <- reactiveVal(data.frame())
  reviewed_id <- reactiveVal(NULL)
  observeEvent(input$reviewed, {
    reviewed_id(if (isTRUE(input$reviewed)) review_id() else NULL)
  })
  attempt <- function(operation) {
    tryCatch(operation(), error = function(error) {
      while (inherits(error$parent, "condition")) {
        error <- error$parent
      }
      status(paste("Action refused:", conditionMessage(error)))
    })
  }
  reset_review <- function() {
    reviewed_id(NULL)
    update_switch("reviewed", value = FALSE, session = session)
  }
  begin <- function(operation, message, ...) {
    if (identical(task$status(), "running")) {
      stop("Wait for the current background task to finish.")
    }
    status(message)
    task$invoke(operation, ...)
  }
  observeEvent(task$status(), {
    session$sendCustomMessage(
      "tempest-demo-busy",
      identical(task$status(), "running")
    )
    if (identical(task$status(), "success")) {
      result <- task$result()
      retained_report(result$state$retained_report)
      history(result$state$history)
      if (result$operation %in% c("initial", "correction")) {
        candidate(result$candidate)
        card(result$card)
        review_id(result$review_id)
        basis(result$head)
        reset_review()
        status(
          if (identical(result$operation, "initial")) {
            "The initial 82% research is ready. Inspect its evidence, then record an explicit review."
          } else {
            "The corrected note reports 74%. It is a new candidate; accepted research has not changed."
          }
        )
      } else if (result$operation %in% c("accept", "withdraw")) {
        basis(result$value)
        reset_review()
        if (identical(result$operation, "withdraw")) {
          restart(
            "Acceptance withdrawn. Reopen again to verify that fresh reuse is refused."
          )
        }
        status(
          if (identical(result$operation, "accept")) {
            "Reviewed research accepted. The exact report and evidence are retained for a new session."
          } else {
            "Acceptance withdrawn. Historical reports remain readable; fresh reuse is now refused."
          }
        )
      } else if (result$operation %in% c("refresh")) {
        basis(result$state$head)
        reset_review()
        status(
          "Review basis refreshed. Review the candidate again before accepting."
        )
      } else {
        proof <- result$value
        restart(paste(
          "A fresh R process rechecked current acceptance and eligibility, admitted exact evidence",
          "into a new Co-STORM session, and verified unchanged sources after save/resume.",
          paste("Evidence records:", proof$records),
          paste("Selection:", proof$selection_id),
          sep = "\n"
        ))
        status(
          "Fresh-process reuse succeeded with the exact accepted evidence."
        )
      }
    } else if (identical(task$status(), "error")) {
      attempt(function() task$result())
    }
  })
  session$onFlushed(function() task$invoke("initial"), once = TRUE)
  observeEvent(
    input$correction,
    attempt(function() {
      begin(
        "correction",
        "Researching the corrected note in a background process."
      )
    })
  )
  observeEvent(input$refresh, {
    attempt(function() begin("refresh", "Refreshing the review basis."))
  })
  observeEvent(
    input$accept,
    attempt(function() {
      if (
        is.null(candidate()) ||
          !isTRUE(input$reviewed) ||
          !identical(reviewed_id(), review_id())
      ) {
        stop(
          "Review the exact current candidate and its source evidence first."
        )
      }
      reason <- trimws(input$reason)
      if (!nzchar(reason)) {
        stop("Supply a review reason.")
      }
      previous <- basis()
      begin(
        "accept",
        "Retaining reviewed research in a background process.",
        candidate = candidate(),
        review_id = review_id(),
        reason = reason,
        expected = if (is.null(previous)) NULL else previous@id
      )
    })
  )
  observeEvent(
    input$withdraw,
    attempt(function() {
      previous <- basis()
      if (is.null(previous) || !identical(previous@action, "accept")) {
        stop("There is no accepted research in this review basis to withdraw.")
      }
      begin("withdraw", "Withdrawing acceptance.", expected = previous@id)
    })
  )
  observeEvent(
    input$reopen,
    attempt(function() {
      events <- graft::graft_history(store, "synthetic-pilot")
      accepted <- Filter(
        function(event) identical(event@action, "accept"),
        events
      )
      if (!length(accepted)) {
        stop("Accept reviewed research before attempting reuse.")
      }
      begin(
        "reopen",
        "Rechecking acceptance and reopening exact evidence in a fresh R process.",
        decision_id = tail(accepted, 1L)[[1L]]@id
      )
    })
  )
  output$research_card <- renderUI({
    req(card())
    shinymcp::mcp_embed(card(), tool = "review_tempest_research")
  })
  output$status <- renderText(status())
  output$restart <- renderText(restart())
  output$decision <- renderText({
    event <- basis()
    if (is.null(event)) {
      "No accepted research."
    } else {
      paste(event@action, "·", event@reason)
    }
  })
  output$retained_report <- renderText({
    gsub("<!-- tempest-briefing-item:[[:xdigit:]]+ -->", "", retained_report())
  })
  output$history <- renderTable(history())
  output$versions <- renderText({
    packages <- c("tempest", "ellmer", "deputy", "dsprrr", "graft", "shinymcp")
    paste(
      c(
        paste(
          packages,
          vapply(
            packages,
            function(package) as.character(packageVersion(package)),
            character(1)
          )
        ),
        paste("Demo directory:", directory)
      ),
      collapse = "\n"
    )
  })
}

shinyApp(ui, server)
