#' Launch the enriched research application
#'
#' Opens a dedicated Shiny application for research briefs, optional R analyses
#' and illustrations, and portable reports. Each research or MCP discovery job
#' runs in a separate R process. Cancelling a job or closing its browser session
#' stops its process tree. The existing [tempest_app()] remains available for
#' interactive Co-STORM sessions.
#'
#' @param ... Arguments passed to [shiny::runApp()].
#' @param config Research configuration from [tempest_config()]. The model
#'   selected in the app applies to all research roles. Custom chat factories
#'   and other configuration settings are retained.
#' @param tools Named list of trusted, zero-argument R functions. Each selected
#'   function creates a list of ellmer tool definitions inside the research
#'   worker. Factories must work in a fresh R process; use explicit package
#'   namespaces and do not capture open connections. Tools are attached only
#'   to research experts, under Tempest's existing Deputy research permissions.
#' @param mcp_config Optional path to an MCP JSON configuration with a
#'   `mcpServers` object. The app also accepts a session-local JSON upload.
#'   Only explicitly selected servers are contacted during discovery, and only
#'   selected tools are attached during research. MCP transport and
#'   authentication are supplied by Deputy and its supported mcptools versions.
#' @param output_dir Parent directory for newly generated report directories.
#'   Existing reports are never overwritten. The default lasts for the current
#'   R session; choose a persistent directory to retain reports after R exits.
#' @param report_library Enable browsing previously published app reports in
#'   `output_dir`. Defaults to `FALSE`. When enabled, every user of this app
#'   can open and download the reports in that directory. Use a dedicated
#'   directory managed by the host and enable this only for an audience that
#'   can read the entire collection.
#' @param model Initial provider/model selection, editable in the application.
#'   When omitted with a configured Chat object, starts with that Chat's model.
#'   A supplied Chat can change models within its provider; use a custom
#'   `config` chat factory to support switching providers.
#' @param graft_store Optional local directory path, `graft::ArtifactStore`
#'   (including `graft::graft_store()` and `graft::graft_store_postgres()`), or
#'   zero-argument store factory `function()` returning a `graft::ArtifactStore`
#'   for reviewed project memory. Defaults to `NULL` (disabled). When supplied,
#'   completed runs are published as unaccepted candidates that you can review,
#'   accept into a named stream, correct, or withdraw; new runs can consult
#'   accepted streams through read-only `graft::graft_tools()` or pin an
#'   accepted stream as their comparison basis. For PostgreSQL stores, pass a
#'   zero-argument factory function or configure standard `libpq` credentials
#'   (`PGPASSWORD`, `.pgpass`, or `PGSERVICE`) so isolated background workers
#'   can reconnect without serializing credentials to disk.
#' @param memory_purpose Consultation purpose recorded on Graft decisions and
#'   memory recall tools. Defaults to `"research"`.
#' @param memory_actor Default reviewer label shown in the Graft review panel.
#'   Defaults to `"local-reviewer"`.
#' @param memory_eligible Optional one-argument host eligibility function
#'   `function(stream)` returning `TRUE` or `FALSE`. Defaults to allowing all
#'   streams in the local store. Multi-user hosts must supply an authenticated
#'   policy function.
#'
#' @details
#' Run the application for trusted users. MCP configurations can launch local
#' programs, and host-supplied tool factories execute R code. Discovery does
#' not enable tools. Tool selections do not override Deputy's research
#' permissions: tools requiring filesystem writes, shell execution, or other
#' denied effects remain unavailable. External tool output is research context,
#' not automatically a verified source or claim.
#'
#' Generated R analysis and image generation are disabled initially and enabled
#' separately for each run. R execution uses the local account's access; it is
#' not an OS sandbox. Image generation uses [tempest_image_generator()] and
#' reads `OPENAI_API_KEY` in the worker. Credentials and uploaded MCP
#' configuration contents are not copied into report downloads. Host tools
#' remain responsible for the contents of their own returned data.
#'
#' A configured Ragnar store is copied into private staging for each research
#' run and opened inside its worker. Existing corpus contents remain available;
#' newly ingested chunks belong to that run and are not written back to the
#' host store. The temporary copy is removed when the job ends. Embedding
#' functions must work in a fresh R process without captured open connections.
#'
#' A deployment that owns its evidence sources sets the
#' `tempest.shiny.retriever` option described in [tempest_app()]. The app calls
#' it in the Shiny process when a research run starts and hands the retriever
#' to that run's worker, so it must survive serialization to a fresh R process.
#'
#' @return Invisibly, the result of [shiny::runApp()].
#' @examples
#' \dontrun{
#' tempest_researcher_app(
#'   output_dir = "research-reports",
#'   report_library = TRUE,
#'   graft_store = "research-memory"
#' )
#'
#' tempest_researcher_app(
#'   tools = list(plant_data = function() {
#'     list(ellmer::tool(
#'       function() as.data.frame(datasets::CO2),
#'       name = "read_co2_data",
#'       description = "Read the built-in CO2 plant experiment data",
#'       arguments = list(),
#'       annotations = ellmer::tool_annotations(read_only_hint = TRUE)
#'     ))
#'   }),
#'   mcp_config = "mcp.json"
#' )
#' }
#' @export
tempest_researcher_app <- function(
  ...,
  config = tempest_config(),
  tools = list(),
  mcp_config = NULL,
  output_dir = file.path(tempdir(), "tempest-researcher"),
  model = "openai/gpt-6.1-sol",
  report_library = FALSE,
  graft_store = NULL,
  memory_purpose = "research",
  memory_actor = NULL,
  memory_eligible = NULL
) {
  for (package in c("shiny", "bslib", "callr", "zip")) {
    tempest_require(package, "The dedicated researcher application needs it.")
  }
  if (!S7::S7_inherits(config, TempestConfig)) {
    tempest_abort("{.arg config} must be created by {.fn tempest_config}.")
  }
  if (missing(model) && !is.null(config@chat)) {
    model <- config@chat$get_model()
  }
  tempest_enriched_string(output_dir, "output_dir")
  tempest_enriched_string(model, "model")
  rlang::check_bool(report_library)
  memory_purpose <- tempest_graft_memory_check_purpose(memory_purpose)
  memory_actor <- tempest_graft_memory_check_actor(memory_actor)
  memory_eligible_fn <- tempest_graft_memory_eligible(memory_eligible)
  memory_store <- NULL
  memory_handoff <- NULL
  memory_streams <- character()
  if (!is.null(graft_store)) {
    memory_store <- tempest_graft_store_open(graft_store, create = TRUE)
    memory_handoff <- tempest_graft_store_handoff(
      graft_store,
      opened_store = memory_store
    )
    memory_streams <- tempest_graft_memory_accepted_streams(
      memory_store,
      purpose = memory_purpose,
      eligible = memory_eligible_fn
    )$stream
  }
  catalog <- tempest_researcher_tool_catalog(tools)
  servers <- tempest_researcher_mcp_servers(mcp_config)
  runner <- getOption("tempest.app_runner", shiny::runApp)
  if (!is.function(runner)) {
    tempest_abort("The configured Shiny app runner must be a function.")
  }
  owns_factory_connection <- tempest_graft_store_is_factory(graft_store) &&
    tempest_graft_store_is_postgres(memory_store)
  app <- shiny::shinyApp(
    ui = tempest_researcher_ui(
      catalog,
      servers,
      model,
      max_experts = config@max_active_experts,
      library_enabled = report_library,
      memory_enabled = !is.null(memory_store),
      memory_streams = memory_streams
    ),
    server = tempest_researcher_app_server(
      config,
      tools,
      mcp_config,
      output_dir,
      report_library = report_library,
      graft_store = memory_store,
      graft_store_handoff = memory_handoff,
      memory_purpose = memory_purpose,
      memory_actor = memory_actor,
      memory_eligible = memory_eligible_fn
    ),
    onStart = if (owns_factory_connection) {
      function() {
        shiny::onStop(function() tempest_graft_store_close(memory_store))
      }
    } else {
      NULL
    }
  )
  old <- options(ellmer_timeout_s = tempest_shiny_provider_timeout())
  on.exit(options(old), add = TRUE)
  invisible(runner(app, ...))
}

tempest_researcher_app_controller <- function(...) {
  TempestResearcherAppSession$new(...)
}

tempest_researcher_update_task_button <- function(id, state, session) {
  bslib::update_task_button(id, state = state, session = session)
}

tempest_researcher_app_server <- function(
  config,
  tools,
  mcp_config,
  output_dir,
  report_library = FALSE,
  graft_store = NULL,
  graft_store_path = NULL,
  graft_store_handoff = NULL,
  memory_purpose = "research",
  memory_actor = "local-reviewer",
  memory_eligible = NULL
) {
  force(config)
  force(tools)
  force(mcp_config)
  force(output_dir)
  force(report_library)
  force(graft_store)
  force(graft_store_path)
  force(graft_store_handoff)
  force(memory_purpose)
  force(memory_actor)
  force(memory_eligible)
  function(input, output, session) {
    controller_args <- list(
      config = config,
      tools = tools,
      mcp_config = mcp_config,
      output_dir = output_dir
    )
    resolved_handoff <- graft_store_handoff %||%
      if (!is.null(graft_store_path)) {
        list(kind = "local", path = graft_store_path)
      } else {
        NULL
      }
    if (!is.null(resolved_handoff)) {
      controller_args$graft_store_handoff <- resolved_handoff
      controller_args$memory_purpose <- memory_purpose
      controller_args$memory_eligible <- memory_eligible
    }
    controller <- do.call(tempest_researcher_app_controller, controller_args)
    state <- shiny::reactiveVal(controller$snapshot())
    notice <- shiny::reactiveVal(NULL)
    catalog <- shiny::reactiveVal(NULL)
    discovery_servers <- shiny::reactiveVal(character())
    published <- shiny::reactiveVal(NULL)
    resource <- NULL

    library_revision <- shiny::reactiveVal(0L)
    memory_revision <- shiny::reactiveVal(0L)
    open_report <- function(report) {
      evidence <- tempest_researcher_evidence_ui(report)
      next_resource <- paste0("tempest-report-", tempest_uuid("view"))
      shiny::addResourcePath(next_resource, report@path)
      previous_resource <- resource
      resource <<- next_resource
      published(list(
        path = report@path,
        status = report@status,
        evidence = evidence,
        url = paste0(resource, "/index.html")
      ))
      if (!is.null(previous_resource)) {
        try(shiny::removeResourcePath(previous_resource), silent = TRUE)
      }
      notice(NULL)
      invisible(NULL)
    }
    if (report_library) {
      tempest_researcher_library_server(
        "library",
        output_dir,
        open_report,
        library_revision,
        graft_store = graft_store,
        memory_purpose = memory_purpose,
        memory_eligible = memory_eligible,
        memory_revision = memory_revision
      )
    }
    if (!is.null(graft_store)) {
      tempest_researcher_memory_review_server(
        "memory_review",
        store = graft_store,
        output_dir = output_dir,
        current_report = published,
        purpose = memory_purpose,
        default_actor = memory_actor,
        eligible = memory_eligible,
        memory_revision = memory_revision
      )
      shiny::observeEvent(
        memory_revision(),
        {
          accepted <- tempest_graft_memory_accepted_streams(
            graft_store,
            purpose = memory_purpose,
            eligible = memory_eligible
          )$stream
          current_selected <- shiny::isolate(input$memory_basis_stream %||% "")
          if (!current_selected %in% c("", accepted)) {
            current_selected <- ""
          }
          shiny::updateSelectInput(
            session,
            "memory_basis_stream",
            choices = c(
              "None (fresh research)" = "",
              stats::setNames(accepted, accepted)
            ),
            selected = current_selected
          )
        },
        ignoreInit = FALSE
      )
      output$memory_sidebar_status <- shiny::renderUI({
        memory_revision()
        accepted <- tempest_graft_memory_accepted_streams(
          graft_store,
          purpose = memory_purpose,
          eligible = memory_eligible
        )
        n <- nrow(accepted)
        if (n == 0L) {
          "No accepted streams yet. Review and accept a report to build project memory."
        } else {
          sprintf(
            "%d accepted stream%s available for recall.",
            n,
            if (n == 1L) "" else "s"
          )
        }
      })
    }

    refresh <- function() {
      value <- controller$snapshot()
      state(value)
      invisible(value)
    }
    sync_run_button <- function(current) {
      running_research <- identical(current$status, "running") &&
        identical(current$kind, "research")
      tempest_researcher_update_task_button(
        "run",
        state = if (running_research) "busy" else "ready",
        session = session
      )
      invisible(running_research)
    }
    shiny::observe({
      sync_run_button(state())
    })
    attempt <- function(action, message) {
      notice(NULL)
      tryCatch(action(), error = function(error) notice(message))
      refresh()
    }

    shiny::observeEvent(
      input$mcp_file,
      {
        attempt(
          function() {
            servers <- controller$set_mcp_config(input$mcp_file$datapath)
            catalog(NULL)
            shiny::updateSelectizeInput(
              session,
              "mcp_servers",
              choices = servers,
              selected = character()
            )
          },
          "The MCP configuration could not be loaded. Check its JSON format and wait for any active job to finish."
        )
      },
      ignoreNULL = TRUE
    )

    shiny::observeEvent(
      input$mcp_servers,
      {
        catalog(NULL)
      },
      ignoreNULL = FALSE
    )

    shiny::observeEvent(input$discover, {
      attempt(
        function() {
          servers <- input$mcp_servers %||% character()
          controller$discover(servers)
          discovery_servers(servers)
          catalog(NULL)
        },
        "Tool discovery could not start. Select a configured server and check that Deputy's supported mcptools version is installed."
      )
    })

    shiny::observeEvent(input$run, {
      current <- attempt(
        function() {
          available <- catalog()
          selected_mcp <- input$selected_mcp %||% character()
          enabled_ids <- if (is.null(available)) {
            character()
          } else {
            available$id[available$available %||% rep(TRUE, nrow(available))]
          }
          if (!all(selected_mcp %in% enabled_ids)) {
            tempest_abort("Discover and select MCP tools again before running.")
          }
          selected_servers <- if (length(selected_mcp)) {
            unique(available$server[available$id %in% selected_mcp])
          } else {
            character()
          }
          req_payload <- list(
            topic = input$topic,
            model = input$model,
            research_strategy = input$research_strategy %||% "key_questions",
            n_experts = input$n_experts,
            max_rounds = input$max_rounds,
            max_questions = input$max_questions,
            allow_code = isTRUE(input$allow_code),
            allow_images = isTRUE(input$allow_images),
            max_analyses = input$max_analyses,
            max_illustrations = input$max_illustrations,
            selected_tools = input$local_tools %||% character(),
            mcp_servers = selected_servers,
            selected_mcp = selected_mcp
          )
          if (!is.null(graft_store)) {
            basis_stream <- trimws(input$memory_basis_stream %||% "")
            req_payload$use_memory_tools <- isTRUE(input$use_memory_tools)
            req_payload$memory_basis_stream <- if (nzchar(basis_stream)) {
              basis_stream
            } else {
              NULL
            }
          }
          retriever <- tempest_shiny_host_retriever(config, session)
          controller$start(req_payload, retriever = retriever)
        },
        "Research could not start. Check the topic, model, and run limits; rediscover changed MCP tools, and wait for any active job to finish."
      )
      running_research <- identical(current$status, "running") &&
        identical(current$kind, "research")
      if (!running_research) {
        sync_run_button(current)
      }
    })

    shiny::observeEvent(input$cancel, {
      attempt(
        function() controller$cancel(),
        "The job could not be cancelled. Close this app session to stop its worker."
      )
    })

    shiny::observe({
      current <- state()
      if (!identical(current$status, "running")) {
        return(invisible(NULL))
      }
      shiny::invalidateLater(200, session)
      value <- tryCatch(controller$poll(), error = function(error) {
        try(controller$cancel(), silent = TRUE)
        list(
          status = "error",
          kind = current$kind,
          result = NULL,
          error = "The worker could not be read. The job was stopped.",
          progress = current$progress
        )
      })
      if (identical(value$status, "complete")) {
        if (identical(value$kind, "discover")) {
          if (
            identical(discovery_servers(), input$mcp_servers %||% character())
          ) {
            catalog(value$result)
          }
        } else if (identical(value$kind, "research")) {
          tryCatch(
            {
              open_report(tempest_read_enriched_report(value$result$path))
              library_revision(shiny::isolate(library_revision()) + 1L)
              if (!is.null(graft_store)) {
                memory_revision(shiny::isolate(memory_revision()) + 1L)
              }
            },
            error = function(error) {
              value$status <<- "error"
              value$error <<- paste(
                "Research finished, but its report could not be verified or opened.",
                "Previously completed reports are retained."
              )
              value$result <<- NULL
            }
          )
        }
      }
      if (!identical(value, current)) {
        state(value)
      }
    })

    session$onSessionEnded(function() {
      on.exit(try(controller$close(), silent = TRUE), add = TRUE)
      if (!is.null(resource)) {
        shiny::removeResourcePath(resource)
      }
    })

    output$status <- shiny::renderUI({
      current <- state()
      if (!is.null(notice())) {
        return(shiny::div(
          class = "alert alert-danger py-2 px-3 mb-0",
          role = "alert",
          notice()
        ))
      }
      label <- switch(
        current$status,
        idle = if (is.null(published())) {
          "Ready for a research question."
        } else {
          "Saved report open."
        },
        running = if (identical(current$kind, "discover")) {
          "Discovering tools from the selected servers\u2026"
        } else {
          "Research is running. You can keep reading or cancel this run."
        },
        complete = if (identical(current$kind, "discover")) {
          "Tool discovery complete. Select tools to enable them for research."
        } else {
          "Report ready. Review its evidence, methods, and task outcomes below."
        },
        cancelled = "Job cancelled. Previously completed reports are retained.",
        error = current$error %||% "The job did not complete.",
        "Ready."
      )
      if (
        identical(current$status, "running") &&
          identical(current$kind, "research")
      ) {
        return(shiny::div(
          class = "visually-hidden",
          role = "status",
          label
        ))
      }
      alert_class <- switch(
        current$status,
        running = "alert alert-info py-2 px-3 mb-0 d-flex align-items-center gap-2",
        complete = "alert alert-success py-2 px-3 mb-0",
        cancelled = "alert alert-warning py-2 px-3 mb-0",
        error = "alert alert-danger py-2 px-3 mb-0",
        "researcher-status-idle"
      )
      shiny::div(
        class = alert_class,
        role = if (identical(current$status, "error")) "alert" else "status",
        if (identical(current$status, "running")) {
          shiny::span(
            class = "spinner-border spinner-border-sm flex-shrink-0",
            role = "presentation",
            `aria-hidden` = "true"
          )
        },
        shiny::span(label)
      )
    })

    output$progress <- shiny::renderUI({
      tempest_researcher_progress_ui(state())
    })

    output$tools_status <- shiny::renderUI({
      if (is.null(catalog())) {
        return(shiny::p("Select servers and discover their tools to begin."))
      }
      shiny::p(
        nrow(catalog()),
        " tools discovered. Selection applies to the next run."
      )
    })
    output$mcp_tools <- shiny::renderUI({
      value <- catalog()
      if (is.null(value) || !nrow(value)) {
        return(NULL)
      }
      enabled <- value$available %||% rep(TRUE, nrow(value))
      choices <- stats::setNames(
        value$id[enabled],
        paste(value$server[enabled], value$name[enabled], sep = " / ")
      )
      shiny::tagList(
        shiny::checkboxGroupInput("selected_mcp", "Enabled MCP tools", choices),
        shiny::tags$details(
          shiny::tags$summary("Tool descriptions"),
          lapply(seq_len(nrow(value)), function(i) {
            shiny::tags$p(
              shiny::tags$strong(paste(
                value$server[[i]],
                value$name[[i]],
                sep = " / "
              )),
              " \u2014 ",
              value$description[[i]],
              if (!enabled[[i]]) {
                shiny::tags$span(
                  " Unavailable: ",
                  value$reason[[i]] %||% "Not permitted by research policy."
                )
              }
            )
          })
        )
      )
    })

    output$report <- shiny::renderUI({
      report <- published()
      if (is.null(report)) {
        return(tempest_researcher_example_ui())
      }
      shiny::tagList(
        report$evidence,
        if (identical(report$status, "partial")) {
          shiny::p(
            role = "status",
            "Some enrichment tasks failed or were skipped. Their outcomes are included in the report."
          )
        },
        shiny::tags$a(
          href = report$url,
          target = "_blank",
          rel = "noopener",
          "Open report in a new tab"
        ),
        shiny::tags$iframe(
          src = report$url,
          title = "Enriched research report",
          sandbox = "allow-same-origin allow-downloads allow-popups",
          style = "width:100%;height:78vh;min-height:500px;border:0;"
        )
      )
    })

    output$download <- shiny::downloadHandler(
      filename = function() "tempest-research-report.zip",
      content = function(file) {
        report <- shiny::req(published())
        tempest_read_enriched_report(report$path)
        zip::zipr(
          file,
          files = list.files(report$path, all.files = TRUE, no.. = TRUE),
          root = report$path
        )
      },
      contentType = "application/zip"
    )
    output$report_ready <- function(...) !is.null(published())
    shiny::outputOptions(output, "report_ready", suspendWhenHidden = FALSE)
  }
}
