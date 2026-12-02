tempest_researcher_ui <- function(
  tool_catalog = data.frame(id = character(), label = character()),
  mcp_servers = character(),
  model = "openai/gpt-6.1-sol",
  max_experts = 5L,
  library_enabled = FALSE,
  memory_enabled = FALSE,
  memory_streams = character()
) {
  rlang::check_bool(library_enabled)
  rlang::check_bool(memory_enabled)
  max_experts <- min(10L, max_experts)
  if (
    !is.data.frame(tool_catalog) ||
      !all(c("id", "label") %in% names(tool_catalog))
  ) {
    stop("`tool_catalog` must contain `id` and `label` columns.", call. = FALSE)
  }

  tool_choices <- stats::setNames(
    as.character(tool_catalog$id),
    as.character(tool_catalog$label)
  )

  css <- tempest_read_text(tempest_pkg_file("researcher", "researcher.css"))
  theme <- tempest_bs_theme()

  bslib::page_sidebar(
    title = tempest_page_sidebar_title("Researcher"),
    window_title = "Tempest Researcher",
    class = "bslib-page-dashboard",
    theme = theme,
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 390,
      shiny::div(
        class = "researcher-sidebar",
        shiny::div(
          shiny::h2(class = "h5 mb-1", "Research brief"),
          shiny::p(
            class = "researcher-sidebar-intro small text-body-secondary mb-0",
            "Run research with the sources and tools you choose."
          )
        ),
        shiny::textAreaInput(
          "topic",
          "Research question",
          rows = 4,
          placeholder = "What question should this research answer?"
        ),
        tempest_researcher_briefs_ui("briefs", topic_id = "topic"),
        shiny::textInput(
          "model",
          "Model",
          value = model
        ),
        bslib::accordion(
          id = "researcher_options",
          multiple = TRUE,
          open = FALSE,
          class = "researcher-accordion",
          bslib::accordion_panel(
            "Research limits",
            value = "limits",
            icon = shiny::icon("sliders"),
            shiny::selectInput(
              "research_strategy",
              "Research approach",
              choices = c(
                "Key questions" = "key_questions",
                "Expert conversations" = "conversation"
              ),
              selected = "key_questions"
            ),
            shiny::div(
              class = "researcher-number-grid",
              shiny::numericInput(
                "n_experts",
                "Experts",
                min = 1,
                max = max_experts,
                value = min(3L, max_experts),
                step = 1
              ),
              shiny::conditionalPanel(
                "input.research_strategy === 'conversation'",
                shiny::numericInput(
                  "max_rounds",
                  "Rounds",
                  min = 1,
                  max = 10,
                  value = 3,
                  step = 1
                )
              ),
              shiny::conditionalPanel(
                "input.research_strategy === 'key_questions'",
                shiny::numericInput(
                  "max_questions",
                  "Questions per expert",
                  min = 1,
                  max = 10,
                  value = 3,
                  step = 1
                )
              ),
              shiny::numericInput(
                "max_analyses",
                "Analysis steps",
                min = 0,
                max = 10,
                value = 3,
                step = 1
              ),
              shiny::numericInput(
                "max_illustrations",
                "Illustrations",
                min = 0,
                max = 10,
                value = 2,
                step = 1
              )
            ),
            shiny::div(
              class = "researcher-check-stack",
              bslib::input_switch(
                "allow_code",
                "Run generated R code locally",
                value = FALSE
              ),
              shiny::p(
                class = "researcher-help small text-body-secondary",
                "Code runs with your local account's permissions and access. It is not isolated in a sandbox."
              ),
              bslib::input_switch(
                "allow_images",
                "Allow generated illustrations",
                value = FALSE
              )
            )
          ),
          bslib::accordion_panel(
            "Tool access",
            value = "tools",
            icon = shiny::icon("wrench"),
            shiny::p(
              class = "researcher-tools-note small text-body-secondary",
              paste(
                "Use host-provided R tools and MCP JSON configurations.",
                "Discovery only lists tools; select each tool to make it",
                "available under the research permissions."
              )
            ),
            shiny::checkboxGroupInput(
              "local_tools",
              "Host-provided R tools",
              choices = tool_choices
            ),
            shiny::fileInput(
              "mcp_file",
              "MCP configuration JSON",
              accept = c(".json", "application/json"),
              buttonLabel = "Choose JSON",
              placeholder = "No file selected"
            ),
            shiny::selectizeInput(
              "mcp_servers",
              "Configured MCP servers",
              choices = as.character(mcp_servers),
              multiple = TRUE,
              options = list(placeholder = "Choose configured servers")
            ),
            shiny::actionButton(
              "discover",
              "Discover tools",
              icon = shiny::icon("magnifying-glass"),
              class = "btn-outline-primary btn-sm"
            ),
            shiny::div(
              class = "researcher-tools-status",
              role = "status",
              `aria-live` = "polite",
              `aria-atomic` = "true",
              shiny::uiOutput("tools_status")
            ),
            shiny::uiOutput("mcp_tools")
          ),
          if (isTRUE(memory_enabled)) {
            tempest_researcher_memory_sidebar_ui(memory_streams)
          }
        ),
        shiny::div(
          class = "researcher-run-controls",
          bslib::input_task_button(
            "run",
            "Start research",
            icon = shiny::icon("play"),
            label_busy = "Running...",
            auto_reset = FALSE,
            class = "btn-primary"
          ),
          shiny::actionButton(
            "cancel",
            "Cancel",
            class = "btn-outline-secondary"
          )
        )
      )
    ),
    shiny::tags$head(
      tempest_favicon_head(),
      shiny::tags$style(htmltools::HTML(css))
    ),
    shiny::tags$main(
      class = "researcher-main",
      shiny::tags$header(
        class = "researcher-report-header",
        shiny::div(
          shiny::p(class = "researcher-eyebrow", "Research workspace"),
          shiny::h1("Research report"),
          shiny::p(
            class = "researcher-report-deck text-body-secondary",
            "Review the evidence, computations, and methods in one report."
          )
        ),
        shiny::conditionalPanel(
          "output.report_ready === true",
          shiny::downloadButton(
            "download",
            "Download report bundle",
            class = "btn-outline-primary researcher-download",
            icon = NULL
          )
        )
      ),
      shiny::div(
        class = "researcher-live-status",
        role = "status",
        `aria-live` = "polite",
        `aria-atomic` = "true",
        shiny::uiOutput("status")
      ),
      shiny::div(
        class = "researcher-progress",
        role = "region",
        `aria-label` = "Research progress",
        shiny::uiOutput("progress")
      ),
      if (isTRUE(library_enabled)) {
        tempest_researcher_library_ui(
          "library",
          memory_enabled = memory_enabled
        )
      },
      if (isTRUE(memory_enabled)) {
        tempest_researcher_memory_review_ui("memory_review")
      },
      bslib::card(
        full_screen = TRUE,
        class = "researcher-report-paper",
        `aria-label` = "Live research report",
        bslib::card_body(
          class = "researcher-report-body",
          shiny::uiOutput("report", class = "researcher-report-copy")
        )
      )
    )
  )
}

tempest_researcher_starter_briefs <- function() {
  list(
    evidence_comparison = list(
      title = "Evidence comparison",
      description = "Compare published findings on heat exposure in Detroit.",
      question = "What does the best available evidence say about the health effects of urban heat in Detroit, and where do sources agree or disagree?",
      outputs = c(
        "A comparison matrix with 4-6 claims, source links, and evidence strength.",
        "A synthesis of agreement, disagreement, and the reasons for each.",
        "A decision-relevant conclusion with open questions and uncertainty."
      )
    ),
    public_data_analysis = list(
      title = "Public-data analysis",
      description = "Explore ozone measurements in New York with R.",
      question = "In R's airquality dataset, how did measured ozone vary by month in New York from May through September 1973?",
      outputs = c(
        "Trace the measurement units and sampling locations to the dataset documentation.",
        "Use reproducible R code to plot monthly distributions and tabulate the observed and missing days.",
        "Explain uncertainty and distinguish descriptive patterns from causal claims."
      )
    ),
    visual_explainer = list(
      title = "Visual explainer",
      description = "Illustrate how a solar eclipse casts its shadow.",
      question = "Why can one town see a total solar eclipse while a nearby town sees only a partial eclipse?",
      outputs = c(
        "Explain the umbra and penumbra in language a first-time eclipse observer can follow.",
        "Diagram the Sun, Moon, Earth, and two observers. Label distances and sizes that are not to scale.",
        "Include alt text, reading order, source notes, and a boundary between fact and illustration."
      )
    )
  )
}

tempest_researcher_briefs_ui <- function(id = "briefs", topic_id = "topic") {
  ns <- shiny::NS(id)
  briefs <- tempest_researcher_starter_briefs()
  topic_id <- as.character(topic_id)[[1L]]

  actions <- lapply(briefs, function(brief) {
    draft <- paste(
      brief$question,
      "\n\nRequested outputs\n",
      paste0("- ", brief$outputs, collapse = "\n"),
      sep = ""
    )
    shiny::tags$li(
      class = "researcher-brief-action",
      shiny::tags$div(
        class = "researcher-brief-action-copy",
        shiny::tags$strong(brief$title),
        shiny::tags$span(brief$description)
      ),
      shiny::tags$button(
        type = "button",
        class = "btn btn-outline-primary btn-sm researcher-brief-select",
        `data-researcher-brief-trigger` = "true",
        `data-brief-draft` = draft,
        `data-brief-title` = brief$title,
        `aria-label` = paste("Use the", brief$title, "starter"),
        "Use brief"
      )
    )
  })

  script <- paste0(
    "(function() {\n",
    "  function wireResearcherBriefs() {\n",
    "    var panel = document.getElementById('",
    ns("panel"),
    "');\n",
    "    if (!panel || panel.dataset.researcherBriefsWired === 'true') {\n",
    "      return;\n",
    "    }\n",
    "    panel.dataset.researcherBriefsWired = 'true';\n",
    "    var topic = document.getElementById('",
    topic_id,
    "');\n",
    "    var status = document.getElementById('",
    ns("status"),
    "');\n",
    "    panel.addEventListener('click', function(event) {\n",
    "      var button = event.target.closest('[data-researcher-brief-trigger]');\n",
    "      if (!button || !panel.contains(button) || !topic) {\n",
    "        return;\n",
    "      }\n",
    "      var draft = button.getAttribute('data-brief-draft') || '';\n",
    "      var title = button.getAttribute('data-brief-title') || 'starter brief';\n",
    "      if (topic.value.trim() && !window.confirm(\n",
    "        'Replace the current research question with this starter brief?'\n",
    "      )) {\n",
    "        return;\n",
    "      }\n",
    "      topic.value = draft;\n",
    "      topic.dispatchEvent(new Event('input', { bubbles: true }));\n",
    "      topic.dispatchEvent(new Event('change', { bubbles: true }));\n",
    "      if (status) {\n",
    "        status.textContent = 'Drafted the ' + title + ' starter. Edit it, then choose Start research when ready.';\n",
    "      }\n",
    "      topic.focus();\n",
    "    });\n",
    "  }\n",
    "  if (document.readyState === 'loading') {\n",
    "    document.addEventListener('DOMContentLoaded', wireResearcherBriefs);\n",
    "  } else {\n",
    "    wireResearcherBriefs();\n",
    "  }\n",
    "})();"
  )

  shiny::tags$section(
    id = ns("panel"),
    class = "researcher-briefs",
    `aria-labelledby` = ns("heading"),
    bslib::accordion(
      id = ns("accordion"),
      open = FALSE,
      class = "researcher-brief-accordion",
      bslib::accordion_panel(
        title = shiny::span(id = ns("heading"), "Choose a starter brief"),
        value = "briefs",
        icon = shiny::icon("lightbulb"),
        shiny::tags$p(
          class = "researcher-help small text-body-secondary mb-2",
          "Each starter drafts a concrete question and the outputs it should produce. Edit the draft before anything runs."
        ),
        shiny::tags$ul(
          class = "researcher-brief-actions",
          actions
        )
      )
    ),
    shiny::tags$p(
      id = ns("status"),
      class = "researcher-brief-status small text-body-secondary",
      role = "status",
      `aria-live` = "polite",
      `aria-atomic` = "true"
    ),
    shiny::tags$script(htmltools::HTML(script))
  )
}

tempest_researcher_evidence_ui <- function(report) {
  bundle <- jsonlite::read_json(file.path(report@path, "report.json"))
  tags <- htmltools::tags
  sources <- tempest_enriched_render_items(bundle$sources)
  source_item <- function(source) {
    title <- tempest_enriched_render_text(source$title)
    if (!nzchar(title)) {
      title <- tempest_enriched_render_text(source$id, "Source")
    }
    url <- tempest_enriched_render_safe_url(source$url) %||%
      tempest_enriched_render_safe_url(source$locator)
    tags$li(
      if (is.null(url)) {
        title
      } else {
        tags$a(
          title,
          href = url,
          target = "_blank",
          rel = "noopener noreferrer"
        )
      }
    )
  }
  outcomes <- function(tasks, label, empty) {
    tasks <- tempest_enriched_render_items(tasks)
    bslib::accordion_panel(
      title = sprintf("%s (%d)", label, length(tasks)),
      if (!length(tasks)) {
        tags$p(class = "small text-body-secondary mb-0", empty)
      } else {
        tags$ul(
          class = "mb-0",
          lapply(tasks, function(task) {
            status <- switch(
              tempest_enriched_render_text(task$status),
              succeeded = "Completed",
              skipped = "Skipped",
              failed = "Failed",
              "Status unavailable"
            )
            tags$li(tags$strong(status), " \u00b7 ", task$title %||% task$id)
          })
        )
      }
    )
  }
  status_badge <- if (identical(report@status, "partial")) {
    tags$span(
      class = "badge rounded-pill bg-warning-subtle text-warning-emphasis border border-warning-subtle",
      "Partial report"
    )
  } else {
    tags$span(
      class = "badge rounded-pill bg-success-subtle text-success-emphasis border border-success-subtle",
      "Complete report"
    )
  }
  tags$section(
    class = "researcher-evidence-navigator",
    `aria-label` = "Evidence navigator",
    tags$div(
      class = "d-flex flex-wrap align-items-center justify-content-between gap-2 mb-2",
      tags$h2(
        class = "h4 mb-0",
        tempest_enriched_render_text(bundle$title, "Saved report")
      ),
      status_badge
    ),
    tags$p(
      class = "small text-body-secondary mb-3",
      length(sources),
      if (length(sources) == 1L) " recorded source" else " recorded sources"
    ),
    bslib::accordion(
      open = FALSE,
      multiple = TRUE,
      bslib::accordion_panel(
        title = sprintf("Recorded sources (%d)", length(sources)),
        if (length(sources)) {
          tags$ol(class = "mb-0", lapply(sources, source_item))
        } else {
          tags$p(
            class = "small text-body-secondary mb-0",
            "No sources recorded."
          )
        }
      ),
      outcomes(bundle$analyses, "Analysis outcomes", "No analyses recorded."),
      outcomes(
        bundle$illustrations,
        "Illustration outcomes",
        "No illustrations recorded."
      )
    )
  )
}

tempest_researcher_example_ui <- function() {
  # Plant-level summaries from the published example's output-1.csv.
  bars <- function(region, means) {
    shiny::div(
      class = "tempest-example-group",
      shiny::tags$strong(region),
      lapply(seq_along(means), function(i) {
        shiny::div(
          class = "tempest-example-row",
          shiny::span(c("Nonchilled", "Chilled")[[i]]),
          shiny::div(
            class = "tempest-example-track",
            shiny::span(
              class = c("control", "chilled")[[i]],
              style = paste0("width:", 100 * means[[i]] / 40, "%")
            )
          ),
          shiny::span(sprintf("%.2f", means[[i]]))
        )
      })
    )
  }

  shiny::tags$article(
    class = "tempest-example",
    shiny::p(
      class = "sample-label",
      shiny::span(
        class = "badge rounded-pill bg-primary-subtle text-primary-emphasis",
        "Example report"
      )
    ),
    shiny::h2("Chilling and the uptake gap"),
    shiny::p(paste(
      "After chilling and recovery, the difference in average carbon uptake",
      "was larger among the Mississippi plants than among the Quebec plants."
    )),
    shiny::tags$figure(
      shiny::tags$figcaption(
        "Mean carbon uptake across seven concentrations (\u00b5mol CO\u2082/m\u00b2/s)"
      ),
      bars("Mississippi", c(25.95, 15.81)),
      bars("Quebec", c(35.33, 31.75))
    ),
    shiny::p(
      "Each group contained three plants. The full report shows the individual measurements, R analysis, and limits of the comparison."
    ),
    shiny::tags$a(
      class = "btn btn-outline-primary btn-sm mt-1",
      href = "https://jameshwade.github.io/tempest/live-research/index.html",
      target = "_blank",
      rel = "noopener noreferrer",
      "Read the worked example"
    )
  )
}

tempest_researcher_progress_stages <- function() {
  c(
    perspectives = "Perspectives",
    research = "Research",
    verification = "Verify",
    outline = "Outline",
    write = "Write",
    polish = "Polish",
    enrich = "Package"
  )
}

tempest_researcher_stage_detail <- function(stage) {
  switch(
    stage %||% "",
    setup = "Preparing tools and research configuration.",
    perspectives = "Identifying distinct expert perspectives.",
    research = "Gathering sources and evaluating claims.",
    verification = "Verifying claims against collected sources.",
    outline = "Structuring the report outline.",
    write = "Drafting report sections with citations.",
    polish = "Refining narrative flow and citations.",
    enrich = "Running optional analyses, illustrations, and packaging the report.",
    "Starting research worker."
  )
}

tempest_researcher_progress_summary <- function(state) {
  status <- state$status %||% "idle"
  kind <- state$kind %||% ""
  events <- state$progress %||% list()

  if (!identical(kind, "research")) {
    return(NULL)
  }
  if (
    !identical(status, "running") &&
      !(status %in% c("error", "cancelled") && length(events) > 0L)
  ) {
    return(NULL)
  }

  stages <- tempest_researcher_progress_stages()
  stage_ids <- names(stages)
  stage_status <- stats::setNames(rep("pending", length(stages)), stage_ids)
  active_stage <- NA_character_
  latest_message <- NULL
  workflow_succeeded <- FALSE

  for (event in events) {
    if (!is.list(event)) {
      next
    }
    ev_type <- event$event_type %||% ""
    ev_stage <- event$stage %||% ""
    ev_status <- event$status %||% ""
    ev_msg <- trimws(event$message %||% "")
    if (nzchar(ev_msg)) {
      latest_message <- ev_msg
    }
    if (identical(ev_type, "workflow") && identical(ev_status, "succeeded")) {
      workflow_succeeded <- TRUE
    }
    if (ev_stage %in% stage_ids) {
      if (ev_status %in% c("succeeded", "skipped", "failed")) {
        stage_status[[ev_stage]] <- ev_status
        if (identical(active_stage, ev_stage)) {
          active_stage <- NA_character_
        }
      } else if (ev_status %in% c("started", "running")) {
        if (
          !stage_status[[ev_stage]] %in% c("succeeded", "skipped", "failed")
        ) {
          stage_status[[ev_stage]] <- "running"
          active_stage <- ev_stage
        }
      }
    } else if (identical(ev_stage, "setup") && is.na(active_stage)) {
      active_stage <- "setup"
    }
  }

  if (
    identical(status, "running") &&
      isTRUE(workflow_succeeded) &&
      identical(stage_status[["enrich"]], "pending")
  ) {
    stage_status[["enrich"]] <- "running"
    active_stage <- "enrich"
    latest_message <- tempest_researcher_stage_detail("enrich")
  }

  if (status %in% c("error", "cancelled")) {
    running_ids <- stage_ids[stage_status == "running"]
    if (length(running_ids) > 0L) {
      stage_status[running_ids] <- if (identical(status, "error")) {
        "failed"
      } else {
        "pending"
      }
    }
  }

  n_total <- length(stages)
  n_done <- sum(stage_status %in% c("succeeded", "skipped"))
  has_active <- any(stage_status == "running")
  percent <- if (identical(status, "running")) {
    raw_pct <- round(((n_done + if (has_active) 0.5 else 0) / n_total) * 100)
    as.integer(min(96L, max(8L, raw_pct)))
  } else {
    as.integer(min(100L, max(0L, round((n_done / n_total) * 100))))
  }

  stage_label <- if (!is.na(active_stage) && active_stage %in% stage_ids) {
    stages[[active_stage]]
  } else {
    NULL
  }
  headline <- if (identical(status, "running")) {
    if (is.null(stage_label)) {
      if (identical(active_stage, "setup")) {
        "Preparing research"
      } else if (n_done > 0L) {
        "Continuing research\u2026"
      } else {
        "Starting research worker\u2026"
      }
    } else if (identical(active_stage, "enrich")) {
      "Packaging enriched report"
    } else {
      paste0(stage_label, " in progress")
    }
  } else if (identical(status, "cancelled")) {
    if (is.null(stage_label)) {
      "Research cancelled"
    } else {
      paste("Cancelled during", tolower(stage_label))
    }
  } else {
    failed_ids <- stage_ids[stage_status == "failed"]
    failed_label <- if (length(failed_ids) > 0L) {
      stages[[failed_ids[[length(failed_ids)]]]]
    } else {
      stage_label
    }
    if (is.null(failed_label)) {
      "Research did not complete"
    } else {
      paste("Stopped during", tolower(failed_label))
    }
  }

  detail <- latest_message %||%
    if (is.na(active_stage) && n_done > 0L) {
      "Advancing to the next research stage."
    } else {
      tempest_researcher_stage_detail(active_stage)
    }

  list(
    status = status,
    stages = stages,
    stage_status = stage_status,
    n_done = n_done,
    n_total = n_total,
    percent = percent,
    headline = headline,
    detail = detail
  )
}

tempest_researcher_progress_ui <- function(state) {
  summary <- tempest_researcher_progress_summary(state)
  if (is.null(summary)) {
    return(NULL)
  }

  is_running <- identical(summary$status, "running")
  bar_class <- paste(
    "progress-bar",
    if (is_running) {
      "progress-bar-striped progress-bar-animated"
    } else if (identical(summary$status, "error")) {
      "bg-danger"
    } else {
      "bg-warning"
    }
  )

  header_icon <- if (is_running) {
    shiny::span(
      class = "spinner-border spinner-border-sm text-primary flex-shrink-0",
      role = "presentation",
      `aria-hidden` = "true"
    )
  } else if (identical(summary$status, "error")) {
    shiny::icon(
      "triangle-exclamation",
      class = "text-danger",
      `aria-hidden` = "true"
    )
  } else {
    shiny::icon("ban", class = "text-warning", `aria-hidden` = "true")
  }

  step_items <- lapply(names(summary$stages), function(id) {
    st <- summary$stage_status[[id]]
    step_class <- switch(
      st,
      succeeded = "researcher-stage-step is-done",
      skipped = "researcher-stage-step is-skipped",
      running = "researcher-stage-step is-active",
      failed = "researcher-stage-step is-failed",
      "researcher-stage-step is-pending"
    )
    step_icon <- switch(
      st,
      succeeded = shiny::icon("circle-check", `aria-hidden` = "true"),
      skipped = shiny::icon("circle-minus", `aria-hidden` = "true"),
      running = shiny::icon(
        "spinner",
        class = "fa-spin",
        `aria-hidden` = "true"
      ),
      failed = shiny::icon("triangle-exclamation", `aria-hidden` = "true"),
      shiny::icon("circle", `aria-hidden` = "true")
    )
    shiny::tags$li(
      class = step_class,
      step_icon,
      shiny::span(summary$stages[[id]])
    )
  })

  shiny::div(
    class = "card researcher-progress-card",
    shiny::div(
      class = "card-body py-3 px-3 d-grid gap-2",
      shiny::div(
        class = "d-flex flex-wrap align-items-center justify-content-between gap-2",
        shiny::div(
          class = "d-flex align-items-center gap-2",
          header_icon,
          shiny::tags$strong(
            class = "researcher-progress-title",
            summary$headline
          )
        ),
        shiny::span(
          class = "researcher-progress-meta small text-body-secondary",
          sprintf(
            "%d / %d stages \u00b7 %d%%",
            summary$n_done,
            summary$n_total,
            summary$percent
          )
        )
      ),
      shiny::div(
        class = "progress researcher-progress-bar",
        role = "progressbar",
        `aria-label` = "Research progress",
        `aria-valuenow` = summary$percent,
        `aria-valuemin` = "0",
        `aria-valuemax` = "100",
        shiny::div(
          class = bar_class,
          style = paste0("width: ", summary$percent, "%;")
        )
      ),
      shiny::tags$ol(
        class = "researcher-stage-list",
        step_items
      ),
      shiny::div(
        class = "d-flex flex-wrap align-items-center justify-content-between gap-2",
        shiny::p(
          class = "researcher-progress-detail small text-body-secondary mb-0",
          summary$detail
        ),
        if (is_running) {
          shiny::span(
            class = "small text-body-secondary",
            "You can keep reading or cancel this run."
          )
        }
      )
    )
  )
}
