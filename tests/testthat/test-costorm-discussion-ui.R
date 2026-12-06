test_that("the discussion landing surface keeps its research-first flow", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("shinychat")

  app <- tempest:::tempest_shiny_module_env()
  html <- paste(
    as.character(app$mod_chat_ui("chat", app$mod_config_ui("config"))),
    collapse = ""
  )

  expect_match(html, "tempest-chat-welcome-kicker", fixed = TRUE)
  expect_match(html, "Co-STORM discussion", fixed = TRUE)
  expect_match(html, "Start a research discussion", fixed = TRUE)
  expect_match(html, "cited evidence", fixed = TRUE)
  expect_match(html, "chat-topic", fixed = TRUE)
  expect_match(html, "chat-start", fixed = TRUE)
  expect_match(html, "chat-research_options", fixed = TRUE)
  expect_match(html, "tempest-chat-dropdown", fixed = TRUE)
  expect_match(html, "chat-warmup", fixed = TRUE)
  expect_match(html, "chat-suggest", fixed = TRUE)
  expect_match(html, "role=\\&quot;switch\\&quot;", fixed = TRUE)
  expect_match(html, "checked", fixed = TRUE)
  expect_match(html, "chat-setup_settings_toggle", fixed = TRUE)
  expect_match(html, "tempest-chat-start-feedback", fixed = TRUE)
  expect_match(html, "Start the Co-STORM discussion", fixed = TRUE)
  expect_no_match(html, "For a one-shot report, use", fixed = TRUE)
})

test_that("discussion settings stay namespaced and readable", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  app <- tempest:::tempest_shiny_module_env()
  html <- paste(as.character(app$mod_config_ui("config")), collapse = "")
  sidebar <- paste(
    as.character(app$chat_settings_sidebar_ui(
      shiny::NS("chat"),
      app$mod_config_ui("config")
    )),
    collapse = ""
  )

  expect_match(html, "tempest-config-accordion", fixed = TRUE)
  expect_match(html, "config-coordinator", fixed = TRUE)
  expect_match(html, "config-search_provider", fixed = TRUE)
  expect_match(html, "config-research_review", fixed = TRUE)
  expect_match(html, "Route each research role", fixed = TRUE)
  expect_match(
    html,
    "Choose where the expert panel looks for sources",
    fixed = TRUE
  )
  expect_match(html, "Findings are advisory", fixed = TRUE)
  expect_match(sidebar, "chat-session_settings", fixed = TRUE)
  expect_match(sidebar, "chat-save_session", fixed = TRUE)
  expect_match(sidebar, "chat-load_session", fixed = TRUE)
  expect_match(sidebar, "Session controls and defaults", fixed = TRUE)
})

test_that("active discussion status is announced without changing controls", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  app <- tempest:::tempest_shiny_module_env()
  workspace <- new.env(parent = emptyenv())
  workspace$list_retrieved_sources <- function() list()
  workspace$list_proposed_claims <- function() list()
  ses <- list2env(
    list(experts = list(list(name = "Dr. Discussion"))),
    parent = emptyenv()
  )
  class(ses) <- "TempestSession"
  test_session_private(ses, workspace = workspace)

  footer <- paste(
    as.character(app$chat_runtime_footer_ui(
      ses,
      chat_status = "streaming",
      ns = shiny::NS("chat")
    )),
    collapse = ""
  )

  expect_match(footer, "role=\"status\"", fixed = TRUE)
  expect_match(footer, "aria-live=\"polite\"", fixed = TRUE)
  expect_match(footer, "Answering", fixed = TRUE)
  expect_match(footer, "chat-footer_settings_toggle", fixed = TRUE)
  expect_match(footer, "chat-footer_new", fixed = TRUE)
  expect_match(footer, "chat-generate_report", fixed = TRUE)
  expect_match(footer, "chat-report_options", fixed = TRUE)
  expect_match(footer, "chat-report_style", fixed = TRUE)
  expect_match(footer, "tempest-chat-dropdown", fixed = TRUE)
  expect_no_match(footer, "bslib-popover", fixed = TRUE)
  expect_match(footer, "Generate a report from the evidence", fixed = TRUE)
})

test_that("discussion stylesheet uses Bootstrap tokens and keyboard paths", {
  css_path <- system.file("shiny", "www", "discussion.css", package = "tempest")
  if (!nzchar(css_path)) {
    css_path <- testthat::test_path(
      "../../inst/shiny/www/discussion.css"
    )
  }
  skip_if_not(file.exists(css_path), "discussion stylesheet not found")
  css <- paste(readLines(css_path, warn = FALSE), collapse = "\n")

  expect_match(css, "--bs-body-bg", fixed = TRUE)
  expect_match(css, "--bs-primary", fixed = TRUE)
  expect_match(css, "data-bs-theme=\"dark\"", fixed = TRUE)
  expect_match(css, "focus-visible", fixed = TRUE)
  expect_match(css, "prefers-reduced-motion: reduce", fixed = TRUE)
  expect_match(css, "max-width: 767.98px", fixed = TRUE)
})

test_that("streaming footer renders Wrap up button and commands advertise /compact", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  app <- tempest:::tempest_shiny_module_env()
  workspace <- new.env(parent = emptyenv())
  workspace$list_retrieved_sources <- function() list()
  workspace$list_proposed_claims <- function() list()
  ses <- list2env(
    list(experts = list(list(name = "Dr. WrapUp"))),
    parent = emptyenv()
  )
  class(ses) <- "TempestSession"
  test_session_private(ses, workspace = workspace)

  streaming_footer <- paste(
    as.character(app$chat_runtime_footer_ui(
      ses,
      chat_status = "streaming",
      ns = shiny::NS("chat")
    )),
    collapse = ""
  )
  idle_footer <- paste(
    as.character(app$chat_runtime_footer_ui(
      ses,
      chat_status = "idle",
      ns = shiny::NS("chat")
    )),
    collapse = ""
  )

  expect_match(streaming_footer, "chat-wrap_up", fixed = TRUE)
  expect_match(streaming_footer, "Wrap up", fixed = TRUE)
  expect_no_match(idle_footer, "chat-wrap_up", fixed = TRUE)
  expect_match(
    app$chat_command_tools(ses, config = tempest_config()),
    "/compact",
    fixed = TRUE
  )
  expect_match(
    app$chat_command_message("unknown", ses, config = tempest_config()),
    "/compact",
    fixed = TRUE
  )

  local_mocked_bindings(
    tempest_session_usage = function(session) {
      list(
        requests = 2L,
        tool_calls = 1L,
        input_tokens = 200,
        output_tokens = 150,
        cached_tokens = 0,
        total_tokens = 350,
        known_cost_usd = 0
      )
    },
    .env = asNamespace("tempest")
  )
  usage_footer <- paste(
    as.character(app$chat_runtime_footer_ui(
      ses,
      chat_status = "idle",
      ns = shiny::NS("chat")
    )),
    collapse = ""
  )
  expect_match(usage_footer, "2 reqs · 350 tok", fixed = TRUE)
})

test_that("mod_chat_server wires wrap_up button and /compact slash command", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("shinychat")

  app <- tempest:::tempest_shiny_module_env()
  body_text <- paste(deparse(body(app$mod_chat_server)), collapse = "\n")
  expect_match(body_text, "tempest_session_request_wrap_up", fixed = TRUE)
  expect_match(body_text, "tempest_session_microcompact", fixed = TRUE)
  expect_match(body_text, "compact = list(", fixed = TRUE)

  wrap_calls <- 0L
  local_mocked_bindings(tempest_chat_openai = function(...) fake_chat())
  local_mocked_bindings(
    tempest_session_request_wrap_up = function(session, reason = NULL) {
      wrap_calls <<- wrap_calls + 1L
      TRUE
    },
    .env = asNamespace("tempest")
  )
  store <- app$new_session_store()
  host_server <- function(input, output, session) {
    config <- app$mod_config_server("config")
    app$mod_chat_server("chat", config = config, store = store)
  }
  shiny::testServer(host_server, {
    ses <- tempest_session(
      "Wrap up UI server",
      config = tempest_config(chat_fn = function(...) fake_chat()),
      experts = list(test_expert(name = "Dr. UI"))
    )
    store$set_costorm_session(ses)
    session$setInputs(`chat-wrap_up` = 1)
    session$flushReact()
    expect_identical(wrap_calls, 1L)
  })
})
