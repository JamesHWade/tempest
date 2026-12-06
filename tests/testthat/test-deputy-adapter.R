test_that("Deputy adapter guard retains a safe setup failure", {
  error <- tryCatch(
    tempest:::tempest_deputy_adapter_guard(
      stop("graft_snapshot is unavailable")
    ),
    error = identity
  )

  expect_s3_class(error, "tempest_deputy_adapter_error")
  expect_s3_class(error$parent, "simpleError")
  expect_identical(
    conditionMessage(error$parent),
    "graft_snapshot is unavailable"
  )

  secret <- "sk-proj-SUPERSECRET0123456789"
  sensitive_error <- tryCatch(
    tempest:::tempest_deputy_adapter_guard(stop(secret)),
    error = identity
  )
  expect_s3_class(sensitive_error$parent, "tempest_redacted_cause")
  expect_no_match(
    conditionMessage(sensitive_error$parent),
    secret,
    fixed = TRUE
  )
})

test_that("Deputy adapter freezes the current Chat tool permissions", {
  chat <- fake_chat(text = list("ready"))
  chat$register_tools(list(
    ellmer::tool(
      function(claim_id) claim_id,
      "Inspect one evidence claim.",
      arguments = list(claim_id = ellmer::type_string()),
      name = "inspect_evidence"
    ),
    ellmer::tool(
      function(query) query,
      "Search the in-memory workspace.",
      arguments = list(query = ellmer::type_string()),
      name = "search_workspace"
    )
  ))
  manifest <- tempest_research_manifest(
    "deputy-adapter-permissions",
    mode = "costorm",
    config = tempest_config()
  )

  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-permissions",
    agent_id = "tempest-agent-moderator",
    agent_name = "Co-STORM moderator",
    stage = "dialogue",
    role = "moderator"
  )

  expect_s3_class(adapter, "TempestDeputyChatAdapter")
  expect_s3_class(adapter, "Agent")
  expect_s3_class(adapter, "Chat")
  expect_identical(
    tempest:::tempest_deputy_chat_permissions(adapter),
    list(
      bash = FALSE,
      file_read = FALSE,
      file_write = FALSE,
      install_packages = FALSE,
      mode = "standard",
      r_code = FALSE,
      tool_allowlist = c("inspect_evidence", "search_workspace"),
      web = TRUE
    )
  )
  expect_identical(
    names(adapter$get_tools()),
    c("inspect_evidence", "search_workspace")
  )
  expect_identical(adapter$register_tools(list()), adapter)
})

test_that("Deputy adapter is a real Agent for R6 ellmer clients", {
  chat <- suppressWarnings(ellmer::chat_openai(
    model = "gpt-4o-mini",
    api_key = "test-only-not-a-credential"
  ))
  chat$register_tool(ellmer::openai_tool_web_search())
  manifest <- tempest_research_manifest(
    "deputy-adapter-r6-chat",
    mode = "costorm",
    config = tempest_config()
  )

  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-r6-chat",
    stage = "dialogue",
    role = "moderator"
  )
  proxy <- tempest:::tempest_deputy_chat_proxy(adapter)

  expect_s3_class(adapter, "TempestDeputyChatAdapter")
  expect_s3_class(adapter, "Agent")
  expect_s3_class(adapter, "Chat")
  expect_identical(is.environment(adapter), TRUE)
  expect_identical(adapter$get_model(), "gpt-4o-mini")
  expect_identical(names(adapter$get_tools()), "web_search")
  expect_identical(is.list(proxy), TRUE)
  expect_identical(proxy$get_model(), "gpt-4o-mini")
  expect_null(proxy$.__enclos_env__)
  expect_identical(
    tempest:::tempest_deputy_adapter_prompt(list(list(
      ellmer::ContentText("Review the attached evidence."),
      ellmer::ContentText("Include uncertainties.")
    ))),
    "Review the attached evidence.\n\nInclude uncertainties."
  )
})

test_that("provider reasoning stays outside the canonical response", {
  turn <- ellmer::AssistantTurn(list(
    ellmer::ContentThinking("private reasoning"),
    ellmer::ContentText("Visible answer.")
  ))

  expect_identical(
    tempest:::tempest_agent_completion_response_from_turn(turn),
    "Visible answer."
  )
  expect_identical(
    tempest:::tempest_agent_completion_response_matches_turn(
      "Visible answer.\n",
      turn
    ),
    TRUE
  )
  expect_identical(
    tempest:::tempest_agent_completion_response_matches_turn(
      "Different answer.",
      turn
    ),
    FALSE
  )
  expect_identical(
    tempest:::tempest_storm_completion_answer(list(
      provider_turn = turn,
      response = "Visible answer."
    )),
    list(answer_text = "Visible answer.", provider_turn = turn)
  )
})

test_that("Deputy terminal reasons retain current safety semantics", {
  expect_identical(
    tempest:::tempest_deputy_adapter_status("cost_unavailable"),
    "cost_unavailable"
  )
  expect_identical(
    tempest:::tempest_deputy_adapter_status("tool_loop"),
    "tool_loop"
  )
})

test_that("allowlisted tools pass with ambient execution disabled", {
  tool <- ellmer::tool(
    function(query) paste("workspace", query),
    "Search the current Tempest workspace.",
    arguments = list(query = ellmer::type_string()),
    name = "search_workspace",
    annotations = ellmer::tool_annotations(
      read_only_hint = TRUE,
      open_world_hint = FALSE
    )
  )
  permissions <- tempest:::tempest_deputy_adapter_permissions(
    "search_workspace"
  )

  allowed <- deputy::permissions_check(
    permissions,
    tool@name,
    list(query = "claim"),
    context = list(tool_annotations = tool@annotations)
  )
  denied <- deputy::permissions_check(
    permissions,
    "unlisted_workspace_tool",
    list(query = "claim"),
    context = list(tool_annotations = tool@annotations)
  )

  expect_s7_class(allowed, deputy::PermissionResultAllow)
  expect_identical(tool(query = "claim"), "workspace claim")
  expect_s7_class(denied, deputy::PermissionResultDeny)
  expect_match(denied@reason, "not in allowlist", fixed = TRUE)
  expect_identical(permissions$file_read, FALSE)
  expect_identical(permissions$file_write, FALSE)
  expect_identical(permissions$bash, FALSE)
  expect_identical(permissions$r_code, FALSE)
  expect_identical(permissions$web, TRUE)
  expect_identical(permissions$install_packages, FALSE)
  expect_null(permissions$can_use_tool)
})

test_that("sync runs reuse one Deputy session and record exact traces", {
  chat <- fake_chat(text = list("First answer.", "Second answer."))
  manifest <- tempest_research_manifest(
    "deputy-adapter-sync",
    mode = "costorm",
    config = tempest_config()
  )
  starts <- list()
  traces <- list()
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-sync",
    agent_id = "tempest-agent-sync",
    stage = "dialogue",
    role = "moderator",
    on_start = function(pending_run) {
      starts[[length(starts) + 1L]] <<- pending_run
      invisible(pending_run)
    },
    on_run = function(trace) {
      traces[[length(traces) + 1L]] <<- trace
      invisible(trace)
    }
  )

  first <- adapter$chat(
    "First question",
    run_context = list(
      stage = "dialogue",
      role = "moderator",
      correlation_id = "dialogue-turn-1"
    )
  )
  second <- adapter$chat("Second question")

  expect_identical(as.character(first), "First answer.")
  expect_identical(as.character(second), "Second answer.")
  expect_length(starts, 2L)
  expect_length(traces, 2L)
  expect_identical(
    names(starts[[1L]]),
    c(
      "agent_id",
      "completion_id",
      "correlation_id",
      "deputy_run_id",
      "deputy_session_id",
      "role",
      "stage"
    )
  )
  expect_identical(
    vapply(starts, `[[`, character(1), "deputy_run_id"),
    vapply(traces, `[[`, character(1), "deputy_run_id")
  )
  expect_identical(
    vapply(starts, `[[`, character(1), "correlation_id"),
    vapply(traces, `[[`, character(1), "correlation_id")
  )
  expect_identical(
    names(traces[[1L]]),
    c(
      "agent_id",
      "completion_disposition",
      "correlation_id",
      "deputy_run_id",
      "deputy_session_id",
      "role",
      "stage",
      "status",
      "trace_id",
      "trace_type"
    )
  )
  expect_identical(traces[[1L]]$trace_id, traces[[1L]]$deputy_run_id)
  expect_identical(traces[[1L]]$trace_type, "deputy_run")
  expect_identical(traces[[1L]]$status, "complete")
  expect_identical(traces[[1L]]$completion_disposition, "issued")
  expect_identical(traces[[1L]]$correlation_id, "dialogue-turn-1")
  expect_identical(
    tempest:::tempest_opaque_identifier_valid(traces[[2L]]$correlation_id),
    TRUE
  )
  expect_identical(
    traces[[2L]]$correlation_id == traces[[1L]]$correlation_id,
    FALSE
  )
  expect_identical(
    vapply(traces, `[[`, character(1), "deputy_session_id"),
    rep("deputy-session-sync", 2L)
  )
  expect_identical(
    vapply(starts, `[[`, character(1), "deputy_session_id"),
    rep("deputy-session-sync", 2L)
  )
  expect_identical(
    vapply(traces, `[[`, character(1), "agent_id"),
    rep("tempest-agent-sync", 2L)
  )
  expect_identical(
    length(unique(vapply(traces, `[[`, character(1), "deputy_run_id"))),
    2L
  )
  expect_null(adapter$last_execution)
  expect_identical(
    tempest:::tempest_agent_completion_id(first) ==
      tempest:::tempest_agent_completion_id(second),
    FALSE
  )
  expect_identical(
    vapply(chat$.calls(), `[[`, character(1), "transport"),
    rep("stream_async", 2L)
  )
  expect_identical(
    ellmer::contents_markdown(adapter$last_turn()),
    "Second answer."
  )
})

test_that("async chat and streams execute through Deputy Chat", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  chat <- fake_chat(text = list(c("Warmup ", "answer."), "Dialogue answer."))
  manifest <- tempest_research_manifest(
    "deputy-adapter-async",
    mode = "costorm",
    config = tempest_config()
  )
  traces <- list()
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-expert",
    agent_id = "tempest-agent-expert",
    stage = "warmup",
    role = "expert",
    expert_id = "expert-climate",
    on_run = function(trace) {
      traces[[length(traces) + 1L]] <<- trace
      invisible(trace)
    }
  )

  chat_result <- await_tempest_promise(adapter$chat_async(
    "Prepare an orientation",
    run_context = list(
      stage = "warmup",
      role = "expert"
    )
  ))
  stream <- adapter$stream_async(
    "Answer the moderator",
    run_context = list(
      stage = "dialogue",
      role = "expert"
    )
  )
  stream_result <- await_tempest_promise(coro::async(function() {
    text <- character()
    repeat {
      content <- stream()
      if (promises::is.promising(content)) {
        content <- coro::await(content)
      }
      if (coro::is_exhausted(content)) {
        break
      }
      if (inherits(content, "ellmer::ContentText")) {
        text <- c(text, content@text)
      }
    }
    paste(text, collapse = "")
  })())

  expect_null(chat_result$error)
  expect_identical(as.character(chat_result$value), "Warmup answer.")
  expect_null(stream_result$error)
  expect_identical(stream_result$value, "Dialogue answer.")
  expect_length(traces, 2L)
  expect_identical(
    vapply(traces, `[[`, character(1), "stage"),
    c("warmup", "dialogue")
  )
  correlations <- vapply(traces, `[[`, character(1), "correlation_id")
  expect_all_true(vapply(
    correlations,
    tempest:::tempest_opaque_identifier_valid,
    logical(1)
  ))
  expect_identical(
    length(unique(correlations)),
    2L
  )
  expect_identical(
    vapply(traces, `[[`, character(1), "expert_id"),
    rep("expert-climate", 2L)
  )
  expect_identical(
    vapply(chat$.calls(), `[[`, character(1), "transport"),
    rep("stream_async", 2L)
  )
})

test_that("typed cutoffs never issue chat completions", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  terminals <- list()
  traces <- list()
  completions <- list()
  manifest <- tempest_research_manifest(
    "deputy-adapter-cutoff",
    mode = "costorm",
    config = tempest_config()
  )
  make_adapter <- function(transport) {
    response <- paste("Partial answer from", transport)
    chat <- fake_chat(
      text = list(response),
      provider_turns = list(ellmer::AssistantTurn(
        list(ellmer::ContentText(response)),
        tokens = c(0, 0, 0),
        cost = 0,
        finish_reason = "max_tokens"
      ))
    )
    tempest:::tempest_deputy_chat_adapter(
      chat,
      manifest,
      deputy_session_id = paste0("deputy-session-cutoff-", transport),
      stage = "dialogue",
      role = "moderator",
      on_run = function(trace) {
        traces[[length(traces) + 1L]] <<- trace
        invisible(trace)
      },
      on_completion = function(completion) {
        completions[[length(completions) + 1L]] <<- completion
        invisible(completion)
      },
      on_terminal = function(terminal) {
        terminals[[length(terminals) + 1L]] <<- list(
          transport = transport,
          terminal = terminal
        )
        invisible(terminal)
      }
    )
  }

  sync_error <- tryCatch(
    make_adapter("sync")$chat("Answer synchronously"),
    error = identity
  )
  async_result <- await_tempest_promise(
    make_adapter("async")$chat_async("Answer asynchronously")
  )
  stream_adapter <- make_adapter("stream")
  stream <- stream_adapter$stream_async("Answer as a stream")
  stream_result <- await_tempest_promise(coro::async(function() {
    repeat {
      content <- stream()
      if (promises::is.promising(content)) {
        content <- coro::await(content)
      }
      if (coro::is_exhausted(content)) {
        break
      }
    }
  })())
  repeated_stream_result <- await_tempest_promise(stream())

  expect_s3_class(sync_error, "tempest_deputy_adapter_error")
  expect_s3_class(async_result$error, "tempest_deputy_adapter_error")
  expect_s3_class(stream_result$error, "tempest_deputy_adapter_error")
  expect_s3_class(sync_error$parent, "tempest_deputy_run_ending_error")
  expect_s3_class(async_result$error$parent, "tempest_deputy_run_ending_error")
  expect_s3_class(stream_result$error$parent, "tempest_deputy_run_ending_error")
  expect_identical(sync_error$parent$details$finish_reason, "max_tokens")
  expect_identical(
    async_result$error$parent$details$finish_reason,
    "max_tokens"
  )
  expect_identical(
    stream_result$error$parent$details$finish_reason,
    "max_tokens"
  )
  expect_null(repeated_stream_result$error)
  expect_length(terminals, 3L)
  expect_length(traces, 3L)
  expect_length(completions, 0L)
  expect_identical(
    vapply(terminals, `[[`, character(1), "transport"),
    c("sync", "async", "stream")
  )
  expect_identical(
    vapply(
      terminals,
      function(record) record$terminal$disposition,
      character(1)
    ),
    rep("discarded", 3L)
  )
  expect_identical(
    vapply(
      traces,
      `[[`,
      character(1),
      "completion_disposition"
    ),
    rep("discarded", 3L)
  )
})

test_that("failed typed endings keep their reason and safe parent", {
  cause <- rlang::error_cnd(
    "provider_failure",
    message = "provider request failed"
  )
  error <- tryCatch(
    tempest:::tempest_deputy_adapter_ending_error(deputy::RunEndingFailed(
      reason = "provider_error",
      error = cause,
      phase = "stream"
    )),
    error = identity
  )

  expect_s3_class(error, "tempest_deputy_adapter_error")
  expect_s3_class(error$parent, "tempest_deputy_run_ending_error")
  expect_identical(error$parent$reason, "provider_error")
  expect_identical(error$parent$phase, "stream")
  expect_identical(error$parent$parent, cause)

  secret <- "sk-proj-SUPERSECRET0123456789"
  stopped_error <- tryCatch(
    tempest:::tempest_deputy_adapter_ending_error(deputy::RunEndingStopped(
      by = "caller",
      reason = secret
    )),
    error = identity
  )
  expect_identical(stopped_error$parent$reason, "[redacted]")
  expect_no_match(conditionMessage(stopped_error$parent), secret, fixed = TRUE)
})

test_that("async chat returns the canonical multi-block provider response", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  provider_turn <- ellmer::AssistantTurn(
    list(
      ellmer::ContentText("First block."),
      ellmer::ContentThinking("Private reasoning."),
      ellmer::ContentText("Second block.")
    ),
    tokens = c(0, 0, 0),
    cost = 0
  )
  chat <- fake_chat(
    text = list(c("First block.", "Second block.")),
    provider_turns = list(provider_turn)
  )
  manifest <- tempest_research_manifest(
    "deputy-adapter-async-multi-block",
    mode = "costorm",
    config = tempest_config()
  )
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-async-multi-block",
    stage = "dialogue",
    role = "moderator"
  )

  result <- await_tempest_promise(adapter$chat_async("Compare the evidence"))

  expect_null(result$error)
  expect_identical(
    as.character(result$value),
    "First block.\n\nSecond block."
  )
})

test_that("provider and recording errors fail with a fixed safe condition", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  secret <- "sk-proj-SUPERSECRET0123456789"
  provider_error <- function(prompt) stop(secret)
  manifest <- tempest_research_manifest(
    "deputy-adapter-errors",
    mode = "costorm",
    config = tempest_config()
  )
  sync_adapter <- tempest:::tempest_deputy_chat_adapter(
    fake_chat(text = list(provider_error, provider_error)),
    manifest,
    deputy_session_id = "deputy-session-sync-error",
    stage = "dialogue",
    role = "moderator"
  )

  sync_error <- tryCatch(
    sync_adapter$chat("Fail safely"),
    error = identity
  )
  expect_s3_class(sync_error, "tempest_deputy_adapter_error")
  expect_identical(
    conditionMessage(sync_error),
    "Deputy-backed chat execution failed."
  )
  expect_null(sync_error$parent)
  expect_no_match(conditionMessage(sync_error), secret, fixed = TRUE)

  async_adapter <- tempest:::tempest_deputy_chat_adapter(
    fake_chat(text = list(provider_error)),
    manifest,
    deputy_session_id = "deputy-session-async-error",
    stage = "dialogue",
    role = "moderator"
  )
  async_result <- await_tempest_promise(
    async_adapter$chat_async("Fail safely")
  )
  expect_s3_class(async_result$error, "tempest_deputy_adapter_error")
  expect_identical(
    conditionMessage(async_result$error),
    "Deputy-backed chat execution failed."
  )
  expect_null(async_result$error$parent)
  expect_no_match(conditionMessage(async_result$error), secret, fixed = TRUE)

  recording_adapter <- tempest:::tempest_deputy_chat_adapter(
    fake_chat(text = list("Unrecorded sync", "Unrecorded async")),
    manifest,
    deputy_session_id = "deputy-session-recording-error",
    stage = "dialogue",
    role = "moderator",
    on_run = function(trace) stop(secret)
  )
  recording_error <- tryCatch(
    recording_adapter$chat("Complete but fail recording"),
    error = identity
  )
  expect_s3_class(recording_error, "tempest_deputy_adapter_error")
  expect_null(recording_adapter$last_execution)
  async_recording <- await_tempest_promise(
    recording_adapter$chat_async("Complete but fail recording")
  )
  expect_s3_class(async_recording$error, "tempest_deputy_adapter_error")
  expect_null(recording_adapter$last_execution)
})

test_that("terminal stream errors settle without issuing completions", {
  skip_if_not_installed("later")
  skip_if_not_installed("promises")

  terminal_chat <- function(async = FALSE) {
    chat <- fake_chat()
    chat$stream <- function(...) {
      coro::generator(function() {
        coro::yield(ellmer::ContentText("Partial response"))
        stop("private provider failure")
      })()
    }
    chat$stream_async <- function(...) {
      coro::async_generator(function() {
        coro::yield(ellmer::ContentText("Partial response"))
        stop("private provider failure")
      })()
    }
    chat$clone <- function() chat
    chat
  }
  manifest <- tempest_research_manifest(
    "deputy-adapter-terminal-errors",
    mode = "costorm",
    config = tempest_config()
  )
  starts <- list()
  terminals <- list()
  completions <- list()
  callbacks <- list(
    on_start = function(pending_run) {
      starts[[length(starts) + 1L]] <<- pending_run
    },
    on_terminal = function(terminal) {
      terminals[[length(terminals) + 1L]] <<- terminal
    },
    on_completion = function(completion) {
      completions[[length(completions) + 1L]] <<- completion
    }
  )
  make_adapter <- function(chat, session_id) {
    tempest:::tempest_deputy_chat_adapter(
      chat,
      manifest,
      deputy_session_id = session_id,
      stage = "dialogue",
      role = "moderator",
      on_start = callbacks$on_start,
      on_terminal = callbacks$on_terminal,
      on_completion = callbacks$on_completion
    )
  }
  sync <- make_adapter(
    terminal_chat(),
    "deputy-session-terminal-sync"
  )
  async <- make_adapter(
    terminal_chat(async = TRUE),
    "deputy-session-terminal-async"
  )

  sync_error <- tryCatch(sync$chat("Fail after sync output"), error = identity)
  async_result <- await_tempest_promise(
    async$chat_async("Fail after async output")
  )

  expect_s3_class(sync_error, "tempest_deputy_adapter_error")
  expect_s3_class(async_result$error, "tempest_deputy_adapter_error")
  expect_length(starts, 2L)
  expect_length(terminals, 2L)
  expect_length(completions, 0L)
  expect_identical(
    vapply(terminals, \(terminal) terminal$completion_id, character(1)),
    vapply(starts, `[[`, character(1), "completion_id")
  )
  expect_identical(
    vapply(
      terminals,
      \(terminal) terminal$deputy_execution$status,
      character(1)
    ),
    rep("error", 2L)
  )
  expect_identical(
    vapply(
      terminals,
      \(terminal) terminal$deputy_execution$completion_disposition,
      character(1)
    ),
    rep("terminal", 2L)
  )
})

test_that("cancellation interrupts the active Deputy run", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  chat <- fake_chat(text = list(c("First chunk", "ignored chunk")))
  manifest <- tempest_research_manifest(
    "deputy-adapter-cancel",
    mode = "costorm",
    config = tempest_config()
  )
  traces <- list()
  terminals <- list()
  completions <- list()
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-cancel",
    stage = "dialogue",
    role = "moderator",
    on_run = function(trace) {
      traces[[length(traces) + 1L]] <<- trace
      invisible(trace)
    },
    on_terminal = function(terminal) {
      terminals[[length(terminals) + 1L]] <<- terminal
      invisible(terminal)
    },
    on_completion = function(completion) {
      completions[[length(completions) + 1L]] <<- completion
      invisible(completion)
    }
  )
  stream <- adapter$stream_async("Start a cancellable response")
  completion_id <- tempest:::tempest_agent_completion_id(stream)

  first <- await_tempest_promise(stream())
  expect_null(first$error)
  expect_s3_class(first$value, "ellmer::ContentText")
  expect_identical(first$value@text, "First chunk")
  expect_identical(adapter$cancel(), TRUE)
  terminal_error <- tryCatch(
    {
      terminal <- await_tempest_promise(stream())
      terminal$error
    },
    error = identity
  )

  expect_s3_class(terminal_error, "tempest_deputy_adapter_error")
  expect_identical(traces[[1L]]$status, "interrupted")
  expect_length(terminals, 1L)
  expect_length(completions, 0L)
  expect_identical(terminals[[1L]]$completion_id, completion_id)
  expect_identical(terminals[[1L]]$deputy_execution, traces[[1L]])
})

test_that("adapter identity and execution references never expose Agent", {
  chat <- fake_chat(text = list("Serializable response"))
  manifest <- tempest_research_manifest(
    "deputy-adapter-identity",
    mode = "costorm",
    config = tempest_config()
  )
  first <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-identity",
    stage = "dialogue",
    role = "moderator"
  )
  second <- tempest:::tempest_deputy_chat_adapter(
    fake_chat(),
    manifest,
    deputy_session_id = "deputy-session-identity",
    stage = "dialogue",
    role = "moderator"
  )

  identity <- tempest:::tempest_deputy_chat_identity(first)
  expect_identical(
    identity$agent_id,
    tempest:::tempest_deputy_chat_identity(second)$agent_id
  )
  expect_identical(identity$deputy_session_id, "deputy-session-identity")
  expect_identical(
    first$session_id(),
    identity$deputy_session_id
  )
  expect_identical("agent" %in% names(identity), FALSE)
  expect_identical(
    unserialize(serialize(identity, NULL)),
    identity
  )
  expect_no_match(
    jsonlite::toJSON(identity, auto_unbox = TRUE, null = "null"),
    "R6Class|AgentGenerator|<Agent>",
    perl = TRUE
  )

  first$chat("Record a terminal reference")
  execution_error <- tryCatch(
    tempest:::tempest_deputy_chat_last_execution(first),
    error = function(error) error
  )
  expect_s3_class(execution_error, "tempest_deputy_adapter_error")
})

test_that("sync, async, and stream transports carry exact completion IDs", {
  skip_if_not_installed("later")
  skip_if_not_installed("promises")

  chat <- fake_chat(
    text = list(
      "Same response.",
      "Same response.",
      c("Same ", "response.")
    )
  )
  manifest <- tempest_research_manifest(
    "deputy-adapter-completions",
    mode = "costorm",
    config = tempest_config()
  )
  starts <- list()
  completions <- list()
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-completions",
    agent_id = "tempest-agent-completions",
    stage = "dialogue",
    role = "moderator",
    on_start = function(pending_run) {
      starts[[length(starts) + 1L]] <<- pending_run
      invisible(pending_run)
    },
    on_completion = function(completion) {
      completions[[length(completions) + 1L]] <<- completion
      invisible(completion)
    }
  )

  sync <- adapter$chat(
    enc2utf8("Exact sync prompt — 🧪"),
    run_context = list(correlation_id = "completion-sync")
  )
  async <- await_tempest_promise(adapter$chat_async(
    enc2utf8("Exact async prompt — 東京"),
    run_context = list(correlation_id = "completion-async")
  ))
  stream <- adapter$stream_async(
    enc2utf8("Exact stream prompt — café"),
    run_context = list(correlation_id = "completion-stream")
  )
  streamed <- await_tempest_promise(coro::async(function() {
    text <- character()
    repeat {
      content <- stream()
      if (promises::is.promising(content)) {
        content <- coro::await(content)
      }
      if (coro::is_exhausted(content)) {
        break
      }
      text <- c(text, content@text)
    }
    paste(text, collapse = "")
  })())

  expect_null(async$error)
  expect_null(streamed$error)
  expect_identical(as.character(sync), "Same response.")
  expect_identical(as.character(async$value), "Same response.")
  expect_identical(streamed$value, "Same response.")
  ids <- c(
    tempest:::tempest_agent_completion_id(sync),
    tempest:::tempest_agent_completion_id(async$value),
    tempest:::tempest_agent_completion_id(stream)
  )
  expect_length(unique(ids), 3L)
  expect_all_true(vapply(
    ids,
    tempest:::tempest_opaque_identifier_valid,
    logical(1)
  ))
  expect_length(starts, 3L)
  expect_length(completions, 3L)
  expect_identical(
    vapply(starts, `[[`, character(1), "completion_id"),
    ids
  )
  expect_identical(
    vapply(completions, `[[`, character(1), "completion_id"),
    ids
  )
  expect_identical(
    vapply(completions, `[[`, character(1), "response"),
    rep("Same response.", 3L)
  )
  expect_identical(
    vapply(completions, `[[`, character(1), "prompt"),
    c(
      enc2utf8("Exact sync prompt — 🧪"),
      enc2utf8("Exact async prompt — 東京"),
      enc2utf8("Exact stream prompt — café")
    )
  )
  expect_identical(
    vapply(
      completions,
      \(completion) ellmer::contents_markdown(completion$provider_turn),
      character(1)
    ),
    rep("Same response.", 3L)
  )
  expect_identical(
    vapply(
      completions,
      \(completion) completion$deputy_execution$correlation_id,
      character(1)
    ),
    c("completion-sync", "completion-async", "completion-stream")
  )
  expect_all_false(vapply(
    completions,
    function(completion) {
      any(
        c(
          "prompt",
          "response",
          "provider_turn",
          "completion_id"
        ) %in%
          names(completion$deputy_execution)
      )
    },
    logical(1)
  ))
  identity_json <- tempest:::tempest_research_manifest_canonical_json(list(
    pending = starts,
    traces = lapply(completions, `[[`, "deputy_execution")
  ))
  expect_no_match(identity_json, "Same response.", fixed = TRUE)
  expect_no_match(identity_json, "provider_turn", fixed = TRUE)
  expect_null(adapter$last_execution)
  expect_null(adapter$.tempest_deputy_last_execution)
  last_execution_error <- tryCatch(
    tempest:::tempest_deputy_chat_last_execution(adapter),
    error = identity
  )
  expect_s3_class(
    last_execution_error,
    "tempest_deputy_adapter_error"
  )
})

test_that("all transports discard stale provider turns", {
  skip_if_not_installed("later")
  skip_if_not_installed("promises")

  response <- "Same rendered response."
  stale_turn <- ellmer::AssistantTurn(
    contents = list(ellmer::ContentText(response)),
    json = list(
      output = list(list(
        type = "message",
        content = list(list(
          type = "output_text",
          text = response,
          annotations = list(list(
            type = "url_citation",
            title = "Stale source",
            url = "https://example.org/stale-source"
          ))
        ))
      ))
    )
  )
  chat <- fake_chat(text = rep(list(response), 3L))
  chat$set_turns(list(stale_turn))
  chat$last_turn <- function(role = "assistant") stale_turn
  manifest <- tempest_research_manifest(
    "deputy-adapter-stale-turn",
    mode = "costorm",
    config = tempest_config()
  )
  completions <- list()
  terminals <- list()
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-stale-turn",
    stage = "dialogue",
    role = "moderator",
    on_completion = function(completion) {
      completions[[length(completions) + 1L]] <<- completion
    },
    on_terminal = function(terminal) {
      terminals[[length(terminals) + 1L]] <<- terminal
    }
  )

  sync_error <- tryCatch(
    adapter$chat("Reject stale sync turn."),
    error = identity
  )
  async_result <- await_tempest_promise(
    adapter$chat_async("Reject stale async turn.")
  )
  stream <- adapter$stream_async("Reject stale streaming turn.")
  stream_result <- await_tempest_promise(coro::async(function() {
    repeat {
      content <- stream()
      if (promises::is.promising(content)) {
        content <- coro::await(content)
      }
      if (coro::is_exhausted(content)) {
        break
      }
    }
  })())

  expect_s3_class(sync_error, "tempest_agent_completion_binding_error")
  expect_s3_class(
    async_result$error,
    "tempest_agent_completion_binding_error"
  )
  expect_s3_class(
    stream_result$error,
    "tempest_agent_completion_binding_error"
  )
  expect_length(completions, 0L)
  expect_length(terminals, 3L)
  expect_identical(
    vapply(terminals, `[[`, character(1), "disposition"),
    rep("discarded", 3L)
  )
  expect_identical(
    vapply(
      terminals,
      \(terminal) terminal$deputy_execution$status,
      character(1)
    ),
    rep("complete", 3L)
  )
  expect_identical(
    vapply(
      terminals,
      \(terminal) terminal$deputy_execution$completion_disposition,
      character(1)
    ),
    rep("discarded", 3L)
  )
})

test_that("unified Deputy stop reasons and dispositions cover limits and wrap-up", {
  statuses <- tempest:::tempest_deputy_terminal_statuses()
  expect_all_true(
    c("time_limit", "wrap_up_requested", "tool_loop", "cost_unavailable") %in%
      statuses
  )
  for (status in c(
    "time_limit",
    "wrap_up_requested",
    "tool_loop",
    "cost_unavailable"
  )) {
    expect_identical(tempest:::tempest_deputy_adapter_status(status), status)
  }
  expect_identical(
    tempest:::tempest_deputy_status_disposition_valid(
      "request_limit",
      "issued"
    ),
    TRUE
  )
  expect_identical(
    tempest:::tempest_deputy_status_disposition_valid("time_limit", "issued"),
    TRUE
  )
  expect_identical(
    tempest:::tempest_deputy_status_disposition_valid(
      "wrap_up_requested",
      "issued"
    ),
    TRUE
  )
  expect_identical(
    tempest:::tempest_deputy_status_disposition_valid("cost_limit", "issued"),
    FALSE
  )
  expect_identical(
    tempest:::tempest_deputy_status_disposition_valid("cost_limit", "terminal"),
    TRUE
  )
  expect_identical(
    tempest:::tempest_deputy_status_disposition_valid(
      "cost_unavailable",
      "terminal"
    ),
    TRUE
  )
  expect_identical(
    tempest:::tempest_deputy_status_disposition_valid("interrupted", "issued"),
    FALSE
  )

  trace <- tempest:::tempest_agent_completion_trace(list(
    trace_type = "deputy_run",
    trace_id = "run-wrapup-1",
    deputy_run_id = "run-wrapup-1",
    deputy_session_id = "session-wrapup-1",
    agent_id = "agent-wrapup-1",
    status = "time_limit",
    completion_disposition = "issued",
    stage = "warmup",
    role = "expert",
    expert_id = "expert.a",
    correlation_id = "corr-wrapup-1"
  ))
  expect_identical(trace$status, "time_limit")
  expect_identical(trace$completion_disposition, "issued")
  expect_identical(tempest:::tempest_deputy_trace_answered(trace), TRUE)
})

test_that("adapter sets conversation_id, filters ContentRunInstruction, and preserves stream_result", {
  skip_if_not_installed("later")
  skip_if_not_installed("promises")
  chat <- fake_chat(text = list("Streamed synthesis."))
  manifest <- tempest_research_manifest(
    "deputy-adapter-conv-id",
    mode = "costorm",
    config = tempest_config()
  )
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-conv-id",
    stage = "dialogue",
    role = "moderator"
  )

  expect_identical(adapter$conversation_id, manifest@research_run_id)
  expect_identical(
    tempest:::tempest_deputy_adapter_prompt(list(
      list(
        deputy::ContentRunInstruction("Answer with what you have."),
        ellmer::ContentText("Synthesize the evidence.")
      )
    )),
    "Synthesize the evidence."
  )
  turn <- ellmer::AssistantTurn(list(
    deputy::ContentRunInstruction("Internal instruction"),
    ellmer::ContentText("Visible answer.")
  ))
  expect_identical(
    tempest:::tempest_agent_completion_response_from_turn(turn),
    "Visible answer."
  )

  stream <- adapter$stream_async("Check stream result.")
  drained <- await_tempest_promise(coro::async(function() {
    repeat {
      chunk <- stream()
      if (promises::is.promising(chunk)) {
        chunk <- coro::await(chunk)
      }
      if (coro::is_exhausted(chunk)) {
        break
      }
    }
    deputy::stream_result(stream)
  })())
  expect_null(drained$error)
  expect_s7_class(drained$value, deputy::AgentResult)
  expect_identical(drained$value$response, "Streamed synthesis.")
})

test_that("wrap-up completions succeed, emit PostModelRequest usage, and hard limits fail", {
  make_request_chat <- function(wrap_up_on_tool = FALSE, adapter_box = NULL) {
    base <- fake_chat()
    state <- new.env(parent = emptyenv())
    state$request_start_cbs <- list()
    state$request_end_cbs <- list()
    state$round <- 0L
    state$tokens <- data.frame(
      input = numeric(),
      output = numeric(),
      cached_input = numeric(),
      cost = numeric()
    )
    base$on_request_start <- function(cb) {
      id <- length(state$request_start_cbs) + 1L
      state$request_start_cbs[[id]] <- cb
      function() invisible(NULL)
    }
    base$on_request_end <- function(cb) {
      id <- length(state$request_end_cbs) + 1L
      state$request_end_cbs[[id]] <- cb
      function() invisible(NULL)
    }
    base$get_tokens <- function() state$tokens
    record_turn_tokens <- function(turn) {
      state$tokens <- rbind(
        state$tokens,
        data.frame(
          input = turn@tokens[[1L]],
          output = turn@tokens[[2L]],
          cached_input = turn@tokens[[3L]],
          cost = turn@cost
        )
      )
    }
    base$stream_async <- function(
      prompt = NULL,
      stream = c("text", "content"),
      controller = NULL
    ) {
      stream <- match.arg(stream)
      state$round <- state$round + 1L
      round <- state$round
      coro::async_generator(function() {
        turns <- base$get_turns()
        if (
          !is.null(prompt) &&
            !S7::S7_inherits(prompt, deputy::ContentRunInstruction)
        ) {
          turns <- c(
            turns,
            list(ellmer::UserTurn(list(ellmer::ContentText(paste(
              as.character(prompt),
              collapse = ""
            )))))
          )
          base$set_turns(turns)
        }
        for (cb in state$request_start_cbs) {
          coro::await(cb(turns))
        }
        callbacks <- base$.callbacks()
        if (round == 1L) {
          tool <- base$get_tools()[["lookup_fact"]]
          request <- ellmer::ContentToolRequest(
            id = "call-1",
            name = "lookup_fact",
            arguments = list(topic = "batteries"),
            tool = tool
          )
          coro::yield(request)
          a_turn <- ellmer::AssistantTurn(
            list(request),
            tokens = c(input = 100, output = 40, cached_input = 0),
            cost = 0
          )
          record_turn_tokens(a_turn)
          base$set_turns(c(base$get_turns(), list(a_turn)))
          for (cb in state$request_end_cbs) {
            cb(a_turn)
          }
          res <- tryCatch(
            {
              callbacks$on_tool_request(request)
              if (isTRUE(wrap_up_on_tool) && !is.null(adapter_box$adapter)) {
                adapter_box$adapter$request_wrap_up("user_requested")
              }
              val <- tool(topic = "batteries")
              r0 <- ellmer::ContentToolResult(value = val, request = request)
              callbacks$on_tool_result(r0)
              r0
            },
            error = function(e) {
              r0 <- ellmer::ContentToolResult(error = e, request = request)
              callbacks$on_tool_result(r0)
              r0
            }
          )
          base$set_turns(c(base$get_turns(), list(ellmer::UserTurn(list(res)))))
          coro::yield(res)
          if (isTRUE(wrap_up_on_tool)) {
            for (cb in state$request_start_cbs) {
              coro::await(cb(base$get_turns()))
            }
          }
          return(coro::exhausted())
        }
        txt <- ellmer::ContentText("Wrapped-up synthesis.")
        a_turn <- ellmer::AssistantTurn(
          list(txt),
          tokens = c(input = 120, output = 60, cached_input = 0),
          cost = 0
        )
        record_turn_tokens(a_turn)
        base$set_turns(c(base$get_turns(), list(a_turn)))
        for (cb in state$request_end_cbs) {
          cb(a_turn)
        }
        coro::yield(txt)
        coro::exhausted()
      })()
    }
    base
  }

  manifest <- tempest_research_manifest(
    "deputy-adapter-wrapup",
    mode = "costorm",
    config = tempest_config()
  )
  tool <- ellmer::tool(
    function(topic) paste("evidence for", topic),
    "Lookup a fact.",
    arguments = list(topic = ellmer::type_string()),
    name = "lookup_fact",
    annotations = ellmer::tool_annotations(read_only_hint = TRUE)
  )

  # 1. Limit wrap-up (max_requests = 1, on_exceed = "wrap_up")
  wrap_chat <- make_request_chat()
  wrap_chat$register_tool(tool)
  completions <- list()
  usage_snapshots <- list()
  wrap_adapter <- tempest:::tempest_deputy_chat_adapter(
    wrap_chat,
    manifest,
    deputy_session_id = "deputy-session-wrapup-limit",
    stage = "dialogue",
    role = "moderator",
    max_requests = 1L,
    on_exceed = "wrap_up",
    on_completion = function(c) completions[[length(completions) + 1L]] <<- c,
    on_usage = function(u) {
      usage_snapshots[[length(usage_snapshots) + 1L]] <<- u
    }
  )

  answer <- wrap_adapter$chat("Compare batteries.")
  expect_identical(as.character(answer), "Wrapped-up synthesis.")
  expect_length(completions, 1L)
  expect_identical(completions[[1L]]$deputy_execution$status, "request_limit")
  expect_identical(
    completions[[1L]]$deputy_execution$completion_disposition,
    "issued"
  )
  expect_identical(
    tempest:::tempest_deputy_trace_answered(completions[[1L]]$deputy_execution),
    TRUE
  )
  expect_all_true(length(usage_snapshots) >= 1L)
  live <- tempest:::tempest_deputy_chat_usage(wrap_adapter)
  expect_identical(live$deputy_session_id, "deputy-session-wrapup-limit")
  expect_identical(live$stage, "dialogue")
  expect_identical(live$role, "moderator")
  expect_all_true(live$requests >= 1L)
  expect_all_true(live$total_tokens > 0)

  # 2. Host-requested wrap-up ($request_wrap_up)
  box <- new.env(parent = emptyenv())
  host_chat <- make_request_chat(wrap_up_on_tool = TRUE, adapter_box = box)
  host_chat$register_tool(tool)
  host_completions <- list()
  host_adapter <- tempest:::tempest_deputy_chat_adapter(
    host_chat,
    manifest,
    deputy_session_id = "deputy-session-wrapup-host",
    stage = "dialogue",
    role = "moderator",
    max_requests = 5L,
    on_exceed = "wrap_up",
    on_completion = function(c) {
      host_completions[[length(host_completions) + 1L]] <<- c
    }
  )
  box$adapter <- host_adapter
  host_answer <- host_adapter$chat("Gather facts.")
  expect_identical(as.character(host_answer), "Wrapped-up synthesis.")
  expect_identical(
    host_completions[[1L]]$deputy_execution$status,
    "wrap_up_requested"
  )
  expect_identical(
    host_completions[[1L]]$deputy_execution$completion_disposition,
    "issued"
  )

  # 3. Hard limit stop (on_exceed = "stop") still rejects
  stop_chat <- make_request_chat()
  stop_chat$register_tool(tool)
  terminals <- list()
  stop_adapter <- tempest:::tempest_deputy_chat_adapter(
    stop_chat,
    manifest,
    deputy_session_id = "deputy-session-stop-limit",
    stage = "dialogue",
    role = "moderator",
    max_requests = 1L,
    on_exceed = "stop",
    on_terminal = function(t) terminals[[length(terminals) + 1L]] <<- t
  )
  err <- tryCatch(stop_adapter$chat("Hit hard limit."), error = identity)
  expect_s3_class(err, "tempest_deputy_adapter_error")
  expect_identical(terminals[[1L]]$deputy_execution$status, "request_limit")
  expect_identical(
    terminals[[1L]]$deputy_execution$completion_disposition,
    "terminal"
  )
})

test_that("microcompact preserves turn boundaries and offloaded tool results restore", {
  large_url <- "https://example.org/offloaded-paper"
  large_text <- paste(rep("evidence payload text", 20L), collapse = " ")
  offload_tool <- ellmer::tool(
    function(q) {
      list(
        url = large_url,
        title = "Offloaded Study",
        content = large_text
      )
    },
    "Search offloaded source.",
    arguments = list(q = ellmer::type_string()),
    name = "web_search",
    annotations = ellmer::tool_annotations(read_only_hint = TRUE)
  )

  chat <- fake_chat(text = list("Follow-up answer."))
  state <- new.env(parent = emptyenv())
  state$round <- 0L
  base_stream <- chat$stream
  chat$stream <- function(
    prompt = NULL,
    stream = c("text", "content"),
    controller = NULL
  ) {
    state$round <- state$round + 1L
    if (state$round == 1L) {
      tool <- chat$get_tools()[["web_search"]]
      request <- ellmer::ContentToolRequest(
        id = "offload-call-1",
        name = "web_search",
        arguments = list(q = "grid"),
        tool = tool
      )
      callbacks <- chat$.callbacks()
      step <- 0L
      return(function() {
        step <<- step + 1L
        if (step == 1L) {
          chat$set_turns(c(
            chat$get_turns(),
            list(
              ellmer::UserTurn(list(ellmer::ContentText(paste(
                as.character(prompt),
                collapse = ""
              )))),
              ellmer::AssistantTurn(list(request))
            )
          ))
          return(request)
        }
        if (step == 2L) {
          callbacks$on_tool_request(request)
          val <- tool(q = "grid")
          res <- ellmer::ContentToolResult(value = val, request = request)
          callbacks$on_tool_result(res)
          chat$set_turns(c(
            chat$get_turns(),
            list(
              ellmer::UserTurn(list(res)),
              ellmer::AssistantTurn(list(ellmer::ContentText(
                "First offloaded answer."
              )))
            )
          ))
          return(res)
        }
        if (step == 3L) {
          return(ellmer::ContentText("First offloaded answer."))
        }
        coro::exhausted()
      })
    }
    base_stream(prompt = prompt, stream = stream, controller = controller)
  }
  base_stream_async <- chat$stream_async
  chat$stream_async <- function(
    prompt = NULL,
    stream = c("text", "content"),
    controller = NULL
  ) {
    stream <- match.arg(stream)
    if (state$round == 0L) {
      src <- chat$stream(
        prompt = prompt,
        stream = stream,
        controller = controller
      )
      return(coro::async_generator(function() {
        repeat {
          chunk <- src()
          if (coro::is_exhausted(chunk)) {
            break
          }
          coro::yield(chunk)
        }
        coro::exhausted()
      })())
    }
    base_stream_async(prompt = prompt, stream = stream, controller = controller)
  }
  chat$register_tool(offload_tool)

  manifest <- tempest_research_manifest(
    "deputy-adapter-offload",
    mode = "costorm",
    config = tempest_config()
  )
  adapter <- tempest:::tempest_deputy_chat_adapter(
    chat,
    manifest,
    deputy_session_id = "deputy-session-offload",
    stage = "dialogue",
    role = "expert",
    context_policy = deputy::ContextPolicy(
      max_tokens = NULL,
      max_tool_result_bytes = 128L
    )
  )

  expect_identical(
    as.character(adapter$chat("First turn.")),
    "First offloaded answer."
  )
  turns <- adapter$get_turns(activity = FALSE, notes = FALSE)
  tool_user_turn <- Filter(
    \(t) {
      inherits(t, "ellmer::UserTurn") &&
        any(vapply(
          t@contents,
          inherits,
          logical(1),
          "ellmer::ContentToolResult"
        ))
    },
    turns
  )[[1L]]
  offloaded_result <- tool_user_turn@contents[[1L]]
  expect_type(deputy::tool_result_reference(offloaded_result), "character")
  restored_result <- adapter$restore_tool_result(offloaded_result)
  expect_identical(restored_result@value$url, large_url)

  ws <- tempest_research_workspace()
  restore_stub <- list(
    restore_tool_result = function(content) {
      content@value <- ellmer::ContentToolResponseFetch(
        url = restored_result@value$url,
        status = NULL,
        extra = list(
          title = restored_result@value$title,
          content = restored_result@value$content
        )
      )
      content
    }
  )
  harvested <- tempest:::tempest_harvest_native_sources_from_turn(
    tool_user_turn,
    ws,
    agent = restore_stub
  )
  expect_identical(harvested, tempest_source_id(large_url))

  compacted <- adapter$microcompact(keep_last = 0L)
  expect_all_true(compacted$cleared >= 1L)
  expect_identical(
    as.character(adapter$chat("Second turn.")),
    "Follow-up answer."
  )
  expect_no_error(adapter$clear_tool_results())
})
