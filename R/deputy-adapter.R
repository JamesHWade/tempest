# Internal Deputy-backed Chat boundary

tempest_deputy_adapter_error <- function(parent = NULL) {
  tempest_abort(
    "Deputy-backed chat execution failed.",
    class = c("tempest_deputy_adapter_error", "tempest_error"),
    parent = parent
  )
}

tempest_deputy_adapter_guard <- function(expr) {
  tryCatch(
    expr,
    error = function(error) {
      if (
        inherits(error, "tempest_deputy_adapter_error") ||
          inherits(error, "tempest_agent_completion_error")
      ) {
        stop(error)
      }
      parent <- if (tempest_condition_chain_sensitive(error)) {
        tempest_condition_safe_summary(error)
      } else {
        error
      }
      tempest_deputy_adapter_error(parent = parent)
    }
  )
}

tempest_deputy_adapter_tool_names <- function(chat) {
  tools <- chat$get_tools()
  if (!is.list(tools)) {
    tempest_deputy_adapter_error()
  }
  supplied_names <- names(tools) %||% rep("", length(tools))
  tool_names <- vapply(
    seq_along(tools),
    function(index) {
      name <- supplied_names[[index]]
      if (!nzchar(name)) {
        name <- tryCatch(
          tools[[index]]@name,
          error = function(error) ""
        )
      }
      if (
        length(name) != 1L ||
          is.na(name) ||
          !nzchar(trimws(name))
      ) {
        tempest_deputy_adapter_error()
      }
      trimws(name)
    },
    character(1)
  )
  if (anyDuplicated(tool_names)) {
    tempest_deputy_adapter_error()
  }
  sort(tool_names, method = "radix")
}

tempest_deputy_adapter_prepare_tools <- function(chat) {
  tools <- chat$get_tools()
  executable <- vapply(
    tools,
    function(tool) inherits(tool, "ellmer::ToolDef"),
    logical(1)
  )
  native_tools <- tools[!executable]
  if (length(native_tools) > 0L) {
    chat$set_tools(tools[executable])
  }
  native_tools
}

tempest_deputy_adapter_agent_id <- function(run_context) {
  canonical <- tempest_research_manifest_canonical_json(run_context)
  paste0(
    "tempest-agent-",
    substr(
      digest::digest(canonical, algo = "sha256", serialize = FALSE),
      1L,
      32L
    )
  )
}

tempest_deputy_adapter_permissions <- function(tool_allowlist) {
  deputy::Permissions(
    mode = "standard",
    file_read = FALSE,
    file_write = FALSE,
    bash = FALSE,
    r_code = FALSE,
    web = TRUE,
    install_packages = FALSE,
    tool_allowlist = tool_allowlist
  )
}

tempest_deputy_adapter_permission_reference <- function(permissions) {
  list(
    bash = permissions$bash,
    file_read = permissions$file_read,
    file_write = permissions$file_write,
    install_packages = permissions$install_packages,
    mode = permissions$mode,
    r_code = permissions$r_code,
    tool_allowlist = permissions$tool_allowlist %||% character(),
    web = permissions$web
  )
}

tempest_deputy_terminal_statuses <- function() {
  c(
    "abandoned",
    "complete",
    "cost_limit",
    "cost_unavailable",
    "error",
    "hook_requested_stop",
    "input_token_limit",
    "interrupted",
    "output_token_limit",
    "provider_error",
    "request_limit",
    "time_limit",
    "tool_call_limit",
    "tool_loop",
    "total_token_limit",
    "wrap_up_requested"
  )
}

tempest_deputy_wrap_up_statuses <- function() {
  c(
    "request_limit",
    "tool_call_limit",
    "time_limit",
    "tool_loop",
    "wrap_up_requested"
  )
}

tempest_deputy_answerable_statuses <- function() {
  c("complete", tempest_deputy_wrap_up_statuses())
}

tempest_deputy_status_disposition_valid <- function(status, disposition) {
  if (
    !rlang::is_string(status) ||
      !status %in% tempest_deputy_terminal_statuses() ||
      !rlang::is_string(disposition) ||
      !disposition %in% c("issued", "discarded", "terminal")
  ) {
    return(FALSE)
  }
  if (identical(status, "complete")) {
    return(disposition %in% c("issued", "discarded"))
  }
  if (status %in% tempest_deputy_wrap_up_statuses()) {
    return(disposition %in% c("issued", "discarded", "terminal"))
  }
  identical(disposition, "terminal")
}

tempest_deputy_trace_answered <- function(trace) {
  is.list(trace) &&
    rlang::is_string(trace$status) &&
    trace$status %in% tempest_deputy_answerable_statuses() &&
    identical(trace$completion_disposition %||% NULL, "issued")
}

tempest_deputy_adapter_is_run_instruction <- function(content) {
  inherits(content, "deputy::ContentRunInstruction") ||
    inherits(content, "ContentRunInstruction")
}

tempest_deputy_adapter_status <- function(reason) {
  allowed <- tempest_deputy_terminal_statuses()
  if (
    !is.character(reason) ||
      length(reason) != 1L ||
      is.na(reason) ||
      !reason %in% allowed
  ) {
    return("error")
  }
  reason
}

tempest_deputy_adapter_trace <- function(
  reason,
  context,
  fallback_context,
  deputy_session_id,
  agent_id
) {
  run_context <- context$run_context %||% fallback_context
  trace <- list(
    trace_id = context$run_id,
    trace_type = "deputy_run",
    stage = run_context$stage,
    role = run_context$role,
    status = tempest_deputy_adapter_status(reason),
    deputy_run_id = context$run_id,
    deputy_session_id = deputy_session_id,
    agent_id = context$agent_id %||% agent_id
  )
  if (!is.null(run_context$expert_id)) {
    trace$expert_id <- run_context$expert_id
  }
  if (!is.null(run_context$correlation_id)) {
    trace$correlation_id <- run_context$correlation_id
  }
  tempest_research_manifest_canonical_value(trace, "terminal_deputy_trace")
}

tempest_deputy_adapter_pending_run <- function(
  context,
  fallback_context,
  deputy_session_id,
  agent_id,
  completion_id
) {
  run_context <- context$run_context %||% fallback_context
  pending <- list(
    agent_id = tempest_research_manifest_id(
      context$agent_id %||% agent_id,
      "pending_deputy_run$agent_id"
    ),
    completion_id = tempest_research_manifest_id(
      completion_id,
      "pending_deputy_run$completion_id"
    ),
    correlation_id = tempest_research_manifest_id(
      run_context$correlation_id,
      "pending_deputy_run$correlation_id"
    ),
    deputy_run_id = tempest_research_manifest_id(
      context$run_id,
      "pending_deputy_run$deputy_run_id"
    ),
    deputy_session_id = tempest_research_manifest_id(
      deputy_session_id,
      "pending_deputy_run$deputy_session_id"
    ),
    role = tempest_research_manifest_string(
      run_context$role,
      "pending_deputy_run$role"
    ),
    stage = tempest_research_manifest_string(
      run_context$stage,
      "pending_deputy_run$stage"
    )
  )
  if (!is.null(run_context$expert_id)) {
    pending$expert_id <- tempest_research_manifest_id(
      run_context$expert_id,
      "pending_deputy_run$expert_id"
    )
  }
  tempest_research_manifest_canonical_value(
    pending,
    "pending_deputy_run"
  )
}

tempest_deputy_adapter_run_context <- function(run_context) {
  if (is.null(run_context)) {
    run_context <- list()
  }
  if (
    !is.list(run_context) ||
      is.data.frame(run_context) ||
      (length(run_context) > 0L &&
        (is.null(names(run_context)) ||
          anyNA(names(run_context)) ||
          !all(nzchar(names(run_context))) ||
          anyDuplicated(names(run_context)) ||
          length(setdiff(
            names(run_context),
            c(
              "correlation_id",
              "role",
              "stage"
            )
          )) >
            0L))
  ) {
    tempest_deputy_adapter_error()
  }
  if (is.null(run_context$correlation_id)) {
    run_context$correlation_id <- tempest_uuid("deputy-correlation")
  } else {
    run_context$correlation_id <- tempest_research_manifest_id(
      run_context$correlation_id,
      "run_context$correlation_id"
    )
  }
  for (field in intersect(c("role", "stage"), names(run_context))) {
    run_context[[field]] <- tempest_research_manifest_string(
      run_context[[field]],
      paste0("run_context$", field)
    )
  }
  tempest_research_manifest_canonical_value(run_context, "run_context")
}

tempest_deputy_adapter_assert_terminal <- function(
  state,
  starts_before,
  terminals_before,
  completion_id,
  deputy_run_id = NULL
) {
  started <- identical(state$start_count, starts_before + 1L) &&
    !isTRUE(state$start_hook_failed) &&
    exists(completion_id, state$pending_runs, inherits = FALSE)
  terminal <- identical(state$terminal_count, terminals_before + 1L) &&
    !isTRUE(state$hook_failed) &&
    exists(completion_id, state$terminal_traces, inherits = FALSE)
  pending_run <- if (started) {
    get(completion_id, state$pending_runs, inherits = FALSE)
  } else {
    NULL
  }
  trace <- if (terminal) {
    get(completion_id, state$terminal_traces, inherits = FALSE)
  } else {
    NULL
  }
  if (
    started &&
      !is.null(deputy_run_id) &&
      !identical(pending_run$deputy_run_id, deputy_run_id)
  ) {
    started <- FALSE
  }
  if (
    terminal &&
      (!identical(trace$deputy_run_id, pending_run$deputy_run_id) ||
        (!is.null(deputy_run_id) &&
          !identical(trace$deputy_run_id, deputy_run_id)))
  ) {
    terminal <- FALSE
  }
  if (!started || !terminal) {
    tempest_deputy_adapter_error()
  }
  trace
}

tempest_deputy_adapter_content_text <- function(content) {
  if (is.character(content)) {
    return(paste(content, collapse = ""))
  }
  if (inherits(content, "ellmer::ContentText")) {
    return(content@text)
  }
  ""
}

tempest_deputy_adapter_turns <- function(value) {
  if (!is.list(value) || is.data.frame(value)) {
    tempest_agent_completion_binding_abort()
  }
  value
}

tempest_deputy_adapter_turn_boundary <- function(state) {
  turns <- tryCatch(
    {
      get_turns <- state$agent$get_turns
      if (all(c("activity", "notes") %in% names(formals(get_turns)))) {
        get_turns(activity = FALSE, notes = FALSE)
      } else {
        get_turns()
      }
    },
    error = function(error) NULL
  )
  tempest_deputy_adapter_turns(turns)
}

tempest_deputy_adapter_provider_turn <- function(
  state,
  turns_before,
  turns_after,
  response
) {
  turns_before <- tempest_deputy_adapter_turns(turns_before)
  turns_after <- tempest_deputy_adapter_turns(turns_after)
  before_count <- length(turns_before)
  advanced <- length(turns_after) > before_count
  preserved <- before_count == 0L ||
    identical(
      turns_after[seq_len(before_count)],
      turns_before
    )
  if (!advanced || !preserved) {
    tempest_agent_completion_binding_abort()
  }
  provider_turn <- utils::tail(turns_after, 1L)[[1L]]
  provider_turn <- tempest_agent_completion_provider_turn(provider_turn)
  selected_turn <- tryCatch(
    state$agent$last_turn(role = "assistant"),
    error = function(error) NULL
  )
  if (!identical(selected_turn, provider_turn)) {
    tempest_agent_completion_binding_abort()
  }
  response_matches <- tryCatch(
    tempest_agent_completion_response_matches_turn(response, provider_turn),
    error = function(error) FALSE
  )
  if (!isTRUE(response_matches)) {
    tempest_agent_completion_binding_abort()
  }
  provider_turn
}

tempest_deputy_adapter_cleanup <- function(state, completion_id) {
  deputy_run_id <- get0(
    completion_id,
    envir = state$completion_run_ids,
    inherits = FALSE
  )
  environments <- c(
    "completion_runs",
    "completion_run_ids",
    "pending_runs",
    "terminal_traces"
  )
  for (environment in environments) {
    target <- state[[environment]]
    if (exists(completion_id, target, inherits = FALSE)) {
      rm(list = completion_id, envir = target)
    }
  }
  if (
    !is.null(deputy_run_id) &&
      exists(deputy_run_id, state$run_completion_ids, inherits = FALSE)
  ) {
    rm(list = deputy_run_id, envir = state$run_completion_ids)
  }
  invisible(NULL)
}

tempest_deputy_adapter_settle_trace <- function(
  state,
  completion_id,
  starts_before,
  terminals_before,
  disposition,
  deputy_run_id = NULL
) {
  trace <- tempest_deputy_adapter_assert_terminal(
    state,
    starts_before,
    terminals_before,
    completion_id,
    deputy_run_id = deputy_run_id
  )
  disposition <- tempest_research_manifest_choice(
    disposition,
    "completion_disposition",
    c("issued", "discarded", "terminal")
  )
  status_valid <- tempest_deputy_status_disposition_valid(
    trace$status,
    disposition
  )
  if (!status_valid) {
    tempest_deputy_adapter_error()
  }
  trace$completion_disposition <- disposition
  trace <- trace[c(
    "agent_id",
    "completion_disposition",
    setdiff(names(trace), c("agent_id", "completion_disposition"))
  )]
  trace <- tempest_agent_completion_trace(trace)
  state$on_run(trace)
  trace
}

tempest_deputy_adapter_terminal_without_completion <- function(
  state,
  completion_id,
  starts_before,
  terminals_before,
  deputy_run_id = NULL
) {
  trace <- tempest_deputy_adapter_settle_trace(
    state,
    completion_id,
    starts_before,
    terminals_before,
    disposition = "terminal",
    deputy_run_id = deputy_run_id
  )
  state$on_terminal(list(
    completion_id = completion_id,
    deputy_execution = trace,
    disposition = "terminal"
  ))
  tempest_deputy_adapter_cleanup(state, completion_id)
  tempest_deputy_adapter_error()
}

tempest_deputy_adapter_ending_error <- function(ending) {
  reason <- NULL
  phase <- NULL
  cause <- NULL
  details <- list()

  if (S7::S7_inherits(ending, deputy::RunEndingCutOff)) {
    reason <- ending$finish_reason
    details$finish_reason <- reason
    message <- paste0(
      "Deputy provider cut off the answer (",
      reason,
      ")."
    )
  } else if (S7::S7_inherits(ending, deputy::RunEndingLimit)) {
    reason <- ending$reason
    details$reason <- reason
    details$field <- ending$field
    details$actual <- ending$actual
    details$limit <- ending$limit
    details$wrapped_up <- isTRUE(ending$wrapped_up)
    message <- if (identical(reason, "wrap_up_requested")) {
      "Deputy run ended after a wrap-up request."
    } else if (identical(reason, "time_limit")) {
      "Deputy run reached its time limit."
    } else {
      paste0("Deputy run reached the ", reason, " limit.")
    }
  } else if (S7::S7_inherits(ending, deputy::RunEndingStopped)) {
    reason <- ending$reason
    details$by <- ending$by
    details$reason <- reason
    message <- paste0("Deputy run was stopped by ", ending$by)
    if (!is.null(reason)) {
      message <- paste0(message, " (", reason, ")")
    }
    message <- paste0(message, ".")
  } else if (S7::S7_inherits(ending, deputy::RunEndingFailed)) {
    reason <- ending$reason
    phase <- ending$phase
    cause <- ending$error
    details$reason <- reason
    details$phase <- phase
    message <- paste0("Deputy run failed with reason ", reason)
    if (!is.null(phase)) {
      message <- paste0(message, " during ", phase)
    }
    message <- paste0(message, ".")
  } else {
    message <- "Deputy run ended without an answered result."
  }

  if (tempest_contract_sensitive_scalar(message)) {
    message <- "Deputy run ended without an answered result."
  }
  details <- lapply(details, function(value) {
    if (is.character(value) && tempest_contract_sensitive_scalar(value)) {
      return("[redacted]")
    }
    value
  })
  safe_reason <- if (
    is.character(reason) && tempest_contract_sensitive_scalar(reason)
  ) {
    "[redacted]"
  } else {
    reason
  }
  safe_phase <- if (
    is.character(phase) && tempest_contract_sensitive_scalar(phase)
  ) {
    "[redacted]"
  } else {
    phase
  }
  parent <- if (!is.null(cause)) {
    if (tempest_condition_chain_sensitive(cause)) {
      tempest_condition_safe_summary(cause)
    } else {
      cause
    }
  } else {
    NULL
  }
  ending_error <- rlang::error_cnd(
    "tempest_deputy_run_ending_error",
    message = message,
    ending_class = class(ending),
    reason = safe_reason,
    phase = safe_phase,
    details = details,
    parent = parent
  )
  tempest_deputy_adapter_error(parent = ending_error)
}

tempest_deputy_adapter_reject_ending <- function(
  state,
  completion_id,
  starts_before,
  terminals_before,
  trace,
  ending,
  deputy_run_id = NULL
) {
  disposition <- if (identical(trace$status, "complete")) {
    "discarded"
  } else {
    "terminal"
  }
  trace <- tempest_deputy_adapter_settle_trace(
    state,
    completion_id,
    starts_before,
    terminals_before,
    disposition = disposition,
    deputy_run_id = deputy_run_id
  )
  state$on_terminal(list(
    completion_id = completion_id,
    deputy_execution = trace,
    disposition = disposition
  ))
  tempest_deputy_adapter_cleanup(state, completion_id)
  stop(tempest_deputy_adapter_ending_error(ending))
}

tempest_deputy_adapter_discard_completion <- function(
  state,
  completion_id,
  starts_before,
  terminals_before,
  deputy_run_id = NULL
) {
  trace <- tempest_deputy_adapter_settle_trace(
    state,
    completion_id,
    starts_before,
    terminals_before,
    disposition = "discarded",
    deputy_run_id = deputy_run_id
  )
  state$on_terminal(list(
    completion_id = completion_id,
    deputy_execution = trace,
    disposition = "discarded"
  ))
  tempest_deputy_adapter_cleanup(state, completion_id)
  tempest_agent_completion_binding_abort()
}

tempest_deputy_adapter_complete <- function(
  state,
  completion_id,
  prompt,
  response,
  ending,
  starts_before,
  terminals_before,
  turns_before,
  turns_after,
  deputy_run_id = NULL
) {
  trace <- tempest_deputy_adapter_assert_terminal(
    state,
    starts_before,
    terminals_before,
    completion_id,
    deputy_run_id = deputy_run_id
  )
  wrapped_up_limit <- S7::S7_inherits(ending, deputy::RunEndingLimit) &&
    isTRUE(ending$wrapped_up)
  if (
    !S7::S7_inherits(ending, deputy::RunEndingAnswered) &&
      !wrapped_up_limit
  ) {
    return(tempest_deputy_adapter_reject_ending(
      state,
      completion_id,
      starts_before,
      terminals_before,
      trace,
      ending,
      deputy_run_id = deputy_run_id
    ))
  }
  status_ok <- if (wrapped_up_limit) {
    trace$status %in% tempest_deputy_wrap_up_statuses()
  } else {
    identical(trace$status, "complete")
  }
  if (!status_ok) {
    return(tempest_deputy_adapter_terminal_without_completion(
      state,
      completion_id,
      starts_before,
      terminals_before,
      deputy_run_id = deputy_run_id
    ))
  }
  prompt <- tempest_agent_completion_text(prompt)
  response <- tempest_agent_completion_text(response)
  provider_turn <- tryCatch(
    tempest_deputy_adapter_provider_turn(
      state,
      turns_before,
      turns_after,
      response
    ),
    error = function(error) {
      tempest_deputy_adapter_discard_completion(
        state,
        completion_id,
        starts_before,
        terminals_before,
        deputy_run_id = deputy_run_id
      )
    }
  )
  response <- tempest_agent_completion_response_from_turn(provider_turn)
  trace <- tempest_deputy_adapter_settle_trace(
    state,
    completion_id,
    starts_before,
    terminals_before,
    disposition = "issued",
    deputy_run_id = deputy_run_id
  )
  completion <- list(
    completion_id = completion_id,
    prompt = prompt,
    response = response,
    provider_turn = provider_turn,
    deputy_execution = trace
  )
  state$on_completion(completion)
  state$completion_count <- state$completion_count + 1L
  tagged <- tempest_agent_completion_tag(response, completion_id)
  tempest_deputy_adapter_cleanup(state, completion_id)
  tagged
}

tempest_deputy_adapter_prompt <- function(messages) {
  if (!is.list(messages) || length(messages) == 0L) {
    tempest_deputy_adapter_error()
  }
  if (length(messages) == 1L && inherits(messages[[1L]], "ellmer::Turn")) {
    turn <- messages[[1L]]
    contents <- tryCatch(turn@contents, error = function(error) list())
    contents <- Filter(
      Negate(tempest_deputy_adapter_is_run_instruction),
      contents
    )
    if (length(contents) == 0L) {
      return("")
    }
    turn@contents <- contents
    return(tempest_agent_completion_text(
      ellmer::contents_markdown(turn)
    ))
  }
  contents <- if (
    length(messages) == 1L &&
      is.list(messages[[1L]]) &&
      !is.data.frame(messages[[1L]])
  ) {
    messages[[1L]]
  } else {
    messages
  }
  contents <- Filter(
    Negate(tempest_deputy_adapter_is_run_instruction),
    contents
  )
  if (length(contents) == 0L) {
    return("")
  }
  contents <- lapply(contents, function(content) {
    if (is.character(content)) {
      return(ellmer::ContentText(paste(content, collapse = "")))
    }
    content
  })
  turn <- tryCatch(
    ellmer::UserTurn(contents),
    error = function(error) tempest_deputy_adapter_error()
  )
  tempest_agent_completion_text(ellmer::contents_markdown(turn))
}

tempest_deputy_adapter_begin <- function(state, messages, run_context) {
  run_context <- tempest_deputy_adapter_run_context(run_context)
  completion_id <- tempest_agent_completion_new_id(state$completion_registry)
  record <- list(
    completion_id = completion_id,
    prompt = tempest_deputy_adapter_prompt(messages),
    run_context = run_context,
    starts_before = state$start_count,
    terminals_before = state$terminal_count,
    turns_before = tempest_deputy_adapter_turn_boundary(state)
  )
  assign(completion_id, record, state$completion_runs)
  state$unstarted_completion_ids <- c(
    state$unstarted_completion_ids,
    completion_id
  )
  state$start_hook_failed <- FALSE
  state$hook_failed <- FALSE
  record
}

tempest_deputy_adapter_activate <- function(state, completion_id, expr) {
  previous <- state$active_completion_id
  state$active_completion_id <- completion_id
  on.exit(state$active_completion_id <- previous, add = TRUE)
  force(expr)
}

tempest_deputy_adapter_fail <- function(state, record) {
  deputy_run_id <- get0(
    record$completion_id,
    envir = state$completion_run_ids,
    inherits = FALSE
  )
  tryCatch(
    tempest_deputy_adapter_terminal_without_completion(
      state,
      record$completion_id,
      record$starts_before,
      record$terminals_before,
      deputy_run_id = deputy_run_id
    ),
    error = function(error) {
      tempest_deputy_adapter_cleanup(state, record$completion_id)
      stop(error)
    }
  )
}

tempest_deputy_adapter_finish <- function(state, record, response = NULL) {
  result <- state$agent$last_run()
  deputy_run_id <- get0(
    record$completion_id,
    envir = state$completion_run_ids,
    inherits = FALSE
  )
  if (
    is.null(result) ||
      is.null(deputy_run_id) ||
      !identical(result$run_id, deputy_run_id)
  ) {
    return(tempest_deputy_adapter_fail(state, record))
  }
  response <- result$response %||% response
  turns_after <- tempest_deputy_adapter_turn_boundary(state)
  tryCatch(
    tempest_deputy_adapter_complete(
      state,
      record$completion_id,
      record$prompt,
      response,
      result$ending,
      record$starts_before,
      record$terminals_before,
      record$turns_before,
      turns_after,
      deputy_run_id = deputy_run_id
    ),
    error = function(error) {
      tempest_deputy_adapter_cleanup(state, record$completion_id)
      stop(error)
    }
  )
}

tempest_deputy_adapter_sync_stream <- function(state, record, source) {
  completed <- FALSE
  stream <- function(arg, close = FALSE) {
    value <- tryCatch(
      tempest_deputy_adapter_activate(
        state,
        record$completion_id,
        if (close) {
          if (missing(arg)) source(close = TRUE) else source(arg, close = TRUE)
        } else if (missing(arg)) {
          source()
        } else {
          source(arg)
        }
      ),
      error = function(error) tempest_deputy_adapter_fail(state, record)
    )
    if (coro::is_exhausted(value) && !completed) {
      completed <<- TRUE
      tempest_deputy_adapter_guard(
        tempest_deputy_adapter_finish(state, record)
      )
    }
    value
  }
  class(stream) <- class(source)
  tempest_agent_completion_tag(stream, record$completion_id)
}

tempest_deputy_adapter_async_stream <- function(state, record, source) {
  completed <- FALSE
  completion <- new.env(parent = emptyenv())
  completion$value <- NULL
  stream <- function(arg, close = FALSE) {
    value <- tryCatch(
      tempest_deputy_adapter_activate(
        state,
        record$completion_id,
        if (close) {
          if (missing(arg)) source(close = TRUE) else source(arg, close = TRUE)
        } else if (missing(arg)) {
          source()
        } else {
          source(arg)
        }
      ),
      error = function(error) {
        tryCatch(
          tempest_deputy_adapter_fail(state, record),
          error = identity
        )
      }
    )
    if (inherits(value, "condition")) {
      return(promises::promise_reject(value))
    }
    promises::promise_resolve(value) |>
      promises::then(
        onFulfilled = function(content) {
          if (coro::is_exhausted(content) && !completed) {
            completed <<- TRUE
            completion$value <- tempest_deputy_adapter_guard(
              tempest_deputy_adapter_finish(state, record)
            )
          }
          content
        },
        onRejected = function(error) {
          tempest_deputy_adapter_fail(state, record)
        }
      )
  }
  class(stream) <- class(source)
  attr(stream, "deputy_run_state") <- attr(
    source,
    "deputy_run_state",
    exact = TRUE
  )
  attr(stream, "tempest_deputy_completion") <- completion
  tempest_agent_completion_tag(stream, record$completion_id)
}

tempest_deputy_adapter_async_completion <- function(stream) {
  completion <- attr(stream, "tempest_deputy_completion", exact = TRUE)
  if (
    !is.environment(completion) ||
      !exists("value", completion, inherits = FALSE) ||
      is.null(completion$value)
  ) {
    tempest_deputy_adapter_error()
  }
  completion$value
}

TempestDeputyChatAdapter <- R6::R6Class(
  "TempestDeputyChatAdapter",
  inherit = deputy::Agent,
  public = list(
    initialize = function(
      chat,
      permissions,
      usage_limits,
      context_policy,
      session_id,
      run_context,
      agent_id,
      agent_name,
      tempest_state
    ) {
      private$tempest_state <- tempest_state
      super$initialize(
        chat = chat,
        tools = list(),
        permissions = permissions,
        usage_limits = usage_limits,
        context_policy = context_policy,
        session_id = session_id,
        run_context = run_context,
        agent_id = agent_id,
        agent_name = agent_name
      )
      private$tempest_state$agent <- self
      invisible(self)
    },

    chat = function(
      ...,
      echo = "none",
      run_context = list(),
      usage_limits = NULL
    ) {
      state <- private$tempest_state
      messages <- rlang::list2(...)
      record <- tempest_deputy_adapter_begin(state, messages, run_context)
      # deputy::Agent$chat() delegates to self$chat_async() since deputy
      # 0.0.0.9007, which would re-enter this subclass's chat_async() override
      # and start a second completion record. Drive super$stream() directly.
      response <- tryCatch(
        tempest_deputy_adapter_activate(
          state,
          record$completion_id,
          {
            source <- do.call(
              super$stream,
              c(
                messages,
                list(stream = "content", usage_limits = usage_limits)
              )
            )
            chunks <- character()
            repeat {
              chunk <- source()
              if (coro::is_exhausted(chunk)) {
                break
              }
              text <- tempest_deputy_adapter_content_text(chunk)
              if (nzchar(text)) {
                chunks <- c(chunks, text)
              }
            }
            paste(chunks, collapse = "")
          }
        ),
        error = function(error) tempest_deputy_adapter_fail(state, record)
      )
      out <- tempest_deputy_adapter_guard(
        tempest_deputy_adapter_finish(state, record, response)
      )
      if (!identical(echo, "none") && !isFALSE(echo) && !is.null(echo)) {
        cat(out, "\n", sep = "")
      }
      out
    },

    chat_async = function(
      ...,
      echo = "none",
      tool_mode = c("concurrent", "sequential"),
      run_context = list(),
      usage_limits = NULL
    ) {
      tool_mode <- match.arg(tool_mode)
      messages <- rlang::list2(...)
      stream <- do.call(
        self$stream_async,
        c(
          messages,
          list(
            tool_mode = tool_mode,
            stream = "content",
            run_context = run_context,
            usage_limits = usage_limits
          )
        )
      )
      completion_id <- tempest_agent_completion_id(stream)
      coro::async(function() {
        repeat {
          content <- stream()
          if (promises::is.promising(content)) {
            content <- coro::await(content)
          }
          if (coro::is_exhausted(content)) {
            break
          }
        }
        response <- tempest_deputy_adapter_async_completion(stream)
        if (!identical(tempest_agent_completion_id(response), completion_id)) {
          tempest_deputy_adapter_error()
        }
        response
      })()
    },

    stream = function(
      ...,
      stream = c("text", "content"),
      controller = NULL,
      run_context = list(),
      usage_limits = NULL
    ) {
      stream <- match.arg(stream)
      state <- private$tempest_state
      messages <- rlang::list2(...)
      record <- tempest_deputy_adapter_begin(state, messages, run_context)
      source <- tryCatch(
        tempest_deputy_adapter_activate(
          state,
          record$completion_id,
          do.call(
            super$stream,
            c(
              messages,
              list(
                stream = stream,
                controller = controller,
                usage_limits = usage_limits
              )
            )
          )
        ),
        error = function(error) tempest_deputy_adapter_fail(state, record)
      )
      tempest_deputy_adapter_sync_stream(state, record, source)
    },

    stream_async = function(
      ...,
      tool_mode = c("concurrent", "sequential"),
      stream = c("text", "content"),
      controller = NULL,
      run_context = list(),
      usage_limits = NULL
    ) {
      tool_mode <- match.arg(tool_mode)
      stream <- match.arg(stream)
      state <- private$tempest_state
      messages <- rlang::list2(...)
      record <- tempest_deputy_adapter_begin(state, messages, run_context)
      source <- tryCatch(
        tempest_deputy_adapter_activate(
          state,
          record$completion_id,
          do.call(
            super$stream_async,
            c(
              messages,
              list(
                tool_mode = tool_mode,
                stream = stream,
                controller = controller,
                usage_limits = usage_limits
              )
            )
          )
        ),
        error = function(error) tempest_deputy_adapter_fail(state, record)
      )
      tempest_deputy_adapter_async_stream(state, record, source)
    },

    chat_structured = function(...) tempest_deputy_adapter_error(),
    chat_structured_async = function(...) tempest_deputy_adapter_error(),
    request_wrap_up = function(reason = NULL) {
      state <- private$tempest_state
      if (!is.null(state) && is.function(state$on_wrap_up)) {
        tryCatch(state$on_wrap_up(reason), error = function(error) NULL)
      }
      super$request_wrap_up(reason = reason)
    },
    interrupt = function(reason = "interrupted") {
      state <- private$tempest_state
      if (!is.null(state) && is.function(state$on_interrupt)) {
        tryCatch(state$on_interrupt(reason), error = function(error) NULL)
      }
      super$interrupt(reason = reason)
    },
    cancel = function(reason = "interrupted") {
      self$interrupt(reason = reason)
    },
    stop = function(reason = "interrupted") {
      self$interrupt(reason = reason)
    },
    last_usage = function() {
      private$tempest_state$latest_usage
    },
    .tempest_deputy_identity = function() private$tempest_state$identity,
    .tempest_deputy_permissions = function() {
      private$tempest_state$permission_reference
    }
  ),
  private = list(tempest_state = NULL)
)

tempest_deputy_chat_adapter <- function(
  chat,
  manifest,
  deputy_session_id,
  agent_id = NULL,
  agent_name = NULL,
  stage,
  role,
  expert_id = NULL,
  completion_registry = NULL,
  on_start = function(pending_run) invisible(pending_run),
  on_run = function(trace) invisible(trace),
  on_completion = function(completion) invisible(completion),
  on_terminal = function(terminal) invisible(terminal),
  max_requests = 25L,
  max_tool_calls = 25L,
  max_seconds = NULL,
  max_cost_usd = NULL,
  on_exceed = c("wrap_up", "stop", "error"),
  on_unknown_cost = c("continue", "stop"),
  context_policy = NULL,
  on_usage = function(usage) invisible(usage),
  on_wrap_up = function(reason) invisible(reason),
  on_interrupt = function(reason) invisible(reason),
  conversation_id = NULL
) {
  tempest_deputy_adapter_guard({
    on_exceed <- match.arg(on_exceed)
    on_unknown_cost <- match.arg(on_unknown_cost)
    if (
      !inherits(chat, "Chat") ||
        !is.function(on_start) ||
        !is.function(on_run) ||
        !is.function(on_completion) ||
        !is.function(on_terminal) ||
        !is.function(on_usage) ||
        !is.function(on_wrap_up) ||
        !is.function(on_interrupt)
    ) {
      tempest_deputy_adapter_error()
    }
    if (is.null(completion_registry)) {
      completion_registry <- tempest_agent_completion_registry(
        new.env(parent = emptyenv())
      )
    } else {
      completion_registry <- tempest_agent_completion_registry_validate(
        completion_registry
      )
    }
    required_methods <- c(
      "get_model",
      "get_provider",
      "get_system_prompt",
      "get_tokens",
      "get_tools",
      "get_turns",
      "last_turn",
      "on_tool_request",
      "on_tool_result",
      "register_tools",
      "set_system_prompt",
      "set_tools",
      "set_turns",
      "stream",
      "stream_async"
    )
    if (
      any(
        !vapply(
          required_methods,
          function(method) is.function(chat[[method]]),
          logical(1)
        )
      )
    ) {
      tempest_deputy_adapter_error()
    }

    base_run_context <- tempest_deputy_run_context(
      manifest,
      stage = stage,
      role = role,
      expert_id = expert_id
    )
    original_tools <- chat$get_tools()
    tool_allowlist <- tempest_deputy_adapter_tool_names(chat)
    native_tools <- tempest_deputy_adapter_prepare_tools(chat)
    agent_id <- agent_id %||%
      tempest_deputy_adapter_agent_id(base_run_context)
    permissions <- tempest_deputy_adapter_permissions(tool_allowlist)
    usage_limits <- deputy::UsageLimits(
      max_requests = max_requests,
      max_tool_calls = max_tool_calls,
      max_seconds = max_seconds,
      max_cost_usd = max_cost_usd,
      on_exceed = on_exceed,
      on_unknown_cost = on_unknown_cost
    )
    if (is.null(context_policy)) {
      context_policy <- deputy::ContextPolicy(
        max_tokens = NULL,
        max_tool_result_bytes = 64L * 1024L,
        estimator = "auto",
        fallback = "text"
      )
    }
    state <- new.env(parent = emptyenv())
    state$agent <- NULL
    state$base_run_context <- base_run_context
    state$deputy_session_id <- deputy_session_id
    state$completion_registry <- completion_registry
    state$on_start <- on_start
    state$on_run <- on_run
    state$on_completion <- on_completion
    state$on_terminal <- on_terminal
    state$on_usage <- on_usage
    state$on_wrap_up <- on_wrap_up
    state$on_interrupt <- on_interrupt
    state$latest_usage <- NULL
    state$start_count <- 0L
    state$terminal_count <- 0L
    state$completion_count <- 0L
    state$start_hook_failed <- FALSE
    state$hook_failed <- FALSE
    state$active_completion_id <- NULL
    state$unstarted_completion_ids <- character()
    state$completion_runs <- new.env(hash = TRUE, parent = emptyenv())
    state$completion_run_ids <- new.env(hash = TRUE, parent = emptyenv())
    state$run_completion_ids <- new.env(hash = TRUE, parent = emptyenv())
    state$pending_runs <- new.env(hash = TRUE, parent = emptyenv())
    state$terminal_traces <- new.env(hash = TRUE, parent = emptyenv())

    agent <- tryCatch(
      TempestDeputyChatAdapter$new(
        chat = chat,
        permissions = permissions,
        usage_limits = usage_limits,
        context_policy = context_policy,
        session_id = deputy_session_id,
        run_context = base_run_context,
        agent_id = agent_id,
        agent_name = agent_name,
        tempest_state = state
      ),
      error = function(error) {
        chat$set_tools(original_tools)
        stop(error)
      }
    )
    conversation_id <- conversation_id %||% manifest@research_run_id
    if (
      is.character(conversation_id) &&
        length(conversation_id) == 1L &&
        !is.na(conversation_id) &&
        nzchar(conversation_id) &&
        nchar(conversation_id, type = "bytes") <= 256L
    ) {
      attributes(conversation_id) <- NULL
      agent$conversation_id <- conversation_id
    }
    runtime_session_id <- agent$session_id()
    if (!identical(runtime_session_id, deputy_session_id)) {
      tempest_deputy_adapter_error()
    }
    state$deputy_session_id <- runtime_session_id
    if (length(native_tools) > 0L) {
      chat$register_tools(native_tools)
    }
    state$agent_id <- agent$agent_id
    state$identity <- tempest_research_manifest_canonical_value(list(
      agent_id = agent$agent_id,
      agent_name = agent$agent_name,
      deputy_session_id = runtime_session_id,
      run_context = base_run_context,
      tool_allowlist = tool_allowlist
    ))
    state$permission_reference <-
      tempest_deputy_adapter_permission_reference(permissions)

    start_hook <- deputy::HookMatcher(
      event = "SessionStart",
      timeout = 0,
      callback = function(context) {
        started <- tryCatch(
          {
            completion_id <- state$active_completion_id
            if (is.null(completion_id)) {
              completion_id <- state$unstarted_completion_ids[[1L]] %||% NULL
            }
            record <- get(
              completion_id,
              envir = state$completion_runs,
              inherits = FALSE
            )
            context$run_context <- utils::modifyList(
              state$base_run_context,
              record$run_context
            )
            pending_run <- tempest_deputy_adapter_pending_run(
              context,
              fallback_context = state$base_run_context,
              deputy_session_id = state$deputy_session_id,
              agent_id = state$agent_id,
              completion_id = completion_id
            )
            state$on_start(pending_run)
            assign(completion_id, pending_run, state$pending_runs)
            assign(
              context$run_id,
              completion_id,
              state$run_completion_ids
            )
            assign(
              completion_id,
              context$run_id,
              state$completion_run_ids
            )
            state$unstarted_completion_ids <- setdiff(
              state$unstarted_completion_ids,
              completion_id
            )
            state$start_count <- state$start_count + 1L
            TRUE
          },
          error = function(error) FALSE
        )
        state$start_hook_failed <- !started
        NULL
      }
    )
    terminal_hook <- deputy::HookMatcher(
      event = "SessionEnd",
      timeout = 0,
      callback = function(reason, context) {
        completed <- tryCatch(
          {
            completion_id <- get(
              context$run_id,
              envir = state$run_completion_ids,
              inherits = FALSE
            )
            record <- get(
              completion_id,
              envir = state$completion_runs,
              inherits = FALSE
            )
            context$run_context <- utils::modifyList(
              state$base_run_context,
              record$run_context
            )
            trace <- tempest_deputy_adapter_trace(
              reason,
              context,
              fallback_context = state$base_run_context,
              deputy_session_id = state$deputy_session_id,
              agent_id = state$agent_id
            )
            assign(completion_id, trace, state$terminal_traces)
            state$terminal_count <- state$terminal_count + 1L
            TRUE
          },
          error = function(error) FALSE
        )
        state$hook_failed <- !completed
        NULL
      }
    )
    usage_hook <- deputy::HookMatcher(
      event = "PostModelRequest",
      timeout = 0,
      callback = function(context) {
        tryCatch(
          {
            usage <- context$usage
            if (!is.null(usage)) {
              run_context <- context$run_context %||% state$base_run_context
              snapshot <- list(
                requests = as.integer(usage$requests %||% 0L),
                tool_calls = as.integer(usage$tool_calls %||% 0L),
                input_tokens = as.numeric(usage$input_tokens %||% 0),
                output_tokens = as.numeric(usage$output_tokens %||% 0),
                cached_tokens = as.numeric(usage$cached_tokens %||% 0),
                total_tokens = as.numeric(usage$total_tokens %||% 0),
                cost_usd = as.numeric(usage$cost_usd %||% NA_real_),
                known_cost_usd = as.numeric(usage$known_cost_usd %||% 0),
                request_number = as.integer(context$request_number %||% 0L),
                deputy_run_id = context$run_id %||% NA_character_,
                deputy_session_id = state$deputy_session_id,
                stage = run_context$stage %||% state$base_run_context$stage,
                role = run_context$role %||% state$base_run_context$role,
                expert_id = run_context$expert_id %||%
                  state$base_run_context$expert_id %||%
                  NULL
              )
              state$latest_usage <- snapshot
              state$on_usage(snapshot)
            }
          },
          error = function(error) NULL
        )
        NULL
      }
    )
    agent$add_hook(start_hook)
    agent$add_hook(usage_hook)
    agent$add_hook(terminal_hook)

    agent
  })
}

tempest_deputy_chat_proxy <- function(client) {
  if (!is.environment(client)) {
    return(client)
  }
  proxy <- as.list.environment(client, all.names = TRUE)
  proxy$.__enclos_env__ <- NULL
  class(proxy) <- unique(c(class(client), "list"))
  proxy
}

tempest_deputy_chat_identity <- function(x) {
  if (
    !inherits(x, "TempestDeputyChatAdapter") ||
      !inherits(x, "Chat") ||
      !is.function(x$.tempest_deputy_identity)
  ) {
    tempest_deputy_adapter_error()
  }
  tempest_research_manifest_canonical_value(
    x$.tempest_deputy_identity(),
    "deputy_chat_identity"
  )
}

tempest_deputy_chat_permissions <- function(x) {
  if (
    !inherits(x, "TempestDeputyChatAdapter") ||
      !is.function(x$.tempest_deputy_permissions)
  ) {
    tempest_deputy_adapter_error()
  }
  x$.tempest_deputy_permissions()
}

tempest_deputy_trace_validate_base <- function(
  trace,
  required,
  abort_fn,
  invalid_msg,
  missing_msg = NULL,
  identity_msg = NULL,
  plain_msg = NULL,
  pass_parent = FALSE
) {
  if (!is.null(plain_msg) && (!is.list(trace) || is.data.frame(trace))) {
    abort_fn(plain_msg)
  }
  canonical <- tryCatch(
    tempest_research_manifest_traces(list(trace))[[1L]],
    error = function(error) {
      if (isTRUE(pass_parent)) {
        abort_fn(invalid_msg, parent = error)
      } else {
        abort_fn(invalid_msg)
      }
    }
  )
  if (!all(required %in% names(canonical))) {
    abort_fn(missing_msg %||% identity_msg)
  }
  if (
    !identical(canonical$trace_type, "deputy_run") ||
      !identical(canonical$trace_id, canonical$deputy_run_id)
  ) {
    abort_fn(identity_msg %||% missing_msg)
  }
  canonical
}

tempest_deputy_chat_usage <- function(x) {
  if (!inherits(x, "TempestDeputyChatAdapter") || !is.function(x$last_usage)) {
    return(NULL)
  }
  x$last_usage()
}

tempest_deputy_chat_last_execution <- function(x) {
  tempest_deputy_adapter_error()
}
