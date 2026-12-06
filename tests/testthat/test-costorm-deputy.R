test_that("moderator setup preserves a safe cause and redacts credentials", {
  config <- tempest_config(
    chat_fn = function(role, model, system_prompt, echo) fake_chat()
  )
  experts <- list(test_expert(name = "Setup Expert"))
  setup_error <- function(message) {
    local_mocked_bindings(
      tempest_deputy_chat_adapter = function(...) stop(message)
    )
    tryCatch(
      tempest_session("Moderator setup", config = config, experts = experts),
      error = identity
    )
  }

  plain <- setup_error("Deputy setup contract changed")
  expect_s3_class(plain, "tempest_session_error")
  expect_s3_class(plain$parent, "simpleError")
  expect_identical(
    conditionMessage(plain$parent),
    "Deputy setup contract changed"
  )

  secret <- "sk-proj-SUPERSECRET0123456789"
  sensitive <- setup_error(secret)
  expect_s3_class(sensitive$parent, "tempest_redacted_cause")
  expect_no_match(conditionMessage(sensitive$parent), secret, fixed = TRUE)
})

test_that("Deputy expert session IDs bind owner and preserve instances", {
  run_id <- "tempest-run-session-owner"
  first <- tempest:::tempest_deputy_expert_session_id(run_id, "expert.first")
  second <- tempest:::tempest_deputy_expert_session_id(run_id, "expert.first")

  expect_false(identical(first, second))
  expect_true(tempest:::tempest_deputy_expert_session_owned_by(
    first,
    run_id,
    "expert.first"
  ))
  expect_true(tempest:::tempest_deputy_expert_session_owned_by(
    second,
    run_id,
    "expert.first"
  ))
  expect_false(tempest:::tempest_deputy_expert_session_owned_by(
    first,
    run_id,
    "expert.other"
  ))
})

test_that("moderator delegates through persistent Deputy expert execution", {
  expert <- test_expert(name = "Deputy Expert")

  moderator_chat <- local({
    state <- new.env(parent = emptyenv())
    state$turns <- list()
    state$tools <- list()
    state$system_prompt <- NULL
    state$on_tool_request <- function(request) invisible(request)
    state$on_tool_result <- function(result) invisible(result)
    state$request_number <- 0L
    state$raw_chat_calls <- 0L
    state$delegations <- list()
    state$provider <- fake_chat_provider("moderator")

    add_turn <- function(contents) {
      state$turns <- c(
        state$turns,
        list(ellmer::AssistantTurn(contents, tokens = c(6, 3, 0), cost = 0))
      )
    }
    chat <- NULL
    chat <- structure(
      list(
        chat = function(...) {
          state$raw_chat_calls <- state$raw_chat_calls + 1L
          stop("raw moderator chat path")
        },
        stream = function(
          prompt = NULL,
          stream = c("text", "content"),
          controller = NULL
        ) {
          state$request_number <- state$request_number + 1L
          request_number <- state$request_number
          if (request_number %% 2L == 0L) {
            step <- 0L
            return(function() {
              step <<- step + 1L
              if (step == 1L) {
                response <- ellmer::ContentText(paste(
                  "Moderator synthesis",
                  request_number %/% 2L
                ))
                add_turn(list(response))
                return(response)
              }
              coro::exhausted()
            })
          }
          delegation_number <- (request_number + 1L) %/% 2L
          tool <- state$tools[["delegate_to_expert"]]
          request <- ellmer::ContentToolRequest(
            id = paste0("moderator-delegation-", delegation_number),
            name = "delegate_to_expert",
            arguments = list(
              expert_id = expert@expert_id,
              question = paste("Evidence question", delegation_number)
            ),
            tool = tool
          )
          step <- 0L
          function() {
            step <<- step + 1L
            if (step == 1L) {
              add_turn(list(request))
              return(request)
            }
            if (step == 2L) {
              state$on_tool_request(request)
              value <- tool(
                expert_id = request@arguments$expert_id,
                question = request@arguments$question
              )
              if (promises::is.promising(value)) {
                settled <- await_tempest_promise(value)
                if (!is.null(settled$error)) {
                  stop(settled$error)
                }
                value <- settled$value
              }
              delegation_record <- if (inherits(value, "json")) {
                jsonlite::fromJSON(value, simplifyVector = TRUE)
              } else {
                value
              }
              state$delegations[[delegation_number]] <- delegation_record
              result <- ellmer::ContentToolResult(
                value = value,
                request = request
              )
              state$on_tool_result(result)
              return(result)
            }
            coro::exhausted()
          }
        },
        stream_async = function(...) {
          coro::async_generator(function() {
            complete <- FALSE
            while (!complete) {
              source <- chat$stream(...)
              repeat {
                content <- source()
                if (coro::is_exhausted(content)) {
                  break
                }
                complete <- complete ||
                  inherits(
                    content,
                    "ellmer::ContentText"
                  )
                coro::yield(content)
              }
            }
            coro::exhausted()
          })()
        },
        get_turns = function() state$turns,
        set_turns = function(turns) {
          state$turns <- turns
          invisible(NULL)
        },
        get_system_prompt = function() state$system_prompt,
        set_system_prompt = function(prompt) {
          state$system_prompt <- prompt
          invisible(NULL)
        },
        get_tools = function() state$tools,
        set_tools = function(tools) {
          state$tools <- list()
          for (tool in tools) {
            state$tools[[tool@name]] <- tool
          }
          invisible(NULL)
        },
        register_tool = function(tool) {
          state$tools[[tool@name]] <- tool
          invisible(NULL)
        },
        register_tools = function(tools) {
          for (tool in tools) {
            state$tools[[tool@name]] <- tool
          }
          invisible(NULL)
        },
        get_tokens = function() {
          data.frame(input = 10, output = 5, cached_input = 0, cost = 0)
        },
        get_provider = function() state$provider,
        get_model = function() "moderator",
        last_turn = function(role = "assistant") {
          if (length(state$turns) == 0L) {
            return(NULL)
          }
          tail(state$turns, 1L)[[1L]]
        },
        on_tool_request = function(callback) {
          state$on_tool_request <- callback
          invisible(NULL)
        },
        on_tool_result = function(callback) {
          state$on_tool_result <- callback
          invisible(NULL)
        },
        clone = function() chat,
        .state = function() state
      ),
      class = c("Chat", "list")
    )
    chat
  })
  expert_chat <- fake_chat(text = list("Expert answer 1", "Expert answer 2"))
  mindmap <- list(
    nodes = list(list(
      id = "root",
      label = "Deputy integration",
      parent = NULL,
      notes = "",
      source_ids = character()
    )),
    edges = list()
  )
  mindmap_chat <- fake_chat(structured = list(mindmap, mindmap))
  config <- tempest_config(
    chat_fn = function(role, model, system_prompt, echo) {
      if (identical(role, "expert")) {
        return(expert_chat)
      }
      if (identical(role, "mindmap")) {
        return(mindmap_chat)
      }
      if (identical(role, "coordinator")) {
        return(moderator_chat)
      }
      fake_chat()
    }
  )
  session <- tempest_session(
    "Deputy integration",
    config = config,
    experts = list(expert)
  )

  first <- session$step("First user question")
  second <- session$step("Second user question")
  moderator_state <- moderator_chat$.state()
  delegation_tool <- moderator_state$tools[["delegate_to_expert"]]
  delegation_reference <- tempest:::tempest_deputy_adapter_permission_reference(
    tempest:::tempest_deputy_adapter_permissions("delegate_to_expert")
  )
  for (restriction in list(list(mode = "plan"), list(web = FALSE))) {
    delegation_permissions <- do.call(
      deputy::Permissions,
      utils::modifyList(delegation_reference, restriction)
    )
    expect_s7_class(
      deputy::permissions_check(
        delegation_permissions,
        delegation_tool@name,
        list(expert_id = expert@expert_id, question = "Evidence question"),
        context = list(tool_annotations = delegation_tool@annotations)
      ),
      deputy::PermissionResultDeny
    )
  }
  delegations <- moderator_state$delegations
  expert_session <- tempest:::tempest_session_expert_manager(
    session
  )$get_or_create(
    expert@expert_id
  )
  expert_identity <- tempest:::tempest_deputy_chat_identity(
    expert_session$chat
  )
  traces <- tempest:::tempest_session_deputy_traces(session)
  moderator_traces <- Filter(
    \(trace) identical(trace$role, "moderator"),
    traces
  )
  expert_traces <- Filter(
    \(trace) identical(trace$role, "expert"),
    traces
  )

  expect_length(delegations, 2L)
  expect_identical(
    delegations[[2L]]$session_id,
    delegations[[1L]]$session_id
  )
  expect_identical(
    delegations[[2L]]$deputy_session_id,
    delegations[[1L]]$deputy_session_id
  )
  expect_identical(expert_session$session_id, delegations[[1L]]$session_id)
  expect_identical(
    expert_identity$deputy_session_id,
    delegations[[1L]]$deputy_session_id
  )
  expect_identical(
    length(unique(c(
      first$deputy_run_id,
      second$deputy_run_id,
      delegations[[1L]]$deputy_run_id,
      delegations[[2L]]$deputy_run_id
    ))),
    4L
  )
  expect_length(moderator_traces, 2L)
  expect_length(expert_traces, 2L)
  expect_identical(
    unique(vapply(expert_traces, `[[`, character(1), "agent_id")),
    expert_identity$agent_id
  )
  expect_identical(
    unique(vapply(
      expert_traces,
      `[[`,
      character(1),
      "deputy_session_id"
    )),
    expert_identity$deputy_session_id
  )
  expect_identical(moderator_state$raw_chat_calls, 0L)
  expect_identical(
    vapply(expert_chat$.calls(), `[[`, character(1), "transport"),
    rep("stream_async", 2L)
  )

  snapshot <- tempest_session_snapshot(session)
  expect_identical(snapshot$research_manifest$traces, traces)
  expect_identical(
    unlist(
      snapshot$research_manifest$runtime$deputy_run_ids,
      use.names = FALSE
    ),
    sort(vapply(traces, `[[`, character(1), "deputy_run_id"))
  )
  expect_identical(
    unlist(
      snapshot$research_manifest$runtime$deputy_session_ids,
      use.names = FALSE
    ),
    sort(unique(vapply(
      traces,
      `[[`,
      character(1),
      "deputy_session_id"
    )))
  )
})

test_that("unseen-source questions expose their moderator Deputy execution", {
  moderator_chat <- fake_chat(
    text = list(
      "What does the unseen source establish?\nWhat remains uncertain?",
      "Which unseen finding changes the current map?",
      "The unseen finding should be investigated."
    )
  )
  mindmap <- list(
    nodes = list(list(
      id = "root",
      label = "Unseen evidence",
      parent = NULL,
      notes = "",
      source_ids = character()
    )),
    edges = list()
  )
  config <- tempest_config(chat_fn = function(
    role,
    model,
    system_prompt,
    echo
  ) {
    if (identical(role, "coordinator")) {
      return(moderator_chat)
    }
    if (identical(role, "mindmap")) {
      return(fake_chat(structured = list(mindmap)))
    }
    fake_chat()
  })
  session <- tempest_session(
    "Unseen evidence",
    config = config,
    experts = list(test_expert(
      name = "Unseen Evidence Expert"
    ))
  )

  expect_null(session$.__enclos_env__$private$surface_unseen_information())
  expect_length(tempest:::tempest_session_deputy_traces(session), 0L)
  expect_length(moderator_chat$.calls(), 0L)

  tempest:::tempest_session_workspace(
    session
  )$upsert_retrieved_resource(tempest_resource(
    resource_kind = "web",
    locator = "https://example.org/unseen-deputy",
    title = "Unseen Deputy source",
    media_type = "text/html",
    content = "An unseen finding changes the evidence map.",
    metadata = list(
      snippet = "An unseen finding changes the evidence map."
    )
  ))
  surfaced <- session$.__enclos_env__$private$surface_unseen_information(
    max_questions = 1L
  )
  expect_named(
    surfaced,
    c(
      "questions",
      "correlation_id",
      "deputy_run_id",
      "deputy_session_id"
    )
  )
  expect_identical(
    surfaced$questions,
    "What does the unseen source establish?"
  )
  expect_match(surfaced$deputy_run_id, "^run[_-]")
  expect_match(surfaced$deputy_session_id, "^tempest-moderator-")
  execution <- tail(tempest:::tempest_session_deputy_traces(session), 1L)[[1L]]
  expect_identical(surfaced$correlation_id, execution$correlation_id)
  expect_identical(execution$stage, "dialogue")
  expect_identical(execution$role, "moderator")
  expect_identical(is.null(execution$correlation_id), FALSE)

  expect_identical(
    vapply(moderator_chat$.calls(), `[[`, character(1), "transport"),
    "stream_async"
  )
  expect_length(tempest:::tempest_session_deputy_traces(session), 1L)
})

test_that("synchronous warmup binds one correlation across Deputy and stage", {
  source_id <- NULL
  expert_chat <- fake_chat(
    text = list(function(prompt) {
      paste0("A source-backed warmup answer [", source_id, "].")
    })
  )
  extractor_chat <- fake_chat(
    structured = list(function(prompt) {
      list(
        facts = list(list(
          claim = "A source-backed warmup answer",
          sources = list(list(source_id = source_id)),
          confidence = "high",
          support_score = 0.9
        ))
      )
    })
  )
  mindmap <- list(
    nodes = list(list(
      id = "root",
      label = "Synchronous Deputy warmup",
      parent = NULL,
      notes = "",
      source_ids = character()
    )),
    edges = list()
  )
  cfg <- tempest_config(chat_fn = function(
    role,
    model,
    system_prompt,
    echo
  ) {
    if (identical(role, "expert")) {
      return(expert_chat)
    }
    if (identical(role, "judge")) {
      return(extractor_chat)
    }
    if (identical(role, "mindmap")) {
      return(fake_chat(structured = list(mindmap)))
    }
    fake_chat()
  })
  expert <- test_expert(
    name = "Dr. Sync Warmup",
    initial_questions = "What does the source establish?"
  )
  session <- tempest_session(
    "Synchronous Deputy warmup",
    config = cfg,
    experts = list(expert)
  )
  source <- tempest_resource(
    resource_kind = "web",
    locator = "https://example.org/sync-warmup",
    title = "Synchronous warmup source",
    media_type = "text/html",
    content = "A source-backed warmup answer.",
    metadata = list(snippet = "A source-backed warmup answer.")
  )
  tempest:::tempest_session_workspace(session)$upsert_retrieved_resource(source)
  source_id <- tempest:::tempest_session_workspace(
    session
  )$list_retrieved_sources()[[1L]]$id

  result <- session$warmup(verbose = FALSE)
  traces <- tempest:::tempest_session_deputy_traces(session)
  records <- tempest:::tempest_session_stage_records(session)
  trace <- traces[[1L]]
  record <- records[[1L]]

  expect_length(traces, 1L)
  expect_length(records, 1L)
  expect_length(
    tempest:::tempest_session_pending_deputy_runs(session),
    0L
  )
  expect_identical(trace$stage, "warmup")
  expect_identical(trace$role, "expert")
  expect_identical(trace$expert_id, expert@expert_id)
  expect_identical(
    tempest:::tempest_opaque_identifier_valid(trace$correlation_id),
    TRUE
  )
  expect_identical(
    record@trace_references$correlation_id,
    trace$correlation_id
  )
  expect_identical(
    record@trace_references$deputy_run_id,
    trace$deputy_run_id
  )
  expect_identical(
    record@trace_references$deputy_session_id,
    trace$deputy_session_id
  )
  expect_identical(record@trace_references$expert_id, expert@expert_id)
  orientation <- result@orientations[[1L]]
  expect_identical(orientation$deputy_run_id, trace$deputy_run_id)
  expect_identical(orientation$deputy_session_id, trace$deputy_session_id)
})

test_that("Deputy expert restores require the exact current binding wire shape", {
  expert <- test_expert(
    name = "Exact Restore Expert"
  )
  config <- tempest_config(
    chat_fn = function(role, model, system_prompt, echo) fake_chat()
  )
  source_session <- tempest_session(
    "Exact expert restore source",
    config = config,
    experts = list(expert)
  )
  source_manager <- tempest:::tempest_session_expert_manager(source_session)
  source <- source_manager$get_or_create(expert@expert_id)
  binding <- source$profile

  restored_session <- tempest_session(
    "Exact expert restore target",
    config = config,
    experts = list(expert)
  )
  manager <- tempest:::tempest_session_expert_manager(restored_session)
  malformed <- list(
    reordered = binding[rev(names(binding))],
    padded_scalar = within(binding, session_id <- paste0(" ", session_id)),
    scalar_list = within(binding, session_id <- list(session_id)),
    version_list = within(binding, expert_version <- list(expert_version)),
    fingerprint_null = within(binding, expert_fingerprint <- NULL)
  )

  for (candidate in malformed) {
    error <- tryCatch(manager$restore_session(candidate), error = identity)
    expect_s3_class(error, "tempest_deputy_expert_error")
  }
  expect_length(manager$list_sessions(), 0L)
  expect_error(
    manager$restore_session(binding),
    "not owned by this research run and expert"
  )

  expect_true(source_manager$retire_session(binding$session_id)$retired)
  restored <- source_manager$restore_session(binding)
  expect_identical(restored$profile, binding)
  expect_identical(identical(restored$chat, source$chat), FALSE)
})

test_that("delegate_to_expert returns a promise and resolves evidence", {
  skip_if_not_installed("later")
  skip_if_not_installed("promises")
  expert <- test_expert(name = "Dr. AsyncDelegate")
  expert_chat <- fake_chat(text = list("Expert evidence answer."))
  config <- tempest_config(
    chat_fn = function(role, model, system_prompt, echo) {
      if (identical(role, "expert")) {
        return(expert_chat)
      }
      fake_chat()
    }
  )
  session <- tempest_session(
    "Async delegation topic",
    config = config,
    experts = list(expert)
  )
  source <- tempest_resource(
    resource_kind = "web",
    locator = "https://example.org/async-delegate",
    title = "Async Delegation Source",
    media_type = "text/plain",
    content = "Async delegation evidence content."
  )
  tempest:::tempest_session_workspace(session)$upsert_retrieved_resource(source)

  moderator <- tempest:::tempest_session_chat(session, "moderator")
  delegate_tool <- moderator$get_tools()[["delegate_to_expert"]]
  promised <- delegate_tool(
    expert_id = expert@expert_id,
    question = "Summarize async delegation evidence"
  )

  expect_identical(promises::is.promising(promised), TRUE)
  settled <- await_tempest_promise(promised)
  expect_null(settled$error)
  expect_s3_class(settled$value, "json")
  payload <- jsonlite::fromJSON(settled$value, simplifyVector = TRUE)
  expect_identical(payload$expert, "Dr. AsyncDelegate")
  expect_match(payload$response, "Expert evidence answer.", fixed = TRUE)
})

test_that("delegate_to_expert serializes concurrent requests to the same expert", {
  skip_if_not_installed("coro")
  skip_if_not_installed("later")
  skip_if_not_installed("promises")

  expert <- test_expert(name = "Dr. SerialDelegate")
  resolve_first <- NULL
  first_gate <- promises::promise(function(resolve, reject) {
    resolve_first <<- resolve
  })
  expert_chat <- fake_chat(text = list("First answer.", "Second answer."))
  base_stream_async <- expert_chat$stream_async
  call_index <- 0L
  expert_chat$stream_async <- function(
    prompt = NULL,
    stream = c("text", "content"),
    controller = NULL
  ) {
    call_index <<- call_index + 1L
    current_index <- call_index
    inner <- base_stream_async(
      prompt = prompt,
      stream = stream,
      controller = controller
    )
    coro::async_generator(function() {
      if (identical(current_index, 1L)) {
        coro::await(first_gate)
      }
      repeat {
        chunk <- inner()
        if (promises::is.promising(chunk)) {
          chunk <- coro::await(chunk)
        }
        if (coro::is_exhausted(chunk)) {
          break
        }
        coro::yield(chunk)
      }
      coro::exhausted()
    })()
  }

  config <- tempest_config(
    chat_fn = function(role, model, system_prompt, echo) {
      if (identical(role, "expert")) {
        return(expert_chat)
      }
      fake_chat()
    }
  )
  session <- tempest_session(
    "Serialized expert topic",
    config = config,
    experts = list(expert)
  )
  moderator <- tempest:::tempest_session_chat(session, "moderator")
  delegate_tool <- moderator$get_tools()[["delegate_to_expert"]]

  p1 <- delegate_tool(expert_id = expert@expert_id, question = "First question")
  p2 <- delegate_tool(
    expert_id = expert@expert_id,
    question = "Second question"
  )
  later::run_now(0.02)
  expect_identical(length(expert_chat$.calls()), 1L)

  resolve_first(TRUE)
  settled <- await_tempest_promise(promises::promise_all(
    first = p1,
    second = p2
  ))
  expect_null(settled$error)
  expect_identical(length(expert_chat$.calls()), 2L)

  first_payload <- jsonlite::fromJSON(
    settled$value$first,
    simplifyVector = TRUE
  )
  second_payload <- jsonlite::fromJSON(
    settled$value$second,
    simplifyVector = TRUE
  )
  expect_identical(first_payload$response, "First answer.")
  expect_identical(second_payload$response, "Second answer.")

  err_chat <- fake_chat(text = list("Recovered answer."))
  err_base_stream_async <- err_chat$stream_async
  err_call <- 0L
  err_chat$stream_async <- function(
    prompt = NULL,
    stream = c("text", "content"),
    controller = NULL
  ) {
    err_call <<- err_call + 1L
    if (identical(err_call, 1L)) {
      return(coro::async_generator(function() {
        coro::await(promises::promise_resolve(TRUE))
        stop("boom")
      })())
    }
    err_base_stream_async(
      prompt = prompt,
      stream = stream,
      controller = controller
    )
  }
  err_session <- tempest_session(
    "Serialized error recovery topic",
    config = tempest_config(
      chat_fn = function(role, model, system_prompt, echo) {
        if (identical(role, "expert")) {
          return(err_chat)
        }
        fake_chat()
      }
    ),
    experts = list(expert)
  )
  err_delegate <- tempest:::tempest_session_chat(
    err_session,
    "moderator"
  )$get_tools()[["delegate_to_expert"]]

  q1 <- err_delegate(expert_id = expert@expert_id, question = "Failing call")
  q2 <- err_delegate(expert_id = expert@expert_id, question = "Recovery call")
  s1 <- await_tempest_promise(q1)
  s2 <- await_tempest_promise(q2)
  expect_s3_class(s1$error, "tempest_deputy_expert_error")
  expect_null(s2$error)
  recovered_payload <- jsonlite::fromJSON(s2$value, simplifyVector = TRUE)
  expect_identical(recovered_payload$response, "Recovered answer.")
})

test_that("delegate_to_expert runs concurrent requests for different experts in parallel", {
  skip_if_not_installed("coro")
  skip_if_not_installed("later")
  skip_if_not_installed("promises")

  expert_a <- test_expert(name = "Dr. ParallelA")
  expert_b <- test_expert(name = "Dr. ParallelB")
  resolve_a <- NULL
  gate_a <- promises::promise(function(resolve, reject) {
    resolve_a <<- resolve
  })
  chat_a <- fake_chat(text = list("Slow A"))
  base_stream_a <- chat_a$stream_async
  chat_a$stream_async <- function(
    prompt = NULL,
    stream = c("text", "content"),
    controller = NULL
  ) {
    inner <- base_stream_a(
      prompt = prompt,
      stream = stream,
      controller = controller
    )
    coro::async_generator(function() {
      coro::await(gate_a)
      repeat {
        chunk <- inner()
        if (promises::is.promising(chunk)) {
          chunk <- coro::await(chunk)
        }
        if (coro::is_exhausted(chunk)) {
          break
        }
        coro::yield(chunk)
      }
      coro::exhausted()
    })()
  }
  chat_b <- fake_chat(text = list("Fast B"))

  expert_chats <- list()
  expert_chats[[expert_a@expert_id]] <- chat_a
  expert_chats[[expert_b@expert_id]] <- chat_b
  next_expert_idx <- 0L
  session <- tempest_session(
    "Parallel different experts topic",
    config = tempest_config(
      chat_fn = function(role, model, system_prompt, echo) {
        if (identical(role, "expert")) {
          next_expert_idx <<- next_expert_idx + 1L
          if (identical(next_expert_idx, 1L)) {
            return(chat_a)
          }
          return(chat_b)
        }
        fake_chat()
      }
    ),
    experts = list(expert_a, expert_b)
  )
  delegate_tool <- tempest:::tempest_session_chat(
    session,
    "moderator"
  )$get_tools()[["delegate_to_expert"]]

  p_a <- delegate_tool(expert_id = expert_a@expert_id, question = "Slow query")
  a_settled <- FALSE
  promises::then(
    p_a,
    onFulfilled = function(ignored) {
      a_settled <<- TRUE
    },
    onRejected = function(ignored) {
      a_settled <<- TRUE
    }
  )
  p_b <- delegate_tool(expert_id = expert_b@expert_id, question = "Fast query")

  settled_b <- await_tempest_promise(p_b)
  expect_null(settled_b$error)
  expect_identical(
    jsonlite::fromJSON(settled_b$value, simplifyVector = TRUE)$response,
    "Fast B"
  )
  expect_identical(a_settled, FALSE)

  resolve_a(TRUE)
  settled_a <- await_tempest_promise(p_a)
  expect_null(settled_a$error)
  expect_identical(
    jsonlite::fromJSON(settled_a$value, simplifyVector = TRUE)$response,
    "Slow A"
  )
})

test_that("interrupt_active cancels queued expert requests before starting", {
  skip_if_not_installed("coro")
  skip_if_not_installed("later")
  skip_if_not_installed("promises")

  expert_a <- test_expert(name = "Dr. CancelQueued")
  resolve_a <- NULL
  gate_a <- promises::promise(function(resolve, reject) {
    resolve_a <<- resolve
  })
  chat_a <- fake_chat(text = list("First answer.", "Second answer."))
  base_stream_a <- chat_a$stream_async
  chat_a$stream_async <- function(
    prompt = NULL,
    stream = c("text", "content"),
    controller = NULL
  ) {
    inner <- base_stream_a(
      prompt = prompt,
      stream = stream,
      controller = controller
    )
    coro::async_generator(function() {
      coro::await(gate_a)
      repeat {
        chunk <- inner()
        if (promises::is.promising(chunk)) {
          chunk <- coro::await(chunk)
        }
        if (coro::is_exhausted(chunk)) {
          break
        }
        coro::yield(chunk)
      }
      coro::exhausted()
    })()
  }

  session <- tempest_session(
    "Cancel queued expert request topic",
    config = tempest_config(
      chat_fn = function(role, model, system_prompt, echo) {
        if (identical(role, "expert")) {
          return(chat_a)
        }
        fake_chat()
      }
    ),
    experts = list(expert_a)
  )
  manager <- tempest:::tempest_session_expert_manager(session)

  p1 <- manager$request_completion_async(
    expert_a@expert_id,
    "First prompt",
    stage = "dialogue"
  )
  p2 <- manager$request_completion_async(
    expert_a@expert_id,
    "Second prompt",
    stage = "dialogue"
  )
  later::run_now(0.02)
  expect_identical(length(chat_a$.calls()), 1L)

  expect_identical(manager$interrupt_active("user_interrupt"), TRUE)

  resolve_a(TRUE)
  await_tempest_promise(p1)
  s2 <- await_tempest_promise(p2)
  expect_s3_class(s2$error, "tempest_deputy_expert_error")
  expect_match(
    conditionMessage(s2$error),
    "interrupted before starting",
    fixed = TRUE
  )
  expect_identical(length(chat_a$.calls()), 1L)
})

test_that("session wrap-up, microcompact, clear_tool_results, and usage delegate to adapters", {
  expert <- test_expert(name = "Dr. SessionControls")
  mod_chat <- fake_chat(text = list("ok"))
  exp_chat <- fake_chat(text = list("ok"))
  config <- tempest_config(
    chat_fn = function(role, model, system_prompt, echo) {
      if (identical(role, "expert")) {
        return(exp_chat)
      }
      mod_chat
    }
  )
  session <- tempest_session(
    "Session runtime controls",
    config = config,
    experts = list(expert)
  )

  manager <- tempest:::tempest_session_expert_manager(session)
  manager$get_or_create(expert@expert_id)

  usage <- tempest:::tempest_session_usage(session)
  expect_named(
    usage,
    c(
      "requests",
      "tool_calls",
      "input_tokens",
      "output_tokens",
      "cached_tokens",
      "total_tokens",
      "known_cost_usd"
    )
  )
  expect_identical(usage$requests, 0L)
  expect_identical(
    tempest:::tempest_session_microcompact(session),
    list(cleared = 0L, moderator_cleared = 0L, expert_cleared = 0L)
  )
  expect_identical(tempest:::tempest_session_request_wrap_up(session), FALSE)
  expect_no_error(tempest:::tempest_session_clear_tool_results(session))

  moderator <- tempest:::tempest_session_chat(session, "moderator")
  seen <- new.env(parent = emptyenv())
  seen$wrap_up <- NULL
  seen$interrupt <- NULL
  rlang::env_binding_unlock(manager, c("request_wrap_up", "interrupt_active"))
  manager$request_wrap_up <- function(reason = NULL) {
    seen$wrap_up <- reason
    TRUE
  }
  manager$interrupt_active <- function(reason = "interrupted") {
    seen$interrupt <- reason
    TRUE
  }
  rlang::env_binding_lock(manager, c("request_wrap_up", "interrupt_active"))
  expect_no_error(moderator$request_wrap_up("user_stop"))
  expect_no_error(moderator$interrupt("user_interrupt"))
  expect_identical(seen$wrap_up, "user_stop")
  expect_identical(seen$interrupt, "user_interrupt")
})
