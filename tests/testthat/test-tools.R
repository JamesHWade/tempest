test_that("retrieval tools expose canonical research vocabulary", {
  store <- tempest_research_workspace()
  store$upsert_retrieved_resource(test_typed_web_resource(
    "https://example.org/1"
  ))
  source_id <- store$list_retrieved_sources()[[1]]$id
  retriever <- tempest_retriever(
    config = tempest_config(cache_dir = withr::local_tempdir()),
    workspace = store
  )
  tools <- tempest:::tempest_research_tools(
    retriever,
    role = "expert",
    search_provider = "wikipedia"
  )
  tool_names <- vapply(tools, function(tool) tool@name, character(1))
  by_name <- function(name) tools[[match(name, tool_names)]]

  expect_contains(
    tool_names,
    c(
      "web_search",
      "fetch_url",
      "get_retrieved_source",
      "list_retrieved_sources",
      "list_proposed_claims",
      "add_proposed_claim",
      "get_proposed_claim",
      "get_evidence_for_proposed_claim",
      "list_unsupported_proposed_claims"
    )
  )

  added <- by_name("add_proposed_claim")(
    claim_text = "Claim tools store source-backed claims.",
    source_ids = source_id,
    confidence = "high"
  )
  expect_contains(
    names(added),
    c(
      "claim_id",
      "claim_text",
      "source_ids",
      "confidence",
      "verification_status",
      "created_at"
    )
  )
  expect_equal(added$claim_text, "Claim tools store source-backed claims.")
  expect_equal(added$source_ids, source_id)
  expect_equal(added$confidence, "high")
  expect_equal(added$verification_status, "unverified")
  expect_equal(added$support_score, NA_real_)

  claims <- by_name("list_proposed_claims")()
  expect_length(claims, 1)
  expect_equal(claims[[1]]$claim_id, added$claim_id)

  claim <- by_name("get_proposed_claim")(added$claim_id)
  expect_equal(claim$claim_id, added$claim_id)
  expect_equal(claim$retrieved_resources[[1]]$source_id, source_id)
  missing_claim <- by_name("get_proposed_claim")("Cmissing")
  expect_identical(missing_claim$found, FALSE)
  expect_identical(missing_claim$claim_id, "Cmissing")
  missing_source <- by_name("get_retrieved_source")("Smissing")
  expect_identical(missing_source$found, FALSE)
  expect_identical(missing_source$source_id, "Smissing")

  span <- tempest:::tempest_evidence_span(
    source_id = source_id,
    quote = "Photosynthesis",
    relevance_score = 0.8
  )
  span_id <- store$add_evidence_span(span)
  store$link_evidence_to_proposed_claim(added$claim_id, span_id)
  evidence <- by_name("get_evidence_for_proposed_claim")(added$claim_id)
  expect_equal(evidence$claim$claim_id, added$claim_id)
  expect_equal(evidence$evidence_spans[[1]]$quote, "Photosynthesis")
  expect_equal(evidence$cited_sources[[1]]$source_id, source_id)
  missing_evidence <- by_name("get_evidence_for_proposed_claim")("Cmissing")
  expect_identical(missing_evidence$found, FALSE)
  expect_identical(missing_evidence$claim_id, "Cmissing")

  expect_length(by_name("list_unsupported_proposed_claims")(), 0)
  store$verify_proposed_claims_batch(
    list(tempest_claim_support(
      claim_id = added$claim_id,
      evidence_span_id = span_id,
      source_id = source_id,
      verification_status = "unsupported",
      support_score = 0.2,
      rationale = "The exact evidence span does not support the claim."
    )),
    verified_at = "2026-08-16T12:03:00Z"
  )
  unsupported <- by_name("list_unsupported_proposed_claims")()
  expect_length(unsupported, 1)
  expect_equal(unsupported[[1]]$claim_id, added$claim_id)

  expect_equal(
    intersect(
      tool_names,
      c(
        "get_source",
        "list_sources",
        "list_claims",
        "add_claim",
        "get_claim",
        "get_evidence_for_claim",
        "list_unsupported_claims",
        "list_facts",
        "add_fact"
      )
    ),
    character()
  )
})

test_that("research tool effects obey Deputy's capability and mode policies", {
  retriever <- tempest_retriever(
    config = tempest_config(cache_dir = withr::local_tempdir())
  )
  tools <- tempest:::tempest_research_tools(
    retriever,
    role = "expert",
    search_provider = "wikipedia"
  )
  tool_names <- vapply(tools, \(tool) tool@name, character(1))
  read_names <- c(
    "get_retrieved_source",
    "list_retrieved_sources",
    "list_proposed_claims",
    "get_proposed_claim",
    "get_evidence_for_proposed_claim",
    "list_unsupported_proposed_claims"
  )
  web_names <- c("web_search", "fetch_url")
  allowed_names <- function(permissions) {
    allowed <- vapply(
      tools,
      function(tool) {
        result <- deputy::permissions_check(
          permissions,
          tool@name,
          list(),
          context = list(tool_annotations = tool@annotations)
        )
        S7::S7_inherits(result, deputy::PermissionResultAllow)
      },
      logical(1)
    )
    tool_names[allowed]
  }

  standard <- tempest:::tempest_deputy_adapter_permissions(tool_names)
  policy <- function(...) {
    do.call(
      deputy::Permissions,
      utils::modifyList(
        tempest:::tempest_deputy_adapter_permission_reference(standard),
        list(...),
        keep.null = TRUE
      )
    )
  }
  expect_setequal(
    allowed_names(standard),
    c(read_names, web_names, "add_proposed_claim")
  )

  plan <- policy(mode = "plan", tool_allowlist = NULL)
  expect_setequal(allowed_names(plan), read_names)
  expect_setequal(
    allowed_names(policy(mode = "plan", tool_allowlist = tool_names)),
    read_names
  )

  offline <- policy(web = FALSE)
  expect_setequal(
    allowed_names(offline),
    c(read_names, "add_proposed_claim")
  )

  readonly <- policy(mode = "readonly", tool_allowlist = read_names)
  expect_setequal(allowed_names(readonly), read_names)
})

test_that("web tools produce only their delegated retriever spans", {
  local_otel_opt_in()
  state <- local_fake_otel()
  retriever <- tempest_retriever(
    config = tempest_config(
      cache_dir = withr::local_tempdir(),
      cache_enabled = FALSE
    )
  )
  local_mocked_bindings(
    tempest_now_utc = function() "2026-08-20T12:00:00.000000Z",
    tempest_wiki_search = function(query, limit = 8L) {
      tempest:::tempest_search_results(
        title = "Tool result",
        url = "https://example.com/tool-result",
        snippet = "Tool snippet"
      )
    },
    tempest_fetch_url_text = function(url, user_agent = NULL) {
      list(
        kind = "html",
        text = "Tool body",
        title = "Tool source",
        error = NULL
      )
    }
  )
  tools <- tempest:::tempest_tools_web(
    retriever,
    search_provider = "wikipedia"
  )
  tool_names <- vapply(tools, \(tool) tool@name, character(1))
  by_name <- function(name) tools[[match(name, tool_names)]]

  search <- by_name("web_search")("private tool query", k = 1L)
  fetched <- by_name("fetch_url")("https://example.com/private-tool-url")

  expect_identical(nrow(search), 1L)
  expect_identical(fetched$title, "Tool source")
  expect_identical(
    vapply(state$spans, \(span) span$name, character(1)),
    c("tempest.retrieval.search", "tempest.retrieval.fetch")
  )
  expect_identical(
    vapply(state$spans, \(span) span$end_count, integer(1)),
    c(1L, 1L)
  )
})

test_that("native harvesting keeps model prose out of source evidence", {
  workspace <- tempest_research_workspace()
  url <- "https://example.org/native-typed-evidence"
  source_id <- tempest:::tempest_source_id(url)
  model_answer <- "Model-authored answer must not become source evidence."
  local_mocked_bindings(
    tempest_now_utc = function() "2026-08-20T12:00:00.000000Z"
  )

  first_ids <- tempest:::tempest_harvest_native_sources_from_json(
    list(
      text = model_answer,
      annotations = list(list(
        url = url,
        title = "Native evidence",
        snippet = "Native evidence snippet",
        content = "Native evidence body"
      ))
    ),
    workspace
  )
  first <- workspace$get_retrieved_resource(source_id)

  expect_identical(first_ids, source_id)
  expect_identical(S7::S7_inherits(first, tempest:::TempestResource), TRUE)
  expect_identical(first@resource_kind, "web")
  expect_identical(first@locator, url)
  expect_identical(first@title, "Native evidence")
  expect_identical(first@media_type, "text/html")
  expect_identical(first@resource_id, source_id)
  expect_identical(first@content, "Native evidence body")
  expect_identical(first@metadata$kind, "native_search")
  expect_identical(first@metadata$provider_tool, "native")
  expect_identical(first@metadata$snippet, "Native evidence snippet")
  expect_identical(first@metadata$content_text, "Native evidence body")
  expect_null(first@metadata$context_text)
  expect_no_match(
    jsonlite::toJSON(
      tempest:::tempest_resource_data(first, include_content = TRUE),
      auto_unbox = TRUE
    ),
    model_answer,
    fixed = TRUE
  )

  second_ids <- tempest:::tempest_harvest_native_sources_from_json(
    list(url = url),
    workspace
  )
  merged <- workspace$get_retrieved_resource(source_id)
  presented <- workspace$get_retrieved_source(source_id)

  expect_identical(second_ids, source_id)
  expect_identical(merged@title, first@title)
  expect_identical(merged@content, first@content)
  expect_identical(merged@metadata, first@metadata)
  expect_identical(presented$id, source_id)
  expect_identical(presented$content_text, "Native evidence body")
  expect_identical(presented$snippet, "Native evidence snippet")
})

test_that("URL-only native harvesting preserves fetched evidence beyond snippets", {
  workspace <- tempest_research_workspace()
  url <- "https://example.org/native-fetched-evidence"
  quote <- "Captured evidence beyond the initial snippet."
  body <- paste(strrep("Introduction. ", 30), quote)
  resource <- tempest_resource(
    resource_kind = "web",
    locator = url,
    title = "Fetched evidence",
    media_type = "text/html",
    resource_id = tempest:::tempest_source_id(url),
    content = body,
    metadata = list(kind = "html", snippet = substr(body, 1, 300))
  )
  workspace$upsert_retrieved_resource(resource)
  span <- tempest_evidence_span(source_id = resource@resource_id, quote = quote)
  workspace$add_evidence_span(span)

  ids <- tempest:::tempest_harvest_native_sources_from_json(
    list(url = url),
    workspace
  )
  merged <- workspace$get_retrieved_resource(resource@resource_id)

  expect_identical(ids, resource@resource_id)
  expect_identical(merged@content, body)
  expect_identical(merged@content_hash, resource@content_hash)
  expect_identical(workspace$get_evidence_span(span@evidence_span_id), span)
  expect_no_match(resource@metadata$snippet, quote, fixed = TRUE)
  expect_no_error(workspace$validate_integrity())
})

test_that("native harvesting admits newly captured evidence", {
  workspace <- tempest_research_workspace()
  url <- "https://example.org/native-updated-evidence"
  tempest:::tempest_harvest_native_sources_from_json(
    list(url = url, content = "Original captured body."),
    workspace
  )
  ids <- tempest:::tempest_harvest_native_sources_from_json(
    list(url = url, content = "Updated captured body."),
    workspace
  )
  merged <- workspace$get_retrieved_resource(ids[[1]])

  expect_identical(merged@content, "Updated captured body.")
  expect_identical(
    merged@content_hash,
    tempest:::tempest_product_content_hash(
      "Updated captured body.",
      "text/html"
    )
  )
})

test_that("answer source resolution preserves captured provider evidence", {
  workspace <- tempest_research_workspace()
  url <- "https://example.org/native-retry-source"
  resource <- tempest:::tempest_native_resource_from_url(
    url,
    title = "Native retry source",
    context_text = "Captured provider excerpt."
  )
  workspace$upsert_retrieved_resource(resource)
  model_answer <- paste("Current model answer.", url)

  source_ids <- tempest:::tempest_answer_source_ids(
    workspace,
    model_answer,
    character()
  )
  preserved <- workspace$get_retrieved_resource(resource@resource_id)

  expect_identical(source_ids, resource@resource_id)
  expect_identical(preserved, resource)
  expect_identical(preserved@content, "Captured provider excerpt.")
  expect_identical(
    preserved@metadata$context_text,
    "Captured provider excerpt."
  )
})

test_that("URL-only native citations do not capture the model answer", {
  workspace <- tempest_research_workspace()
  url <- "https://example.org/native-url-only"
  model_answer <- "Unsupported model-authored assertion."

  source_ids <- tempest:::tempest_harvest_native_sources_from_json(
    list(
      text = model_answer,
      annotations = list(list(
        url = url,
        title = "URL-only native citation"
      ))
    ),
    workspace
  )
  resource <- workspace$get_retrieved_resource(source_ids[[1]])
  data <- tempest:::tempest_resource_data(resource, include_content = TRUE)

  expect_identical(source_ids, tempest:::tempest_source_id(url))
  expect_null(data$content)
  expect_identical(
    names(data$metadata),
    c("kind", "provider_tool")
  )
  expect_no_match(
    jsonlite::toJSON(data, auto_unbox = TRUE, null = "null"),
    model_answer,
    fixed = TRUE
  )
})

test_that("native harvesting respects ResearchWorkspace max_sources without failing", {
  workspace <- tempest_research_workspace(max_sources = 2L)
  ids <- tempest:::tempest_harvest_native_sources_from_json(
    list(
      annotations = list(
        list(url = "https://example.org/a", title = "A"),
        list(url = "https://example.org/b", title = "B"),
        list(url = "https://example.org/c", title = "C")
      )
    ),
    workspace
  )

  expect_identical(
    ids,
    c(
      tempest_source_id("https://example.org/a"),
      tempest_source_id("https://example.org/b")
    )
  )
  expect_length(workspace$list_retrieved_resources(), 2L)

  merged_ids <- tempest:::tempest_harvest_native_sources_from_json(
    list(
      annotations = list(
        list(
          url = "https://example.org/a",
          title = "A",
          content = "Updated evidence for existing source A."
        ),
        list(url = "https://example.org/d", title = "D")
      )
    ),
    workspace
  )

  expect_identical(merged_ids, tempest_source_id("https://example.org/a"))
  expect_length(workspace$list_retrieved_resources(), 2L)
  expect_identical(
    workspace$get_retrieved_resource(merged_ids[[1]])@content,
    "Updated evidence for existing source A."
  )
})

test_that("native evidence merging rejects TempestResource subclasses", {
  resource <- test_typed_web_resource("https://example.org/merge")
  subclass <- test_subclassed_resource(resource)

  expect_error(
    tempest:::tempest_merge_resource_record(resource, subclass),
    class = "tempest_research_workspace_integrity_error"
  )
  expect_error(
    tempest:::tempest_merge_resource_record(subclass, resource),
    class = "tempest_research_workspace_integrity_error"
  )
})

test_that("native merging preserves the strongest explicit evidence text", {
  url <- "https://example.org/merge-evidence-precedence"
  old_body <- tempest_resource(
    resource_kind = "web",
    locator = url,
    title = "Old full body",
    media_type = "text/html",
    content = "Old full evidence body",
    metadata = list(content_text = "Old full evidence body")
  )
  new_snippet <- tempest_resource(
    resource_kind = "web",
    locator = url,
    title = "New snippet",
    media_type = "text/html",
    content = "New short snippet",
    metadata = list(snippet = "New short snippet")
  )

  merged <- tempest:::tempest_merge_resource_record(old_body, new_snippet)
  expect_identical(merged@content, "Old full evidence body")
  expect_identical(
    merged@content_hash,
    tempest:::tempest_product_content_hash(
      "Old full evidence body",
      "text/html"
    )
  )

  old_context <- tempest_resource(
    resource_kind = "web",
    locator = url,
    title = "Old context",
    media_type = "text/html",
    content = "Old provider context",
    metadata = list(context_text = "Old provider context")
  )
  new_body <- tempest_resource(
    resource_kind = "web",
    locator = url,
    title = "New body",
    media_type = "text/html",
    content = "New full evidence body",
    metadata = list(content_text = "New full evidence body")
  )

  merged <- tempest:::tempest_merge_resource_record(old_context, new_body)
  expect_identical(merged@content, "Old provider context")
  expect_identical(
    merged@content_hash,
    tempest:::tempest_product_content_hash(
      "Old provider context",
      "text/html"
    )
  )
})

test_that("review tools keep nonscalar metadata out of source payloads", {
  workspace <- tempest_research_workspace()
  resource <- tempest_resource(
    resource_kind = "web",
    locator = "https://example.org/nonscalar-tool-metadata",
    title = "Nonscalar tool metadata",
    media_type = "text/html",
    content = "Captured tool evidence",
    metadata = list(
      snippet = list("list snippet"),
      context_text = c("first context", "second context")
    )
  )
  workspace$upsert_retrieved_resource(resource)
  restored <- tempest:::tempest_research_workspace_restore(
    tempest:::tempest_research_workspace_snapshot(workspace)
  )
  tools <- tempest:::tempest_tool_review_functions(restored)

  summaries <- tools$list_retrieved_sources()
  detail <- tools$get_retrieved_source(resource@resource_id)
  expect_identical(summaries[[1]]$snippet, NA_character_)
  expect_identical(detail$excerpt, "Captured tool evidence")
})

test_that("source-management tools expose claim tools without web tools", {
  store <- producer_test_workspace(1)
  source_id <- store$list_retrieved_sources()[[1]]$id
  retriever <- tempest_retriever(
    config = tempest_config(cache_dir = withr::local_tempdir()),
    workspace = store
  )
  tools <- c(
    tempest:::tempest_tools_evidence_read(retriever),
    tempest:::tempest_tools_evidence_write(retriever)
  )
  tool_names <- vapply(tools, function(tool) tool@name, character(1))
  by_name <- function(name) tools[[match(name, tool_names)]]

  expect_contains(
    tool_names,
    c(
      "get_retrieved_source",
      "list_retrieved_sources",
      "list_proposed_claims",
      "add_proposed_claim",
      "get_proposed_claim",
      "get_evidence_for_proposed_claim",
      "list_unsupported_proposed_claims"
    )
  )
  expect_equal(intersect(tool_names, c("web_search", "fetch_url")), character())

  added <- by_name("add_proposed_claim")(
    claim_text = "Native source management stores claims.",
    source_ids = source_id
  )
  expect_equal(added$claim_text, "Native source management stores claims.")
  expect_equal(added$source_ids, source_id)

  claims <- by_name("list_proposed_claims")()
  expect_length(claims, 1)
  expect_equal(claims[[1]]$claim_id, added$claim_id)
})

test_that("claim write tools record dynamic provenance", {
  store <- producer_test_workspace(1)
  source_id <- store$list_retrieved_sources()[[1]]$id
  retriever <- tempest_retriever(
    config = tempest_config(cache_dir = withr::local_tempdir()),
    workspace = store
  )
  expert <- test_expert(name = "Climate Expert")
  current <- list(
    session_id = "expert-session-1",
    expert_id = expert@expert_id,
    retrieval_step_id = "tool-turn-1"
  )
  tools <- c(
    tempest:::tempest_tools_evidence_read(retriever),
    tempest:::tempest_tools_evidence_write(
      retriever,
      claim_provenance = function() current
    )
  )
  tool_names <- vapply(tools, function(tool) tool@name, character(1))
  by_name <- function(name) tools[[match(name, tool_names)]]

  added <- by_name("add_proposed_claim")(
    claim_text = "Dynamic provenance is recorded.",
    source_ids = source_id
  )

  expect_equal(added$session_id, "expert-session-1")
  expect_equal(added$expert_id, expert@expert_id)
  expect_equal(added$retrieval_step_id, "tool-turn-1")
  claim <- store$list_proposed_claims()[[1]]
  expect_equal(claim@session_id, "expert-session-1")
  expect_equal(claim@expert_id, expert@expert_id)
  expect_equal(claim@retrieval_step_id, "tool-turn-1")
})

test_that("source-management tools can be registered read-only", {
  retriever <- tempest_retriever(
    config = tempest_config(cache_dir = withr::local_tempdir()),
    workspace = producer_test_workspace(1)
  )
  tools <- tempest:::tempest_tools_evidence_read(retriever)
  tool_names <- vapply(tools, function(tool) tool@name, character(1))

  expect_contains(
    tool_names,
    c(
      "get_retrieved_source",
      "list_retrieved_sources",
      "list_proposed_claims",
      "get_proposed_claim",
      "get_evidence_for_proposed_claim",
      "list_unsupported_proposed_claims"
    )
  )
  expect_equal(
    intersect(tool_names, c("add_proposed_claim", "add_fact")),
    character()
  )
})

test_that("default tool registration respects read-only evidence roles", {
  store <- producer_test_workspace(1)
  retriever <- tempest_retriever(
    config = tempest_config(cache_dir = withr::local_tempdir()),
    workspace = store
  )
  registered <- list()
  chat <- list(
    register_tools = function(tools) {
      registered[[length(registered) + 1L]] <<- tools
      invisible(NULL)
    }
  )

  tempest:::tempest_research_attach_tools(
    chat,
    retriever,
    role = "coordinator",
    search_provider = "wikipedia"
  )

  tool_names <- vapply(registered[[1]], function(tool) tool@name, character(1))
  expect_contains(
    tool_names,
    c(
      "web_search",
      "fetch_url",
      "get_proposed_claim",
      "list_unsupported_proposed_claims"
    )
  )
  expect_equal(
    intersect(tool_names, c("add_proposed_claim", "add_fact")),
    character()
  )
})
test_that("single expert generation returns deterministic scoped profiles", {
  generated <- list(
    personas = list(list(
      name = "Dr. Rivera",
      title = "Battery policy analyst",
      affiliation = "Independent",
      background = "Studies battery policy.",
      focus_areas = list("recycling", "incentives"),
      perspective = "Policy and market incentives",
      initial_questions = list("Which incentives affect recycling?")
    ))
  )
  chat <- fake_chat(structured = list(generated, generated))
  config <- tempest_config(
    models = list(
      coordinator = "test/coordinator",
      expert = "test/expert"
    ),
    chat_fn = function(role, model, system_prompt, echo) chat
  )

  first <- tempest:::tempest_generate_single_expert(
    "Battery circularity",
    "Policy analysis",
    list(),
    config,
    module = test_program_executions(
      config,
      "tools-single-expert"
    )$personas
  )
  second <- tempest:::tempest_generate_single_expert(
    "Battery circularity",
    "Policy analysis",
    list(),
    config,
    module = test_program_executions(
      config,
      "tools-single-expert"
    )$personas
  )

  expect_identical(
    S7::S7_inherits(first, tempest:::TempestExpertProfile),
    TRUE
  )
  expect_identical(first, second)
  expect_match(first@expert_id, "^expert::[a-f0-9]{64}$")
  expect_match(first@version, "^sha256-[a-f0-9]{64}$")
  expect_identical(first@name, "Dr. Rivera")
  expect_identical(first@title, "Battery policy analyst")
  expect_match(first@description, "Affiliation: Independent", fixed = TRUE)
  expect_match(
    first@description,
    "Background: Studies battery policy.",
    fixed = TRUE
  )
  expect_match(
    first@description,
    "Perspective: Policy and market incentives",
    fixed = TRUE
  )
  expect_match(first@instructions, "Policy and market incentives", fixed = TRUE)
  expect_identical(first@focus_areas, c("recycling", "incentives"))
  expect_identical(
    first@initial_questions,
    "Which incentives affect recycling?"
  )
})
