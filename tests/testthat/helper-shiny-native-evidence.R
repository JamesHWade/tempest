native_openai_json_turn <- function(
  claim_text = "native-backed app claim",
  url = "https://example.org/native-app-source",
  title = "Native app source"
) {
  ellmer::AssistantTurn(
    contents = list(
      ellmer::ContentText(claim_text)
    ),
    json = list(
      output = list(
        list(
          type = "web_search_call",
          action = list(type = "search")
        ),
        list(
          type = "message",
          content = list(list(
            type = "output_text",
            text = claim_text,
            annotations = list(list(
              type = "url_citation",
              title = title,
              url = url,
              snippet = claim_text
            ))
          ))
        )
      )
    )
  )
}

test_expert <- function(
  expert_id = "expert.test",
  name = "Dr. Test",
  title = "Research specialist",
  description = "A test expert profile.",
  instructions = "Answer the assigned question with explicit evidence.",
  initial_questions = character()
) {
  tempest_expert(
    name = name,
    title = title,
    description = paste0(description, "\nFixture label: ", expert_id),
    instructions = instructions,
    initial_questions = initial_questions
  )
}
