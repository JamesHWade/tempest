# Bundled Shiny module loader and runtime dependency checks

tempest_shiny_module_env <- local({
  env <- NULL

  function() {
    if (!is.null(env)) {
      return(env)
    }

    module_dir <- tempest_pkg_file("shiny", "R")
    if (identical(module_dir, "") || !dir.exists(module_dir)) {
      tempest_abort("The bundled Shiny module files were not found.")
    }

    env <<- new.env(parent = asNamespace("tempest"))
    files <- sort(list.files(
      module_dir,
      pattern = "[.][Rr]$",
      full.names = TRUE
    ))
    for (file in files) {
      sys.source(file, envir = env)
    }
    env
  }
})

tempest_shiny_panel_choices <- function() {
  c(
    "chat",
    "sources",
    "facts",
    "mindmap",
    "transcript",
    "report",
    "storm",
    "review"
  )
}

tempest_shiny_require_ui <- function(panels) {
  tempest_require("shiny", "tempest_app() builds Shiny UI.")
  tempest_require("bslib", "tempest_app() builds a bslib UI.")
  if ("chat" %in% panels) {
    tempest_shinychat_require()
    tempest_require("zip", "Tempest session downloads require zip.")
  }
  invisible(NULL)
}

tempest_shiny_require_server <- function(panels) {
  tempest_require("shiny", "tempest_app() runs Shiny modules.")
  if (any(c("chat", "storm") %in% panels)) {
    tempest_require(
      "promises",
      "Tempest Shiny background work requires promises."
    )
    tempest_require("later", "Tempest Shiny async callbacks require later.")
  }
  if ("chat" %in% panels) {
    tempest_shinychat_require()
  }
  if ("storm" %in% panels) {
    tempest_require("mirai", "the Tempest STORM panel requires mirai.")
  }
  invisible(NULL)
}

# The bundled app builds one retriever per Co-STORM session or STORM run. A
# host that owns its evidence sources replaces it through the
# `tempest.shiny.retriever` option, documented in `tempest_app()`.
tempest_shiny_host_retriever <- function(config, session = NULL) {
  factory <- getOption("tempest.shiny.retriever")
  if (is.null(factory)) {
    return(NULL)
  }
  if (!is.function(factory)) {
    tempest_abort(
      "The {.option tempest.shiny.retriever} option must be a function or `NULL`.",
      class = c("tempest_shiny_error", "tempest_error")
    )
  }
  default <- tempest_retriever(
    config = config,
    workspace = tempest_research_workspace()
  )
  retriever <- factory(config = config, session = session, default = default)
  if (is.null(retriever)) {
    return(NULL)
  }
  if (!tempest_retriever_compatible(retriever)) {
    tempest_abort(
      c(
        "The {.option tempest.shiny.retriever} function must return a retriever or `NULL`.",
        i = "A retriever has a ResearchWorkspace at {.code $workspace} and {.code search()} and {.code fetch()} methods."
      ),
      class = c("tempest_shiny_error", "tempest_error")
    )
  }
  retriever
}
