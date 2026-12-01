# Shared bslib theme, branding, and dark-mode contrast helpers for all
# built-in Tempest Shiny applications (`tempest_app()`,
# `tempest_researcher_app()`, and `tempest_app(demo = TRUE)`).

tempest_bs_theme <- function(rules = NULL) {
  brand_path <- tempest_pkg_file("shiny", "_brand.yml")
  use_brand <- nzchar(brand_path) &&
    file.exists(brand_path) &&
    requireNamespace("brand.yml", quietly = TRUE)

  theme <- if (use_brand) {
    bslib::bs_theme(
      version = 5,
      preset = "shiny",
      brand = brand_path
    )
  } else {
    bslib::bs_theme(
      version = 5,
      preset = "shiny",
      brand = FALSE,
      bg = "#FCFDFE",
      fg = "#162430",
      primary = "#2B6476",
      secondary = "#556674",
      success = "#2E7D5B",
      info = "#3D8094",
      warning = "#D99B26",
      danger = "#B4434D",
      base_font = c(
        "system-ui",
        "-apple-system",
        "BlinkMacSystemFont",
        "Segoe UI",
        "Roboto",
        "sans-serif"
      ),
      heading_font = c(
        "system-ui",
        "-apple-system",
        "BlinkMacSystemFont",
        "Segoe UI",
        "Roboto",
        "sans-serif"
      ),
      code_font = c(
        "ui-monospace",
        "SFMono-Regular",
        "Menlo",
        "Monaco",
        "Consolas",
        "monospace"
      ),
      "border-radius" = "0.5rem",
      "card-border-radius" = "0.75rem"
    )
  }

  theme <- bslib::bs_add_variables(
    theme,
    "primary-dark" = "#5eb8d0",
    "link-dark" = "#7cc9df",
    "link-dark-hover" = "#a8e0ee",
    .where = "defaults"
  )

  theme <- bslib::bs_add_rules(theme, tempest_bs_theme_rules())
  if (!is.null(rules) && length(rules) > 0L) {
    theme <- bslib::bs_add_rules(theme, rules)
  }
  theme
}

tempest_bs_theme_rules <- function() {
  paste(
    c(
      ":root {",
      "  --tempest-serif: ui-serif, Georgia, 'Iowan Old Style', 'Palatino Linotype', serif;",
      "}",
      "",
      "/* Dark-mode contrast polish for Tempest teal primary & links. */",
      "[data-bs-theme='dark'] {",
      "  --bs-primary: #{$primary-dark};",
      "  --bs-primary-rgb: #{to-rgb($primary-dark)};",
      "  --bs-link-color: #{$link-dark};",
      "  --bs-link-color-rgb: #{to-rgb($link-dark)};",
      "  --bs-link-hover-color: #{$link-dark-hover};",
      "  --bs-link-hover-color-rgb: #{to-rgb($link-dark-hover)};",
      "  --bs-primary-text-emphasis: #{$link-dark};",
      "  --bs-primary-bg-subtle: rgba(94, 184, 208, 0.16);",
      "  --bs-primary-border-subtle: rgba(94, 184, 208, 0.34);",
      "}",
      "",
      "[data-bs-theme='dark'] .btn-primary {",
      "  --bs-btn-color: #ffffff;",
      "  --bs-btn-bg: #2b6e82;",
      "  --bs-btn-border-color: #2b6e82;",
      "  --bs-btn-hover-color: #ffffff;",
      "  --bs-btn-hover-bg: #35839a;",
      "  --bs-btn-hover-border-color: #35839a;",
      "  --bs-btn-active-color: #ffffff;",
      "  --bs-btn-active-bg: #245d6e;",
      "  --bs-btn-active-border-color: #245d6e;",
      "  --bs-btn-disabled-color: #ffffff;",
      "  --bs-btn-disabled-bg: #2b6e82;",
      "  --bs-btn-disabled-border-color: #2b6e82;",
      "}",
      "",
      "[data-bs-theme='dark'] .btn-outline-primary {",
      "  --bs-btn-color: #{$link-dark};",
      "  --bs-btn-border-color: rgba(124, 201, 223, 0.55);",
      "  --bs-btn-hover-color: #0f202e;",
      "  --bs-btn-hover-bg: #{$primary-dark};",
      "  --bs-btn-hover-border-color: #{$primary-dark};",
      "  --bs-btn-active-color: #0f202e;",
      "  --bs-btn-active-bg: #{$link-dark};",
      "  --bs-btn-active-border-color: #{$link-dark};",
      "}",
      "",
      "[data-bs-theme='dark'] .btn-outline-secondary {",
      "  --bs-btn-color: #c7d5df;",
      "  --bs-btn-border-color: rgba(199, 213, 223, 0.38);",
      "  --bs-btn-hover-color: #ffffff;",
      "  --bs-btn-hover-bg: rgba(199, 213, 223, 0.14);",
      "  --bs-btn-hover-border-color: rgba(199, 213, 223, 0.6);",
      "  --bs-btn-active-color: #ffffff;",
      "  --bs-btn-active-bg: rgba(199, 213, 223, 0.22);",
      "  --bs-btn-active-border-color: rgba(199, 213, 223, 0.7);",
      "}",
      "",
      "/* Unified navbar brand & spacing across Tempest apps. */",
      ".tempest-brand {",
      "  display: inline-flex;",
      "  align-items: center;",
      "  gap: 0.55rem;",
      "  font-weight: 650;",
      "  letter-spacing: -0.02em;",
      "  line-height: 1;",
      "}",
      "",
      ".tempest-brand-logo {",
      "  display: block;",
      "  flex: 0 0 auto;",
      "  border-radius: 0.45rem;",
      "}",
      "",
      ".tempest-brand-subtitle {",
      "  color: var(--bs-secondary-color);",
      "  font-weight: 500;",
      "  font-size: 0.88em;",
      "}",
      "",
      ".tempest-brand-sep {",
      "  color: var(--bs-border-color);",
      "  font-weight: 400;",
      "}",
      "",
      "/* Keep accordion sections inside bslib sidebars clean and borderless. */",
      ".bslib-sidebar-layout > .sidebar .accordion {",
      "  --bs-accordion-bg: transparent;",
      "  --bs-accordion-active-bg: var(--bs-primary-bg-subtle);",
      "  --bs-accordion-active-color: var(--bs-primary-text-emphasis);",
      "  --bs-accordion-border-color: var(--bs-border-color-translucent);",
      "}"
    ),
    collapse = "\n"
  )
}

tempest_logo_resource_path <- function(prefix = "tempest-logos") {
  logo_dir <- system.file("shiny", "logos", package = "tempest")
  if (!nzchar(logo_dir) || !dir.exists(logo_dir)) {
    return("logos")
  }

  target <- normalizePath(logo_dir, winslash = "/", mustWork = TRUE)
  paths <- shiny::resourcePaths()
  current <- if (prefix %in% names(paths)) {
    unname(paths[[prefix]])
  } else {
    NULL
  }
  if (!is.null(current)) {
    current <- normalizePath(current, winslash = "/", mustWork = FALSE)
  }
  if (!is.null(current) && !identical(current, target)) {
    suffix <- sum(utf8ToInt(target)) %% 100000L
    prefix <- paste0(prefix, "-", suffix)
    current <- if (prefix %in% names(paths)) {
      unname(paths[[prefix]])
    } else {
      NULL
    }
    if (!is.null(current)) {
      current <- normalizePath(current, winslash = "/", mustWork = FALSE)
    }
  }
  if (is.null(current)) {
    shiny::addResourcePath(prefix, target)
  }
  prefix
}

tempest_logo_src <- function() {
  paste0(tempest_logo_resource_path(), "/tempest.svg")
}

tempest_brand_title <- function(subtitle = NULL, logo_size = 28L) {
  shiny::span(
    class = "tempest-brand",
    shiny::tags$img(
      src = tempest_logo_src(),
      alt = "",
      width = as.integer(logo_size),
      height = as.integer(logo_size),
      class = "tempest-brand-logo"
    ),
    shiny::span("tempest"),
    if (!is.null(subtitle) && nzchar(subtitle)) {
      shiny::tagList(
        shiny::span(class = "tempest-brand-sep", `aria-hidden` = "true", "/"),
        shiny::span(class = "tempest-brand-subtitle", subtitle)
      )
    }
  )
}

tempest_page_sidebar_title <- function(
  subtitle = NULL,
  dark_mode_id = "dark_mode"
) {
  shiny::div(
    class = "d-flex align-items-center justify-content-between w-100 gap-2",
    tempest_brand_title(subtitle = subtitle),
    bslib::input_dark_mode(id = dark_mode_id)
  )
}

tempest_favicon_head <- function() {
  shiny::tags$link(
    rel = "icon",
    type = "image/svg+xml",
    href = tempest_logo_src()
  )
}
