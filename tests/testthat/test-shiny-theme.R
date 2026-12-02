test_that("tempest_bs_theme builds a Bootstrap 5 theme with dark-mode rules and no web fonts", {
  skip_if_not_installed("bslib")
  skip_if_not_installed("sass")
  withr::local_options(sass.cache = FALSE)

  theme <- tempest:::tempest_bs_theme()
  expect_identical(bslib::is_bs_theme(theme), TRUE)

  css <- sass::sass(
    theme,
    options = sass::sass_options(output_style = "compressed")
  )
  expect_match(css, "[data-bs-theme='dark']", fixed = TRUE)
  expect_match(css, ".tempest-brand", fixed = TRUE)
  expect_no_match(css, "fonts.googleapis.com", fixed = TRUE)
  expect_no_match(css, "use.typekit.net", fixed = TRUE)
})

test_that("tempest_brand_title and tempest_page_sidebar_title render brand chrome and dark mode", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  brand_html <- as.character(tempest:::tempest_brand_title("Researcher"))
  expect_match(brand_html, "tempest.svg", fixed = TRUE)
  expect_match(brand_html, "tempest-brand", fixed = TRUE)
  expect_match(brand_html, "Researcher", fixed = TRUE)

  header_html <- as.character(tempest:::tempest_page_sidebar_title(
    "Researcher"
  ))
  expect_match(header_html, "tempest.svg", fixed = TRUE)
  expect_match(header_html, "bslib-input-dark-mode", fixed = TRUE)
  expect_match(header_html, 'id="dark_mode"', fixed = TRUE)
})

test_that("redesigned tempest.svg logo is valid accessible SVG", {
  logo_path <- system.file("shiny", "logos", "tempest.svg", package = "tempest")
  skip_if(identical(logo_path, ""), "Logo file not found")

  doc <- xml2::read_xml(logo_path)
  expect_identical(xml2::xml_name(doc), "svg")
  expect_identical(xml2::xml_attr(doc, "aria-label"), "tempest")
  expect_identical(xml2::xml_attr(doc, "viewBox"), "0 0 64 64")
})

test_that("mind map adapts node colors for dark mode", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  app <- tempest:::tempest_shiny_module_env()
  mindmap <- list(
    nodes = list(
      list(id = "root", label = "Topic", source_ids = c("S1", "S2"))
    ),
    edges = list()
  )

  light_vn <- app$mindmap_to_visnetwork(mindmap, dark = FALSE)
  dark_vn <- app$mindmap_to_visnetwork(mindmap, dark = TRUE)

  expect_identical(
    identical(light_vn$nodes$color, dark_vn$nodes$color),
    FALSE
  )
})
