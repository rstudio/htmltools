# Some basic test coverage of asFillContainer() and asFillItem().
# Note that these expectations aren't as important as the e2e test coverage
# we'll have via bslib::card(), shiny::plotOutput(), shiny::uiOutput()
# (those will also be testing the client-side CSS)
test_that("asFillContainer() and asFillItem()", {

  x <- bindFillRole(div(), container = TRUE)
  expect_true(
    doRenderTags(x) == "<div class=\"html-fill-container\"></div>"
  )
  expect_equal(htmlDependencies(x), list(fillDependencies()))

  x <- bindFillRole(div(), item = TRUE)
  expect_true(
    doRenderTags(x) == "<div class=\"html-fill-item\"></div>"
  )
  expect_equal(htmlDependencies(x), list(fillDependencies()))

  x <- bindFillRole(x, container = TRUE, overwrite = TRUE)
  expect_true(
    doRenderTags(x) == "<div class=\"html-fill-container\"></div>"
  )

  x <- bindFillRole(
    div(span()), .cssSelector = "span", container = TRUE, item = TRUE
  )
  expect_true(
    doRenderTags(x) == "<div>\n  <span class=\"html-fill-item html-fill-container\"></span>\n</div>"
  )

  x <- bindFillRole(x, .cssSelector = "span", container = FALSE, item = FALSE, overwrite = TRUE)

  expect_true(
    doRenderTags(x) == "<div>\n  <span></span>\n</div>"
  )

  x <- bindFillRole(
    tagList(div(span())), .cssSelector = "span", container = TRUE
  )
  expect_true(
    doRenderTags(x) == "<div>\n  <span class=\"html-fill-container\"></span>\n</div>"
  )

  expect_warning(
    bindFillRole(tagList()),
    "htmltools::tag"
  )
  expect_warning(
    bindFillRole(tagList()),
    "htmltools::tag"
  )

  expect_warning(
    bindFillRole(div(span()), .cssSelector = "foo"),
    "cssSelector"
  )
})
test_that("bindFillRole can select tags in a rendered object", {
  .GlobalEnv$as.tags.htmltools_test_fill <- function(x, ...) x$tags
  on.exit(rm("as.tags.htmltools_test_fill", pos = .GlobalEnv), add = TRUE)

  wrapped <- structure(list(tags = div()), class = "htmltools_test_fill")
  expect_true(tagQuery(bindFillRole(wrapped, item = TRUE))$hasClass("html-fill-item"))

  wrapped$tags <- tagList(div(id = "target", class = "html-fill-container"), span())
  result <- bindFillRole(wrapped, item = TRUE, overwrite = TRUE, .cssSelector = "#target")
  expect_identical(
    renderTags(result)$html,
    renderTags(tagList(div(id = "target", class = "html-fill-item"), span()))$html
  )
  expect_identical(findDependencies(result)[[1L]]$name, "htmltools-fill")
})
