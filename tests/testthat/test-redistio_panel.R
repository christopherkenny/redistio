test_that('`redistio_panel()` validates inputs', {
  expect_error(redistio_panel(c('a', 'b'), render = identity))
  expect_error(redistio_panel('a'))
  expect_error(redistio_panel('a', render = identity, ui = identity))
})

test_that('`format_panel_table()` formats numbers and blanks NAs', {
  html <- as.character(format_panel_table(data.frame(x = c(1730210, NA))))
  expect_match(html, '1,730,210', fixed = TRUE)
  expect_no_match(html, 'NA', fixed = TRUE)
})

test_that('render panels update with the plan', {
  panel <- redistio_panel('n', render = \(plan) sum(!is.na(plan)))
  plan <- shiny::reactiveVal(c(1L, NA_integer_))

  shiny::testServer(panel$server, args = list(ctx = list(plan = plan)), {
    expect_match(output$panel$html, '1')
    plan(c(1L, 2L))
    session$flushReact()
    expect_match(output$panel$html, '2')
  })
})
