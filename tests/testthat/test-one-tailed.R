test_that("the results explain the effect of the one-tailed check", {
  fixtures <- withr::local_tempdir()
  wording <- file.path(fixtures, "wording.html")
  plain <- file.path(fixtures, "plain.html")
  writeLines(
    paste0(
      "<html><body><p>We used one-tailed tests. ",
      "Here t(10) = 2.00, p = .037. Also t(10) = 2.00, p = .073.</p></body></html>"
    ),
    wording
  )
  writeLines("<html><body><p>Here t(10) = 2.00, p = .037.</p></body></html>", plain)

  app <- shinytest2::AppDriver$new(
    app_dir = testthat::test_path("../.."), name = "one-tailed-results"
  )
  withr::defer(app$stop())
  expect_true(app$get_js(
    "document.body.textContent.includes('Check the paper to confirm which tests were one-tailed.')"
  ))
  app$upload_file(files = c(wording, plain))

  table_rows <- paste0(
    "JSON.stringify(Array.from(document.querySelectorAll('#table table tr'), ",
    "row => Array.from(row.cells, cell => cell.textContent)))"
  )
  three_rows <- "document.querySelectorAll('#table table tbody tr').length === 3"
  app$wait_for_js(three_rows)
  displayed <- jsonlite::fromJSON(app$get_js(table_rows))
  status <- match("One-tailed check", displayed[1, ])
  p_value <- match("Computed p-value", displayed[1, ])
  consistency <- match("Consistency", displayed[1, ])

  expect_identical(displayed[-1, status], c("Adjusted", "Wording found", ""))
  expect_identical(displayed[-1, p_value], c("0.03669", "0.07339", "0.07339"))
  expect_identical(
    displayed[-1, consistency],
    c("Consistent", "Consistent", "Decision Inconsistency")
  )

  app$set_inputs(one_tail = FALSE)
  app$wait_for_js(paste0(
    three_rows, " && !document.querySelector('#table table').textContent.includes('One-tailed check')"
  ))
  displayed <- jsonlite::fromJSON(app$get_js(table_rows))
  expect_false("One-tailed check" %in% displayed[1, ])
  expect_identical(
    displayed[-1, consistency],
    c("Decision Inconsistency", "Consistent", "Decision Inconsistency")
  )
})
