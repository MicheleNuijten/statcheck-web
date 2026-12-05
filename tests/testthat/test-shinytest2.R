library(shinytest2)

test_that("a PDF upload displays its recalculated statistical result", {
  app <- AppDriver$new(name = "pdf-upload", load_timeout = 30000)
  on.exit(app$stop(), add = TRUE)

  app$upload_file(files = normalizePath("Paper1.pdf"))
  app$wait_for_value(output = "table", timeout = 15000)

  result <- app$get_js("
    (() => {
      const rows = Array.from(document.querySelectorAll('#table tbody tr'));
      const row = rows.find(tr => tr.cells.length === 5 &&
        tr.cells[2].textContent.trim().startsWith('t(37)'));
      return row ? [1, 3, 4].map(i => row.cells[i].textContent.trim()) : null;
    })()
  ")
  expect_equal(unlist(result), c("Paper1.pdf", "0.00002", "Consistent"))
})
