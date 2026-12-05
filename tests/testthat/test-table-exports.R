test_that("CSV and Excel downloads omit the table row numbers", {
  fixture <- tempfile("article-", fileext = ".html")
  writeLines("<p>The comparison was t(30) = 2.12, p = .043.</p>", fixture)
  on.exit(unlink(fixture), add = TRUE)
  app <- shinytest2::AppDriver$new(load_timeout = 30000)
  on.exit(app$stop(), add = TRUE)

  app$upload_file(files = fixture)
  app$wait_for_value(output = "table", timeout = 15000)
  row <- app$get_js("document.querySelector('#table tbody').innerText")
  expect_true(startsWith(row, "1\t"))
  app$get_js("
    (() => {
      window.statcheckTestExports = [];
      const createObjectURL = URL.createObjectURL;
      URL.createObjectURL = function(blob) {
        const reader = new FileReader();
        reader.onload = () => window.statcheckTestExports.push(reader.result);
        reader.readAsDataURL(blob);
        return createObjectURL.call(this, blob);
      };
    })()")

  for (i in seq_along(c("csv", "excel"))) {
    kind <- c("csv", "excel")[i]
    app$click(selector = "#table .buttons-collection")
    app$click(selector = paste0(".dt-button-collection .buttons-", kind))
    app$wait_for_js(paste0("window.statcheckTestExports.length === ", i),
                    timeout = 10000)
  }

  csv_uri <- app$get_js("window.statcheckTestExports[0]")
  csv <- rawToChar(jsonlite::base64_dec(sub("^[^,]+,", "", csv_uri)))
  expected <- c("File", "Statistical reference", "Computed p-value", "Consistency")
  expect_identical(names(read.csv(text = csv, check.names = FALSE)), expected)

  xlsx_uri <- app$get_js("window.statcheckTestExports[1]")
  xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(xlsx), add = TRUE)
  writeBin(jsonlite::base64_dec(sub("^[^,]+,", "", xlsx_uri)), xlsx)
  sheet <- xml2::read_xml(unz(xlsx, "xl/worksheets/sheet1.xml"))
  file_cell <- xml2::xml_find_first(sheet, "//*[local-name()='c'][.//*[local-name()='t' and text()='File']]")
  header <- xml2::xml_text(xml2::xml_find_all(xml2::xml_parent(file_cell), ".//*[local-name()='t']"))
  expect_identical(header, expected)
  expect_true(startsWith(xml2::xml_attr(file_cell, "r"), "A"))
})
