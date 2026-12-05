test_that("plain text uploads are offered and produce statcheck results", {
  app_directory <- normalizePath(file.path("..", ".."))
  previous <- setwd(app_directory)
  on.exit(setwd(previous), add = TRUE)

  app <- new.env(parent = globalenv())
  sys.source("app.R", envir = app)
  rendered <- xml2::read_html(htmltools::renderTags(app$ui)$html)
  input <- xml2::xml_find_first(rendered, "//input[@id='files']")
  expect_setequal(strsplit(xml2::xml_attr(input, "accept"), ",")[[1L]],
                  c(".pdf", ".htm", ".html", ".doc", ".docx", ".txt"))

  files <- c(tempfile(fileext = ".txt"), tempfile(fileext = ".TXT"))
  for (path in files) {
    writeLines("The comparison was t(30) = 2.12, p = .043.", path)
  }
  on.exit(unlink(files), add = TRUE)
  uploads <- data.frame(
    name = c("paper.txt", "PAPER.TXT"),
    datapath = files,
    size = file.size(files),
    type = "text/plain"
  )
  server <- function(input, output, session) app$server(input, output)
  shiny::testServer(server, {
    session$setInputs(files = uploads, one_tail = TRUE)
    table <- jsonlite::fromJSON(output$table, simplifyVector = FALSE)
    expect_setequal(unlist(table$x$data[[2L]]), uploads$name)
    expect_equal(unlist(table$x$data[[5L]]), rep("Consistent", 2L))
    expect_identical(output$error, "")
  })
})
