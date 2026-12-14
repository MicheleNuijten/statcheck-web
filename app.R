
# Setup -------------------------------------------------------------------

# Load packages
library(statcheck)
library(shiny)
library(bslib)
library(pdftools)
library(htm2txt)
library(readtext)
library(DT)
library(tools)

# Set options
options(shiny.sanitize.errors = FALSE)
options(shiny.maxRequestSize = 100 * 1024 ^ 2)

# Check a file using the same readers as statcheck.
check_upload <- function(file, one_tail) {
  file_extension <- tools::file_ext(file$name)
  suppressMessages(
    if (file_extension == "pdf") {
      statcheck::checkPDF(file$datapath, OneTailedTxt = one_tail)
    } else if (file_extension %in% c("htm", "html")) {
      statcheck::checkHTML(file$datapath, OneTailedTxt = one_tail)
    } else {
      # Extract Word documents before checking their text.
      text <- readtext::readtext(file$datapath)$text
      statcheck::statcheck(text, OneTailedTxt = one_tail)
    }
  )
}

one_tail_status <- function(results, unadjusted) {
  detected <- results$one_tailed_in_txt %in% TRUE
  status <- rep("", nrow(results))
  if (!any(detected)) {
    return(status)
  }

  # A second check is only needed for files with matching wording.
  status[detected] <- "Wording found"
  if (!is.data.frame(unadjusted) || !identical(results$raw, unadjusted$raw)) {
    status[detected] <- "Could not compare"
    return(status)
  }

  fields <- c("computed_p", "error", "decision_error")
  differences <- Map(function(adjusted, original) {
    different <- adjusted != original
    missing <- is.na(different)
    different[missing] <- xor(is.na(adjusted[missing]), is.na(original[missing]))
    different
  }, results[fields], unadjusted[fields])
  status[detected & Reduce(`|`, differences)] <- "Adjusted"
  status
}

# UI ----------------------------------------------------------------------

ui <- navbarPage(
  theme = bs_theme(version = 5),
  title = "statcheck // web", 
  collapsible = TRUE,
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "css/styles.css"),
    tags$script(
      src = "https://kit.fontawesome.com/0c3170759b.js", 
      crossorigin = "anonymous")
  ),
  tabPanel("Home",
           tags$div(class = "container",
                    tags$div(class = "center",
                             tags$img(
                               src = "./img/statcheck-cropped.png", 
                               title = "statcheck",
                               style = "max-width: 500px"),
                             tags$p(class = "fw-bold fs-4", "statcheck on the web")
                    ),
                    tags$p(
                      "To check a PDF, DOCX or HTML file for errors in statistical 
          reporting, upload it below. See the FAQ page for more information 
          about what statcheck can and cannot do."
                    ),
                    hr(),
                    fileInput(inputId = "files", 
                              label = "Upload files (pdf, html, or docx):",
                              multiple = TRUE,
                              accept = c("pdf", "htm", "html", "doc", "docx")
                    ),
                    h5("Settings:", class = "settings"),
                    checkboxInput("one_tail",
                                  label = "Try to identify and correct for one-tailed tests",
                                  value = TRUE,
                                  width = "100%"
                    ),
                    tags$p(
                      class = "small text-muted",
                      "\"Wording found\" means the file contains wording such as \"one-tailed\".",
                      "\"Adjusted\" means the check changed the computed p-value or consistency.",
                      "Check the paper to confirm which tests were one-tailed."
                    ),
                    hr(),
                    
                    # Only show the download button if there are results
                    uiOutput("downloadButtonTxt"),
                    uiOutput("downloadButtonUI"), 
                    
                    
                    HTML("<br><br>"),
                    
                    conditionalPanel(
                      condition = "!output.error",
                      DT::dataTableOutput("table"),
                      tags$div(class = "text-warning fw-bold", textOutput("file_notes")),
                      textOutput("sessionInfo")
                    ),
                    
                    conditionalPanel(
                      condition = "output.error",
                      tags$div(
                        class = "text-danger fw-bold",
                        textOutput("error")
                      )
                    ),
                    conditionalPanel(
                      condition = "output.error",
                      tags$div(
                        class = "mt-3",
                        textOutput("sessionInfo2")
                      )
                    )
           ) 
  ),
  tabPanel("FAQ",
           tags$div(class = "container",
                    includeHTML("html/FAQ.html")
           )
  ),
  tabPanel("Contact",
           tags$div(class = "container",
                    includeHTML("html/contact.html")
           )
  ),
  tabPanel("Contributors",
           tags$div(class = "container",
                    includeHTML("html/contributors.html")
           )
  ),
  tabPanel("Software/Packages",
           tags$div(class = "container",
                    includeHTML("html/software.html")
           )
  )
)

# Server ------------------------------------------------------------------

server <- function(input, output) {
  # Create variables to store statcheck results and error status
  values <- reactiveValues(res = NULL, error = NULL, notes = NULL)
  
  # Render the error message
  output$error <- renderText(values$error)
  output$file_notes <- renderText(values$notes)
  outputOptions(output, "error", suspendWhenHidden = FALSE)
  
  observe({
    files <- input$files
    
    # Reset error messages when a new file is uploaded
    values$error <- NULL
    
    # Validate file types
    valid_extensions <- c("pdf", "htm", "html", "doc", "docx")
    invalid_files <- !tools::file_ext(files$name) %in% valid_extensions
    if (any(invalid_files)) {
      values$error <- "Please select only PDF, HTML, or Word files."
      return(NULL)
    }
    
  })
  
  # Render the statcheck results table
  output$table <- renderDataTable(
    extensions = "Buttons", 
    server = FALSE,
    options = list(
      dom = 'Bfrtip',
      buttons = 
        list('copy', 'print', list(
          extend = 'collection',
          buttons = list(
            list(extend = 'csv', filename = input$file$name),
            list(extend = 'excel', filename = input$file$name),
            list(extend = 'pdf', filename = input$file$name)
          ),
          text = 'Download table'
        )
        )
    ), 
    {
      req(input$files)
      files <- input$files # this creates a dataframe with file info
      one_tail <- isTRUE(input$one_tail)
      
      # create empty list to store results of separate files
      statcheck_results <- list() 
      unreadable <- character(0)  # files that could not be read
      no_results <- character(0)  # files read fine, but without results
      
      # Use progress indicator
      withProgress(message = 'Processing files...', value = 0, {
        
        # loop over files
        for(i in 1:nrow(files)){
          
          file <- files[i, ]
          
          out <- try(check_upload(file, one_tail), silent = TRUE)

          if (inherits(out, "try-error")) {
            unreadable <- c(unreadable, file$name)
          } else if (is.null(out)) {
            no_results <- c(no_results, file$name)
          } else {
            if (one_tail) {
              out$one_tail_status <- one_tail_status(
                out, try(check_upload(file, one_tail = FALSE), silent = TRUE)
              )
            }
            out$source <- file$name
            statcheck_results[[i]] <- out
          }
          
        }
        
        file_notes <- c(
          if (length(unreadable) > 0) paste0(
            "Could not read: ", paste(unreadable, collapse = ", "),
            ". The file may be damaged, password-protected, or a scanned image without text."),
          if (length(no_results) > 0) paste0(
            "No statistical results found in: ", paste(no_results, collapse = ", "),
            ". See the FAQ page for common reasons why statcheck doesn't detect results.")
        )
        values$notes <- if (length(file_notes) > 0) paste(file_notes, collapse = " ") else NULL
        
        res <- do.call(rbind, statcheck_results)
        
        # Print which statcheck version was run
        version <- sessionInfo()$otherPkgs$statcheck$Version
        output$sessionInfo <- renderText({
          paste0("Statcheck package version: ", version)
        })
        
        # create a second session info for second conditional panel
        # bit of a hacky solution...
        output$sessionInfo2 <- renderText({
          paste0("Statcheck package version: ", version)
        })
        
        # Check whether any results were found
        if (is.null(res)) {
          values$error <- paste(file_notes, collapse = " ")
          
          # store empty df in res, in order to generate "empty" statcheck report
          values$res <- data.frame()
          
          return(NULL)
        }
        
        # replace chi symbol in raw result by letter X to avoid errors in 
        # compiling latex report
        chi2raw_loc <- which(res$test_type == "Chi2")
        res$raw[chi2raw_loc] <- gsub("^[^\\(]+", "X2", res$raw[chi2raw_loc])
        
        # Clean up the data frame
        res$error <- ifelse(res$error == FALSE, "Consistent", ifelse(
          res$decision_error == TRUE, "Decision Inconsistency", "Inconsistency")
        )
        
        tail_status <- res$one_tail_status
        res <- subset(res, select = c(source, raw, computed_p, error))
        
        # Format the computed p-value column
        res$computed_p <- sprintf("%.05f", res$computed_p)
        
        # Create human-friendly column names
        names(res) <- c("File", "Statistical reference", "Computed p-value", 
                        "Consistency")
        
        # All went well so store that there is no error in case there previously was 
        # one
        values$error <- NULL
        
        # store result in a reactive value so that it can be accessed outside
        # this function as wel
        values$res <- res
        
        if (any(nzchar(tail_status))) {
          res[["One-tailed check"]] <- tail_status
        }
        return(res)
      })
    }
  )
  
  
  # Conditionally render the download button if statcheck correctly ran
  output$downloadButtonTxt <- renderUI({
    req(values$res)  # Ensure that results are available
    
    if (!is.null(values$res)) {
      HTML("<em>Generating the report may take a few moments.</em>")
    }
  })
  
  output$downloadButtonUI <- renderUI({
    req(values$res)  # Ensure that results are available
    
    if (!is.null(values$res)) {
      downloadButton("report", "Download report")
    }
  })
  
  # Render the report
  output$report <- downloadHandler(
    
    filename = function() {
      paste("statcheck_report_", Sys.Date(), ".pdf", sep = "")
    },
    
    content = function(file) {
      req(values$res)  # Ensure `res` is available
      
      # Copy the report template to a temporary location
      tempReport <- file.path(tempdir(), "report_template.Rmd")
      file.copy("templates/report_template.Rmd", tempReport, overwrite = TRUE)
      tempImg <- file.path(tempdir(), "statcheck-cropped.png")
      file.copy("www/img/statcheck-cropped.png", tempImg, overwrite = TRUE)
      
      # Collect additional information
      file_name <- input$files$name
      date <- Sys.Date()
      statcheck_version <- sessionInfo()$otherPkgs$statcheck$Version
      one_tailed <- ifelse(input$one_tail, "On", "Off")
      
      # Knit the document, passing the `params` list, and evaluate in an 
      # isolated environment
      rmarkdown::render(tempReport, output_file = file,
                        params = list(results = values$res, 
                                      file_name = file_name,
                                      date = date,
                                      statcheck_version = statcheck_version,
                                      one_tailed = one_tailed),  
                        output_format = "pdf_document",
                        envir = new.env(parent = globalenv()))
    }
  )
}

# Run application ---------------------------------------------------------

shinyApp(ui = ui, server = server)