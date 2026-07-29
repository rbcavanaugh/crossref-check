library(shiny)
library(DT)          # install.packages("DT")
library(rcrossref)   # install.packages("rcrossref")
library(openxlsx)    # install.packages("openxlsx")
library(shinyjs)     # install.packages("shinyjs")
library(quarto)      # install.packages("quarto")

# polite pool: higher rate limits from Crossref
# set CROSSREF_EMAIL in your .Renviron file (run usethis::edit_r_environ() to open it)
options(rcrossref_email = Sys.getenv("CROSSREF_EMAIL"))

doi_clean        <- function(x) gsub("[.,;:)>\"']+$", "", trimws(x))
doi_valid_format <- function(x) grepl("^10\\.\\d{4,9}/[-._;()/:A-Za-z0-9]+$", x)

# --- helpers ----------------------------------------------------------------

split_refs <- function(text) {
  refs <- strsplit(text, "\n")[[1]]
  refs <- trimws(refs)
  refs[nchar(refs) > 20]
}

extract_doi <- function(ref) {
  # whitelist from Crossref's own recommended pattern: 10.NNNN/suffix
  # suffix allows [-._;()/:A-Za-z0-9] - covers 74.4M of 74.9M Crossref DOIs
  m <- regmatches(ref, regexpr(
    "(?:(?:https?://)?(?:dx\\.)?doi\\.org/|doi:\\s*)(10\\.\\d{4,9}/[-._;()/:A-Za-z0-9]+)",
    ref, perl = TRUE
  ))
  if (length(m) == 0)
    m <- regmatches(ref, regexpr("10\\.\\d{4,9}/[-._;()/:A-Za-z0-9]+", ref))
  if (length(m) == 0) return(NA_character_)
  doi_clean(sub(".*?(10\\.\\d{4,9}/.*)", "\\1", m, perl = TRUE))
}

title_overlap <- function(ref, cr_title) {
  if (is.na(cr_title) || nchar(cr_title) < 10) return(NA_real_)
  ref_words   <- tolower(strsplit(ref,      "\\W+")[[1]])
  title_words <- tolower(strsplit(cr_title, "\\W+")[[1]])
  title_words <- title_words[nchar(title_words) > 3]   # skip short/stop words
  if (length(title_words) == 0) return(NA_real_)
  round(mean(title_words %in% ref_words), 2)
}

safe_col <- function(cr, col) {
  v <- cr[[col]]
  if (is.null(v) || length(v) == 0) NA_character_ else as.character(v[[1]])
}

short_ref <- function(ref) {
  if (nchar(ref) > 90) paste0(substr(ref, 1, 87), "...") else ref
}

make_row <- function(ref, status, cr_doi = NA_character_,
                     cr_title = NA_character_, score = NA_real_,
                     title_overlap = NA_real_) {
  data.frame(
    Reference     = ref,
    Status        = status,
    CR_DOI        = cr_doi,
    CR_Title      = cr_title,
    Score         = score,
    Title_Overlap = title_overlap,
    stringsAsFactors = FALSE
  )
}

# --- ui ---------------------------------------------------------------------

ui <- fluidPage(
  useShinyjs(),
  tags$style(HTML(".container-fluid { padding-left: 5%; padding-right: 5%; padding-top: 2%; }")),
  titlePanel("Manuscript Reference Checker"),
  textAreaInput("refs", NULL,
                width = "100%", rows = 12,
                placeholder = "Paste references here, one per line."),
  actionButton("check", "Check References", class = "btn-primary"),
  disabled(downloadButton("download",        "Download CSV")),
  disabled(downloadButton("download_excel",  "Download Excel")),
  disabled(actionButton("report_btn", "Download Report (PDF)", icon = icon("file-pdf"))),
  checkboxInput("doi_only", "Skip references without a DOI (faster)", value = FALSE),
  uiOutput("instructions"),
  hr(),
  uiOutput("summary"),
  DTOutput("results"),
  tags$hr(),
  tags$p(
    style = "text-align:center; color:#888; font-size:0.85em; margin-top:20px;",
    "This web app was developed by ",
    tags$a("Rob Cavanaugh", href = "https://rbcavanaugh.github.io", target = "_blank"),
    ". It is not perfect and has not been validated; results should be manually checked. ",
    "The source code is available on ",
    tags$a("github", href = "https://github.com/rbcavanaugh/crossref-check", target = "_blank"),
    "."
  )
)

# --- server -----------------------------------------------------------------

server <- function(input, output, session) {
  
  has_results <- reactiveVal(FALSE)
  observeEvent(input$check, { has_results(FALSE); disable("download"); disable("download_excel"); disable("report_btn") })
  
  output$instructions <- renderUI({
    if (has_results()) return(NULL)
    tags$div(style = "margin-top:10px; color:#555;",
             tags$b("How to paste your reference list:"),
             tags$ul(
               tags$li("Paste one reference per line - numbered lists are fine"),
               tags$li("DOIs are extracted automatically in any common format:",
                       tags$code("doi:10.xxxx/xxx"),
                       ", ",
                       tags$code("https://doi.org/10.xxxx/xxx"),
                       ", or a bare ",
                       tags$code("10.xxxx/xxx")),
               tags$li("References without a DOI will be searched by author, title, and year"),
               tags$li("Tick ", tags$em("Skip references without a DOI"), " to check only DOI-bearing references - faster for large lists")
             ),
             tags$br(),
             tags$b("How it works:"),
             tags$ul(
               tags$li("DOIs are extracted from each reference using a regex pattern based on ", tags$a("Crossref's own specification", href = "https://www.crossref.org/blog/dois-and-matching-regular-expressions/", target = "_blank")),
               tags$li("Each DOI is looked up directly via the ", tags$a("Crossref REST API", href = "https://api.crossref.org", target = "_blank"), " and confirmed against the returned record"),
               tags$li("References without a DOI are searched by full citation text; the best match is returned with a relevance score - above 95 flagged as a possible match, 80–95 as low confidence, below 80 as not verified"),
               tags$li(tags$b("Incorrect DOI"), " is flagged when a cited DOI fails to resolve but a high-confidence text match exists - a common pattern in AI-hallucinated references")
             )
    )
  })
  
  results <- eventReactive(input$check, {
    req(input$refs, nchar(trimws(input$refs)) > 0)
    
    refs <- split_refs(input$refs)
    shiny::validate(need(length(refs) > 0, "No references detected."))
    
    dois  <- vapply(refs, extract_doi, character(1))
    valid <- !is.na(dois) & doi_valid_format(dois)
    n_doi    <- sum(valid)
    n_search <- sum(!valid)
    
    withProgress(message = "Starting...", value = 0, {
      
      # --- 1. DOI lookups (individual calls with rate limiting) ---------------
      batch      <- NULL
      found_dois <- character(0)
      if (n_doi > 0) {
        valid_dois <- unname(dois[valid])
        doi_cache  <- list()
        for (i in seq_along(valid_dois)) {
          d <- valid_dois[i]
          setProgress(0.5 * i / n_doi,
                      message = paste("Looking up DOI", i, "of", n_doi),
                      detail  = d)
          Sys.sleep(0.2)
          res <- tryCatch(
            cr_works(dois = d)$data,
            warning = function(w) {
              if (grepl("429", conditionMessage(w))) {
                Sys.sleep(5)
                tryCatch(cr_works(dois = d)$data, error = function(e) NULL, warning = function(w2) NULL)
              } else {
                NULL
              }
            },
            error = function(e) NULL
          )
          if (!is.null(res) && nrow(res) > 0) doi_cache[[tolower(d)]] <- res[1, , drop = FALSE]
        }
        found_dois <- names(doi_cache)
        n_found    <- length(found_dois)
        setProgress(0.5,
                    message = paste("DOI lookup complete -", n_found, "of", n_doi, "found"),
                    detail  = if (n_search > 0) paste(n_search, "references still need text search") else "Assembling results...")
      }
      
      # --- 2. per-ref assembly -----------------------------------------------
      search_i <- 0
      rows <- lapply(seq_along(refs), function(i) {
        ref <- refs[i]
        doi <- dois[i]
        
        if (valid[i]) {
          cached <- doi_cache[[tolower(doi)]]
          if (!is.null(cached)) {
            cr_title <- safe_col(cached, "title")
            overlap  <- title_overlap(ref, cr_title)
            status   <- if (!is.na(overlap) && overlap < 0.5) "Title mismatch" else "DOI valid"
            make_row(ref, status,
                     cr_doi        = safe_col(cached, "doi"),
                     cr_title      = cr_title,
                     title_overlap = overlap)
          } else {
            # DOI not found - run text search to check for hallucinated DOI
            Sys.sleep(0.2)
            cr <- tryCatch(cr_works(query = ref, limit = 1)$data, error = function(e) NULL)
            if (!is.null(cr) && nrow(cr) > 0) {
              s <- suppressWarnings(as.numeric(safe_col(cr, "score")))
              if (!is.na(s) && s > 90) {
                make_row(ref, "Incorrect DOI",
                         cr_doi   = safe_col(cr, "doi"),
                         cr_title = safe_col(cr, "title"),
                         score    = s)
              } else {
                make_row(ref, "DOI not found", score = s)
              }
            } else {
              make_row(ref, "DOI not found")
            }
          }
        } else if (isTRUE(input$doi_only)) {
          make_row(ref, "No DOI - skipped")
        } else {
          search_i <<- search_i + 1
          setProgress(0.5 + 0.5 * search_i / max(n_search, 1),
                      message = paste("Text searching reference", search_i, "of", n_search),
                      detail  = short_ref(ref))
          Sys.sleep(0.1)
          cr <- tryCatch({
            res <- cr_works(query = ref, limit = 1)
            if (is.null(res)) NULL else res$data
          }, error = function(e) {
            if (grepl("429", conditionMessage(e))) {
              Sys.sleep(5)
              tryCatch(cr_works(query = ref, limit = 1)$data, error = function(e2) NULL)
            }
          })
          if (!is.null(cr) && nrow(cr) > 0) {
            s <- suppressWarnings(as.numeric(safe_col(cr, "score")))
            if (!is.na(s) && s < 80) {
              make_row(ref, "No DOI - not verified", score = s)
            } else {
              status <- if (is.na(s) || s > 95) "Possible text match" else
                "Low confidence match"
              make_row(ref, status,
                       cr_doi   = safe_col(cr, "doi"),
                       cr_title = safe_col(cr, "title"),
                       score    = s)
            }
          } else {
            make_row(ref, "No DOI - not verified")
          }
        }
      })
    })
    
    do.call(rbind, rows)
  })
  
  observe({
    req(results())
    has_results(TRUE)
    enable("download")
    enable("download_excel")
    enable("report_btn")
  })
  
  output$summary <- renderUI({
    df <- results()
    n  <- nrow(df)
    pct <- function(k) paste0(k, " (", round(100 * k / n), "%)")
    
    n_doi_valid  <- sum(df$Status == "DOI valid")
    n_mismatch   <- sum(df$Status == "Title mismatch")
    n_possible   <- sum(df$Status == "Possible text match")
    n_low        <- sum(df$Status == "Low confidence match")
    n_incorrect  <- sum(df$Status == "Incorrect DOI")
    n_notfound   <- sum(df$Status == "DOI not found")
    n_noDOI      <- sum(df$Status == "No DOI - not verified")
    n_skipped    <- sum(df$Status == "No DOI - skipped")
    
    headline <- if (n_incorrect > 0 || n_mismatch > 0) {
      list(label = "RED FLAGS DETECTED", color = "#cc0000")
    } else if (n_notfound > 0 || n_low > 0) {
      list(label = "REQUIRES ATTENTION", color = "#b38600")
    } else {
      list(label = "HEALTHY",            color = "#2a7a2a")
    }
    
    
    bold <- function(text, color) tags$b(text, style = paste0("color:", color))
    
    tags$div(
      tags$p(style = "text-align:center; font-size:1.2em; margin-bottom:8px;",
             "References: ",
             tags$b(headline$label, style = paste0("color:", headline$color))
      ),
      tags$p(style = "font-size:1.05em; margin-bottom:12px;",
             n, " references checked. ",
             if (n_skipped > 0) tagList(bold(paste0(n_skipped, " skipped (no DOI)."), "#888888"), " "),
             bold(pct(n_doi_valid),  "#2a7a2a"), " confirmed via DOI. ",
             bold(pct(n_possible),   "#b38600"), " possible text matches (verify manually). ",
             bold(pct(n_low),        "#cc6600"), " low confidence matches. ",
             bold(pct(n_noDOI),      "#b38600"), " no DOI - could not verify. ",
             bold(pct(n_notfound),   "#cc0000"), " DOI not found. ",
             if (n_mismatch > 0) tagList(bold(pct(n_mismatch), "#cc0000"), " DOI valid but title mismatch. "),
             bold(pct(n_incorrect),  "#cc0000"), " incorrect DOI - possible hallucination."
      )
    )
  })
  
  # shared prep for both downloads
  download_df <- reactive({
    df <- results()
    priority <- c(
      "Incorrect DOI"         = 1,
      "Title mismatch"        = 2,
      "DOI not found"         = 3,
      "Low confidence match"  = 4,
      "No DOI - not verified" = 5,
      "No DOI - skipped"      = 6,
      "Possible text match"   = 7,
      "DOI valid"             = 8
    )
    df <- df[order(priority[df$Status]), ]
    names(df)[names(df) == "Reference"] <- "Original Reference"
    names(df)[names(df) == "CR_DOI"]   <- "crossref.org DOI"
    names(df)[names(df) == "CR_Title"] <- "crossref.org title"
    df
  })
  
  output$download <- downloadHandler(
    filename = function() paste0("references_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(download_df(), file, row.names = FALSE)
  )
  
  output$download_excel <- downloadHandler(
    filename = function() paste0("references_", Sys.Date(), ".xlsx"),
    content  = function(file) {
      df <- download_df()
      
      status_colors <- c(
        "Incorrect DOI"         = "#ffb3b3",
        "Title mismatch"        = "#ffb3b3",
        "DOI not found"         = "#ffd6d6",
        "Low confidence match"  = "#ffe0b3",
        "No DOI - not verified" = "#fffacc",
        "Possible text match"   = "#fffff0",
        "No DOI - skipped"      = "#efefef"
      )
      
      wb  <- createWorkbook()
      addWorksheet(wb, "References")
      writeData(wb, "References", df)
      
      # header style
      addStyle(wb, "References",
               createStyle(textDecoration = "bold", fgFill = "#d9d9d9",
                           border = "Bottom", wrapText = FALSE),
               rows = 1, cols = seq_len(ncol(df)), gridExpand = TRUE)
      
      # row styles by status
      status_col <- which(names(df) == "Status")
      for (i in seq_len(nrow(df))) {
        color <- status_colors[df$Status[i]]
        if (!is.na(color)) {
          addStyle(wb, "References",
                   createStyle(fgFill = color),
                   rows = i + 1, cols = seq_len(ncol(df)), gridExpand = TRUE,
                   stack = TRUE)
        }
      }
      
      setColWidths(wb, "References", cols = seq_len(ncol(df)), widths = "auto")
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  observeEvent(input$report_btn, {
    showModal(modalDialog(
      title = "Download Report",
      textInput("article_id", label = "Article identifier (optional)",
                placeholder = "e.g. Smith et al. 2024, student initials"),
      footer = tagList(
        modalButton("Cancel"),
        downloadButton("download_report", "Generate & Download")
      ),
      easyClose = TRUE
    ))
  })
  
  output$download_report <- downloadHandler(
    filename = function() paste0("reference_check_", Sys.Date(), ".pdf"),
    content  = function(file) {
      df        <- download_df()
      tmp_dir   <- tempfile()
      dir.create(tmp_dir)
      data_path <- file.path(tmp_dir, "data.rds")
      saveRDS(df, data_path)
      tmp_qmd <- file.path(tmp_dir, "report.qmd")
      file.copy("report_template.qmd", tmp_qmd, overwrite = TRUE)
      quarto_render(
        input           = tmp_qmd,
        execute_params  = list(
          data_path  = data_path,
          article_id = input$article_id,
          date       = format(Sys.Date(), "%B %d, %Y")
        ),
        output_format = "typst"
      )
      file.copy(file.path(tmp_dir, "report.pdf"), file)
    }
  )
  
  output$results <- renderDT({
    df <- results()
    df$Score         <- NULL
    df$Title_Overlap <- NULL
    names(df)[names(df) == "Reference"] <- "Original Reference"
    names(df)[names(df) == "CR_Title"]  <- "crossref.org title"
    names(df)[names(df) == "CR_DOI"]   <- "crossref.org DOI"
    priority <- c(
      "Incorrect DOI"         = 1,
      "Title mismatch"        = 2,
      "DOI not found"         = 3,
      "Low confidence match"  = 4,
      "No DOI - not verified" = 5,
      "No DOI - skipped"      = 6,
      "Possible text match"   = 7,
      "DOI valid"             = 8
    )
    df <- df[order(priority[df$Status]), ]
    df$Status <- factor(df$Status)
    datatable(df, rownames = FALSE, filter = "top",
              options = list(
                pageLength = 50, dom = "tp",
                autoWidth  = FALSE,
                scrollX    = TRUE,
                columnDefs = list(
                  list(width = "50%",  targets = 0),  # Original Reference
                  list(width = "12%",  targets = 1),  # Status
                  list(width = "18%",  targets = 2),  # crossref.org DOI
                  list(width = "20%",  targets = 3)   # crossref.org title
                ),
                initComplete = JS("function(settings, json) {",
                                  "$(this.api().table().node()).css('font-size', '12px');",
                                  "}")
              )) |>
      formatStyle(
        "Status",
        target = "row",
        backgroundColor = styleEqual(
          c("Incorrect DOI", "Title mismatch", "DOI not found", "Low confidence match", "No DOI - not verified", "Possible text match", "No DOI - skipped"),
          c("#ffb3b3",       "#ffb3b3",        "#ffd6d6",       "#ffe0b3",              "#fffacc",               "#fffff0",            "#efefef")
        )
      )
  })
}

shinyApp(ui, server)