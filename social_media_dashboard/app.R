
library(shiny)
library(ggplot2)
library(DT)

# -------------------- FILE PATHS --------------------
project_dir <- "D:/LIVE STREAMING PROJECT"
results_dir <- file.path(project_dir, "r", "results")


# -------------------- USER INTERFACE --------------------

ui <- fluidPage(
  tags$head(
    tags$title("SocialStream Analytics"),
    tags$style(HTML("
      body {
        background: #f3f6fb;
        font-family: 'Segoe UI', Arial, sans-serif;
        color: #202b3c;
      }
      .top-header {
        background: linear-gradient(120deg, #172554, #4338ca);
        color: white;
        padding: 25px 30px;
        margin: -15px -15px 22px -15px;
        border-radius: 0 0 16px 16px;
      }
      .top-header h2 { font-weight: 700; margin-top: 0; }
      .top-header p { color: #dbeafe; margin-bottom: 0; }
      .kpi {
        background: white;
        border-radius: 12px;
        padding: 20px;
        margin-bottom: 18px;
        min-height: 115px;
        box-shadow: 0 3px 12px rgba(30,41,59,0.07);
        border-top: 4px solid #6366f1;
      }
      .kpi-label {
        color: #64748b;
        font-size: 13px;
        font-weight: 600;
        text-transform: uppercase;
      }
      .kpi-value {
        color: #1e293b;
        font-size: 27px;
        font-weight: 750;
        margin-top: 10px;
      }
      .panel {
        background: white;
        padding: 20px;
        border-radius: 12px;
        margin-bottom: 20px;
        box-shadow: 0 3px 12px rgba(30,41,59,0.06);
      }
      .nav-tabs > li > a { font-weight: 600; }
      .btn-primary {
        background: #4338ca;
        border-color: #4338ca;
      }
      .sidebar {
        background: white;
        border-radius: 12px;
        padding: 18px;
        box-shadow: 0 3px 12px rgba(30,41,59,0.06);
      }
      .note { color: #64748b; font-size: 12px; }
    "))
  ),
  
  div(
    class = "top-header",
    h2("SocialStream Analytics"),
    p("Real-time social media stream | Apache Flume • HDFS • Hive • Python • R"),
    p("Dashboard based on the latest exported Hive analysis results")
  ),
  
  sidebarLayout(
    sidebarPanel(
      class = "sidebar",
      h4("Dashboard Controls"),
      dateRangeInput(
        "date_range", "Daily analysis date range",
        start = Sys.Date() - 365,
        end = Sys.Date(),
        format = "yyyy-mm-dd"
      ),
      actionButton("refresh", "Refresh Results", class = "btn-primary"),
      br(), br(),
      downloadButton("download_daily", "Download Daily CSV"),
      hr(),
      p(class = "note",
        "The date filter applies to daily analysis. Hourly, author and content metrics cover the exported dataset.")
    ),
    
    mainPanel(
      tabsetPanel(
        id = "main_tabs",
        
        # -------------------- OVERVIEW --------------------
        tabPanel(
          "Overview",
          br(),
          uiOutput("kpi_row1"),
          uiOutput("kpi_row2"),
          fluidRow(
            column(12, div(class = "panel",
                           h4("Daily Post Activity"),
                           plotOutput("overview_daily", height = "320px")))
          ),
          fluidRow(
            column(6, div(class = "panel",
                          h4("Hourly Activity"),
                          plotOutput("overview_hourly", height = "280px"))),
            column(6, div(class = "panel",
                          h4("Content Snapshot"),
                          plotOutput("overview_content", height = "280px")))
          )
        ),
        
        # -------------------- TIME ANALYSIS --------------------
        tabPanel(
          "Time Analysis",
          br(),
          div(class = "panel",
              h4("Daily Post Trend"),
              plotOutput("daily_plot", height = "360px")),
          div(class = "panel",
              h4("Posts by Hour (UTC)"),
              plotOutput("hourly_plot", height = "350px")),
          div(class = "panel",
              h4("Busiest Dates"),
              DTOutput("busiest_dates"))
        ),
        
        # -------------------- AUTHOR ANALYSIS --------------------
        tabPanel(
          "Author Analysis",
          br(),
          div(class = "panel",
              h4("Top 10 Most Active Authors"),
              p(class = "note",
                "Author identifiers are Bluesky DID values, not real names."),
              plotOutput("authors_plot", height = "420px"),
              DTOutput("authors_table"))
        ),
        
        # -------------------- CONTENT ANALYSIS --------------------
        tabPanel(
          "Content Analysis",
          br(),
          uiOutput("content_kpis"),
          fluidRow(
            column(6, div(class = "panel",
                          h4("Hashtags and Links"),
                          plotOutput("content_bar", height = "300px"))),
            column(6, div(class = "panel",
                          h4("Post Length Summary"),
                          plotOutput("length_bar", height = "300px")))
          ),
          div(class = "panel",
              h4("How to interpret the metrics"),
              p("Hashtag posts are records whose text contains the # character."),
              p("Link posts are records whose text contains a URL pattern."),
              p("Long posts are records with more than 200 characters."))
        ),
        
        # -------------------- DATA EXPLORER --------------------
        tabPanel(
          "Data Explorer",
          br(),
          div(class = "panel",
              h4("Daily Summary Table"),
              p("Search, sort, and inspect daily post totals."),
              DTOutput("daily_table"))
        )
      )
    )
  )
)

# -------------------- SERVER --------------------
server <- function(input, output, session) {
  
  read_tsv_safe <- function(filename, header = FALSE) {
    path <- file.path(results_dir, filename)
    if (!file.exists(path) || file.info(path)$size == 0) {
      return(NULL)
    }
    
    tryCatch(
      read.delim(
        path, header = header, sep = "\t",
        stringsAsFactors = FALSE, check.names = FALSE,
        quote = "", comment.char = ""
      ),
      error = function(e) NULL
    )
  }
  
  load_results <- function() {
    daily <- read_tsv_safe("daily_posts.tsv")
    hourly <- read_tsv_safe("hourly_posts.tsv")
    authors <- read_tsv_safe("top_authors.tsv")
    metrics <- read_tsv_safe("content_metrics.tsv")
    
    if (!is.null(daily) && ncol(daily) >= 2) {
      names(daily)[1:2] <- c("date", "posts")
      daily$date <- as.Date(daily$date)
      daily$posts <- suppressWarnings(as.numeric(daily$posts))
      daily <- daily[!is.na(daily$date) & !is.na(daily$posts), ]
      daily <- daily[order(daily$date), ]
    }
    
    if (!is.null(hourly) && ncol(hourly) >= 2) {
      names(hourly)[1:2] <- c("hour", "posts")
      hourly$hour <- sprintf("%02d", as.integer(hourly$hour))
      hourly$posts <- suppressWarnings(as.numeric(hourly$posts))
    }
    
    if (!is.null(authors) && ncol(authors) >= 2) {
      names(authors)[1:2] <- c("author", "posts")
      authors$posts <- suppressWarnings(as.numeric(authors$posts))
      authors$author <- as.character(authors$author)
    }
    
    if (!is.null(metrics) && ncol(metrics) >= 6) {
      names(metrics)[1:6] <- c(
        "total_posts", "unique_authors", "hashtag_posts",
        "link_posts", "avg_length", "long_posts"
      )
      metrics <- as.list(metrics[1, 1:6])
      metrics <- lapply(metrics, function(x) suppressWarnings(as.numeric(x)))
    }
    
    list(
      daily = daily, hourly = hourly,
      authors = authors, metrics = metrics
    )
  }
  
  results <- reactiveVal(load_results())
  
  observeEvent(input$refresh, {
    results(load_results())
    showNotification("Exported Hive results reloaded.", type = "message")
  })
  
  current <- reactive(results())
  
  filtered_daily <- reactive({
    d <- current()$daily
    if (is.null(d) || nrow(d) == 0) return(NULL)
    
    req(input$date_range)
    d <- d[
      d$date >= input$date_range[1] &
        d$date <= input$date_range[2], , drop = FALSE
    ]
    d
  })
  
  fmt_num <- function(x) {
    if (is.null(x) || length(x) == 0 || is.na(x)) return("N/A")
    format(round(x), big.mark = ",", scientific = FALSE)
  }
  
  kpi_card <- function(label, value) {
    div(class = "kpi",
        div(class = "kpi-label", label),
        div(class = "kpi-value", value))
  }
  
  output$kpi_row1 <- renderUI({
    m <- current()$metrics
    d <- filtered_daily()
    total <- if (!is.null(m)) m$total_posts else
      if (!is.null(d)) sum(d$posts, na.rm = TRUE) else NA
    authors <- if (!is.null(m)) m$unique_authors else NA
    avg <- if (!is.null(m)) m$avg_length else NA
    
    fluidRow(
      column(4, kpi_card("Total Posts", fmt_num(total))),
      column(4, kpi_card("Unique Authors", fmt_num(authors))),
      column(4, kpi_card("Average Characters", 
                         if (length(avg) && !is.na(avg)) sprintf("%.2f", avg) else "N/A"))
    )
  })
  
  output$kpi_row2 <- renderUI({
    m <- current()$metrics
    hashtag <- if (!is.null(m)) m$hashtag_posts else NA
    links <- if (!is.null(m)) m$link_posts else NA
    long <- if (!is.null(m)) m$long_posts else NA
    
    fluidRow(
      column(4, kpi_card("Hashtag Posts", fmt_num(hashtag))),
      column(4, kpi_card("Link Posts", fmt_num(links))),
      column(4, kpi_card("Posts > 200 Characters", fmt_num(long)))
    )
  })
  
  output$content_kpis <- renderUI({
    m <- current()$metrics
    if (is.null(m)) return(tags$p("Content metrics file is missing."))
    
    fluidRow(
      column(4, kpi_card("Hashtag Posts", fmt_num(m$hashtag_posts))),
      column(4, kpi_card("Link Posts", fmt_num(m$link_posts))),
      column(4, kpi_card("Long Posts", fmt_num(m$long_posts)))
    )
  })
  
  make_daily_plot <- function() {
    d <- filtered_daily()
    validate(need(!is.null(d) && nrow(d) > 0,
                  "No daily data in the selected date range."))
    ggplot(d, aes(x = date, y = posts)) +
      geom_line(color = "#4f46e5", linewidth = 1) +
      geom_point(color = "#0ea5e9", size = 2) +
      labs(x = "Date", y = "Number of posts") +
      theme_minimal(base_size = 13) +
      theme(panel.grid.minor = element_blank())
  }
  
  output$overview_daily <- renderPlot(make_daily_plot())
  output$daily_plot <- renderPlot(make_daily_plot())
  
  make_hourly_plot <- function() {
    h <- current()$hourly
    validate(need(!is.null(h) && nrow(h) > 0,
                  "Hourly results are missing."))
    ggplot(h, aes(x = hour, y = posts)) +
      geom_col(fill = "#6366f1", width = 0.75) +
      labs(x = "Hour of day (UTC)", y = "Number of posts") +
      theme_minimal(base_size = 12)
  }
  
  output$overview_hourly <- renderPlot(make_hourly_plot())
  output$hourly_plot <- renderPlot(make_hourly_plot())
  
  output$overview_content <- renderPlot({
    m <- current()$metrics
    validate(need(!is.null(m), "Content metrics are missing."))
    
    chart_data <- data.frame(
      type = c("Hashtags", "Links"),
      count = c(m$hashtag_posts, m$link_posts)
    )
    ggplot(chart_data, aes(x = type, y = count, fill = type)) +
      geom_col(width = 0.6, show.legend = FALSE) +
      scale_fill_manual(values = c("Hashtags" = "#8b5cf6",
                                   "Links" = "#06b6d4")) +
      labs(x = NULL, y = "Number of posts") +
      theme_minimal(base_size = 12)
  })
  
  output$daily_table <- renderDT({
    d <- filtered_daily()
    validate(need(!is.null(d) && nrow(d) > 0, "No daily data available."))
    datatable(d, rownames = FALSE,
              colnames = c("Date", "Total Posts"),
              options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$busiest_dates <- renderDT({
    d <- filtered_daily()
    validate(need(!is.null(d) && nrow(d) > 0, "No daily data available."))
    d <- d[order(-d$posts), ]
    datatable(head(d, 10), rownames = FALSE,
              colnames = c("Date", "Total Posts"),
              options = list(dom = "tip", pageLength = 10))
  })
  
  output$authors_plot <- renderPlot({
    a <- current()$authors
    validate(need(!is.null(a) && nrow(a) > 0,
                  "Top authors file is missing."))
    a <- a[order(a$posts), ]
    a$author <- factor(a$author, levels = a$author)
    
    ggplot(a, aes(x = author, y = posts)) +
      geom_col(fill = "#4f46e5") +
      coord_flip() +
      labs(x = "Author identifier", y = "Post count") +
      theme_minimal(base_size = 11)
  })
  
  output$authors_table <- renderDT({
    a <- current()$authors
    validate(need(!is.null(a) && nrow(a) > 0,
                  "Top authors file is missing."))
    datatable(a, rownames = FALSE,
              colnames = c("Author DID", "Post Count"),
              options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$content_bar <- renderPlot({
    m <- current()$metrics
    validate(need(!is.null(m), "Content metrics are missing."))
    x <- data.frame(
      category = c("Hashtag posts", "Link posts"),
      count = c(m$hashtag_posts, m$link_posts)
    )
    ggplot(x, aes(x = category, y = count, fill = category)) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = c("#8b5cf6", "#06b6d4")) +
      labs(x = NULL, y = "Post count") +
      theme_minimal(base_size = 12)
  })
  
  output$length_bar <- renderPlot({
    m <- current()$metrics
    validate(need(!is.null(m), "Content metrics are missing."))
    x <- data.frame(
      category = c("Average length", "Over 200 chars"),
      value = c(m$avg_length, m$long_posts)
    )
    ggplot(x, aes(x = category, y = value, fill = category)) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = c("#0ea5e9", "#f59e0b")) +
      labs(x = NULL, y = "Value") +
      theme_minimal(base_size = 12)
  })
  
  output$download_daily <- downloadHandler(
    filename = function() paste0("daily_posts_", Sys.Date(), ".csv"),
    content = function(file) {
      d <- filtered_daily()
      if (is.null(d)) d <- data.frame(date = as.Date(character()), posts = numeric())
      write.csv(d, file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
