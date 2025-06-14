# app.R

library(shiny)
library(ggplot2)
library(plotly)

# === CONFIGURATION ===
# Point these at your in-memory objects (or leave patternDF2 = NULL to use upload)
priceData  <- TSData       # data.frame with columns DATE and PRICE
pipData    <- PIPData      # integer vector of 1-based PIP indices
patternDF1 <- res8     # first patterns DataFrame
patternDF2 <- bind_rows(res1)         # optionally assign e.g. patterns2 here, or leave NULL
# === END CONFIGURATION ===

# Helper: make a Plotly plot for a given patterns DF and selected row
makePatternPlot <- function(patternsDF, idx) {
  pat     <- patternsDF[idx, ]
  
  # 1) find the 1-based start position in pipData
  startPos <- pat$patternInfo.firstIndexinPrePro
  # 2) slice out exactly six pivots, in the order they were chosen
  piv_all  <- pipData[startPos:(startPos + 6 - 1)]
  # 3) sort into time order
  piv_idx  <- sort(piv_all)
  
  piv_idx <- piv_idx[!is.na(piv_idx)]
  if (length(piv_idx) < 6) return(NULL)
  
  # log PIP info
  pip_dates  <- priceData$DATE[piv_idx]
  pip_prices <- priceData$PRICE[piv_idx]
  message("=== Pattern #", idx, ": ", pat$patternInfo.PatternName, " ===")
  for (i in seq_along(piv_idx)) {
    message(sprintf("  PIP%1d: %s @ %g",
                    i,
                    as.character(pip_dates[i]),
                    pip_prices[i]))
  }
  
  brk_idx  <- pat$patternInfo.breakoutIndexinOrig
  is_valid <- isTRUE(pat$patternInfo.validPattern)
  if (is_valid) {
    brk_date  <- priceData$DATE[brk_idx]
    brk_price <- priceData$PRICE[brk_idx]
    message(sprintf("  → Breakout: %s @ %g", as.character(brk_date), brk_price))
  } else {
    message("  → No breakout (invalid pattern)")
  }
  
  first_pip <- min(piv_idx)
  last_pt   <- if (is_valid) brk_idx else max(piv_idx)
  # compute window bounds
  left  <- max(1, first_pip - 5)
  right <- min(length(priceData$DATE), last_pt + 5)
  
  # build a proper data.frame from two vectors
  df_win <- data.frame(
    DATE  = priceData$DATE[left:right],
    PRICE = priceData$PRICE[left:right]
  )
  
  
  # Zigzag skeleton
  zig <- data.frame(
    date  = priceData$DATE[piv_idx],
    price = priceData$PRICE[piv_idx]
  )
  
  xmin <- priceData$DATE[first_pip]
  xmax <- priceData$DATE[max(piv_idx)]
  
  # Colors
  rect_fill <- if (is_valid) "#ddffdd" else "#ffdddd"
  zz_color  <- if (is_valid) "steelblue" else "gray50"
  pt_color  <- if (is_valid) "darkgreen" else "darkred"
  
  xmin_str <- as.character(xmin)
  brk_str  <- if (is_valid) as.character(priceData$DATE[brk_idx]) else "no breakout"
  
  p <- ggplot(df_win, aes(x = DATE, y = PRICE)) +
    annotate("rect",
             xmin = xmin, xmax = xmax,
             ymin = -Inf, ymax = Inf,
             fill = rect_fill, alpha = 0.4) +
    geom_line(linewidth = 0.8) +
    geom_line(data = zig, aes(x = date, y = price),
              color = zz_color, linewidth = 1.2) +
    geom_point(data = zig, aes(x = date, y = price),
               color = zz_color, size = 3) +
    { if (is_valid)
      geom_point(aes(x = priceData$DATE[brk_idx],
                     y = priceData$PRICE[brk_idx]),
                 color = pt_color, size = 4)
      else NULL } +
    ggtitle(sprintf(
      "%s pattern #%d (%s → %s)",
      pat$patternInfo.PatternName,
      idx,
      xmin_str,
      brk_str
    )) +
    xlab("Date") + ylab("Price") +
    theme_minimal(base_size = 14)
  
  ggplotly(p, tooltip = c("x", "y"))
}

ui <- fluidPage(
  titlePanel("Interactive SHS/iSHS Pattern Explorer"),
  sidebarLayout(
    sidebarPanel(
      h4("Pattern Set #1 (configured)"),
      sliderInput("pattern1_idx", "Select pattern # (DF1):",
                  min = 1, max = nrow(patternDF1),
                  value = 1, step = 1,
                  animate = animationOptions(interval = 1000)),
      hr(),
      h4("Pattern Set #2"),
      p("Either configure `patternDF2` at the top, or upload below:"),
      fileInput("pattern2_file", "Upload DF2 (.csv/.rds):",
                accept = c(".csv", ".rds")),
      uiOutput("pattern2_ui")
    ),
    mainPanel(
      plotlyOutput("patternPlot1", height = "400px"),
      conditionalPanel(
        "input.pattern2_file != null || patternDF2_configured",
        tags$hr(),
        plotlyOutput("patternPlot2", height = "400px")
      )
    )
  )
)

server <- function(input, output, session) {
  # Expose whether patternDF2 was set in config
  patternDF2_configured <- !is.null(patternDF2)
  
  # Reactive container for DF2 (config or upload)
  patternDF2_rv <- reactiveVal(patternDF2)
  
  # If user uploads, override
  observeEvent(input$pattern2_file, {
    req(input$pattern2_file)
    ext <- tools::file_ext(input$pattern2_file$name)
    df <- switch(tolower(ext),
                 csv = read.csv(input$pattern2_file$datapath, stringsAsFactors = FALSE),
                 rds = readRDS(input$pattern2_file$datapath),
                 stop("Unsupported file format")
    )
    patternDF2_rv(df)
  })
  
  # Slider UI for DF2 when available
  output$pattern2_ui <- renderUI({
    df2 <- patternDF2_rv()
    if (is.null(df2)) return(NULL)
    sliderInput("pattern2_idx", "Select pattern # (DF2):",
                min = 1, max = nrow(df2),
                value = 1, step = 1,
                animate = animationOptions(interval = 1000))
  })
  
  # Plot #1
  output$patternPlot1 <- renderPlotly({
    makePatternPlot(patternDF1, input$pattern1_idx)
  })
  
  # Plot #2
  output$patternPlot2 <- renderPlotly({
    df2 <- patternDF2_rv()
    idx <- input$pattern2_idx
    req(df2, idx)
    makePatternPlot(df2, idx)
  })
}

shinyApp(ui, server)
