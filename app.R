library(shiny)
library(plotly)
library(ggplot2)

# REPLACE THESE with actual in-memory objects
priceData  <- dataList$TSData
pipData    <- dataList$PIPData
patternDF1 <- res8

makePatternPlot <- function(patternsDF, idx) {
  pat <- patternsDF[idx, ]
  startPos <- pat$patternInfo.firstIndexinPrePro
  piv_idx <- sort(pipData[startPos:(startPos + 5)])
  
  pip_dates <- priceData$DATE[piv_idx]
  pip_prices <- priceData$PRICE[piv_idx]
  
  message("=== Pattern #", idx, ": ", pat$patternInfo.PatternName, " ===")
  for (i in seq_along(piv_idx)) {
    message(sprintf("  PIP%d: %d @ %.4f", i, piv_idx[i], pip_prices[i]))
  }
  
  brk_idx <- pat$patternInfo.breakoutIndexinOrig
  is_valid <- isTRUE(pat$patternInfo.validPattern)
  
  if (is_valid) {
    message(sprintf("  → Breakout: %d @ %.2f",
                    brk_idx,
                    priceData$PRICE[brk_idx]))
  } else {
    message("  → No breakout")
  }
  
  left <- max(1, min(piv_idx) - 5)
  right <- min(nrow(priceData), if (is_valid) brk_idx + 5 else max(piv_idx) + 5)
  
  df <- priceData[left:right, ]
  
  zz <- data.frame(DATE = priceData$DATE[piv_idx], PRICE = priceData$PRICE[piv_idx])
  breakout_point <- if (is_valid) {
    data.frame(DATE = priceData$DATE[brk_idx], PRICE = priceData$PRICE[brk_idx])
  } else NULL
  
  p <- ggplot(df, aes(x = DATE, y = PRICE)) +
    geom_line() +
    geom_point(data = zz, aes(x = DATE, y = PRICE), color = "blue", size = 2) +
    geom_line(data = zz, aes(x = DATE, y = PRICE), color = "blue") +
    { if (!is.null(breakout_point))
      annotate("point", x = breakout_point$DATE, y = breakout_point$PRICE, size = 4, colour = "red")
    } +
    ggtitle(sprintf("%s Pattern #%d", pat$patternInfo.PatternName, idx)) +
    theme_minimal()
  ggplotly(p)
}

ui <- fluidPage(
  titlePanel("SHS/iSHS Pattern Viewer"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("idx", "Pattern index:", min = 1, max = nrow(patternDF1), value = 1, step = 1)
    ),
    mainPanel(plotlyOutput("patternPlot"))
  )
)

server <- function(input, output, session) {
  output$patternPlot <- renderPlotly({
    makePatternPlot(patternDF1, input$idx)
  })
}

shinyApp(ui, server)
