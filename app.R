library(shiny)
library(quantmod)
library(ggplot2)
library(TTR)

symbol <- "AAPL"

stock_data <- getSymbols(
  symbol,
  src = "yahoo",
  from = "2023-01-01",
  auto.assign = FALSE
)

ui <- fluidPage(
  
  titlePanel("Stock Portfolio Dashboard"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      dateRangeInput(
        "date_range",
        "Select Date Range",
        start = "2023-01-01",
        end = Sys.Date()
      ),
      
      checkboxGroupInput(
        "technical_indicators",
        "Technical Indicators",
        choices = c(
          "Moving Average",
          "RSI",
          "MACD"
        ),
        selected = "Moving Average"
      )
      
    ),
    
    mainPanel(
      plotOutput("stock_chart", height = "600px")
    )
    
  )
  
)

server <- function(input, output) {
  
  output$stock_chart <- renderPlot({
    
    df <- data.frame(
      Date = index(stock_data),
      Close = as.numeric(Cl(stock_data))
    )
    
    df <- subset(
      df,
      Date >= input$date_range[1] &
        Date <= input$date_range[2]
    )
    
    df$MA20 <- SMA(df$Close, 20)
    df$MA50 <- SMA(df$Close, 50)
    
    df$Signal <- ifelse(
      df$MA20 > df$MA50,
      "Buy",
      "Sell"
    )
    
    p <- ggplot(df,
                aes(Date, Close)) +
      geom_line(color = "blue") +
      theme_minimal()
    
    if("Moving Average" %in% input$technical_indicators){
      
      p <- p +
        geom_line(
          aes(y = MA20),
          color = "green"
        ) +
        geom_line(
          aes(y = MA50),
          color = "red"
        )
    }
    
    p <- p +
      geom_text(
        aes(label = Signal),
        size = 2,
        color = "purple"
      )
    
    print(p)
    
  })
  
}

shinyApp(ui, server)