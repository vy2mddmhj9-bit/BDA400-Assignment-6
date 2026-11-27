# BDA400 Assignment 6 - Technical Analysis using R
# Step 1: Data collection and setup
# Run once: install.packages(c('shiny','ggplot2','quantmod','TTR','xts'))
library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

# Step 2: Interactive dashboard UI
ui <- fluidPage(
  titlePanel('Stock Portfolio Dashboard'),
  sidebarLayout(sidebarPanel(
    textInput('symbol', 'Yahoo Finance ticker', 'AAPL'),
    dateRangeInput('dates', 'Date range', start='2023-01-01', end='2023-07-01'),
    selectInput('period','Time frame',c('Daily','Weekly','Monthly')),
    selectInput('chart','Chart type',c('Line','Candlestick','Area')),
    checkboxGroupInput('indicators','Technical indicators',
      c('Moving Averages','RSI','MACD'), selected='Moving Averages'),
    numericInput('short','Short MA periods',20,min=2,max=100,step=1),
    numericInput('long','Long MA periods',50,min=3,max=250,step=1),
    selectInput('rule','Trading rule',c('MA crossover','MA position')),
    checkboxInput('labels','Show signal labels',TRUE),
    actionButton('fetch','Fetch / refresh data'),
    helpText('Indicators use the selected time frame. Signals are educational, not investment advice.')
  ), mainPanel(
    textOutput('summary'), plotOutput('price',height='480px'),
    conditionalPanel("input.indicators.indexOf('RSI') >= 0",plotOutput('rsi',height='220px')),
    conditionalPanel("input.indicators.indexOf('MACD') >= 0",plotOutput('macd',height='240px')),
    h4('Recent trading signals'), tableOutput('signals')
  ))
)

server <- function(input, output, session) {
  # Fetch extra history for indicator warm-up, then filter for display.
  raw <- eventReactive(input$fetch, {
    symbol <- toupper(trimws(input$symbol))
    dates <- input$dates
    validate(need(nzchar(symbol),'Enter a ticker.'),
             need(length(dates)==2 && all(!is.na(dates)) && dates[1]<=dates[2], 'Choose valid dates.'))
    x <- tryCatch(getSymbols(symbol, src='yahoo', from=dates[1]-365*23,
      to=dates[2]+1, auto.assign=FALSE), error=function(e) NULL)
    validate(need(!is.null(x) && NROW(x)>0,'No Yahoo Finance data. Check ticker, dates and internet connection.'))
    x <- na.omit(OHLC(x))
    validate(need(NROW(x)>0,'No complete OHLC records.'))
    list(x=x, dates=dates, symbol=symbol)
  }, ignoreNULL=FALSE)

  analyzed <- reactive({
    r <- raw(); x <- r$x
    if(input$period=='Weekly') x <- to.weekly(x, indexAt='endof', drop.time=TRUE)
    if(input$period=='Monthly') x <- to.monthly(x, indexAt='endof', drop.time=TRUE)
    s <- input$short; l <- input$long
    validate(need(is.finite(s) && is.finite(l) && s==floor(s) && l==floor(l) && s>=2 && l>s && l<=250,
      'Use whole-number MA periods: 2 <= short < long <= 250.'))
    d <- data.frame(Date=as.Date(zoo::index(x)), Open=as.numeric(Op(x)),
      High=as.numeric(Hi(x)), Low=as.numeric(Lo(x)), Close=as.numeric(Cl(x)))
    # Step 3: Technical indicators (NA when insufficient history)
    safe <- function(n, f) if(nrow(d)>=n) as.numeric(f()) else rep(NA_real_,nrow(d))
    d$Short <- safe(s,function() SMA(d$Close,n=s))
    d$Long <- safe(l,function() SMA(d$Close,n=l))
    d$RSI <- safe(15,function() RSI(d$Close,n=14))
    d$MACD <- d$MACDSignal <- NA_real_
    if(nrow(d)>=34) {
      m <- MACD(d$Close,nFast=12,nSlow=26,nSig=9,percent=FALSE)
      d$MACD <- as.numeric(m[,1]); d$MACDSignal <- as.numeric(m[,2])
    }
    # Step 4: Trading rules and annotations
    # Crossover detects a change; position reproduces the assignment's example.
    delta <- d$Short-d$Long
    previous <- c(NA_real_,head(delta,-1))
    d$Signal <- ifelse(is.na(delta),'Unavailable','Hold')
    if(input$rule=='MA crossover') {
      d$Signal[which(previous<=0 & delta>0)] <- 'Buy'
      d$Signal[which(previous>=0 & delta<0)] <- 'Sell'
      d$Signal[which(is.na(previous))] <- 'Unavailable'
    } else {
      d$Signal[which(delta>0)] <- 'Buy'; d$Signal[which(delta<0)] <- 'Sell'
    }
    d <- d[d$Date>=r$dates[1] & d$Date<=r$dates[2],,drop=FALSE]
    validate(need(nrow(d)>0,'No trading periods in this date range.'))
    d
  })
  output$summary <- renderText({
    d <- analyzed(); paste(raw()$symbol, '|',input$period,'| Latest close:',round(tail(d$Close,1),2),'| Latest signal:',tail(d$Signal,1))
  })
  output$price <- renderPlot({
    d <- analyzed(); d$Direction <- ifelse(d$Close>=d$Open,'Up','Down')
    w <- switch(input$period,Daily=.65,Weekly=4,Monthly=18)
    p <- ggplot(d,aes(Date,Close))
    if(input$chart=='Line') p <- p+geom_line(colour='#234d75')+geom_point(size=.6)
    if(input$chart=='Area') p <- p+geom_area(fill='#9ecae1')+geom_line(colour='#234d75')
    if(input$chart=='Candlestick') p <- p+geom_linerange(aes(ymin=Low,ymax=High,colour=Direction))+geom_rect(aes(xmin=Date-w/2,xmax=Date+w/2,ymin=pmin(Open,Close),ymax=pmax(Open,Close),fill=Direction),colour=NA)+scale_fill_manual(values=c(Up='#16845b',Down='#bd3942'))+scale_colour_manual(values=c(Up='#16845b',Down='#bd3942'))
    if('Moving Averages' %in% input$indicators) p <- p+geom_line(aes(y=Short),colour='#d88700',linewidth=.8,na.rm=TRUE)+geom_line(aes(y=Long),colour='#7953a1',linewidth=.8,na.rm=TRUE)
    if(input$labels) {
      events <- d[d$Signal %in% c('Buy','Sell'),,drop=FALSE]
      holds <- d[d$Signal=='Hold',,drop=FALSE]
      p <- p+geom_point(data=holds,shape=1,colour='grey55',size=1)+geom_point(data=events,shape=21,fill='white',size=3)+geom_text(data=events,aes(label=Signal),vjust=-1,check_overlap=TRUE,size=3)
    }
    p+labs(title=paste(raw()$symbol,'price and trading signals'),x=NULL,y='Price (ticker currency)',caption='Orange: short MA | Purple: long MA | Grey circles: Hold (when enabled)')+theme_minimal(base_size=13)+scale_y_continuous(expand=expansion(mult=c(.05,.15)))
  })
  # RSI and MACD use aligned date panels because their units differ from price.
  output$rsi <- renderPlot({
    ggplot(analyzed(),aes(Date,RSI))+geom_line(colour='#7953a1',na.rm=TRUE)+geom_hline(yintercept=c(30,70),linetype='dashed')+coord_cartesian(ylim=c(0,100))+labs(title='RSI (14)',x=NULL,y='RSI')+theme_minimal()
  })
  output$macd <- renderPlot({
    ggplot(analyzed(),aes(Date,MACD))+geom_col(aes(y=MACD-MACDSignal),fill='grey75',na.rm=TRUE)+geom_line(colour='#234d75',na.rm=TRUE)+geom_line(aes(y=MACDSignal),colour='#d88700',na.rm=TRUE)+labs(title='MACD (12, 26, 9)',subtitle='Blue: MACD | Orange: signal | Bars: histogram',x=NULL,y='MACD')+theme_minimal()
  })
  output$signals <- renderTable({
    d <- analyzed(); head(d[rev(seq_len(nrow(d))),c('Date','Close','Short','Long','Signal')],10)
  },digits=2)
}
shinyApp(ui,server)
