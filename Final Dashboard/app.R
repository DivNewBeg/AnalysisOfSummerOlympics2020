#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)
library(shinyjs)
library(plotly)
library(ggplot2)

#Define UI for application that draws a histogram
ui <- fluidPage(
  useShinyjs(),
  
  #includeCSS("www/App-style.css"),

  # App title ----
  titlePanel(h1("Analysis of Nations' performance in the Summer Olympics, 2020", align = "center")),
  
  # Sidebar layout with input and output definitions ----
  sidebarLayout(
    
    # Sidebar panel for inputs ----
    sidebarPanel(
      
      radioButtons("modeRBG", "Select mode:",
                   choices = c("Presentation" = "P", "Exploration" = "E"),
                   selected = "P", inline = TRUE),
      
      disabled(sliderInput("perfLevelRS", label = "Customize performance level ranges:", min = 1, max = 38, value = c(15, 30), dragRange = TRUE)),
      
      disabled(sliderInput("gdpLevelRS", label = "Customize GDP level ranges:", min = 1, max = 198, value = c(15, 30), dragRange = TRUE)),
      
      sliderInput("popLevelRS", label = "Customize population level ranges:", min = 1, max = 198, value = c(15, 30), dragRange = TRUE),
      
      sliderInput("pcGDPLevelRS", label = "Customize per-capita GDP level ranges:", min = 1, max = 194, value = c(15, 30), dragRange = TRUE),
      
      radioButtons("perfLevelRBG", "Select performance level:",
                   choices = c("High Performance" = "H", "Moderate Performance" = "M", "Poor Performance" = "P"),
                   selected = "H"),

      width = 3
      
    ),
    
    # Main panel for displaying outputs ----
    mainPanel(
      
      # Output: Tabset w/ plot, summary, and table ----
      tabsetPanel(type = "tabs",
                  id = "tabs",
                  tabPanel("Introduction", HTML("<br><b>Topic questions</b>: -
                    <ol><li>What are the most typical characteristics that distinguish high performing countries from poor performing countries?</li>
                    <li>Which countries have significantly different Olympic performances compared to most countries with similar characteristics, and what are the reasons for those differences?</li></ol>
                    <p><b>Data sources</b>: -
                    <ol><li>Alan, B. (2021). Tokyo 2020 Olympics Medals. Retrieved from Kaggle: <cite><a href='https://www.kaggle.com/datasets/berkayalan/2021-olympics-medals-in-tokyo?resource=download'>https://www.kaggle.com/datasets/berkayalan/2021-olympics-medals-in-tokyo?resource=download</a></cite></li>
                        <li>Medal Tally Ranking Systems. (n.d.). Retrieved from topendsports.com: <cite><a href='https://www.topendsports.com/events/summer/medal-tally/rankings.htm'>https://www.topendsports.com/events/summer/medal-tally/rankings.htm</a></cite></li>
                        <li>The World Bank. (n.d.). GDP (Current US$). Retrieved from The World Bank: <cite><a href='https://data.worldbank.org/indicator/NY.GDP.MKTP.CD'>https://data.worldbank.org/indicator/NY.GDP.MKTP.CD</a></cite></li>
                        <li>The World Bank. (n.d.). Population, Total. Retrieved from The World Bank: <cite><a href='https://data.worldbank.org/indicator/SP.POP.TOTL'>https://data.worldbank.org/indicator/SP.POP.TOTL</a></cite></li>
                        <li>Top End Sports. (n.d.). Medal Tally Ranking System. Retrieved from Top End Sports: <cite><a href='https://www.topendsports.com/events/summer/medal-tally/rankings.htm'>https://www.topendsports.com/events/summer/medal-tally/rankings.htm</a></cite></li>
                        <li>www.Whereig.com. (2021). List of Countries Participating in Olympics - 206 NOCs Nations List. www.Whereig.com. Retrieved from<cite><a href='https://www.whereig.com/olympics/summer-olympics-participating-countries.html'>https://www.whereig.com/olympics/summer-olympics-participating-countries.html</a></cite></li></ol>"), id = "introTab"),
                  
                  tabPanel(HTML("Analysis by GDP"),  
                           fluidRow(width = 12,
                                    column(6,plotlyOutput("gdpPieChart1"), id = "analysisGDPTab"),
                                    column(6,plotlyOutput("gdpPieChart2"), id = "analysisGDPTab")
                           ),
                           fluidRow(width = 12,
                                    column(6, uiOutput("gdpAnalysisText1"), id = "analysisGDPTab"),
                                    column(6, uiOutput("gdpAnalysisText2"), id = "analysisGDPTab"),
                           )
                  ),
                  tabPanel(HTML("Analysis by Population"),
                           fluidRow(width = 12,
                                    column(6,plotlyOutput("popPieChart1"), id = "analysisPopTab"),
                                    column(6,plotlyOutput("popPieChart2"), id = "analysisPopTab")
                           ),
                           fluidRow(width = 12,
                                    column(6, uiOutput("popAnalysisText1"), id = "analysisPopTab"),
                                    column(6, uiOutput("popAnalysisText2"), id = "analysisPopTab"),
                           )),
                  tabPanel(HTML("Analysis by per-capita GDP"),
                           fluidRow(width = 12,
                                    column(12,plotlyOutput("pcGDPPieChart"), id = "analysispcGDPTab")
                           ),
                           fluidRow(width = 12,
                                    column(8, uiOutput("pcGDPAnalysisText"), id = "analysispcGDPTab")
                           )),
                  tabPanel("Comparative Analysis", 
                           fluidRow(width = 12,
                                    column(7, plotOutput("summBarPlot"), id = "compAnalysisTab")),
                           fluidRow(width = 12,
                                    column(8, uiOutput("concText"), id = "compAnalysisTab"))
                           
                           ),
                  tabPanel("Outliers and Conclusion", 
                           fluidRow(width = 12,
                                    column(6, plotOutput("outlierBarPlot"), id = "outAnalysisTab"),
                                    column(6, div(style = "max-height: 280px; overflow-y: scroll;", tableOutput("outlierTable")), id = "outAnalysisTab")),
                           fluidRow(width = 12,
                                    column(6, uiOutput("outlierAnalysisText1"), id = "outAnalysisTab"),
                                    column(6, uiOutput("outlierAnalysisText2"), id = "outAnalysisTab")),
                           fluidRow(width = 12,
                                    column(12, uiOutput("conclusionText"), id = "outAnalysisTab"))
                  )
      )
    )
  )
)

getGDPShareByPerfLevels <- function(olympicDataDF, highPerfFrom = 15, ModPerfFrom = 30){
  
  totalGDP <- 0
  highPerfGDP <- 0
  modPerfGDP <- 0
  poorPerfGDP <- 0
  
  for(i in 1:nrow(olympicDataDF)){
    
    totalGDP <- totalGDP + olympicDataDF[i, 5]
    
    if(olympicDataDF[i, 3] <= highPerfFrom){
      highPerfGDP <- highPerfGDP + olympicDataDF[i, 5]
    }
    else if (olympicDataDF[i, 3] <= ModPerfFrom){
      modPerfGDP <- modPerfGDP + olympicDataDF[i, 5]
    }
  }
  
  highPerfGDP <- round(highPerfGDP, 2)
  modPerfGDP <- round(modPerfGDP, 2)
  
  poorPerfGDP <- totalGDP - highPerfGDP - modPerfGDP
  poorPerfGDP <- round(poorPerfGDP, 2)
  
  retDataFrame <- data.frame(perfLevel = c(HTML("High Perform<br>Nations"), HTML("Moderate Perform<br>Nations"), HTML("Poor Perform<br>Nations")), gdpShare = c(highPerfGDP, modPerfGDP, poorPerfGDP))
  
  return (retDataFrame)
}

getGDPShareByPerfLevelsPieChart <- function(gdpShareByPerfLevelDF)
{
  cols <- c("darkgreen", "lightgreen", "greenyellow")
  
  gdpPieChart <- plot_ly(
    data = gdpShareByPerfLevelDF,
    labels = ~perfLevel,
    values = ~gdpShare,
    hoverinfo = ~paste("$",gdpShare,"Trillion"),
    text = ~paste("$",gdpShare,"Trillion"),
    type = "pie",
    insidetextorientation='horizontal',
    marker = list(colors = cols)
  )
  
  gdpPieChart <- gdpPieChart %>% layout(title = HTML("<b>GDP Share by olympic performance levels</b>"), height = 350, width = 500, margin = list(l = 90, t = 65), legend = list(traceorder = "keep", x = 1.1, y = 1.1))

  return(gdpPieChart)
}

getPerfShareByGDPLevels <- function(olympicDataDF, highPerfFrom = 15, modPerfFrom = 30, highGDPFrom = 30, modGDPFrom = 60, selPerfLevel){

  #Select data for high performing nations
  if (selPerfLevel == 'H'){
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' <= highPerfFrom, ]

  }
  #Select data for moderate performing nations
  else if (selPerfLevel == 'M'){
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' > highPerfFrom & olympicDataDF$'Fibonacci_Ranking' <= modPerfFrom, ]
  }
  #Select data for poor performing nations
  else{
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' > modPerfFrom, ]
  }
  
  highGDP <- 0
  modGDP <- 0
  lowGDP <- 0
  
  for(i in 1:nrow(olympicDataPerfLevelDF)){
    if(olympicDataPerfLevelDF[i, "GDP.Ranking"] <= highGDPFrom){
      highGDP <- highGDP + 1
    }
    else if(olympicDataPerfLevelDF[i, "GDP.Ranking"] <= modGDPFrom){
      modGDP <- modGDP + 1
    }
    else{
      lowGDP <- lowGDP + 1
    }
  }
  
  retDataFrame <- data.frame(gdpLevel = c(HTML("High GDP<br>Nations"), HTML("Moderate GDP<br>Nations"), HTML("Low GDP<br>Nations")), perfShare = c(highGDP, modGDP, lowGDP))
  return (retDataFrame)  
  
}

getPerfLevelByGDPLevelPieChart <- function(perfLevelByGDPShareDF)
{
  cols <- c("darkblue", "blue", "lightblue")
  
  gdpPieChart <- plot_ly(
    data = perfLevelByGDPShareDF,
    labels = ~gdpLevel,
    values = ~perfShare,
    hoverinfo = ~paste(perfShare,"Nations"),
    text = ~paste(perfShare,"Nations"),
    type = "pie",
    insidetextorientation='horizontal',
    marker = list(colors = cols)
  )
  
  gdpPieChart <- gdpPieChart %>% layout(title = HTML("<b>Olympic performance by GDP Levels</b>"), height = 350, width = 480, margin = list(l = 90, t = 65), legend = list(traceorder = "keep", x = 1.1, y = 1.1))
  return(gdpPieChart)
}

enableDisableBasedOnMode <- function(input, output)
{
  
  #Presentation mode
  if(input$modeRBG == 'P'){
    shinyjs::disable("perfLevelRS")        
    shinyjs::disable("gdpLevelRS")
    shinyjs::disable("popLevelRS")
    shinyjs::disable("pcGDPLevelRS")
  }
  #Exploration mode
  else{
    shinyjs::enable("perfLevelRS")        
    shinyjs::enable("gdpLevelRS")
    shinyjs::enable("popLevelRS")
    shinyjs::enable("pcGDPLevelRS")
  }
}

restorePresentationSettings <- function(input, output, session, highestRank, highestGDPRank)
{
  #If mode is 'Presentation'.
  if(input$modeRBG == 'P')
  {
    
    #Nations with ranking 15 and above would be considered high performers.
    #Nations with ranking higher than or equal to 30 and lower than 15 would be considered moderate performers.  
    updateSliderInput(
      session = session,
      inputId = "perfLevelRS",
      min = 1,
      max = highestRank(),
      value = c(15, 30)
    )
    
    #Disable range-slider.
    shinyjs::disable("perfLevelRS")
    
    #Nations with ranking 30 and above would be considered high GDP nations.
    #Nations with ranking higher than or equal to 60 and lower than 30 would be considered moderate GDP nations.  
    #Additionally, disable range-slider.
    updateSliderInput(
      session = session,
      inputId = "gdpLevelRS",
      min = 1,
      max = highestGDPRank(),
      value = c(15, 30)
    )
    
    #Disable range-slider
    shinyjs::disable("gdpLevelRS")
    
    #Nations with population 30 and above would be considered high population nations.
    #Nations with population higher than or equal to 60 and lower than 30 would be considered moderate population nations.  
    updateSliderInput(
      session = session,
      inputId = "popLevelRS",
      min = 1,
      max = highestGDPRank(),
      value = c(15, 30)
    )
    
    #Disable range-slider
    shinyjs::disable("popLevelRS")
    
    #Nations with population 30 and above would be considered high population nations.
    #Nations with population higher than or equal to 60 and lower than 30 would be considered moderate population nations.  
    updateSliderInput(
      session = session,
      inputId = "pcGDPLevelRS",
      min = 1,
      max = highestGDPRank(),
      value = c(15, 30)
    )
    
    #Disable range-slider
    shinyjs::disable("pcGDPLevelRS")
    
  }
  else
  {
    shinyjs::enable("perfLevelRS")
    shinyjs::enable("gdpLevelRS")
    shinyjs::enable("popLevelRS")
    shinyjs::enable("pcGDPLevelRS")
    
  }
}

getPopShareByPerfLevels <- function(olympicDataDF, highPerfFrom = 15, ModPerfFrom = 30){
  
  totalPop <- 0
  highPerfPop <- 0
  modPerfPop <- 0
  poorPerfPop <- 0
  
  for(i in 1:nrow(olympicDataDF)){
    
    totalPop <- totalPop + olympicDataDF[i, 8]
    
    if(olympicDataDF[i, 3] <= highPerfFrom){
      highPerfPop <- highPerfPop + olympicDataDF[i, 8]
    }
    else if (olympicDataDF[i, 3] <= ModPerfFrom){
      modPerfPop <- modPerfPop + olympicDataDF[i, 8]
    }
  }

  highPerfPop <- round(highPerfPop, 2)
  modPerfPop <- round(modPerfPop, 2)
  
  poorPerfPop <- totalPop - highPerfPop - modPerfPop
  poorPerfPop <- round(poorPerfPop, 2)
  
  retDataFrame <- data.frame(perfLevel = c(HTML("High Perform<br>Nations"), HTML("Moderate Perform<br>Nations"), HTML("Poor Perform<br>Nations")), popShare = c(highPerfPop, modPerfPop, poorPerfPop))
  
  return (retDataFrame)
}

getPopShareByPerfLevelsPieChart <- function(popShareByPerfLevelDF)
{
  cols <- c("darkgreen", "lightgreen", "greenyellow")
  
  gdpPieChart <- plot_ly(
    data = popShareByPerfLevelDF,
    labels = ~perfLevel,
    values = ~popShare,
    hoverinfo = ~paste(popShare, "Million"),
    text = ~paste(popShare,"Million"),
    type = "pie",
    insidetextorientation='horizontal',
    marker = list(colors = cols)
  )
  
  gdpPieChart <- gdpPieChart %>% layout(title = HTML("<b>Population Share by olympic performance levels</b>"), height = 350, width = 500, margin = list(l = 90, t = 65), legend = list(traceorder = "keep", x = 1.1, y = 1.1))
  
  return(gdpPieChart)
}

getPerfShareByPopLevels <- function(olympicDataDF, highPerfFrom = 15, modPerfFrom = 30, highPopFrom = 30, modPopFrom = 60, selPerfLevel){
  
  #Select data for high performing nations
  if (selPerfLevel == 'H'){
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' <= highPerfFrom, ]
    
  }
  #Select data for moderate performing nations
  else if (selPerfLevel == 'M'){
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' > highPerfFrom & olympicDataDF$'Fibonacci_Ranking' <= modPerfFrom, ]
  }
  #Select data for poor performing nations
  else{
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' > modPerfFrom, ]
  }
  
  highPop <- 0
  modPop <- 0
  lowPop <- 0
  
  for(i in 1:nrow(olympicDataPerfLevelDF)){
    if(olympicDataPerfLevelDF[i, "Population.Ranking"] <= highPopFrom){
      highPop <- highPop + 1
    }
    else if(olympicDataPerfLevelDF[i, "Population.Ranking"] <= modPopFrom){
      modPop <- modPop + 1
    }
    else{
      lowPop <- lowPop + 1
    }
  }
  
  retDataFrame <- data.frame(popLevel = c(HTML("High Pop<br>Nations"), HTML("Moderate Pop<br>Nations"), HTML("Low Pop<br>Nations")), perfShare = c(highPop, modPop, lowPop))
  return (retDataFrame)
  
}

getPerfShareByPopLevelsPieChart <- function(perfShareByPopLevelDF)
{
  cols <- c("#800080", "#9370DB", "#E6E6FA")
  
  gdpPieChart <- plot_ly(
    data = perfShareByPopLevelDF,
    labels = ~popLevel,
    values = ~perfShare,
    hoverinfo = ~paste(perfShare,"Nations"),
    text = ~paste(perfShare,"Nations"),
    type = "pie",
    insidetextorientation='horizontal',
    marker = list(colors = cols)
  )
  
  gdpPieChart <- gdpPieChart %>% layout(title = HTML("<b>Olympic performance by Population Levels</b>"), height = 350, width = 480, margin = list(l = 90, t = 65), legend = list(traceorder = "keep", x = 1.1, y = 1.1))
  return(gdpPieChart)
}

getPerfShareBypcGDPLevels <- function(olympicDataDF, highPerfFrom = 15, modPerfFrom = 30, highpcGDPFrom = 30, modpcGDPFrom = 60, selPerfLevel){
  
  #Select data for high performing nations
  if (selPerfLevel == 'H'){
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' <= highPerfFrom, ]
    
  }
  #Select data for moderate performing nations
  else if (selPerfLevel == 'M'){
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' > highPerfFrom & olympicDataDF$'Fibonacci_Ranking' <= modPerfFrom, ]
  }
  #Select data for poor performing nations
  else{
    olympicDataPerfLevelDF <- olympicDataDF[olympicDataDF$'Fibonacci_Ranking' > modPerfFrom, ]
  }
  
  highpcGDP <- 0
  modpcGDP <- 0
  lowpcGDP <- 0
  
  for(i in 1:nrow(olympicDataPerfLevelDF)){
    
    if(olympicDataPerfLevelDF[i, "Per.Capita.GDP.Ranking"] <= highpcGDPFrom){
      highpcGDP <- highpcGDP + 1
    }
    else if(olympicDataPerfLevelDF[i, "Per.Capita.GDP.Ranking"] <= modpcGDPFrom){
      modpcGDP <- modpcGDP + 1
    }
    else{
      lowpcGDP <- lowpcGDP + 1
    }
  }
  
  retDataFrame <- data.frame(pcGDPLevel = c(HTML("High per-capita<br>GDP Nations"), HTML("Moderate per-capita<br>GDP Nations"), HTML("Low per-capita<br>GDP Nations")), perfShare = c(highpcGDP, modpcGDP, lowpcGDP))
  return (retDataFrame)
  
}

getPerfShareBypcGDPLevelsPieChart <- function(perfShareBypcGDPLevelDF)
{
  cols <- c("#8B0000", "#FF0000", "#FF9999")
  
  gdpPieChart <- plot_ly(
    data = perfShareBypcGDPLevelDF,
    labels = ~pcGDPLevel,
    values = ~perfShare,
    hoverinfo = ~paste(perfShare,"Nations"),
    text = ~paste(perfShare,"Nations"),
    type = "pie",
    insidetextorientation='horizontal',
    marker = list(colors = cols)
  )
  
  gdpPieChart <- gdpPieChart %>% layout(title = HTML("<b>Olympic performance by per-capita GDP Levels</b>"), height = 350, width = 500, margin = list(l = 90, t = 65), legend = list(traceorder = "keep", x = 1.1, y = 1.1))
  return(gdpPieChart)
}

getPerfAttributionData <- function(olympicDataDF, highPerfFrom = 15, modPerfFrom = 30, highGDPFrom = 30, modGDPFrom = 60, highPopFrom = 30, modPopFrom = 60, highpcGDPFrom = 30, modpcGDPFrom = 60){
  
  attributionDF <- data.frame(
    analysisBasis <- c("GDP", "GDP", "Population", "Population", "Per-Capita GDP", "Per-Capita GDP"),
    resultType <- c("Explained", "Unexplained", "Explained", "Unexplained", "Explained", "Unexplained"),
    numNations <- c(0, 0, 0, 0, 0, 0))
  
  attributionDF[3, ]
  
  countGDPExplained <- 0
  countGDPUnexplained <- 0
  countPopExplained <- 0
  countPopUnexplained <- 0
  countpcGDPExplained <- 0
  countpcGDPUnexplained <- 0
  countUnexplained <- 0
  
  for(i in 1:(nrow(olympicDataDF))){
    
    currentUnexplained <- TRUE
    
    #Looking at high performance nations
    if(olympicDataDF[i, 'Fibonacci_Ranking'] <= highPerfFrom){
      
      #Olympic rankings is commensurate with the GDP rankings.
      if(olympicDataDF[i, 'GDP.Ranking'] <= highGDPFrom){
        
        countGDPExplained <- countGDPExplained + 1
        currentUnexplained <- FALSE

      }
      #Olympic rankings is NOT commensurate with the GDP rankings.
      else
      {
        countGDPUnexplained <- countGDPUnexplained + 1
      }

      #Olympic rankings is commensurate with the population rankings.
      if(olympicDataDF[i, 'Population.Ranking'] <= highPopFrom){
        
        countPopExplained <- countPopExplained + 1
        currentUnexplained <- FALSE
        
      }
      #Olympic rankings is NOT commensurate with the population rankings.
      else
      {
        countPopUnexplained <- countPopUnexplained + 1
      }
      
      #Olympic rankings is commensurate with the per-capita GDP rankings.
      if(olympicDataDF[i, 'Per.Capita.GDP.Ranking'] <= highpcGDPFrom){
        
        countpcGDPExplained <- countpcGDPExplained + 1
        currentUnexplained <- FALSE
        
      }
      #Olympic rankings is NOT commensurate with the per-capita GDP rankings.
      else
      {
        countpcGDPUnexplained <- countpcGDPUnexplained + 1
      }      
      
    }
    #Looking at moderate performance nations
    else if(olympicDataDF[i, 'Fibonacci_Ranking'] <= modPerfFrom){
      
      #Olympic ranking is commensurate with the GDP rankings.      
      if(olympicDataDF[i, 'GDP.Ranking'] <= modGDPFrom & olympicDataDF[i, 'GDP.Ranking'] > highGDPFrom){
        
        countGDPExplained <- countGDPExplained + 1
        currentUnexplained <- FALSE

      }
      else
      {
        countGDPUnexplained <- countGDPUnexplained + 1
      }
      
      #Olympic ranking is commensurate with the population rankings.
      if(olympicDataDF[i, 'Population.Ranking'] <= modPopFrom & olympicDataDF[i, 'Population.Ranking'] > highPopFrom){
        
        countPopExplained <- countPopExplained + 1
        currentUnexplained <- FALSE
        
      }
      #Olympic rankings is NOT commensurate with the population rankings.
      else
      {
        countPopUnexplained <- countPopUnexplained + 1
      }
      
      #Olympic rankings is commensurate with the per-capita GDP rankings.
      if(olympicDataDF[i, 'Per.Capita.GDP.Ranking'] <= modpcGDPFrom & olympicDataDF[i, 'Per.Capita.GDP.Ranking'] > highpcGDPFrom){
        
        countpcGDPExplained <- countpcGDPExplained + 1
        currentUnexplained <- FALSE
        
      }
      #Olympic rankings is NOT commensurate with the per-capita GDP rankings.
      else
      {
        countpcGDPUnexplained <- countpcGDPUnexplained + 1
      }        
    }
    #Looking at poor performance nations
    else{

      if(olympicDataDF[i, 'GDP.Ranking'] > modGDPFrom){
        
        countGDPExplained <- countGDPExplained + 1
        currentUnexplained <- FALSE
        
      }
      else
      {
        countGDPUnexplained <- countGDPUnexplained + 1

      }      
      
      #Olympic rankings is commensurate with the population rankings.
      if(olympicDataDF[i, 'Population.Ranking'] > modPopFrom){
        
        countPopExplained <- countPopExplained + 1
        currentUnexplained <- FALSE
        
      }
      #Olympic rankings is NOT commensurate with the population rankings.
      else
      {
        countPopUnexplained <- countPopUnexplained + 1
      }
      
      #Olympic rankings is commensurate with the per-capita GDP rankings.
      if(olympicDataDF[i, 'Per.Capita.GDP.Ranking'] > modpcGDPFrom){
        
        countpcGDPExplained <- countpcGDPExplained + 1
        currentUnexplained <- FALSE
        
      }
      #Olympic rankings is NOT commensurate with the population rankings.
      else
      {
        countpcGDPUnexplained <- countpcGDPUnexplained + 1
      }          
    }
    
    if(currentUnexplained == TRUE ){
      
      countUnexplained <- countUnexplained + 1
      
    }
  }
  
  attributionDF[attributionDF$analysisBasis == "GDP" & resultType == "Explained", "numNations"] <- countGDPExplained
  attributionDF[attributionDF$analysisBasis == "GDP" & resultType == "Unexplained", "numNations"] <- countGDPUnexplained
  
  attributionDF[attributionDF$analysisBasis == "Population" & resultType == "Explained", "numNations"] <- countPopExplained
  attributionDF[attributionDF$analysisBasis == "Population" & resultType == "Unexplained", "numNations"] <- countPopUnexplained
  
  attributionDF[attributionDF$analysisBasis == "Per-Capita GDP" & resultType == "Explained", "numNations"] <- countpcGDPExplained
  attributionDF[attributionDF$analysisBasis == "Per-Capita GDP" & resultType == "Unexplained", "numNations"] <- countpcGDPUnexplained
  
  attributionDF[attributionDF$analysisBasis == "Unexplained", "numNations"] <- countUnexplained
  
  return(attributionDF)
}

getOutlierAnalysisData <- function(olympicDataDF, highPerfFrom = 15, modPerfFrom = 30, highGDPFrom = 30, modGDPFrom = 60, highPopFrom = 30, modPopFrom = 60, highpcGDPFrom = 30, modpcGDPFrom = 60)
{

  outlierDF <- data.frame(
    analysisBasis = c("Population", "Per-Capita GDP", "Unexplained"),
    numNations = c(0, 0, 0))
    
  
  countPop <- 0
  nationPop_vec <- c()
  nationpcGDP_vec <- c()
  nationUnexplained_vec <- c()
  
  countpcGDP <- 0
  countUnexplained <- 0
  
  for(i in 1:nrow(olympicDataDF))
  {
    explainedByGDP <- FALSE
    explainedByPop <- FALSE
    explainedBypcGDP <- FALSE
    
    if((olympicDataDF[i, 'Fibonacci_Ranking'] <= highPerfFrom) & (olympicDataDF[i, 'GDP.Ranking'] <= highGDPFrom)){
      explainedByGDP <- TRUE
    }
    else if((olympicDataDF[i, 'Fibonacci_Ranking'] > highPerfFrom & olympicDataDF[i, 'Fibonacci_Ranking'] <= modPerfFrom) & (olympicDataDF[i, 'GDP.Ranking'] > highGDPFrom & olympicDataDF[i, 'GDP.Ranking'] <= modGDPFrom)){
      explainedByGDP <- TRUE
    }
    else if((olympicDataDF[i, 'Fibonacci_Ranking'] > modPerfFrom) & (olympicDataDF[i, 'GDP.Ranking'] > modGDPFrom)){
      explainedByGDP <- TRUE
    }
    else{
      
      explainedByGDP <- FALSE
      
      if((olympicDataDF[i, 'Fibonacci_Ranking'] <= highPerfFrom) & (olympicDataDF[i, 'Population.Ranking'] <= highPopFrom)){
        explainedByPop <- TRUE
        countPop <- countPop + 1
        nationPop_vec <- c(nationPop_vec, olympicDataDF[i, 'Nation'])
      }
      else if((olympicDataDF[i, 'Fibonacci_Ranking'] > highPerfFrom & olympicDataDF[i, 'Fibonacci_Ranking'] <= modPerfFrom) & (olympicDataDF[i, 'Population.Ranking'] > highPopFrom & olympicDataDF[i, 'Population.Ranking'] <= modPopFrom)){
        explainedByPop <- TRUE
        countPop <- countPop + 1
        nationPop_vec <- c(nationPop_vec, olympicDataDF[i, 'Nation'])
      }
      else if((olympicDataDF[i, 'Fibonacci_Ranking'] > modPerfFrom) & (olympicDataDF[i, 'Population.Ranking'] > modGDPFrom)){
        explainedByPop <- TRUE
        countPop <- countPop + 1
        nationPop_vec <- c(nationPop_vec, olympicDataDF[i, 'Nation'])
      }
      else{
        explainedByPop <- FALSE
        
        if((olympicDataDF[i, 'Fibonacci_Ranking'] <= highPerfFrom) & (olympicDataDF[i, 'Per.Capita.GDP.Ranking'] <= highpcGDPFrom)){
          explainedBypcGDPPop <- TRUE
          countpcGDP <- countpcGDP + 1
          nationpcGDP_vec <- c(nationpcGDP_vec, olympicDataDF[i, 'Nation'])
        }
        else if((olympicDataDF[i, 'Fibonacci_Ranking'] > highPerfFrom & olympicDataDF[i, 'Fibonacci_Ranking'] <= modPerfFrom) & (olympicDataDF[i, 'Per.Capita.GDP.Ranking'] > highpcGDPFrom & olympicDataDF[i, 'Per.Capita.GDP.Ranking'] <= modpcGDPFrom)){
          explainedBypcGDP <- TRUE
          countpcGDP <- countpcGDP + 1
          nationpcGDP_vec <- c(nationpcGDP_vec, olympicDataDF[i, 'Nation'])
        }
        else if((olympicDataDF[i, 'Fibonacci_Ranking'] > modPerfFrom) & (olympicDataDF[i, 'Per.Capita.GDP.Ranking'] > modpcGDPFrom)){
          explainedBypcGDP <- TRUE
          countpcGDP <- countpcGDP + 1
          nationpcGDP_vec <- c(nationpcGDP_vec, olympicDataDF[i, 'Nation'])
        }
        else{
          explainedBypcGDP <- FALSE
          countUnexplained <- countUnexplained + 1
          nationUnexplained_vec <- c(nationUnexplained_vec, olympicDataDF[i, 'Nation'])
        }
      }
    }
  }
  
  outlierDF[outlierDF$analysisBasis == "Population", "numNations"] <- countPop
  
  outlierDF[outlierDF$analysisBasis == "Per-Capita GDP", "numNations"] <- countpcGDP
  
  outlierDF[outlierDF$analysisBasis == "Unexplained", "numNations"] <- countUnexplained
  
  return(list(outlierDF, nationPop_vec, nationpcGDP_vec, nationUnexplained_vec))
}


# Define server logic required to draw a histogram
server <- function(input, output, session){
  
  #Load the dataframe.
  olympicDataDF <- read.csv("Olympic Performance Analysis.csv")
  
  
  #Set the max-limit based on the highest ranking in the dataframe.
  highestRank <- reactive({
    max(olympicDataDF$Fibonacci_Ranking)
    })
  
  #Set the max-limit based on the highest GDP ranking in the dataframe.
  highestGDPRank <- reactive({
    max(olympicDataDF$"GDP.Ranking")
  })
  
  output$gdpAnalysisText1 <- renderUI({HTML("High performance nations(top 15 in Olympic rankings) hold nearly 72.5% of the total GDP.
                                             This is more than twice the sum of the GDP held by moderate and poor performance nations.
                                             This points to high correlation between GDP and Olympic performance.<br>
                                             ")})
  
  output$gdpAnalysisText2 <- renderUI({HTML("75% of high performance nations have high GDPs (top 15 in GDP rankings).
                                             The percentage of high GDP nations reduces sharply as we move to moderate and poor performance nations.
                                             This further supports the existence of high correlation between GDP and Olympic performance.
                                             
                                             <br><br>However, this also points to the existence of outliers. 18.8% of high performance nations have
                                             low GDPs and 1.37% of poor performance nations have high GDPs.
                                             ")})
  
  output$popAnalysisText1 <- renderUI({HTML("Population share seems to be evenly balanced between High performance nations (top 15 in Olympic rankings),
                                             moderate performance nations (between 16 and 30 in Olympic rankings), and poor performance nations (Olympic
                                             ranking lower than 31). This points to the absence of correlation between population and Olympic performance.")})
  
  output$popAnalysisText2 <- renderUI({HTML("Furthermore, only 25% of high performance nations have high population. However, the percentage of high population
                                             nations reduces further as we move to moderate and low performance nations. This points to the existence of
                                             weak correlation between population and Olympic performance.
                                             
                                             <br><br>However, it also points the presence of a significant number of outliers. 18.8% of high performance nations
                                             are low population nations and 1.37% of poor performance nations are high population nations.<br>
                                             The presence of such a significant number of outliers is not surprising given the weak correlation.
                                            ")})
  
  output$pcGDPAnalysisText <- renderUI({HTML("Only 12.5% of high performance nations are high per-capita GDP nations. The percentage of high per-capita GDP nations
                                              increases to 13.9% as we move to moderate performance nations. However, it sharply decreases to 5.48% as
                                              we move to poor performance nations.<br><br>
                                              From the above observation, the following conclusions can be made: -<br>
                                              1) There is a nearly non-existent correlation between per-capita GDP and Olympic performance as we move from moderate to
                                                 high performance nations.<br>
                                              2) There is a weak correlation between per-capita GDP and Olympic performance as we move from poor performation nations to
                                                 moderate performance nations.
                                            ")})
  
  output$concText <- renderUI({HTML("As can be seen, the Olympic performance of 160 nations can be explained by their GDPs. Though 'Population' and
                                    'Per-capita GDP' are also correlated with Olympic performance, they  explain the Olympic performance of only 142 and
                                    140 nations respectively.
                                    ")})
  
  output$outlierAnalysisText1 <- renderUI({HTML("Out of the 38 nations: -<br>
                                               1) 6 nations' performance can be attributed to their population.<br>
                                               2) 6 nations' performance can be attributed to their per-capita GDP.<br>
                                               3) 26 nations' performance is unexplained.<br>
                                    ")})
  
  output$outlierAnalysisText2 <- renderUI({HTML("The table above mentions various outlying nations and the factors that could explain their outlying
                                                 performances.<br> In a majority of cases (26 nations), however, the reasons for outlying performances
                                                 remain unexplained.
                                    ")})
  
  output$conclusionText <- renderUI({HTML("<br>Based on the visualizations, it can be concluded that GDP is the most typical characteristic that 
                                           distinguishes high performance nations from poor performance nations. Furthermore, there are 
                                           nations whose performance is not commensurate with their GDPs. The performance of some of these nations can
                                           be attributed to their population and per-capita GDPs. However, there are still a substantial number of
                                           nations whose performances cannot be attributed to the characteristics that have been
                                           studied in this project.
                                    ")})
  

  observeEvent(input$tabs, {
    
    selected_tab <- input$tabs         
    
    if(selected_tab == "Introduction"){
      
      #Disable 'mode' radio-buttons.
      shinyjs::disable("modeRBG")
      
      #Enable/Disable all items on the sidebar base on the mode (which is always 'presentation' in this tab).
      disable("perfLevelRS")        
      disable("gdpLevelRS")
      disable("popLevelRS")
      disable("pcGDPLevelRS")
      disable("perfLevelRBG")
      
      #Show 'Performance Level' range-slider.
      show("perfLevelRS")
      #Show 'GDP level' range-slider.
      show("gdpLevelRS")
      #Show 'Performance level' radio-buttons.
      show("perfLevelRBG")
      
      #Hide 'Population level' range-slider.
      hide("popLevelRS")
      #Hide 'per-capita GDP level' range-slider.
      hide("pcGDPLevelRS")
      
    }
    else if(selected_tab == "Analysis by GDP"){
      
      #Enable 'mode' radio-buttons.
      shinyjs::enable("modeRBG")
      
      #Enable/Disable all items on the sidebar base on the mode.
      enableDisableBasedOnMode(input, output)
      enable("perfLevelRBG")
      
      #Show 'Performance Level' range-slider.
      show("perfLevelRS")
      #Show 'GDP level' range-slider.
      show("gdpLevelRS")
      #Show 'Performance level' radio-buttons.
      show("perfLevelRBG")
      
      #Hide 'Population level' range-slider.
      hide("popLevelRS")
      #Hide 'per-capita GDP level' range-slider.
      hide("pcGDPLevelRS")      
      
    }
    else if(selected_tab == "Analysis by Population"){
      
      #Enable 'mode' radio-buttons.
      shinyjs::enable("modeRBG")
      
      #Enable/Disable all items on the sidebar base on the mode.
      enableDisableBasedOnMode(input, output)
      
      #Show 'Performance Level' range-slider.
      show("perfLevelRS")
      #Show 'GDP level' range-slider.
      hide("gdpLevelRS")
      #Hide 'per-capita GDP level' range-slider.
      hide("pcGDPLevelRS")
      
      #Show 'Performance level' radio-buttons.
      show("perfLevelRBG")
      
      #Show 'Population level' range-slider.
      show("popLevelRS")
    }
    else if(selected_tab == "Analysis by per-capita GDP"){
      
      #Enable 'mode' radio-buttons.
      shinyjs::enable("modeRBG")
      
      #Enable/Disable all items on the sidebar base on the mode.
      enableDisableBasedOnMode(input, output)
      
      #Show 'Performance Level' range-slider.
      show("perfLevelRS")
      #Hide 'GDP level' range-slider.
      hide("gdpLevelRS")
      #Show 'per-capita GDP level' range-slider.
      show("pcGDPLevelRS")
      
      #Show 'Performance level' radio-buttons.
      show("perfLevelRBG")
      
      #Hide 'Population level' range-slider.
      hide("popLevelRS")
    
    }
    else{
      #Enable 'mode' radio-buttons.
      shinyjs::enable("modeRBG")
      
      #Enable/Disable all items on the sidebar base on the mode.
      enableDisableBasedOnMode(input, output)
      
      #Show 'Performance Level' range-slider.
      show("perfLevelRS")
      #Show 'GDP level' range-slider.
      show("gdpLevelRS")
      #Show 'per-capita GDP level' range-slider.
      show("pcGDPLevelRS")
      
      #Hide 'Performance level' radio-buttons.
      hide("perfLevelRBG")
      
      #Show 'Population level' range-slider.
      show("popLevelRS")
    }
  })
  
  #Based on the radio-button group, adjust the performance level range slider.
  observeEvent(input$modeRBG, {
    
    restorePresentationSettings(input, output, session, highestRank, highestGDPRank)
  })
  
  output$gdpPieChart1 <- renderPlotly({
    
    gdpShareByPerfLevelDF <- getGDPShareByPerfLevels(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2])
    gdpPieChart <- getGDPShareByPerfLevelsPieChart(gdpShareByPerfLevelDF)
    gdpPieChart
  })
  
  output$gdpPieChart2 <- renderPlotly({
    
    perfLevelByGDPShareDF <- getPerfShareByGDPLevels(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2], input$gdpLevelRS[1], input$gdpLevelRS[2], input$perfLevelRBG[1])
    gdpPieChart <- getPerfLevelByGDPLevelPieChart(perfLevelByGDPShareDF) 
    gdpPieChart
  })
  
  output$popPieChart1 <- renderPlotly({
    
    popShareByPerfLevelDF <- getPopShareByPerfLevels(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2])
    popPieChart <- getPopShareByPerfLevelsPieChart(popShareByPerfLevelDF)
    popPieChart
  })
  
  output$popPieChart2 <- renderPlotly({
    
    perfShareByPopLevelDF <- getPerfShareByPopLevels(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2], input$popLevelRS[1], input$popLevelRS[2], input$perfLevelRBG[1])
    popPieChart <- getPerfShareByPopLevelsPieChart(perfShareByPopLevelDF)
    popPieChart
  })
  
  output$pcGDPPieChart <- renderPlotly({
    
    perfShareBypcGDPLevelDF <- getPerfShareBypcGDPLevels(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2], input$pcGDPLevelRS[1], input$pcGDPLevelRS[2], input$perfLevelRBG[1])
    popPieChart <- getPerfShareBypcGDPLevelsPieChart(perfShareBypcGDPLevelDF)
    popPieChart
  })
  
  output$summBarPlot <- renderPlot({
    
    attributionDF <- getPerfAttributionData(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2], input$gdpLevelRS[1], input$gdpLevelRS[2], input$popLevelRS[1], input$popLevelRS[2], input$pcGDPLevelRS[1], input$pcGDPLevelRS[2])
    attributionDF$resultType <- factor(attributionDF$resultType)
    
    attributionDF$analysisBasis <- factor(attributionDF$analysisBasis, levels = c("GDP", "Population", "Per-Capita GDP"))
    
    ggplot(attributionDF, aes(x = analysisBasis, y = numNations, fill = resultType)) + 
      geom_bar(stat = "identity") +
      labs(x = "Analysis by", y = "Number of nations", fill = "Result of analysis") +
      ggtitle(HTML("Explanation of the performance of participating nations")) +
      theme(plot.title = element_text(size = "18", color = "black", hjust = 0.2, vjust = -1)) +
      geom_text(aes(label = numNations, vjust = 5))
    
  })
  
  output$outlierBarPlot <- renderPlot({
    
    outlier <- getOutlierAnalysisData(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2], input$gdpLevelRS[1], input$gdpLevelRS[2], input$popLevelRS[1], input$popLevelRS[2], input$pcGDPLevelRS[1], input$pcGDPLevelRS[2])
    outlierDF <- as.data.frame(outlier[1])

    outlierDF$analysisBasis <- factor(outlierDF$analysisBasis, levels = c("Population", "Per-Capita GDP", "Unexplained"))
    
    ggplot(outlierDF, aes(x = analysisBasis, y = numNations, fill = analysisBasis)) + 
      geom_bar(stat = "identity") +
      labs(x = "Explained by", y = "Number of outlying nations", fill = "Result of analysis") +
      ggtitle(HTML("Analysis of outlying nations")) +
      theme(plot.title = element_text(size = "18", color = "black", hjust = 0.4, vjust = -1)) +
      geom_text(aes(label = numNations, vjust = 5))
    
  })
  
  output$outlierTable <- renderTable({
    outlier <- getOutlierAnalysisData(olympicDataDF, input$perfLevelRS[1], input$perfLevelRS[2], input$gdpLevelRS[1], input$gdpLevelRS[2], input$popLevelRS[1], input$popLevelRS[2], input$pcGDPLevelRS[1], input$pcGDPLevelRS[2])
    
    outlyingNations_DF <- data.frame(Nation = c(), "Performance explained by" = c())
    
    temp_DF <- data.frame(Nation = as.vector(outlier[[2]]), "Performance explained by" = "Population")
    outlyingNations_DF <- rbind(outlyingNations_DF, temp_DF)
    
    temp_DF <- data.frame(Nation = as.vector(outlier[[3]]), "Performance explained by" = "Per-capita GDP")
    outlyingNations_DF <- rbind(outlyingNations_DF, temp_DF)
    
    temp_DF <- data.frame(Nation = as.vector(outlier[[4]]), "Performance explained by" = "Unexplained")
    outlyingNations_DF <- rbind(outlyingNations_DF, temp_DF)
    
    names(outlyingNations_DF)[1] <- "Nation"
    names(outlyingNations_DF)[2] <- "Performance explained by"
    
    outlyingNations_DF
  })
  
}  

# Run the application 
shinyApp(ui = ui, server = server)
