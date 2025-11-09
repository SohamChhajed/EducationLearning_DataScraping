library(shiny)
library(DBI)
library(RSQLite)
library(dplyr)
library(plotly)
library(DT)
library(stringr)
library(lubridate)
library(tidytext)
library(stopwords)

get_con <- function() dbConnect(SQLite(), "ed_learn.db")

ui <- fluidPage(
  titlePanel("Interactive Educational Data Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("table", "Select Dataset:",
                  choices = c("openlearn_courses",
                              "programming_modules",
                              "socialmedia_eda_dataset")),
      
      hr(),
      h4("Add Record"),
      uiOutput("add_ui"),
      actionButton("add_btn", "Add Record", class="btn-success"),
      
      br(), br(),
      h4("Delete Record"),
      uiOutput("delete_ui"),
      actionButton("delete_btn", "Delete Record", class="btn-danger"),
      hr()
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Data Table", DTOutput("table_view")),
        
        tabPanel("Visualization",
                 br(),
                 selectInput("chart", "Select Visualization:", choices = NULL, width = "60%"),
                 br(),
                 plotlyOutput("plot", height = "550px")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Update chart dropdown based on selected table
  observe({
    charts <- switch(input$table,
                     
                     "openlearn_courses" = c("Courses per Subject",
                                             "Publication Trend by Year",
                                             "Courses Published by Decade",
                                             "Top 10 Subjects",
                                             "Update Activity Trend"),
                     
                     "programming_modules" = c("Module Duration",
                                               "Duration Distribution",
                                               "Content Keyword Frequency",
                                               "Duration Boxplot",
                                               "Modules Sorted by Duration"),
                     
                     "socialmedia_eda_dataset" = c("Top 10 Videos by Views",     # NEW
                                                   "Likes vs Views",
                                                   "Top 10 Channels by Total Views",
                                                   "Like-to-View Ratio Distribution",
                                                   "Average Views Per Year"))
    
    updateSelectInput(session, "chart", choices = charts)
  })
  
  # Reactive DB data fetch
  data_react <- reactive({
    con <- get_con(); on.exit(dbDisconnect(con))
    dbReadTable(con, input$table)
  })
  
  # DataTable Display
  output$table_view <- renderDT({
    datatable(data_react(), options = list(scrollX = TRUE))
  })
  
  # Dynamic add form
  output$add_ui <- renderUI({
    df <- data_react()
    lapply(names(df), function(col){
      textInput(paste0("add_", col), label = col)
    })
  })
  
  # Add to DB
  observeEvent(input$add_btn, {
    df <- data_react()
    new_row <- sapply(names(df), function(col) input[[paste0("add_", col)]])
    con <- get_con(); on.exit(dbDisconnect(con))
    dbWriteTable(con, input$table, as.data.frame(t(new_row), stringsAsFactors = FALSE), append = TRUE)
  })
  
  # Delete dropdown
  output$delete_ui <- renderUI({
    selectInput("delete_value", "Select Row to Delete:", choices = data_react()[[1]])
  })
  
  # Delete record
  observeEvent(input$delete_btn, {
    con <- get_con(); on.exit(dbDisconnect(con))
    key_col <- names(data_react())[1]
    dbExecute(con, paste0("DELETE FROM ", input$table, " WHERE ", key_col, "=?"), list(input$delete_value))
  })
  
  # Visualization
  output$plot <- renderPlotly({
    df <- data_react()
    
    # ----------- OPENLEARN COURSES -----------
    if(input$table == "openlearn_courses"){
      
      df$first_published <- suppressWarnings(dmy(df$first_published))
      df$year <- year(df$first_published)
      
      if(input$chart == "Courses per Subject"){
        plt <- plot_ly(df %>% count(subject),
                       x=~n, y=~subject, type="bar", orientation="h",
                       marker=list(line=list(width=1,color="white")))
      }
      
      if(input$chart == "Publication Trend by Year"){
        plt <- plot_ly(df %>% count(year),
                       x=~year, y=~n, type="scatter", mode="lines+markers")
      }
      
      if(input$chart == "Courses Published by Decade"){
        df$decade <- floor(df$year/10)*10
        plt <- plot_ly(df %>% count(decade),
                       x=~decade, y=~n, type="bar",
                       marker=list(line=list(width=1,color="white")))
      }
      
      if(input$chart == "Top 10 Subjects"){
        plt <- plot_ly(df %>% count(subject) %>% arrange(desc(n)) %>% head(10),
                       x=~n, y=~subject, type="bar", orientation="h",
                       marker=list(line=list(width=1,color="white")))
      }
      
      if(input$chart == "Update Activity Trend"){
        df$updated <- suppressWarnings(dmy(df$updated))
        df$upd_year <- year(df$updated)
        plt <- plot_ly(df %>% count(upd_year),
                       x=~upd_year, y=~n, type="scatter", mode="lines+markers")
      }
    }
    
    # ----------- PROGRAMMING MODULES -----------
    if(input$table == "programming_modules"){
      
      df$hours <- as.numeric(gsub("[^0-9]","", df$duration))
      
      if(input$chart == "Module Duration"){
        plt <- plot_ly(df,
                       x=~hours, y=~module_name, type="bar", orientation="h",
                       marker=list(line=list(width=1,color="white")))
      }
      
      if(input$chart == "Duration Distribution"){
        plt <- plot_ly(df, x=~hours, type="histogram",
                       marker=list(line=list(width=1,color="white")))
      }
      
      if(input$chart == "Content Keyword Frequency"){
        words <- df %>%
          mutate(content = tolower(content),
                 content = str_replace_all(content, "[^a-z\\s]", " ")) %>%
          unnest_tokens(word, content) %>%
          filter(!word %in% stopwords("en"), nchar(word) > 3) %>%
          count(word, sort = TRUE) %>%
          slice_head(n = 20)
        
        plt <- plot_ly(words, x=~n, y=~word, type="bar", orientation="h",
                       marker=list(line=list(width=1,color="white")))
      }
      
      if(input$chart == "Duration Boxplot"){
        plt <- plot_ly(df, y=~hours, type="box")
      }
      
      if(input$chart == "Modules Sorted by Duration"){
        plt <- plot_ly(df %>% arrange(desc(hours)),
                       x=~hours, y=~module_name, type="bar", orientation="h",
                       marker=list(line=list(width=1,color="white")))
      }
    }
    
    # ----------- SOCIAL MEDIA (UPDATED) -----------
    if(input$table == "socialmedia_eda_dataset"){
      
      df$viewCount <- as.numeric(df$viewCount)
      df$likeCount <- as.numeric(df$likeCount)
      
      # ✅ New replacement graph (removed log-scale issue)
      if(input$chart == "Top 10 Videos by Views"){
        top <- df %>% arrange(desc(viewCount)) %>% head(10)
        plt <- plot_ly(top, x=~viewCount, y=~title,
                       type="bar", orientation="h",
                       marker=list(line=list(width=1,color="white"))) %>%
          layout(title="Top 10 Most Viewed Videos")
      }
      
      if(input$chart == "Likes vs Views"){
        plt <- plot_ly(df, x=~viewCount, y=~likeCount, type="scatter", mode="markers")
      }
      
      if(input$chart == "Top 10 Channels by Total Views"){
        top <- df %>% group_by(channelTitle) %>% summarise(total=sum(viewCount)) %>%
          arrange(desc(total)) %>% head(10)
        
        plt <- plot_ly(top, x=~total, y=~channelTitle, type="bar", orientation="h",
                       marker=list(line=list(width=1,color="white")))
      }
      
      if(input$chart == "Like-to-View Ratio Distribution"){
        df$ratio <- df$likeCount/df$viewCount
        plt <- plot_ly(df, y=~ratio, type="box")
      }
      
      if(input$chart == "Average Views Per Year"){
        plt <- plot_ly(df %>% group_by(year) %>% summarise(avg=mean(viewCount)),
                       x=~year, y=~avg, type="scatter", mode="lines+markers")
      }
    }
    
    plt %>% layout(title = input$chart)
  })
}

shinyApp(ui, server)
