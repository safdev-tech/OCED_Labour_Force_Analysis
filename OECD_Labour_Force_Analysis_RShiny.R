# R Shiny FInal Project - OECD Labour Market Analysis
#=============

# Setting Working Directory
# setwd(".../Datasets/")

# Loading libraries

library(tidyverse)
library(dplyr)
library(shiny)
library(plotly)
library(ggplot2)
library(DT)
library(shinycssloaders)
####################################

# Loading Labour Force Status data
labour_force_status <- read_csv("OECD.ELS.SAE,DSD_LFS@DF_LFS_INDIC,1.1+all.csv")
head(labour_force_status)
str(labour_force_status)

# Selecting relevant columns of interest
labour_force <- data.frame(labour_force_status) %>% select(c(5:7,10,12:14,16,17,19)) %>% 
  filter(Sex != "Total", Reference.area %in% c("Australia", "Austria", "Belgium", "Canada", "Chile", "Colombia",   
                                         "Costa Rica", "Czech Republic", "Denmark", "Estonia", "Finland", "France",  
                                         "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Israel", "Italy", "Japan",   
                                         "Korea", "Latvia", "Lithuania", "Luxembourg", "Mexico", "Netherlands", "New Zealand",   
                                         "Norway", "Poland", "Portugal", "Slovak Republic", "Slovenia", "Spain", "Sweden",   
                                         "Switzerland", "Turkey", "United Kingdom", "United States") ) %>% 
  rename(Country = Reference.area, Age_Group = Age) %>%
  mutate(OBS_VALUE = as.numeric(OBS_VALUE))

# Previewing and examining the selected labour force dataset
head(labour_force)

dim(labour_force)
summary(labour_force)
table(labour_force$Sex)
table(labour_force$MEASURE)
table(labour_force$Age_Group)
count(labour_force, Country)
length(unique(labour_force$Country))
length(unique(labour_force$Age_Group))
length(unique(labour_force$Sex))
length(unique(labour_force$TIME_PERIOD))

# Loading Job Tenure dataset
avg_job_tenure <- read_csv("OECD.ELS.SAE,DSD_TENURE@DF_TENURE_AVE,1.0+all.csv")

job_tenure <- data.frame(avg_job_tenure) %>% select(c(5:7,12:14,16,19,21)) %>% 
  filter(Sex != "Total", Reference.area %in% c("Australia", "Austria", "Belgium", "Canada", "Chile", "Colombia",   
                               "Costa Rica", "Czech Republic", "Denmark", "Estonia", "Finland", "France",  
                               "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Israel", "Italy", "Japan",   
                               "Korea", "Latvia", "Lithuania", "Luxembourg", "Mexico", "Netherlands", "New Zealand",   
                               "Norway", "Poland", "Portugal", "Slovak Republic", "Slovenia", "Spain", "Sweden",   
                               "Switzerland", "Turkey", "United Kingdom", "United States") ) %>% 
  rename(Country = Reference.area, Age_Group = Age) %>%
  mutate(OBS_VALUE = as.numeric(OBS_VALUE))

# Previewing and examining the dataset
head(job_tenure)

dim(job_tenure)
str(job_tenure)
summary(job_tenure)
table(job_tenure$Sex)
table(job_tenure$MEASURE)
table(job_tenure$Age_Group)
table(job_tenure$Job.tenure)
count(job_tenure, Country)
length(unique(job_tenure$Country))
length(unique(job_tenure$TIME_PERIOD))
length(unique(job_tenure$Age_Group))


####################################


#===========================
# Building a relational database
#===========================

library(RSQLite)
library(readr)

con <- RSQLite::dbConnect(drv = RSQLite::SQLite(), dbname = "labour_market")

RSQLite::dbListTables(con)

RSQLite::dbWriteTable(con, "lfs", 
                      value = labour_force,
                      overwrite = TRUE, 
                      append = FALSE)

RSQLite::dbWriteTable(con, "tenure", 
                      value = job_tenure,
                      overwrite = TRUE, 
                      append = FALSE)

RSQLite::dbListTables(con)


lf_tenure <- dbGetQuery(con, "SELECT l.REF_AREA, l.Country, l.Sex, l.AGE, l.Age_Group, 
      COALESCE(t.MEASURE, l.MEASURE) AS MEASURE,
      COALESCE(t.TIME_PERIOD, l.TIME_PERIOD) AS TIME_PERIOD,
      COALESCE(t.OBS_VALUE, l.OBS_VALUE) AS OBS_VALUE
      FROM lfs AS l 
      LEFT JOIN tenure AS t
      ON t.REF_AREA = l.REF_AREA 
      AND t.TIME_PERIOD = l.TIME_PERIOD")

dbDisconnect(con)


# --- Testing and Analysing the data prior to implementing in R Shiny ---  


#============================

# Creating the Shiny app
ui <- fluidPage(
  
  titlePanel(title = "OECD Labor Market Analysis"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("country", "OECD Countries:",
                  choices = sort(unique(lf_tenure$Country)),
                  selected = unique(lf_tenure$Country),
                  multiple = TRUE),
      
      checkboxGroupInput("gender", "Gender:",
                  choices = unique(lf_tenure$Sex),
                  selected = unique(lf_tenure$Sex)),
      
      selectInput("age", "Age Group:",
                  choices = unique(lf_tenure$Age_Group),
                  selected = unique(lf_tenure$Age_Group)[1],
                  multiple = TRUE),
      
      sliderInput("year_range", "Year:",
                  min = min(lf_tenure$TIME_PERIOD),
                  max = max(lf_tenure$TIME_PERIOD),
                  value = c(min(lf_tenure$TIME_PERIOD), max(lf_tenure$TIME_PERIOD)))
    ),
  
  mainPanel(
    tabsetPanel(
      tabPanel("Overview of OECD Labour Market",
              fluidRow(
                column(width = 6, withSpinner(plotlyOutput("emp_trend"), type = 6)),
                column(width = 6, withSpinner(plotlyOutput("unemp_trend"), type = 6))
              )
      ),
      
      tabPanel("Country Labour Market Trends",
              fluidRow(
                column(width = 12, withSpinner(plotlyOutput("top_countries"), type = 6)),
                column(width = 12, withSpinner(DTOutput("country_table"), type = 6))
              )
      ),
      tabPanel("Average Employment Tenure",
              fluidRow(
                column(width = 12, plotlyOutput("average_tenure"), type = 6)) 
               )
      )
    )
  )
)

# Define server logic
server <- function(input, output, session) {
  
  # Setting reactive dataset
  reactive_data <- reactive({
    lf_tenure %>%
      filter(
        Country %in% input$country,
        Sex %in% input$gender,
        Age_Group %in% input$age,
        TIME_PERIOD >= input$year_range[1],
        TIME_PERIOD <= input$year_range[2]
      )
  })
  
  # Employment trend
  output$emp_trend <- renderPlotly({
    req(reactive_data())
    
    emp_data <- reactive_data() %>%
      filter(MEASURE == "EMP_RATIO") %>%
      group_by(TIME_PERIOD, Sex) %>%
      summarise(avg_emp = mean(OBS_VALUE, na.rm = TRUE), .groups = "drop")
    
    validate(  
      need(nrow(emp_data) > 0, "No Employment data available")  
    ) 
    
    plot_ly(emp_data,
            x = ~TIME_PERIOD,
            y = ~avg_emp,
            color = ~Sex,
            type = "scatter",
            mode = "lines+markers",  
            marker = list(color = "darkgreen")) %>%
      layout(title = list(
              text = "Fig. 1: Overall employment growth starting with a post-Covid19 recovery <br>
             <sup> <em>Employment Ratio Trend over the Period (2019-2023)</em></sup>",
              x = 0.5, font = list(size = 12)),        
             xaxis = list(title = "Year"),
             yaxis = list(title = "Employment Ratio (%)"),  
             annotations = list(  
               x = 0.05,  
               y = -0.1,
               xref = "paper",  
               yref = "paper",  
               text = "Data source: OECD",  
               showarrow = FALSE,  
               font = list(size = 10, color = "grey"),  
               xanchor = "right",  
               yanchor = "auto" ))
  })
  
  # Unemployment trend
  output$unemp_trend <- renderPlotly({
    req(reactive_data())
    
    unemp_data <- reactive_data() %>%
      filter(MEASURE == "UNE_RATE") %>%
      group_by(TIME_PERIOD, Sex) %>%
      summarise(avg_unemp = mean(OBS_VALUE, na.rm = TRUE), .groups = "drop")
    
    validate(  
      need(nrow(unemp_data) > 0, "No Unemployment data available")  
    ) 
    
    plot_ly(unemp_data,
            x = ~TIME_PERIOD,
            y = ~avg_unemp,
            color = ~Sex,
            type = "scatter",
            mode = "lines+markers",  
            marker = list(color = "darkgreen")) %>%
      layout(title = list(
        text = "Fig. 2: Overall decrease of unemployment, especially post-Covid19 crisis<br>
             <sup> <em>Unemployment Rate Trend over the Period (2019-2023)</em></sup>",
        x = 0.5, font = list(size = 12)),
             xaxis = list(title = "Year"),
             yaxis = list(title = "Unemployment Rate (%)"),  
             annotations = list(  
               x = 0.05,  
               y = -0.1,
               xref = "paper",  
               yref = "paper",  
               text = "Data source: OECD",  
               showarrow = FALSE,  
               font = list(size = 10, color = "grey"),  
               xanchor = "right",  
               yanchor = "auto" ))
  })
  
  
  # Top countries chart
  output$top_countries <- renderPlotly({
    req(reactive_data())
    
    top_data <- reactive_data() %>%
      filter(MEASURE == "EMP_RATIO") %>%
      group_by(Country) %>%
      summarise(avg_emp = mean(OBS_VALUE, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(avg_emp))
    
    plot_ly(top_data,
            x = ~reorder(Country, -avg_emp),
            y = ~avg_emp,
            type = "bar",
            marker = list(color = "steelblue")) %>%
            layout(title = list(
              text = "Fig. 3: Top Countries by Employment Ratio<br>
             <sup> <em>Employment Rate Trend by Country over the Period (2019-2023)</em></sup>",
              x = 0.5, font = list(size = 16)),
             xaxis = list(title = "Country",  
                          tickangle = 15),
             yaxis = list(title = "Average Employment Ratio (%)"),  
            hoverlabel = list(bgcolor = "white"),  
            margin = list(b = 100),  
            annotations = list(  
              x = -1,  
              y = -0.25,
              xref = "paper",  
              yref = "paper",  
              text = "Data source: OECD",  
              showarrow = FALSE,  
              font = list(size = 10, color = "grey"),  
              xanchor = "right",  
              yanchor = "auto" ))
  })
  
  # Labour Force country table
  output$country_table <- renderDT({
    req(reactive_data())
    
    tbl_data <- reactive_data() %>%
      filter(MEASURE == "EMP_RATIO") %>%
      group_by(Country) %>%
      summarise(
        `Average Employment Ratio` = round(mean(OBS_VALUE, na.rm = TRUE), 2),
        `Min Employment Ratio` = round(min(OBS_VALUE, na.rm = TRUE), 2),
        `Max Employment Ratio` = round(max(OBS_VALUE, na.rm = TRUE), 2)
      ) %>%
      arrange(desc(`Average Employment Ratio`))
    
    datatable(tbl_data,
              options = list(
                pageLength = 10,
                scrollX = TRUE,
                dom = 'Bfrtip',
                buttons = c('copy', 'csv', 'excel', 'pdf', 'print')
              ),  
    rownames = FALSE) %>%  
    formatStyle(columns = names(tbl_data),  
                backgroundColor = 'white',  
                borderBottom = '1px solid #ddd')
  })
    # Employment Tenure
    output$average_tenure <- renderPlotly({
      tenure_data <- reactive_data() %>% 
        filter(MEASURE %in% c("TENURE_EMP", "TENURE_EMP_DEP")) %>%
        group_by(TIME_PERIOD) %>%
        summarise(avg_tenure = mean(OBS_VALUE, na.rm = TRUE), .groups = "drop")
      
      validate(  
        need(nrow(tenure_data) > 0, "No Tenure data available")  
      ) 
      
      plot_ly(tenure_data,
              x = ~TIME_PERIOD,
              y = ~avg_tenure,
              type = "scatter",
              mode = "lines+markers",  
              marker = list(color = "darkgreen")) %>%
        layout(title = list(
          text = "Fig. 4: Job Tenure<br>
             <sup> <em>Average Employment Tenure Trend over the Period (2019-2023)</em></sup>",
          x = 0.5, font = list(size = 16)),
               xaxis = list(title = "Year"),
               yaxis = list(title = "Job Tenure (%)"),  
               annotations = list(  
                 x = 1,  
                 y = -0.15,
                 xref = "paper",  
                 yref = "paper",  
                 text = "Data source: OECD",  
                 showarrow = FALSE,  
                 font = list(size = 10, color = "grey"),  
                 xanchor = "right",  
                 yanchor = "auto" ))
  })
}

# Run the application
shinyApp(ui, server)
