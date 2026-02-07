library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(tidyr)

#load data set
cleaned_data <- read.csv("cleaned_graduate_survey.csv")

# define ui
ui <- dashboardPage(
  dashboardHeader(title = "Eduvos IT Graduates Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Top Tools", tabName = "tools", icon = icon("code")),
      menuItem("Top Industries", tabName = "industries", icon = icon("building")),
      menuItem("Top Job Roles", tabName = "roles", icon = icon("briefcase")),
      menuItem("Employment Rate", tabName = "employment", icon = icon("chart-line"))
    )
  ),
  dashboardBody(
    tabItems(
      # tab 1: top tools
      tabItem(
        tabName = "tools",
        h2("Top Tools Used by Graduates"),
        fluidRow(
          box(plotOutput("top_proglang"), title = "Top Programming Languages", width = 8),
          box(plotOutput("top_databases"), title = "Top Databases", width = 8)
        ),
        fluidRow(
          box(plotOutput("top_platforms"), title = "Top Platforms", width = 8),
          box(plotOutput("top_frameworks"), title = "Top Web Frameworks", width = 8)
        )
      ),
      # tab 2: industries
      tabItem(
        tabName = "industries",
        h2("Top Industries Graduates Enter"),
        fluidRow(
          box(plotOutput("top_industries"), title = "Top Industries", width = 14)
        )
      ),
      # tab 3: job roles
      tabItem(
        tabName = "roles",
        h2("Top Job Roles for Graduates"),
        fluidRow(
          box(plotOutput("top_roles"), title = "Top Job Roles", width = 14)
        )
      ),
      # tab 4: employment rate
      tabItem(
        tabName = "employment",
        h2("Employment Rate by Study Field"),
        fluidRow(
          box(plotOutput("employment_rate"), title = "Employment Rate", width = 14)
        )
      )
    )
  )
)

# define server logic
server <- function(input, output) {
  # Top Programming Languages
  output$top_proglang <- renderPlot({
    cleaned_data %>%
      separate_rows(ProgLang, sep = ";") %>%
      count(ProgLang) %>%
      arrange(desc(n)) %>%
      head(7) %>%
      ggplot(aes(x = reorder(ProgLang, n), y = n)) +
      geom_bar(stat = "identity", fill = "steelblue") +
      labs(x = "Programming Language", y = "Count")
  })
  
  # top databases
  output$top_databases <- renderPlot({
    cleaned_data %>%
      separate_rows(Databases, sep = ";") %>%
      count(Databases) %>%
      arrange(desc(n)) %>%
      head(7) %>%
      ggplot(aes(x = reorder(Databases, n), y = n)) +
      geom_bar(stat = "identity", fill = "brown") +
      labs(x = "Database", y = "Count")
  })
  
  # top platforms
  output$top_platforms <- renderPlot({
    cleaned_data %>%
      separate_rows(Platform, sep = ";") %>%
      count(Platform) %>%
      arrange(desc(n)) %>%
      head(7) %>%
      ggplot(aes(x = reorder(Platform, n), y = n)) +
      geom_bar(stat = "identity", fill = "lightgreen") +
      labs(x = "Platform", y = "Count")
  })
  
  # top web frameworks
  output$top_frameworks <- renderPlot({
    cleaned_data %>%
      separate_rows(WebFramework, sep = ";") %>%
      count(WebFramework) %>%
      arrange(desc(n)) %>%
      head(7) %>%
      ggplot(aes(x = reorder(WebFramework, n), y = n)) +
      geom_bar(stat = "identity", fill = "steelblue") +
      labs(x = "Web Framework", y = "Count")
  })
  
  # top industries
  output$top_industries <- renderPlot({
    cleaned_data %>%
      separate_rows(Industry, sep = ";") %>%
      count(Industry) %>%
      arrange(desc(n)) %>%
      head(7) %>%
      ggplot(aes(x = reorder(Industry, n), y = n)) +
      geom_bar(stat = "identity", fill = "yellow") +
      labs(x = "Industry", y = "Count")
  })
  
  # top job roles
  output$top_roles <- renderPlot({
    cleaned_data %>%
      count(Role) %>%
      arrange(desc(n)) %>%
      head(7) %>%
      ggplot(aes(x = reorder(Role, n), y = n)) +
      geom_bar(stat = "identity", fill = "lightblue") +
      labs(x = "Job Role", y = "Count")
  })
  
  # employment rate
  output$employment_rate <- renderPlot({
    cleaned_data %>%
      group_by(StudyField) %>%
      count(Employment) %>%
      spread(key = Employment, value = n, fill = 0) %>%
      mutate(EmploymentRate = `Employed` / (`Employed` + `Not Employed`)) %>%
      ggplot(aes(x = reorder(StudyField, EmploymentRate), y = EmploymentRate)) +
      geom_bar(stat = "identity", fill = "orange") +
      labs(x = "Study Field", y = "Employment Rate (%)")
  })
}

# run the application
shinyApp(ui, server)


install.packages('rsconnect')
library(rsconnect)
