library(shiny)
library(here)
library(tidyverse)
library(ggsci)
library(plotly)
library(scales)

###################
#### Load data ####
###################

## Expenses 
df_expenses <- read.csv(here("data", 
                             "df_expenses.csv"
                             )
                        )

## Categories 
df_categories <- read.csv(here("data", 
                               "df_categories.csv"
                               )
                          )

# Sort expenses categories 
df_categories$Category <- factor(df_categories$Category, 
                               levels = c("Groceries", "Alcohol","Gas", "FastFood & Restaurants", 
                                          "Shopping", "Entertainment", "Phone&Internet", "Subscriptions",
                                          "Home", "Transportation", "Car", "Immigration", "Vacation",  "Other" 
                                          )
                               )

## Budget 
exp_budget <- read.csv(here("data", 
                            "exp_budget.csv"
                            )
                       )

# Merge with budget 
df_categories <- df_categories %>% 
  left_join(exp_budget) %>% 
  mutate(YearMonth = as.Date(YearMonth))

########################
#### User Interface ####
########################

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Monthly Expenses")
    , fluidRow(
      column(5, 
             selectInput(inputId = "category", 
                         label = "Category", 
                         choices = c("Groceries", "Alcohol", "Gas", "FastFood & Restaurants", "Shopping", "Entertainment", "Phone&Internet", 
                                     "Subscriptions", "Home", "Transportation", "Car", "Immigration", "Vacation", "Other"
                                     ), 
                         selected = "Groceries"
                         )
             )
    )
    , fluidRow(
      column(12, 
             plotlyOutput(outputId = "p_exp", 
                          width = "80%", 
                          height = "550px"
                          )
             )
      )
    )



################
#### Server ####
################

# Define server logic required to draw a histogram
server <- function(input, output) {
  # Create summary table
  sum_data <- reactive({
    df_categories %>% 
      filter(Category == input$category) %>%
      summarise(.by = c(YearMonth, Category),
                total = sum(total)) %>%
      left_join(exp_budget)
  })
  
  # Create plot 
    output$p_exp <- renderPlotly({
      data <- sum_data()
      
      p <- ggplot(data, aes(x = YearMonth,
                   y = total, 
                   color = Category)
        ) + 
        geom_point(size = 3) + 
        geom_line() + 
        geom_hline(aes(yintercept = Budget),
                   color = "red",
                   linetype = "dashed"
        ) +
        scale_x_date(date_labels = "%Y-%b",
                     date_breaks = "5 month"
        ) + 
        scale_y_continuous(labels = dollar_format() ) + 
        scale_color_lancet() +
        labs(x = "",
             y = "Total Amount ($)",
             title = paste0("Total monthly expenses: ", input$category), 
             caption = "dashed line indicates the budget"
        ) +
        theme_bw(base_size = 13) + 
        theme(panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8),
              axis.title = element_text(face = "bold", color = "black"), 
              axis.text = element_text(colour = "black"),
              legend.position = "none"
        )
      
      ggplotly(p) %>%
        layout(
          plot_bgcolor = 'white',
          paper_bgcolor = 'white',
          xaxis = list(showline = TRUE, linecolor = 'black', mirror = TRUE),
          yaxis = list(showline = TRUE, linecolor = 'black', mirror = TRUE)
        )
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
