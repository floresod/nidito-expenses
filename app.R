# library(shiny)
# library(here)
# library(tidyverse)
# library(ggsci)
# library(plotly)
# library(scales)
# library(shinythemes)

pacman::p_load(shiny, 
               here,
               tidyverse, 
               ggsci, 
               plotly, 
               scales,
               shinythemes
               )

# load functions 
source(here("functions.R"))

###################
#### Load data ####
###################

## Expenses 
df_expenses <- read.csv(here("data", 
                             "df_expenses.csv"
                             )
                        )
tb_monthtly_exp <- readRDS(here("data", 
                                "tb_monthly_exp.rds"
                                )
                           )

## Categories 
df_categories <- readRDS(here("data", 
                               "df_categories.rds"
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
  # Theme 
  theme = shinytheme("cerulean"),
  
  # Application title
  titlePanel("Nidito Expenses Dashboard"),
  
  tabsetPanel(
    
    # First tab
    tabPanel(
      "Monthly Expenses",
      
      fluidRow(
        column(
          5,
          selectInput(
            inputId = "category",
            label = "Category",
            choices = c(
              "Groceries", "Alcohol", "Gas",
              "FastFood & Restaurants", "Shopping",
              "Entertainment", "Phone&Internet",
              "Subscriptions", "Home",
              "Transportation", "Car",
              "Immigration", "Vacation", "Other"
            ),
            selected = "Groceries"
          )
        )
      ),
      
      fluidRow(
        column(
          12,
          plotOutput(
            outputId = "p_exp",
            width = "80%",
            height = "550px"
          )
        )
      )
    ),
    
    # Second tab
    tabPanel(
      "Year comparisons",
      
      fluidRow(
        column(
          12,
          plotlyOutput(
            outputId = "p_hm_yr",
            width = "80%",
            height = "650px"
          )
        )
      )
    )
    
  )
)


################
#### Server ####
################

# Define server logic required to draw a histogram
server <- function(input, output) {
 # Monthly expenses over time - reactive 
  output$p_exp <- renderPlot({
    
    plot_category_expenses(
      data = tb_monthtly_exp,
      budget_data = exp_budget,
      category_name = input$category
    )
    
  }
  
  )
  # Heatmap tab 2
  output$p_hm_yr <- renderPlotly({
    df_categories %>%
      filter(!(Category %in% c("Other", "Vacation", "Immigration", "Transportation", "Car"))) %>%
      mutate( Year = as.factor(year(YearMonth)),
              Month = month(YearMonth, label = TRUE)
      ) %>%
      filter(Year != 2022) %>%
      ggplot(aes(x = Month,
                 y = Year,
                 fill = total
      )
      ) +
      geom_tile(color = "white", 
                na.rm = TRUE
      ) +
      scale_fill_gradient(low = "#FFF3B0",  # light
                          high = "#006D77", # dark
                          labels = dollar_format()
      ) + 
      facet_wrap(~Category, 
                 ncol = 3
      ) +
      labs(fill = "Total",
           #title = "Monthly Spending Heatmap"
      ) +
      theme_bw(base_size = 13) +
      theme(strip.text = element_text(face = "bold", colour = "white", size = 14),
            strip.background = element_rect(fill = "#020973"),
            axis.text.x = element_text(angle = 90),
            #legend.position = "inside",
            #legend.position.inside = c(0.85, 0.15),
            legend.text = element_text(size = 8), 
            legend.title = element_text(face = "bold"), 
            panel.grid = element_blank(), 
            axis.title = element_text(face = "bold", color = "black")
      )
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
