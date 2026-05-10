#######################################
######## -- FUNCTIONS -- ##############
#######################################

################################
#### Plot Expenses Category ####
################################
library(dplyr)
library(ggplot2)
library(scales)

plot_category_expenses <- function(data, budget_data, category_name) {
  
  data %>% 
    filter(Category == category_name) %>% 
    left_join(budget_data, by = "Category") %>% 
    ggplot(aes(x = YearMonth,
               y = TotalAmount)) + 
    
    geom_point(size = 3, color = "#020973") + 
    
    geom_line(color = "#020973") +
    
    geom_hline(aes(yintercept = Budget), 
               color = "red", 
               linetype = "dashed") +
    
    geom_line(aes(y = avg_3m), 
              color = "#730242", 
              linetype = "dashed") +
    
    geom_line(aes(y = avg_6m), 
              color = "#736B02",
              linetype = "dashed") +
    
    geom_line(aes(y = avg_12m), 
              color = "#027333", 
              linetype = "dashed") +
    
    scale_x_date(date_labels = "%Y-%b",
                 date_breaks = "4 month") + 
    
    scale_y_continuous(labels = dollar_format(),
                       breaks = seq(0, 1000, 100)) + 
    
    labs(
      x = "",
      y = "Total Amount",
      title = paste("Monthly", category_name, "Expenses"),
      caption = "Red dashed line indicates the budget"
    ) +
    
    theme_bw(base_size = 13) + 
    
    theme(
      axis.title = element_text(face = "bold", color = "black"), 
      axis.text = element_text(color = "black")
    )
}



