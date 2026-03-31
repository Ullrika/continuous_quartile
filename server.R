library(shiny)

library(sn)
library(SHELF)
library(ggplot2)

library(tidyverse)
library(patchwork)
library(scales)


source("functions.R")

function(input, output, session) {
  
  # Reactive values to store table data
  table_data <- reactiveVal(data.frame(
    label = c("L", "Q1", "M", "Q3", "U"), 
    probability = c(0.01, 0.25, 0.5, 0.75, 0.99), 
    value = c(10, 18, 20, 30, 100)
    #value = c(-3, -1, 0, 1, 3) #rep("",5) start with empty cells - doesnt work
  ))
  
  output$table <- 
    renderDT(datatable(table_data(),
                       rownames = FALSE,
                       # display edit for column 1, 2
                       editable = list(target = 'cell', disable = list(columns = c(0, 1))),
                       options = list(lengthChange = FALSE, 
                                      bInfo = FALSE, 
                                      info = FALSE, 
                                      searching = FALSE,
                                      paging = FALSE)
    ) %>%
      # highlight column 3
      formatStyle(columns = 3,  
                  backgroundColor = styleEqual(table_data()$value, 
                                               rep('#e8f4f8', nrow(table_data()))))
    )
  
  observeEvent(input$table_cell_edit, {
    info = input$table_cell_edit
    str(info)
    df = table_data()
    df[info$row, info$col+1] <- info$value
    table_data(df)
  })
  
  observeEvent(input$makeplot, {
    df <- table_data()
    output$plots <- renderPlot({
      plot_list <- make_plot(get_dist(data.frame(probability = df$probability, 
                                                 value = df$value),
                                      nonnegative = input$nonnegative))
      plot_list$p4
    })
  })
  
  observeEvent(input$calcfeedback, {
    df <- table_data()
    fit2 <- get_dist(data.frame(probability = df$probability,
                                value = df$value),
                     nonnegative = input$nonnegative)
    output$p_feedback <- renderText({
      paste("The quantile for this probability is", 
            round(fit2$q_fitted_dist(input$q_feedback, fit2$pars), 3))
    })
    output$q_feedback <- renderText({
      paste("The probability that the quantity is less than", 
            input$p_feedback, "is", 
            round(100 * fit2$p_fitted_dist(input$p_feedback, fit2$pars), 2), "%")
    })
  })
  
}