library(shiny)
library(shinydashboard)
library(emojifont)
library(shinyjs)
library(tidyverse)
library(bslib)
library(bsicons)
library(broom)
library(knitr)
library(kableExtra)
source("ui.R")

disable_func_opt <- function(input,output,session){
  disable(id = "user_absences_opt")
  disable("user_address_opt")
  disable("user_study_opt")
  disable("user_goout_opt")
  disable("user_health_opt")
}

disable_func_own <- function(input,output,session){
  disable("select")
  disable(id = "user_absences_own")
  disable("user_address_own")
  disable("user_travel_own")
  disable("user_study_own")
  disable("user_paid_own")
  disable("user_activities_own")
  disable("user_internet_own")
  disable("user_romantic_own")
  disable("user_famrel_own")
  disable("user_goout_own")
  disable("user_health_own")
  disable("user_freetime_own")
}

enable_func_opt<- function(input,output,session){
  enable("user_absences_opt")
  enable("user_address_opt")
  enable("user_study_opt")
  enable("user_goout_opt")
  enable("user_health_opt")
}

enable_func_own <- function(input,output,session){
  enable("select")
  enable("user_absences_own")
  enable("user_address_own")
  enable("user_travel_own")
  enable("user_study_own")
  enable("user_paid_own")
  enable("user_activities_own")
  enable("user_internet_own")
  enable("user_romantic_own")
  enable("user_goout_own")
  enable("user_famrel_own")
  enable("user_health_own")
  enable("user_absences_own")
  enable("user_freetime_own")
}

reset_func_opt <- function(input, output, session){
  updateTextInput(session, "user_absences_opt", placeholder = "Enter an integer...", value = "" )
  updateSelectInput(session, "user_address_opt", selected = "")
  updateSelectInput(session, "user_study_opt", selected = "")
  updateSelectInput(session, "user_goout_opt", selected = "")
  updateSelectInput(session, "user_health_opt", selected = "")
  
  updateCollapse(session, "opt_assumptions", close = c("Homoskedasticity, Linearity & Normality"))
  updateCollapse(session, "opt_model", close = c("Linear Model"))
  output$assump_information = renderUI({""})
  output$opt_results = renderUI({NULL})
  output$absences_warning1 = renderUI({""})
  output$opt_error = renderUI({""})
  output$reset_opt = renderUI({""})  
  output$assumption_plots = renderPlot({NULL})
  output$table = renderUI({""})
  output$opt_uncertainty = renderUI({""})
}

reset_func_own <- function(input, output, session){
  updateSelectizeInput(session, "select", choices = c("Address" = "address", "Travel Time" = "traveltime", "Study Time" = "studytime", "Paid" = "paid",
                                                      "Internet Access" = "internet", "Romantic Relationship" = "romantic", "Family Relationship" = "famrel",
                                                      "Go Out" = "goout", "Health" = "health", "Absences" = "absences", "Free Time" = "freetime", "Activities" = "activities"),
                       selected=character(0))
  updateTextInput(session, "user_absences_own", placeholder = "Enter an integer...", value = "" )
  updateSelectInput(session, "user_address_own", selected = "")
  updateSelectInput(session, "user_travel_own", selected = "")
  updateSelectInput(session, "user_study_own", selected = "")
  updateSelectInput(session, "user_paid_own", selected = "")
  updateSelectInput(session, "user_goout_own", selected = "")
  updateSelectInput(session, "user_health_own", selected = "")
  updateSelectInput(session, "user_internet_own", selected = "")
  updateSelectInput(session, "user_romantic_own", selected = "")
  updateSelectInput(session, "user_romantic_own", selected = "")
  updateSelectInput(session, "user_famrel_own", selected = "")
  updateSelectInput(session, "user_freetime_own", selected = "")
  updateSelectInput(session, "user_activities_own", selected = "")
  
  updateCollapse(session, "own_assumptions", close = c("Homoskedasticity, Linearity & Normality"))
  updateCollapse(session, "own_model_box", close = c("Linear Model"))
  
  output$empty_model <- renderUI({""})
  output$own_absence_error = renderUI({""})
  output$own_results = renderUI({NULL})
  output$reset_own = renderUI({""})
  output$assumption_plots_own = renderPlot({NULL})
  output$table_own = renderUI({""})
  output$own_uncertainty = renderUI({""})
  output$own_assumption_description = renderUI({""})
}

read_data = function(){
  data.raw = read.table("student-mat.csv",sep=";",header=TRUE)
  
  factorcols = setdiff(colnames(data.raw),c('age','G1','G2','G3','absences')) #Get all the columns to be turned into factors
  data.school = data.raw %>% mutate_at(factorcols, as.factor)
  cols.non_predict = c('G1','G2')
  cols.predict = c('G3','address','traveltime','studytime','paid','activities','internet','romantic','famrel','goout','health','absences','freetime')
  data.school = select(data.school, all_of(cols.predict)) # Remove all the variables we decided against using.
  data.school = data.school[data.school$G3 != 0,]
  
  return(data.school)
}

function(input, output, session) {
  
  # Getting the data
  model_data = read_data()
  column_names = colnames(model_data) %>% toupper()
  #print(colnames(model_data))
  
  # Reactive values
  started <- reactiveVal(FALSE) 
  
  on_opt <- reactiveVal(FALSE)
  on_own <- reactiveVal(FALSE)
  optmodel <- reactiveVal(FALSE)
  ownmodel <- reactiveVal(FALSE)
  current_model <- reactiveVal("opt_model") # Default
  
  restart <- reactiveVal(FALSE)
  
  
  # Observe the Start button
  observeEvent(input$start, {
    started(TRUE)  # Set to TRUE to switch to the main page
  })
  
  # Observe which model the user chooses
  observeEvent(input$choice,{
    if(input$choice == "own_model"){
      on_own(TRUE)
      on_opt(FALSE)
      current_model("own_model")
      reset_func_opt(input, output, session)
    }
    else{
      on_opt(TRUE)
      on_own(FALSE)
      current_model("opt_model")
      reset_func_own(input, output, session)
    }
  })
  
  # Generate Opt Model
  observeEvent(input$build_opt,{
    days1 = -1
    # Generate warning message for absences
    output$absences_warning1 = renderUI({
      if(grepl("^-?\\d+$", input$user_absences_opt)){
        days1 = as.integer(input$user_absences_opt)  
        if(days1 > 93 || days1 < 0){
          HTML("<div class='warning-text'>Please enter an integer between 0 and 93</div>")
        }
      }
      else{
        HTML("<div class='warning-text'>Enter an integer between 0 and 93</div>")
      }
    })
    
    output$opt_error = renderUI({
      if(input$user_address_opt == ""||input$user_goout_opt == ""|| input$user_health_opt == "" || input$user_study_opt == ""){
        HTML("<div class='warning-text'>Select an input for ALL variables</div>")
      }
    })
    
    if(grepl("^-?\\d+$", input$user_absences_opt)){
      days1 = as.integer(input$user_absences_opt)  
    }
    req(days1 >= 0 && days1 <= 93) 
    req(input$user_address_opt != "")
    req(input$user_goout_opt != "")
    req(input$user_health_opt != "")
    req(input$user_study_opt != "")
    
    disable("choice")
    disable("build_opt")
    disable("build_own")
    disable_func_opt(input,output,session)  
    disable_func_own(input,output,session)
    
    # Generate the model
    opt_model = lm(G3 ~ address + goout + health + absences + studytime, data = model_data)
    
    user_input = list(address = input$user_address_opt, goout = as.factor(input$user_goout_opt), 
                      health = as.factor(input$user_health_opt), absences = as.numeric(input$user_absences_opt), 
                      studytime = as.factor(input$user_study_opt))
    
    # You scored ... whatever they scored 
    var_opt_model = c("absences", "address", "goout", "health", "studytime")
    
    coefficients = coef(opt_model)
    user_score = coefficients[1]
    coefficients = coefficients[-1]
    
    user_results = list()
    
    for (i in var_opt_model) {
      if (i == "absences") {
        user_results[["absences"]] = as.numeric(input$user_absences_opt)
      } else if (i == "address") {
        user_results[["address"]] = input$user_address_opt
      } else if (i == "studytime") {
        user_results[["studytime"]] = input$user_study_opt
      } else if (i == "goout") {
        user_results[["goout"]] = input$user_goout_opt
      } else if (i == "health") {
        user_results[["health"]] = input$user_health_opt
      }
    }
    
    for(input_name in names(user_results)){
      for(name in names(coefficients)){
        if(name == "absences" && input_name == name){
          coefficient = coefficients[name]
          user_score = user_score + coefficient * user_results[[input_name]]
          break
        }
        else if (str_sub(name, -3) == "yes" || str_sub(name, -3)== "no"){
          variable = str_sub(name, 1, nchar(name) - 3)
          in_model = str_sub(name, -3)
          coefficient = coefficients[name]
          
          if(input_name == variable && user_results[[input_name]] == in_model){
            user_score = user_score + coefficient
            print(user_score)
            break
          }
        }
        else{
          variable = str_sub(name, 1, -2)
          in_model = str_sub(name, -1)
          coefficient = coefficients[name]
          print(variable)
          print(in_model)
          print(coefficient)
          
          if(input_name == variable && user_results[[input_name]] == in_model){
            user_score = user_score + coefficient
            break
          }
        }        
      }
    }
    to_print = as.numeric(user_score[1])  # Extract as numeric
    
    
    # The model used to estimate your score...
    tidy_model = tidy(opt_model) #make this a nice table
    table_html = kable(tidy_model, format = "html", 
                       table.attr = "style='border: 3px solid black;'") %>%
      kable_styling("striped", full_width = F)
    output$table <- renderUI({
      HTML(table_html)
    })
    
    # Uncertainty associated with the prediction (e.g. confidence and/or prediction intervals)
    conf_interval_opt = predict(opt_model, newdata = user_input, interval = "confidence", level = 0.9)
    prediction_interval_opt = predict(opt_model, newdata = user_input, interval = "prediction", level = 0.9)
    
    conf_low = round(conf_interval_opt[2], 2)
    conf_high = round(conf_interval_opt[3],2)
    
    pred_low = round(prediction_interval_opt[2],2)
    pred_high = round(prediction_interval_opt[3],2)
    
    output$opt_uncertainty = renderUI({
      output_html = HTML("<h3> <u>90% Confidence Interval</u></h3>")
      output_html = HTML(paste0(output_html), "<p style='font-size:16px'>The range of plausible values for the average marks based on your conditions is</p>")
      output_html = HTML(paste0(output_html), "<h4 style= text-align:center;>[",conf_low, " , ", conf_high, "]</h4>")
      if(to_print >= conf_low && to_print <=conf_high){
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Yay! Your estimated score lies within the confidence interval.</p>")
      }
      else{
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Boo! Your estimated score does not lie within the confidence interval.</p>")
      }
      output_html = HTML(paste0(output_html), "<h3> <u>90% Prediction Interval</u></h3>")
      output_html = HTML(paste0(output_html), "<p style='font-size:16px'>The range of plausible values for a new individual data point based on your conditions is</p>")
      output_html = HTML(paste0(output_html), "<h4 style= text-align:center;>[",pred_low, " , ", pred_high, "]</h4>")
      if(to_print >= pred_low && to_print <=pred_high){
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Cool! Your estimated score lies within the prediction interval.</p>")
      }
      else{
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Too bad! Your estimated score does not lie within the prediction interval.</p>")
      }
    })
    # Assumptions tab...
    output$assumption_plots <- renderPlot({
      plot_data = model_data |>
        mutate(
          fitted = opt_model$fitted.values,
          resid = opt_model$residuals
        )
      d1 = ggplot(plot_data, aes(x = fitted, y = resid)) +
        geom_point() + geom_hline(yintercept = 0, colour = "gray", lty = 2) +
        theme_bw() + labs(title = "Residual plot", x = "Fitted values", y = "Residuals")
      d2 = ggplot(plot_data, aes(sample = resid)) +
        geom_qq() + geom_qq_line() + theme_bw() +
        labs(title = "Q-Q plot", x = "Theoretical quantiles", y = "Residuals")
      gridExtra::grid.arrange(d1, d2, ncol = 2)
    })    
    
    output$assump_information = renderUI({
      HTML("<p style = 'font-size:16px;'> To check for homoskedasticity and linearity, refer to the 'Residual Plot'. Use the 'Q-Q Plot' to test for normality")
    })
    output$opt_results = renderUI({
      output_html = HTML("<h1>You Scored...</h1>")
       if(to_print <= 10){
         output_html = HTML(paste0(output_html, 
                            "<div style='background-color: #c82424; color: white; padding: 10px; border-radius: 5px;'>
                            <p style='font-size:40px; text-align:center;'>", round(to_print,2), "</p>
                            </div>"))
         output_html = HTML(paste0(output_html),"<p></p>","<p style='font-size:16px'>Oh no! You failed :(</p>")
       }
       else{
         output_html = HTML(paste0(output_html, 
                            "<div style='background-color: green; color: white; padding: 10px; border-radius: 5px;'>
                            <p style='font-size:40px; text-align:center;'>", round(to_print,2), "</p>
                            </div>"))
         output_html = HTML(paste0(output_html), "<p></p>","<p style='font-size:16px'>Congrats! This means you passed :D </p>")
       }
      output_html = HTML(paste0(output_html), "<h2> Model </h2>",
                         "<p style = 'font-size:16px'>Use the collapsing box below to view the model used to estimate your score, </p>")
      # Return output
      output_html
    })
    
    
    output$reset_opt = renderUI({
      actionButton("opt_reset", "RESET", class = "button1")
    })
  })
  
  # Generate Own Model 
  observeEvent(input$build_own,{
    selected_values = input$select
    print(selected_values)
    if(length(selected_values) == 0){
      output$empty_model <- renderUI({
        HTML("<div class='warning-text'>Cannot build an empty model</div>")        
      })
    }
    req(length(selected_values) != 0)
    error = 0
    if ("absences" %in% selected_values){
      output$own_absence_error = renderUI({
        if(grepl("^-?\\d+$", input$user_absences_own)){
          days = as.integer(input$user_absences_own)
          if(days > 93 || days < 0){
            HTML("<div class='warning-text'>Please enter an integer between 0 and 93</div>")
          }
        }
        else{
          HTML("<div class='warning-text'>Enter an integer between 0 and 93</div>")
        }
      })
    }
    if("traveltime" %in% selected_values){
      if(input$user_travel_own == ""){
        error = error + 1
      }
    }
    if("internet" %in% selected_values){
      if(input$user_internet_own == ""){
        error = error + 1
      }
    }
    if("famrel" %in% selected_values){
      if(input$user_famrel_own == ""){
        error = error + 1
      }
    }
    if("address" %in% selected_values){
      if(input$user_address_own == ""){
        error = error + 1
      }
    }
    if("romantic" %in% selected_values){
      if(input$user_romantic_own == ""){
        error = error + 1
      }
    }
    if("goout" %in% selected_values){
      if(input$user_goout_own == ""){
        error = error + 1
      }
    }
    if("health" %in% selected_values){
      if(input$user_health_own == ""){
        error = error + 1
      }
    }
    if("freetime" %in% selected_values){
      if(input$user_freetime_own == ""){
        error = error + 1
      }
    }
    if("activities" %in% selected_values){
      if(input$user_activities_own == ""){
        error = error + 1
      }
    }
    if("studytime" %in% selected_values){
      if(input$user_study_own == ""){
        error = error + 1
      }
    }
    if("paid" %in% selected_values){
      if(input$user_paid_own == ""){
        error = error + 1
      }
    }
    
    if(error != 0){
      output$empty_model <- renderUI({
        HTML("<div class='warning-text'>Select an input for ALL variables</div>")
      })
    }
    else{
      output$empty_model <- renderUI({NULL})
    }
    
    if ("absences" %in% selected_values){
      days = -1
      if(grepl("^-?\\d+$", input$user_absences_own)){
        days = as.integer(input$user_absences_own)
      }
      req(days >= 0 && days <= 93)
    }
    if("traveltime" %in% selected_values){
      print(1)
      req(input$user_travel_own != "")
    }
    if("internet" %in% selected_values){
      print(2)
      req(input$user_internet_own != "")
    }
    if("famrel" %in% selected_values){
      print(3)
      req(input$user_famrel_own != "")
    }
    if("address" %in% selected_values){
      print(4)
      req(input$user_address_own != "")
    }
    if("romantic" %in% selected_values){
      print(5)
      req(input$user_romantic_own != "")
    }
    if("goout" %in% selected_values){
      print(6)
      req(input$user_goout_own != "")
    }
    if("health" %in% selected_values){
      print(7)
      req(input$user_health_own != "")
    }
    if("freetime" %in% selected_values){
      print(8)
      req(input$user_freetime_own != "")
    }
    if("activities" %in% selected_values){
      print(9)
      req(input$user_activities_own != "")
    }
    if("studytime" %in% selected_values){
      print(10)
      print(input$user_study_own)
      req(input$user_study_own != "")
    }
    if("paid" %in% selected_values){
      print(11)
      req(input$user_paid_own != "")
    }
    
    disable("choice")
    disable("build_opt")
    disable("build_own")    
    disable_func_opt(input,output,session)  
    disable_func_own(input,output,session)
  
    # Generate the model
    independent = "G3"
    
    testing = reformulate(response = independent, termlabels = selected_values)
    user_model = lm(testing, data = model_data)

    # The model used to estimate your score...
    tidy_model = tidy(user_model) #make this a nice table
    table_html = kable(tidy_model, format = "html", 
                       table.attr = "style='border: 3px solid black;'") %>%
      kable_styling("striped", full_width = F)
    output$table_own <- renderUI({
      HTML(table_html)
    })
    
    # Result
    coefficients = coef(user_model)
    user_score = coefficients[1]
    coefficients = coefficients[-1]
    
    user_results = list()
    
    for (i in selected_values) {
      if (i == "absences") {
        user_results[["absences"]] = as.numeric(input$user_absences_own)
      } else if (i == "paid") {
        user_results[["paid"]] = input$user_paid_own
      } else if (i == "address") {
        user_results[["address"]] = input$user_address_own
      } else if (i == "romantic") {
        user_results[["romantic"]] = input$user_romantic_own
      } else if (i == "internet") {
        user_results[["internet"]] = input$user_internet_own
      } else if (i == "traveltime") {
        user_results[["traveltime"]] = input$user_travel_own
      } else if (i == "studytime") {
        user_results[["studytime"]] = input$user_study_own
      } else if (i == "famrel") {
        user_results[["famrel"]] = input$user_famrel_own
      } else if (i == "goout") {
        user_results[["goout"]] = input$user_goout_own
      } else if (i == "activities") {
        user_results[["activities"]] = input$user_activities_own
      } else if (i == "health") {
        user_results[["health"]] = input$user_health_own
      } else if (i == "freetime") {
        user_results[["freetime"]] = input$user_freetime_own
      }
    }
    

    for(name in names(coefficients)){
      for(input_name in names(user_results)){
        if(name == "absences" && input_name == name){
          coefficient = coefficients[name]
          user_score = user_score + coefficient * user_results[[input_name]]
        }
        else if (str_sub(name, -3) == "yes" || str_sub(name, -3)== "no"){
          variable = str_sub(name, 1, nchar(name) - 3)
          in_model = str_sub(name, -3)
          coefficient = coefficients[name]
          
          if(input_name == variable && user_results[[input_name]] == in_model){
            user_score = user_score + coefficient
          }
        }
        else{
          variable = str_sub(name, 1, -2)
          in_model = str_sub(name, -1)
          coefficient = coefficients[name]
          
          if(input_name == variable && user_results[[input_name]] == in_model){
            user_score = user_score + coefficient          
          }
        }
      }
    }
    to_print = as.numeric(user_score[1])  # Extract as numeric


    # Prediction 
    user_value = c()
    for (i in selected_values) {
      if(i == "absences"){
        user_value = append(user_value, as.numeric(input$user_absences_own))
      }
      else if (i == "paid"){
        user_value = append(user_value, input$user_paid_own)
      }
      else if (i == "address"){
        user_value = append(user_value, input$user_address_own)
      }
      else if (i == "romantic"){
        user_value = append(user_value, input$user_romantic_own)
      }
      else if (i == "internet"){
        user_value = append(user_value, input$user_internet_own)
      }
      else if(i == "traveltime"){
        user_value = append(user_value, as.factor(input$user_travel_own))
      }
      else if (i == "studytime"){
        user_value = append(user_value, as.factor(input$user_study_own))
      }
      else if (i == "famrel"){
        user_value = append(user_value, as.factor(input$user_famrel_own))
      }
      else if (i == "goout"){
        user_value = append(user_value, as.factor(input$user_goout_own))
      }
      else if (i == "activities"){
        user_value = append(user_value, input$user_activities_own)
      }
      else if (i == "health"){
        user_value = append(user_value, as.factor(input$user_health_own))
      }
      else if (i == "freetime"){
        user_value = append(user_value, as.factor(input$user_freetime_own))
      }
    }
    
    # Uncertainty associated with the prediction
    confidence_interval_own = predict(user_model, new_data = user_value,interval = "confidence", level = 0.9 )
    prediction_interval_own = predict(user_model, new_data = user_value,interval = "prediction", level = 0.9 )
    
    conf_int_own = as.numeric(confidence_interval_own[1,])
    pred_int_own = as.numeric(prediction_interval_own[1,])
    
    lower_conf = round(conf_int_own[2], 2)
    higher_conf = round(conf_int_own[3], 2)
    
    lower_pred = round(pred_int_own[2], 2)
    higher_pred = round(pred_int_own[3], 2)
    
    output$own_uncertainty = renderUI({
      output_html = HTML("<h3> <u>90% Confidence Interval</u></h3>")
      output_html = HTML(paste0(output_html), "<p style='font-size:16px'>The range of plausible values for the average marks based on your conditions is</p>")
      output_html = HTML(paste0(output_html), "<h4 style= text-align:center;>[",lower_conf, " , ", higher_conf, "]</h4>")
      if(to_print >= lower_conf && to_print <=higher_conf){
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Yay! Your estimated score lies within the confidence interval.</p>")
      }
      else{
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Boo! Your estimated score does not lie within the confidence interval.</p>")
      }
      output_html = HTML(paste0(output_html), "<h3> <u>90% Prediction Interval</u></h3>")
      output_html = HTML(paste0(output_html), "<p style='font-size:16px'>The range of plausible values for a new individual data point based on your conditions is</p>")
      output_html = HTML(paste0(output_html), "<h4 style= text-align:center;>[",lower_pred, " , ", higher_pred, "]</h4>")
      if(to_print >= lower_pred && to_print <=higher_pred){
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Cool! Your estimated score lies within the prediction interval.</p>")
      }
      else{
        output_html = HTML(paste0(output_html), "<p style='font-size:16px'>Too bad! Your estimated score does not lie within the prediction interval.</p>")
      }
    })    
    
    # Assumptions 
    output$assumption_plots_own <- renderPlot({
      plot_data = model_data |>
        mutate(
          fitted = user_model$fitted.values,
          resid = user_model$residuals
        )
      d1 = ggplot(plot_data, aes(x = fitted, y = resid)) +
        geom_point() + geom_hline(yintercept = 0, colour = "gray", lty = 2) +
        theme_bw() + labs(title = "Residual plot", x = "Fitted values", y = "Residuals")
      d2 = ggplot(plot_data, aes(sample = resid)) +
        geom_qq() + geom_qq_line() + theme_bw() +
        labs(title = "Q-Q plot", x = "Theoretical quantiles", y = "Residuals")
      gridExtra::grid.arrange(d1, d2, ncol = 2)
    })    
    
    output$own_assumption_description = renderUI({
      HTML("<p style = 'font-size:16px;'> To check for homoskedasticity and linearity, refer to the 'Residual Plot'. Use the 'Q-Q Plot' to test for normality")
    })
    
    
    output$own_results = renderUI({
      output_html = HTML("<h1>You Scored...</h1>")
      if(to_print <= 10){
        output_html = HTML(paste0(output_html,
                                  "<div style='background-color: #c82424; color: white; padding: 10px; border-radius: 5px;'>
                            <p style='font-size:40px; text-align:center;'>", round(to_print,2), "</p>
                            </div>"))
        output_html = HTML(paste0(output_html),"<p></p>","<p style='font-size:16px'>Oh no! You failed :(</p>")
      }
      else{
        output_html = HTML(paste0(output_html,
                                  "<div style='background-color: green; color: white; padding: 10px; border-radius: 5px;'>
                            <p style='font-size:40px; text-align:center;'>", round(to_print,2), "</p>
                            </div>"))
        output_html = HTML(paste0(output_html), "<p></p>","<p style='font-size:16px'>Congrats! This means you passed :D </p>")
      }
      output_html = HTML(paste0(output_html), "<h2> Model </h2>",
                         "<p style = 'font-size:16px'>Use the collapsing box below to view the model used to estimate your score, </p>")
      # Return output
      output_html
    })
    
    
    
    
    output$reset_own = renderUI({
      actionButton("own_reset", "RESET", class = "button1")
    })
    
  })
  
  # Observe restart button
  observeEvent(input$opt_reset,{
    enable("choice")
    enable("build_opt")
    enable("build_own")
    updateRadioButtons(session, "choice", selected = "opt_model")
    enable_func_opt(input, output, session)
    enable_func_own(input, output, session)
    reset_func_opt(input, output, session)
    reset_func_own(input, output, session)
  })  
  
  observeEvent(input$own_reset,{
    enable("choice")
    enable("build_opt")
    enable("build_own")
    updateRadioButtons(session, "choice", selected = "opt_model")
    enable_func_opt(input, output, session)
    enable_func_own(input, output, session)
    reset_func_opt(input, output, session)
    reset_func_own(input, output, session)
  })  
  
  # Main Display 
  output$mainUI <- renderUI({
    if (!started()) {
      # Welcome page UI
      welcome
    } else {
      # Main app UI
      main_page
    }
  })
}
