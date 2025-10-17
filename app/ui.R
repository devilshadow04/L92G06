library(shiny)
library(bslib)
library(shinyjs)
library(bsicons)
library(shinyWidgets)
library(shinyBS)

#########################
#### Welcome Page UI ####
#########################
welcome = fluidPage(
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  div(class = "home-page",
      HTML("<h1 style='text-align:center;'>Maths Grade Prediction App &#129299; &#128175;</h1>"),
      HTML("<p>Tired of poor math grades? <b>L92G06</b>'s Shiny App can help you succeed*</p>"),
      HTML("<h3>About This App  &#129504;</h3>"),
      HTML("<p> This app uses data from two Portuguese schools to create predictive models. The explanatory variable
                     available for building these model are 'lifestyle' related. </p>"),
      HTML("<p>This app seeks to provide users insight on how their lifestyle choices influence their math grades."),
      HTML("<h3>Getting Started &#128640; </h3>"),
      HTML("<p>The user has the option to select <b>L92G06</b>'s <u>optimal</u> model or create their own model.
                     Once a model has been selected, the user can adjust their grade estimates by modifying the input values.</p>"),
      HTML("<p>Ready to transform yourself into an academic weapon*? Press 'START' to continue &#128170;</p>"),
      HTML("<p style='font-size:8pt;'>*not guaranteed</p>"),
      div(
        class = "center-button",
        actionButton("start", "START", class = "button1")
      )
  )
)
###############################
###### Var Prompts (OWN) ######
###############################
absences_prompt2 = textInput("user_absences_own",
                            label = div("Absences:",
                                        span(
                                          'data-toggle' = "tooltip",
                                          'data-placement' = "right",
                                          title = "Number of days absent (0-93)",
                                          bs_icon("info-circle")
                                        )),
                            placeholder = "Enter an integer..."
)
address_prompt2 = selectInput("user_address_own",
                             label = div("Address:",
                                         span(
                                           'data-toggle' = "tooltip",
                                           'data-placement' = "right",
                                           title = "Type of area where you live",
                                           bs_icon("info-circle")
                                         )),
                             list("Select a response..." = "",
                                  "Urban" = "U", 
                                  "Rural" = "R"),
                             selected = ""
)
travel_prompt2 = selectInput("user_travel_own",
                            label = div("Travel Time:",
                                        span(
                                          'data-toggle' = "tooltip",
                                          'data-placement' = "right",
                                          title = "Home to school travel time",
                                          bs_icon("info-circle")
                                        )),
                            list("Select a response..." = "",
                                 "1: <15 mins" = 1,
                                 "2: 15 - 30 mins" = 2,
                                 "3: 30 - 60 mins" = 3,
                                 "4: >60 mins" = 4),
                            selected = ""
)
study_prompt2 = selectInput("user_study_own",
                           label = div("Study Time:",
                                       span(
                                         'data-toggle' = "tooltip",
                                         'data-placement' = "right",
                                         title = "Weekly Study Time",
                                         bs_icon("info-circle")
                                       )),
                           list("Select a response..." = "",
                                "1: <2 hours" = 1,
                                "2: 2 - 5 hours" = 2,
                                "3: 5 - 10 hours" = 3,
                                "4: >10 hours" = 4),
                           selected = ""
)
paid_prompt2 = selectInput("user_paid_own",
                          label = div("Paid:",
                                      span(
                                        'data-toggle' = "tooltip",
                                        'data-placement' = "right",
                                        title = "Extra paid classes for maths",
                                        bs_icon("info-circle")
                                      )),
                          list("Select a response..." = "",
                               "Yes" = "yes", 
                               "No" = "no"),
                          selected = ""
)
activities_prompt2 = selectInput("user_activities_own",
                                label = div("Activities:",
                                            span(
                                              'data-toggle' = "tooltip",
                                              'data-placement' = "right",
                                              title = "Extra-curricular activities",
                                              bs_icon("info-circle")
                                            )),
                                list("Select a response..." = "",
                                     "Yes" = "yes", 
                                     "No" = "no"),
                                selected = ""
)
internet_prompt2 = selectInput("user_internet_own",
                              label = div("Internet:",
                                          span(
                                            'data-toggle' = "tooltip",
                                            'data-placement' = "right",
                                            title = "Availability of internet access at home",
                                            bs_icon("info-circle")
                                          )),
                              list("Select a response..." = "",
                                   "Yes" = "yes", 
                                   "No" = "no"),
                              selected = ""
)
romantic_prompt2 = selectInput("user_romantic_own",
                              label = div("Romantic:",
                                          span(
                                            'data-toggle' = "tooltip",
                                            'data-placement' = "right",
                                            title = "With a romantic relationship",
                                            bs_icon("info-circle")
                                          )),
                              list("Select a response..." = "",
                                   "Yes" = "yes", 
                                   "No" = "no"),
                              selected = ""
)
famrel_prompt2 = selectInput("user_famrel_own",
                            label = div("Family Relationship:",
                                        span(
                                          'data-toggle' = "tooltip",
                                          'data-placement' = "right",
                                          title = "Quality of family relationship",
                                          bs_icon("info-circle")
                                        )),
                            list("Select a response..." = "",
                                 "1: Very low" = 1, 
                                 "2" = 2,
                                 "3" = 3,
                                 "4" = 4,
                                 "5: Very high" = 5),
                            selected = ""
)
goout_prompt2 = selectInput("user_goout_own",
                           label = div("Go Out:",
                                       span(
                                         'data-toggle' = "tooltip",
                                         'data-placement' = "right",
                                         title = "Going out with friends",
                                         bs_icon("info-circle")
                                       )),
                           list("Select a response..." = "",
                                "1: Very low" = 1, 
                                "2" = 2,
                                "3" = 3,
                                "4" = 4,
                                "5: Very high" = 5),
                           selected = ""
)
health_prompt2 = selectInput("user_health_own",
                            label = div("Health:",
                                        span(
                                          'data-toggle' = "tooltip",
                                          'data-placement' = "right",
                                          title = "Current health status",
                                          bs_icon("info-circle")
                                        )),
                            list("Select a response..." = "",
                                 "1: Very bad" = 1, 
                                 "2" = 2,
                                 "3" = 3,
                                 "4" = 4,
                                 "5: Very good" = 5),
                            selected = ""
) 
freetime_prompt2 = selectInput("user_freetime_own",
                              label = div("Free Time:",
                                          span(
                                            'data-toggle' = "tooltip",
                                            'data-placement' = "right",
                                            title = "Free time after school",
                                            bs_icon("info-circle")
                                          )),
                              list("Select a response..." = "",
                                   "1: Very low" = 1, 
                                   "2" = 2,
                                   "3" = 3,
                                   "4" = 4,
                                   "5: Very high" = 5),
                              selected = ""
)
###############################
###### Var Prompts (OPT) ######
###############################
absences_prompt1 = textInput("user_absences_opt",
                            label = div("Absences:",
                                        span(
                                          'data-toggle' = "tooltip",
                                          'data-placement' = "right",
                                          title = "Number of days absent (0-93)",
                                          bs_icon("info-circle")
                                        )),
                            placeholder = "Enter an integer..."
)
address_prompt1 = selectInput("user_address_opt",
                             label = div("Address:",
                                         span(
                                           'data-toggle' = "tooltip",
                                           'data-placement' = "right",
                                           title = "Type of area where you live",
                                           bs_icon("info-circle")
                                         )),
                             list("Select a response..." = "",
                                  "Urban" = "U", 
                                  "Rural" = "R"),
                             selected = ""
)

study_prompt1 = selectInput("user_study_opt",
                           label = div("Study Time:",
                                       span(
                                         'data-toggle' = "tooltip",
                                         'data-placement' = "right",
                                         title = "Weekly Study Time",
                                         bs_icon("info-circle")
                                       )),
                           list("Select a response..." = "",
                                "1: <2 hours" = 1,
                                "2: 2 - 5 hours" = 2,
                                "3: 5 - 10 hours" = 3,
                                "4: >10 hours" = 4),
                           selected = ""
)

goout_prompt1 = selectInput("user_goout_opt",
                           label = div("Go Out:",
                                       span(
                                         'data-toggle' = "tooltip",
                                         'data-placement' = "right",
                                         title = "Going out with friends",
                                         bs_icon("info-circle")
                                       )),
                           list("Select a response..." = "",
                                "1: Very low" = 1, 
                                "2" = 2,
                                "3" = 3,
                                "4" = 4,
                                "5: Very high" = 5),
                           selected = ""
)
health_prompt1 = selectInput("user_health_opt",
                            label = div("Health:",
                                        span(
                                          'data-toggle' = "tooltip",
                                          'data-placement' = "right",
                                          title = "Current health status",
                                          bs_icon("info-circle")
                                        )),
                            list("Select a response..." = "",
                                 "1: Very bad" = 1, 
                                 "2" = 2,
                                 "3" = 3,
                                 "4" = 4,
                                 "5: Very good" = 5),
                            selected = ""
) 

#######################################
####### CONDITIONAL PANEL FOR #########
####### OPTIMAL MODEL         #########
#######################################
conditionalpanel_opt = conditionalPanel(
  condition = "input.choice == 'opt_model'",
  absences_prompt1, uiOutput("absences_warning1"),
  address_prompt1,
  goout_prompt1,
  study_prompt1,
  health_prompt1,
  div(
    class = "center-button",
    actionButton("build_opt", "BUILD", class = "button1")

  ), uiOutput("opt_error")
)

#######################################
####### CONDITIONAL PANEL FOR #########
#######        OWN MODEL      #########
#######################################
conditionalpanel_own = conditionalPanel(
  condition = "input.choice == 'own_model'",
  selectizeInput(
    "select",
    label = div("Select Variables:",
                span(
                  'data-toggle' = "tooltip",
                  'data-placement' = "right",
                  title = "Variables to be included in your model",
                  bs_icon("info-circle")
                )),
    list("Address" = "address", "Travel Time" = "traveltime", "Study Time" = "studytime", "Paid" = "paid",
         "Internet Access" = "internet", "Romantic Relationship" = "romantic", "Family Relationship" = "famrel",
         "Go Out" = "goout", "Health" = "health", "Absences" = "absences", "Free Time" = "freetime", "Activities" = "activities"),
    multiple = TRUE
  ),
  conditionalPanel(
    condition = "input.select.includes('absences')",
    absences_prompt2,
    uiOutput("own_absence_error")
  ),
  conditionalPanel(
    condition = "input.select.includes('address')",
    address_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('traveltime')",
    travel_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('studytime')",
    study_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('paid')",
    paid_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('activities')",
    activities_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('internet')",
    internet_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('romantic')",
    romantic_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('famrel')",
    famrel_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('goout')",
    goout_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('health')",
    health_prompt2
  ),
  conditionalPanel(
    condition = "input.select.includes('freetime')",
    freetime_prompt2
  ),
  div(
    class = "center-button",
    actionButton("build_own", "BUILD", class = "button1")
  ), uiOutput("empty_model")
)
#######################################
######### MAIN PAGE DISPLAY ###########
#######################################

main_page = fluidPage(
  div(class = "model-page", 
      tags$script(
        HTML(
          "$(function () { 
        $('[data-toggle=tooltip]').tooltip();   
      });"
        )
      ),
      HTML("<h1 style = 'text-align:center;'> Unlock Your Math Potential  &#128275; &#128200; </h1>"),
      HTML("<h4 style = 'text-align:center; font-size:14pt'>Find out how you can change your lifestyle to improve your Math grades &#x1F914;</h4>"),
      sidebarPanel(style = "height: 85vh; overflow-y: auto;",
        radioButtons("choice", label = "Select a Model",
                      c("L92G06's Optimal Model" = "opt_model",
                        "Create a Model" = "own_model"),
                      selected = "opt_model"
        ),
        conditionalpanel_own,
        conditionalpanel_opt,
        width = 4),
      mainPanel(
        conditionalPanel(
          condition = "input.choice == 'opt_model'",
          uiOutput("opt_results"),
          conditionalPanel(
            condition = "output.opt_results != null",
            bsCollapse(
              id = "opt_model",
              bsCollapsePanel(title = "Linear Model",
                              uiOutput("table"),
                              style = "warning")
            ),
            HTML("<h2> Prediction Uncertainty</h2>"),
            uiOutput("opt_uncertainty"),
            HTML("<h2> Model Assumptions </h2>"),
            HTML("<p>For a linear model to be valid, three main assumptions need to be met: homoskedasticity, linearity and normality. 
               Use the collapsing box to view  whether the assumptions have been met </p>"),
            bsCollapse(
              id = "opt_assumptions",
              bsCollapsePanel(title = "Homoskedasticity, Linearity & Normality",
                              uiOutput("assump_information"),
                              plotOutput("assumption_plots"),
                              style = "info")
            )
          ),
          div(
            class = "center-button",
            uiOutput("reset_opt")
          )
        ),
        conditionalPanel(
          condition = "input.choice == 'own_model'",
          uiOutput("own_results"),
          conditionalPanel(
            condition = "output.own_results != null",
            bsCollapse(
              id = "own_model_box",
              bsCollapsePanel(title = "Linear Model",
                              uiOutput("table_own"),
                              style = "warning")
            ),
            HTML("<h2> Prediction Uncertainty</h2>"),
            uiOutput("own_uncertainty"),
            HTML("<h2> Model Assumptions </h2>"),
            HTML("<p style = 'font-size:16px'>For a linear model to be valid, three main assumptions need to be met: homoskedasticity, linearity and normality.
               Use the collapsing box to view  whether the assumptions have been met </p>"),
            bsCollapse(
              id = "own_assumptions",
              bsCollapsePanel(title = "Homoskedasticity, Linearity & Normality",
                              uiOutput("own_assumption_description"),
                              plotOutput("assumption_plots_own"),
                              style = "info")
            )
          ),
          div(
            class = "center-button",
            uiOutput("reset_own")
          )
        )
      )
  )
)

# Define UI for application that draws a histogram
fluidPage(
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  useShinyjs(),
  uiOutput("mainUI")
)
