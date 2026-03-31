library(shiny)
library(bslib)
library(DT)

fluidPage(
    titlePanel(
    div(
      h1("Exercise: Continuous quantity")#,
      #      h4("Exercise: Individual judgement and behavioural aggregation", style = "margin-top: 10px;")
    )      
  ),
  tabPanel(
    h2("Instructions"),
    p("In this part of the exercise, you can visualise your quantitative judgements about a continuous Quantity of Interest (QoI)"),
    div(
      style = "background-color: #f0f0f0; padding: 15px; border-left: 4px solid #0066cc; margin-bottom: 20px;",
      "Disclaimer: This exercise is for exploration of how quantitative judgements can support specification of an uncertainty distribution.", 
      "It is not a tool for fitting distributions and generating calculated summaries. "
    ),
    br(),
    p("In the previous part, you have made your judgements using the quartile methods resulting in five quantiles."),
    "Specify your five judgements from the quartile method", 
    checkboxInput("nonnegative", "Check this box if you quantity of interest is limited at zero (cannot take negative values)", FALSE),
    layout_columns( 
      card(
        p(em("Double click to enter your values. Enter value in a cell and then click somewhere else in table to leave the cell."), style = "color: #0066cc; font-size: 14px;"),
        DTOutput("table", fill = FALSE, width = "100%")
      ),
      col_widths = c("100%")
    ),
    layout_columns( 
      card(
        DTOutput("table", fill = FALSE, width = "100%")
      ),
      col_widths = c("100%")
    ),
    
    layout_columns(
      card(
        actionButton("makeplot", label="Make plot", style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
        plotOutput("plots"),
      ),
      card(
        actionButton("calcfeedback", label="Calculate", style="color: #fff; background-color: #BAD405; border-color: #2e6da4"),
        br(),
        numericInput(
          "q_feedback",
          "Specify a probability and get the corresponding quantile from the distribution",
          value = "0.05"
        ),
        p(verbatimTextOutput("p_feedback")),
        numericInput(
          "p_feedback",
          "Specify a value and get the corresponding probability from the distribution",
          value = "0"
        ),
        p(verbatimTextOutput("q_feedback"))
      )
    )
  )
)

# ,
#     tabPanel(
#       "Select QoI",
#       h2("Quantity of Interest"),
#       p("Here we consider a continuous quantity"),
#       radioButtons( 
#         inputId = "qoi",
#         label = "Choose what QoI to practice on", 
#         choices = c(
#           "The distance between Parma and Zurich",
#           "The price of dollar"
#         )
#       ),
#       p("Clearly this statement is either true or false"),
#       p("You will be asked about your uncertainty in this QoI")
#     ),
#     
#     tabPanel(
#       "Elicitation task",
#       h2("Elicitation task"),
#       div(
#         style = "background-color: #f0f0f0; padding: 15px; border-left: 4px solid #0066cc; margin-bottom: 20px;",
#         strong("You selected this True/False statement:"),
#         br(),
#         uiOutput("choice1")
#       ),
#       p("You will be asked for your assessment of the probability that this statement is true "),
#       p("This will be your subjective judgement of how likely the statement is to be true"),
#       p("Since either the statement is true or it isn't, this probability captures all of your uncertainty"),
#       p("To help you think about this, you could compare the event to events with well-known probabilities"),
#       p("Given your unique knowledge and experience, your probability is likely to be different to those of others"),
#       p("This is natural, and does not mean that anyone is wrong"),
#       p("Your probability represents your strength of belief in the statement")
#     ),
#     
#     tabPanel(
#       "Evidence dossier",
#       h2("Evidence available"),
#       div(
#         style = "background-color: #f0f0f0; padding: 15px; border-left: 4px solid #0066cc; margin-bottom: 20px;",
#         strong("True/False statement:"),
#         br(),
#         uiOutput("choice2")
#       ),
#       uiOutput("evidence_content"),
#       uiOutput("evidence_image")
#     ),
#     
#     tabPanel(
#       "Individual Judgement",
#       h2("Your judgement"),
#       div(
#         style = "background-color: #f0f0f0; padding: 15px; border-left: 4px solid #0066cc; margin-bottom: 20px;",
#         strong("True/False statement:"),
#         br(),
#         uiOutput("choice3")
#       ),
#       p("Please provide your probability (as a percentage), and a rationale, for the statement to be true"),
#       numericInput(
#         "prob_judgement_numeric",
#         "Your probability",
#         value = NA,
#         min = 0, max = 100
#       ),
#       sliderInput(
#         "prob_judgement_slider", 
#         "", 
#         min = 0, max = 100, value = 50), 
#       verbatimTextOutput("prob_judgement1"),
#       textAreaInput( 
#         "rationale", 
#         "Your rationale", 
#         value = "Fill in!"
#       ),
#       verbatimTextOutput("rationale1"),
#       actionButton("submit_ind", "Press to submit"),
#       uiOutput("feedback_individual_content1")
#     ),
#     
#     tabPanel(
#       "Feedback",
#       div(
#         style = "background-color: #f0f0f0; padding: 15px; border-left: 4px solid #0066cc; margin-bottom: 20px;",
#         strong("Your judgement:"),
#         br(),
#         uiOutput("feedback_individual_content2")
#       ),
#       div(
#         style = "background-color: #f0f0f0; padding: 15px; border-left: 4px solid #0066cc; margin-bottom: 20px;",
#         strong("Formulated as %certain of the more probable outcome:"),
#         br(),
#         uiOutput("feedback_individual_content3")
#       ),
#       uiOutput("feedback_individual_content4")
#     ),
#     
#     tabPanel(
#       "Group Judgement",
#       h2("Demonstration of a consensus session"),
#       h3("A facilitator show the judgements and rationales provided by each expert"),
#       p("The table shows your judgement together with two fictional experts B and C"),
#       tabPanel("experts",DT::dataTableOutput("expert_table")),
#       h3("The facilitator then moderate a dicussion between the experts"),
#       p("Typical questions can be:"),
#       tags$ul(
#         tags$li("Why did you provide the value you did?"),
#         tags$li("What process did you use?"),
#         tags$li("What information did you use as basis for your judgement?")
#       ),
#       p("When the discussion is over, the facilitator will ask the experts to imagine that a rational impartial observer (RIO) has been present for the elicitation and discussion"),
#       p(strong("Based on the values and rationales and listening to the discussions, what would be a sensitive consensus probability for the QoI held by a RIO?")),
#       h3("The group of experts may then reach a consensus judgement and summarise the rationales"),
#       actionButton("submit_group", "Press and go to the last page"),
#       # uiOutput("rio_content")
#     ),
#     
#     tabPanel(
#       "End",
#       h2("Feedback"),
#       p("In this exercise you have"),
#       tags$ul(
#         tags$li("practiced making your own judgements and"),
#         tags$li("have seen how judgements from multiple experts can be handled when using behavioural aggregation")
#       ),
#       br(),
#       div(
#         style = "background-color: #f0f0f0; padding: 15px; border-left: 4px solid #0066cc; margin-bottom: 20px;",
#         #strong("Formulated as %certain of the more probable outcome:"),
#         #strong("Formulated as %certain of the more probable outcome:"),
#         #br(),
#         uiOutput("feedback_group_content")
#       ),
#       p("You can download your judgements"),
#       downloadButton(
#         "downloadData",
#         label = "Download your judgements",
#         class = NULL,
#         icon = shiny::icon("download")
#       ),
#       br(),
#       h4("You have now completed this exercise!")
#     )
#   )
#   
# )