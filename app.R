library(shiny)
library(randomForest)
library(dplyr)
library(shinyalert)
library(rsconnect)
library(caret)

print(getwd())
print(list.files())

load("final_rf_model.RData")
final_rf_model <- final_model
final_rf_model
load("predictor_dat_imputed.RData")

predictor_dat_imputed <- predictor_dat_imputed %>% select(-anx_or_dep_final_yn_t)
str(predictor_dat_imputed)



# Define the UI
ui <- fluidPage(
  column(12, align = "left",
         h2("Created by Mathew Wingerson"),
         p("Mathew.Wingerson@CUAnschutz.edu | PhD Student | https://medschool.cuanschutz.edu/orthopedics/research/labs/howell-concussion-lab")
  ),
  titlePanel("Random Forest Prediction: Development of Anxiety or Depression After Concussion"),
  
  sidebarLayout(
    sidebarPanel(
      uiOutput("dynamic_inputs"),
      actionButton("submit", "Predict")
    ),
    
    mainPanel(
      textOutput("prediction")
    )
  )
)

# Define the server function
server <- function(input, output, session) {
  feature_names <- names(predictor_dat_imputed)
  feature_types <- sapply(predictor_dat_imputed, class)
  
  feature_name_mapping <- c(
    "height" = "Height? [cm]",
    "nih_ethnicity" = "Ethnicity?" ,
    "inj_finalfu" = "Time from injury to final follow-up visit? [days]",  
    "amnesia_yn" = "When you sustained your concussion, did you experience amnesia?",
    "anx_t" = "PROMIS anxiety t-score",
    "dep_t" = "PROMIS depressive symptoms t-score",            
    "mob_t" = "PROMIS Mobility t-score",           
    "pcsi_total_preinj" = "Pre-injury PCSI total score",  
    "pcsi_score_current" = "Current PCSI total score", 
    "schl_miss_days" = "How many full school days have you missed because of your injury?",
    "class_mostconcern" = "In class, what are you most concerned about?",    
    "class_affectschool" = "How concerned are you about this injury affecting your school learning and performance?",
    "class_subtroub___2" = "Are you having trouble in MATH class since your injury? [select 'No' if not applicable]",
    "class_subtroub___4" = "Are you having trouble in SOCIAL STUDIES/HISTORY class since your injury? [select 'No' if not applicable]",
    "b1318_clumsy_b" = "Moves in a clumsy manner? [before injury]",
    "b1318_slow_b" = "Feeling slowed down? [before injury]",   
    "b1318_sleepmor_b" = "Sleeping more than usual? [before injury]",   
    "b1318_rememb_b" = "Difficulty remembering? [before injury]",   
    "b1318_drowsy_b" = "Drowsiness? [before injury]",
    "b1318_nausea_b" = "Drowsiness? [before injury]",
    "b1318_confused_b" = "Getting confused with directions or tasks? [before injury]",
    "b1318_diffconc_b" = "Difficulty concentrating? [before injury]",
    "b1318_clumsy_c" = "Moves in a clumsy manner? [currently]",
    "b1318_fatig_c" = "Fatigue? [currently]",
    "b1318_drowsy_c" = "Drowsiness? [currently]",
    "b1318_emo_c" = "Feeling more emotional? [currently]",        
    "b1318_confused_c" = "Getting confused with directions or tasks? [currently]",
    "b1318_answslow_c" = "Answering questions more slowly than usual? [currently]",
    "b1318_foggy_c" = "Feeling mentally foggy? [currently]",
    "b1318_noises_c" = "Sensitivity to noise? [currently]",
    "b1318_nausea_c" = "Nausea? [currently]",
    "b1318_diffconc_c" = "Difficulty concentrating? [currently]",
    "b1318_irrit_c" = "Irritability? [currently]",
    "b1318_sad_c" = "Sadness? [currently]",     
    "b1318_slow_c" = "Feeling slowed down? [currently]",     
    "b1318_rememb_c" = "Difficulty remembering? [currently]",     
    "b1318_sensligh_c" = "Sensitivity to light? [currently]",     
    "b1318_diff_current" = "In general, to what degree does the patient feel 'different' than before the injury (0 = no difference; 4 = very differrent)? [currently]"
  )
  
  numeric_scales <- list(
    "height" = list(min = 50, max = 200, step = 1),
    "inj_finalfu" = list(min = 0, max = 150, step = 1),       
    "anx_t" = list(min = 0, max = 100, step = 1),
    "dep_t" = list(min = 0, max = 100, step = 1),         
    "mob_t" = list(min = 0, max = 100, step = 1),        
    "pcsi_total_preinj" = list(min = 0, max = 130, step = 1),
    "pcsi_score_current" = list(min = 0, max = 130, step = 1),
    "schl_miss_days" = list(min = 0, max = 50, step = 1),
    "b1318_clumsy_b" = list(min = 0, max = 6, step = 1),
    "b1318_slow_b" = list(min = 0, max = 6, step = 1),
    "b1318_rememb_b" = list(min = 0, max = 6, step = 1),
    "b1318_drowsy_b" = list(min = 0, max = 6, step = 1),
    "b1318_confused_b" = list(min = 0, max = 6, step = 1),
    "b1318_nausea_b" = list(min = 0, max = 6, step = 1),
    "b1318_sleepmor_b" = list(min = 0, max = 6, step = 1),
    "b1318_diffconc_b" = list(min = 0, max = 6, step = 1),
    "b1318_clumsy_c" = list(min = 0, max = 6, step = 1),
    "b1318_fatig_c" = list(min = 0, max = 6, step = 1),
    "b1318_drowsy_c" = list(min = 0, max = 6, step = 1),
    "b1318_emo_c" = list(min = 0, max = 6, step = 1),      
    "b1318_confused_c" = list(min = 0, max = 6, step = 1),
    "b1318_answslow_c" = list(min = 0, max = 6, step = 1),
    "b1318_foggy_c" = list(min = 0, max = 6, step = 1),
    "b1318_noises_c" = list(min = 0, max = 6, step = 1),
    "b1318_nausea_c" = list(min = 0, max = 6, step = 1),
    "b1318_diffconc_c" = list(min = 0, max = 6, step = 1),
    "b1318_irrit_c" = list(min = 0, max = 6, step = 1),
    "b1318_sad_c" = list(min = 0, max = 6, step = 1),
    "b1318_slow_c" = list(min = 0, max = 6, step = 1),
    "b1318_rememb_c" = list(min = 0, max = 6, step = 1),
    "b1318_sensligh_c" = list(min = 0, max = 6, step = 1),
    "b1318_diff_current" = list(min = 0, max = 4, step = 1)
  )
  
  input_types <- list(
    "height" = "numeric",
    "nih_ethnicity" = "radio",
    "inj_finalfu" = "numeric",
    "amnesia_yn" = "radio",
    "anx_t" = "numeric",
    "dep_t" =  "numeric",
    "mob_t" = "numeric",
    "pcsi_total_preinj" = "numeric",
    "pcsi_score_current" = "numeric",
    "schl_miss_days" ="numeric",
    "class_mostconcern" = "radio",    
    "class_affectschool" = "radio",
    "class_subtroub___2" = "radio",
    "class_subtroub___4" = "radio",
    "b1318_clumsy_b" = "slider",
    "b1318_slow_b" = "slider",
    "b1318_rememb_b" = "slider",
    "b1318_drowsy_b" = "slider",
    "b1318_confused_b" = "slider",
    "b1318_nausea_b" = "slider",
    "b1318_sleepmor_b" = "slider",
    "b1318_diffconc_b" = "slider",
    "b1318_clumsy_c" = "slider",
    "b1318_fatig_c" = "slider",
    "b1318_drowsy_c" = "slider",
    "b1318_emo_c" = "slider",
    "b1318_confused_c" = "slider",
    "b1318_answslow_c" = "slider",
    "b1318_foggy_c" = "slider",
    "b1318_noises_c" = "slider",
    "b1318_nausea_c" = "slider",
    "b1318_diffconc_c" = "slider",
    "b1318_irrit_c" = "slider",
    "b1318_sad_c" = "slider",
    "b1318_slow_c" = "slider",
    "b1318_rememb_c" = "slider",
    "b1318_sensligh_c" = "slider",
    "b1318_diff_current" = "slider",
    "class_subtroub___2" = "radio",
    "class_subtroub___4" = "radio"
  )
  
  output$dynamic_inputs <- renderUI({
    input_list <- list()
    
    # Define sections and their variables
    sections <- list(
      "Demographic Information" = c("height", "nih_ethnicity"),
      "Injury Characteristics" = c("inj_finalfu", "amnesia_yn"),
      "PROMIS Scores" = c("anx_t", "dep_t", "mob_t"),
      "PCSI Total Scores" = c("pcsi_total_preinj","pcsi_score_current"),
      "School Information" = c("schl_miss_days", "class_mostconcern", "class_affectschool", "class_subtroub___2", "class_subtroub___4"),
      "Pre-Injury Symptoms" = c("b1318_drowsy_b", "b1318_clumsy_b", "b1318_slow_b", "b1318_rememb_b", "b1318_sleepmor_b",
                                "b1318_confused_b", "b1318_nausea_b", "b1318_diffconc_b"
                                ),
      "Current Symptoms" = c("b1318_clumsy_c", "b1318_fatig_c","b1318_drowsy_c", "b1318_emo_c","b1318_confused_c",
                             "b1318_answslow_c", "b1318_foggy_c", "b1318_slow_c", "b1318_noises_c",
                             "b1318_diffconc_c", "b1318_rememb_c", "b1318_sensligh_c", "b1318_irrit_c", "b1318_nausea_c",
                             "b1318_sad_c", "b1318_diff_current")
    )
    
    # Iterate through sections and variables
    for (section_name in names(sections)) {
      # Add header for the section
      input_list <- append(input_list, list(tags$h3(section_name)))
      
      # Add inputs for the variables in the section
      for (variable in sections[[section_name]]) {
        user_friendly_name <- feature_name_mapping[[variable]]
        
        if (is.null(user_friendly_name)) {
          user_friendly_name <- variable
        }
        
        input_type <- input_types[[variable]]
        
        if (input_type == "numeric") {
          scale <- numeric_scales[[variable]]
          input_list <- append(input_list, list(
            numericInput(variable, user_friendly_name, value = scale$min, min = scale$min, max = scale$max, step = scale$step)
          ))
        } else if (input_type == "slider") {
          scale <- numeric_scales[[variable]]
          input_list <- append(input_list, list(
            sliderInput(variable, user_friendly_name, min = scale$min, max = scale$max, value = scale$min, step = scale$step)
          ))
        } else if (input_type == "radio") {
          input_list <- append(input_list, list(
            radioButtons(variable, user_friendly_name, 
                         choices = levels(predictor_dat_imputed[[variable]]), 
                         selected = levels(predictor_dat_imputed[[variable]])[1])
          ))
        } else if (input_type == "dropdown") {
          input_list <- append(input_list, list(
            selectInput(variable, user_friendly_name, 
                        choices = levels(predictor_dat_imputed[[variable]]), 
                        selected = levels(predictor_dat_imputed[[variable]])[1])
          ))
        }
      }
    }
    
    do.call(tagList, input_list)
  })
  
  
  observeEvent(input$submit, {
    user_input <- reactive({
      data <- sapply(feature_names, function(x) {
        req(input[[x]])  # Ensure input is not NULL
        print(x)  # Debugging print statement
        if (feature_types[x] %in% c("numeric", "integer")) {
          as.numeric(input[[x]])
        } else if (feature_types[x] == "factor") {
          factor(input[[x]], levels = levels(predictor_dat_imputed[[x]]))
        }
      }, simplify = FALSE)
      
      data <- as.data.frame(data, stringsAsFactors = TRUE)
      colnames(data) <- feature_names
      
      # Ensure the factors have the correct levels
      factor_columns <- c("class_mostconcern", "amnesia_yn", "nih_ethnicity", "class_affectschool", "class_subtroub___2", "class_subtroub___4")
      for (col in factor_columns) {
        if (col %in% names(data)) {
          data[[col]] <- factor(data[[col]], levels = levels(predictor_dat_imputed[[col]]))
        }
      }
      
      # Debugging print statements
      print("User Input Data after factor level adjustment:")
      print(data)
      data
    })
    
    req(nrow(user_input()) > 0)  # Ensure user_input is not empty
    
    prediction <- predict(final_rf_model, user_input(), type = "raw")
    
    shinyalert::shinyalert(
      title = "Prediction Result",
      text = paste("Expected to develop anxiety or depressive symptoms?", prediction),
      type = "info"
    )    
  })
}

# Run the app
shinyApp(ui = ui, server = server)
