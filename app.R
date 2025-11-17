library(shiny)
library(tidyverse)
library(naniar)
library(ggplot2)
library(readxl)
library(muhaz)
library(survival)
library(plotly)
library(survminer)
library(cowplot)
library(gridExtra)
library(forestplot)
library(boot)
library(rms)
library(broom)
library(gtsummary)
library(gt)
library(jsonlite)
library(caret)
library(shinythemes)
library(shinydashboard)
library(DT)




data <- read_excel("BCD_2024_3_Data_set.xlsx")
data <- data %>% 
  mutate(Treatment_Arm = ifelse(Treatment_Arm == "Placebo", "Control", "Treatment"),
         Age_Group = ifelse(Age < 65, "<65", ">=65"),
         Death_coded = ifelse(Survival_Status == "Deceased", 1, 0),
         progression_coded = ifelse(Progression_Status == "Progressed", 1, 0),
         PD_L1_Expression = as.factor(PD_L1_Expression),  # Convert to factor
         ECOG = as.factor(ECOG),  # Convert to factor
         Treatment_Arm = as.factor(Treatment_Arm),
         Disease_Status = as.factor(Disease_Status),
         Primary_Tumor = as.factor(Primary_Tumor),
         Gender = as.factor(Gender),
         Disease_Classification = as.factor(Disease_Classification),
         Virology_Status = as.factor(Virology_Status),
         MSI_Status = as.factor(MSI_Status),
         Age_Group = as.factor(Age_Group))  # Ensure all relevant columns are factors
data <- na.omit(data)

factor_vars <- c("PD_L1_Expression", "ECOG", "Treatment_Arm", "Disease_Status", 
                 "Primary_Tumor", "Gender", "Age_Group", "Disease_Classification", 
                 "Virology_Status", "MSI_Status")

for (var in factor_vars) {
  if (length(unique(data[[var]])) < 2) {
    data[[var]] <- NULL
  }
}


ui <- navbarPage(
  theme = shinytheme("flatly"), # Specify the theme here
  collapsible = TRUE,
  # Adding the title and the image in the header
  tags$style(HTML("
    .custom-box {
      padding: 8px;
      margin-bottom: 5px;
      height: 100px; /* Decrease the height of the box */
      width: 160px; /* Decrease the width of the box */
    }
    
    .green-box {
      background-color: #28a745 !important;
      color: white !important;
      border-radius: 10px;
      text-align: center;
      margin: 0 auto; /* Center align the box */
    }
    
    .blue-box {
      background-color: #007bff !important;
      color: white !important;
      border-radius: 10px;
      text-align: center;
      margin: 0 auto; /* Center align the box */
    }
    
    .purple-box {
      background-color: #6f42c1 !important;
      color: white !important;
      border-radius: 10px;
      text-align: center;
      margin: 0 auto; /* Center align the box */
    }
    
    .orange-box {
      background-color: #fd7e14 !important;
      color: white !important;
      border-radius: 10px;
      text-align: center;
      margin: 0 auto; /* Center align the box */
    }
    
    .red-box {
      background-color: #dc3545 !important;
      color: white !important;
      border-radius: 10px;
      text-align: center;
      margin: 0 auto; /* Center align the box */
    }
    
    .value-box-icon {
      font-size: 16px;
      margin-bottom: 5px;
    }
    
    .value-box-value {
      font-size: 16px;
      font-weight: bold;
    }
    
    .value-box-subtitle {
      font-size: 12px;
    }
    
    .branch-container {
      display: flex;
      flex-direction: column;
      align-items: center;
    }
    
    .branch-row {
      display: flex;
      justify-content: space-between;
      width: 100%;
    }
  ")), 
  
  # Introduction tabPanel
  tabPanel("Introduction", 
           fluidRow(
             # Project Overview
             column(width = 4,
                    h2("Project Overview"),
                    p("This project examines the outcomes of a simulated clinical trial for patients with
                    biliary tract cancer. By comparing a study treatment to a control group, we analyze
                    survival rates and progression-free survival. The analysis includes sections on
                    descriptive statistics, variable exploration, survival and progression analysis
                    , model evaluation, and survival prediction"),
                    # Total Enrollment (placed below Project Overview)
                    h2("Total enrollment for the Study"),
                    fluidRow(
                      column(width = 12, class = "branch-container",
                             div(class = "custom-box green-box",
                                 div(class = "value-box-icon", icon("user")),
                                 div(class = "value-box-value", "685"),
                                 div(class = "value-box-subtitle", "Total Patients")
                             ),
                             fluidRow(
                               column(width = 6, div(class = "custom-box green-box",
                                                     div(class = "value-box-icon", icon("user")),
                                                     div(class = "value-box-value", "343"),
                                                     div(class = "value-box-subtitle", "Control")
                               )),
                               column(width = 6, div(class = "custom-box green-box",
                                                     div(class = "value-box-icon", icon("user")),
                                                     div(class = "value-box-value", "341"),
                                                     div(class = "value-box-subtitle", "Treatment")
                               ))
                             ),
                             fluidRow(
                               column(width = 6,
                                      div(class = "custom-box blue-box",
                                          div(class = "value-box-icon", icon("user")),
                                          div(class = "value-box-value", "Mean Age: 49 years"),
                                          div(class = "value-box-subtitle", "")
                                      ),
                                      div(class = "custom-box purple-box",
                                          div(class = "value-box-icon", icon("female")),
                                          div(class = "value-box-value", "Female: 161 (47%)"),
                                          div(class = "value-box-subtitle", "")
                                      ),
                                      div(class = "custom-box orange-box",
                                          div(class = "value-box-icon", icon("male")),
                                          div(class = "value-box-value", "Male: 183 (53%)"),
                                          div(class = "value-box-subtitle", "")
                                      )
                               ),
                               column(width = 6,
                                      div(class = "custom-box blue-box",
                                          div(class = "value-box-icon", icon("user")),
                                          div(class = "value-box-value", "Mean Age: 52 years"),
                                          div(class = "value-box-subtitle", "")
                                      ),
                                      div(class = "custom-box purple-box",
                                          div(class = "value-box-icon", icon("female")),
                                          div(class = "value-box-value", "Female: 186 (55%)"),
                                          div(class = "value-box-subtitle", "")
                                      ),
                                      div(class = "custom-box orange-box",
                                          div(class = "value-box-icon", icon("male")),
                                          div(class = "value-box-value", "Male: 155 (45%)"),
                                          div(class = "value-box-subtitle", "")
                                      )
                               )
                             )
                      )
                    )
             ),
             # Status per Covariate by Treatment Arm
             column(width = 8,
                    h2("Status per Covariate by Treatment Arm"),
                    selectInput("selected_status", "Choose Status:", 
                                choices = c("Progression", "Survival")),
                    uiOutput("covariate_ui"),
                    plotlyOutput("statusBarPlot", height = "300px") # Adjust chart size
             )
           )),
  
  #
  tabPanel("Descriptive Statistics", 
           gt_output("descriptiveTable")),
  tabPanel(
    "Survival Analysis",
    fluidRow(
      column(
        width = 6,
        plotlyOutput("combinedPlotOverall", height = "400px", width = "600px"),
        htmlOutput("plotInterpretation")
      ),
      column(
        width = 6,
        actionButton("toggle_table", "Show Table"),  # Button to toggle the table
        uiOutput("tableUI")  # Output UI element for the table
      )
    )
  ),
  tabPanel(
    "Progression-free survival Analysis",
    fluidRow(
      column(
        width = 6,
        plotlyOutput("combinedPlotProgression", height = "400px", width = "600px"),
        htmlOutput("plotInterpretationProgression")
      ),
      column(
        width = 6,
        actionButton("toggle_progression_table", "Show Table"),
        uiOutput("progressionTableUI")
      )
    )
  ),
  tabPanel("Model Analysis",
           tabsetPanel(
             tabPanel("Model Analysis for survival",
                      gt_output("modelSummaryA")),
             tabPanel("Model Analysis for progression-free survival",
                      gt_output("modelSummaryB"))
           )
  ),
  tabPanel("Survival Prediction Model",
           h3("Input Data for Prediction"),
           fluidRow(
             column(4, uiOutput("predict_treatment_arm")),
             column(4, uiOutput("predict_disease_status")),
             column(4, uiOutput("predict_primary_tumor"))
           ),
           fluidRow(
             column(4, uiOutput("predict_gender")),
             column(4, uiOutput("predict_age_group")),
             column(4, uiOutput("predict_pd_l1"))
           ),
           fluidRow(
             column(4, uiOutput("predict_ecog")),
             column(4, uiOutput("predict_disease_classification")),
             column(4, uiOutput("predict_virology_status"))
           ),
           fluidRow(
             column(4, uiOutput("predict_msi_status"))
           ),
           actionButton("predict", "Predict"),
           mainPanel(
             fluidRow(
               column(6,
                      plotOutput("survivalPlot", height = "300px", width = "400px")  # Adjusted size
               ),
               column(6,
                      tableOutput("predictionResult"),
                      textOutput("modelExplanation")  # Changed from verbatimTextOutput to textOutput
               )
             )
           )
  ))

server <- function(input, output, session) {
  
  # Detailed descriptive statistics table
  
  output$descriptiveTable <- render_gt({
    data %>%
      select(-c(Gender, Age, Age_Group, progression_coded, Death_coded)) %>%
      tbl_summary(
        by = "Treatment_Arm",
        type = list(all_categorical() ~ "categorical", all_continuous() ~ "continuous"),
        statistic = list(
          all_categorical() ~ "{n} ({p}%)", 
          all_continuous() ~ "{mean} ({sd})",
          Overall_Survival ~ "{median} ({IQR})", 
          Progression_Free_Survival ~ "{median} ({IQR})"
        ),
        label = list(
          Race ~ "Race",
          Primary_Tumor ~ "Primary Tumor Location",
          Disease_Status ~ "Disease Status",
          Survival_Status ~ "Survival Status",
          Progression_Status ~ "Progression Status"
        )
      ) %>%
      as_gt() %>%
      tab_header(
        title = "**Descriptive Statistics by Treatment Arm**",
        subtitle = "Summary of categorical and continuous variables"
      )  %>%
      tab_options(
        table.font.names = "Arial",
        table.font.size = px(12),
        heading.title.font.size = px(16),
        heading.subtitle.font.size = px(14),
        table.border.top.color = "black",
        table.border.bottom.color = "black",
        table.border.left.color = "black",
        table.border.right.color = "black"
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "lightblue"),
          cell_text(weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = everything()
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "lightgreen"),
          cell_text(weight = "bold", color = "darkgreen")
        ),
        locations = cells_column_labels(
          columns = everything()
        )
      ) %>%
      tab_style(
        style = cell_fill(color = "lightcoral"),
        locations = cells_row_groups()
      ) 
    
  })
  
  observe({
    df <- data
    
    output$predict_treatment_arm <- renderUI({
      selectInput("predict_treatment_arm", "Treatment Arm", choices = unique(df$Treatment_Arm))
    })
    output$predict_disease_status <- renderUI({
      selectInput("predict_disease_status", "Disease Status", choices = unique(df$Disease_Status))
    })
    output$predict_primary_tumor <- renderUI({
      selectInput("predict_primary_tumor", "Primary Tumor", choices = unique(df$Primary_Tumor))
    })
    output$predict_gender <- renderUI({
      selectInput("predict_gender", "Gender", choices = unique(df$Gender))
    })
    output$predict_age_group <- renderUI({
      selectInput("predict_age_group", "Age Group", choices = unique(df$Age_Group))
    })
    output$predict_pd_l1 <- renderUI({
      selectInput("predict_pd_l1", "PD-L1 Expression", choices = unique(df$PD_L1_Expression))
    })
    output$predict_disease_classification <- renderUI({
      selectInput("predict_disease_classification", "Disease Classification", choices = unique(df$Disease_Classification))
    })
    output$predict_virology_status <- renderUI({
      selectInput("predict_virology_status", "Virology Status", choices = unique(df$Virology_Status))
    })
    output$predict_msi_status <- renderUI({
      selectInput("predict_msi_status", "MSI Status", choices = unique(df$MSI_Status))
    })
    output$predict_ecog <- renderUI({
      selectInput("predict_ecog", "ECOG", choices = unique(df$ECOG))
    })
  })
  
  cox_model <- reactive({
    data <- data
    
    # Only include factors with at least two levels
    valid_factors <- sapply(data, function(x) length(unique(x)) > 1)
    formula <- as.formula(paste("Surv(Overall_Survival, Death_coded) ~", 
                                paste(names(data)[valid_factors], collapse = " + ")))
    
    coxph(formula, data = data)
  })
  
  
  output$covariate_ui <- renderUI({
    selectInput("selected_covariate", "Choose a Covariate:", 
                choices = c("Disease Status" = "Disease_Status", 
                            "Primary Tumor" = "Primary_Tumor", 
                            "Gender" = "Gender", 
                            "PD-L1 Expression" = "PD_L1_Expression", 
                            "Disease Classification" = "Disease_Classification", 
                            "Virology Status" = "Virology_Status", 
                            "MSI Status" = "MSI_Status", 
                            "ECOG" = "ECOG"))
  })
  # Render the appropriate plot based on selected status
  output$statusBarPlot <- renderPlotly({
    req(input$selected_covariate)
    data <- data %>%
      filter(
        !!sym(input$selected_covariate) != "Missing"
      ) %>% 
      mutate(
        Treatment_Arm = as.factor(Treatment_Arm),
        Covariate = as.factor(!!sym(input$selected_covariate))
      )
    if (input$selected_status == "Progression") {
      p <- data %>% 
        count(Treatment_Arm, Progression_Status, Covariate) %>%
        ggplot(aes(x = Treatment_Arm, y = n, fill = Progression_Status)) +
        geom_bar(stat = "identity", position = "dodge") +
        labs(
          title = paste("Progression Status by", input$selected_covariate, "and Treatment Arm"),
          x = "Progression Status",
          y = "Count",
          fill = "Progression Status"
        ) +
        facet_wrap(as.formula(paste("~ Covariate")), scales = "free") +  # Use facet_wrap with formula
        scale_fill_manual(values = c("Progressed" = "red", "Not Progressed" = "green")) +
        theme_minimal()
      
      ggplotly(p)
      
    } else {
      ps <- data %>%
        count(Treatment_Arm, Survival_Status, Covariate) %>%
        ggplot(aes(x = Treatment_Arm, y = n, fill = Survival_Status)) +
        geom_bar(stat = "identity", position = "dodge") +
        labs(
          title = paste("Survival Status by",  input$selected_covariate, "and Treatment Arm"),
          x = "Survival Status",
          y = "Count",
          fill = "Survival Status"
        ) +
        facet_wrap(as.formula(paste("~ Covariate")), scales = "free") +  # Use facet_wrap with formula
        scale_fill_manual(values = c("Deceased" = "red", "Alive" = "green")) +
        theme_minimal()
      
      
      ggplotly(ps)
    }
  })
  
  ## survival plot and forest plot
  
  
  
  output$coxphTestResultsSurvival <- renderPrint({
    data <- data
    
    if (nrow(data) == 0 || any(is.na(data$Overall_Survival)) || any(is.na(data$Death_coded))) {
      cat("No valid data for Cox PH Model\n")
      return()
    }
    
    cox_model <- coxph(Surv(Overall_Survival, Death_coded) ~ 
                         Treatment_Arm + Disease_Status + Primary_Tumor + Gender + Age_Group + 
                         PD_L1_Expression + Disease_Classification + Virology_Status + MSI_Status + ECOG, 
                       data = data)
    
    ph_test <- cox.zph(cox_model)
    print(ph_test)
  })
  
  
  output$hazardPlotProgression <- renderPlot({
    data <- data
    
    if (nrow(data) == 0 || any(is.na(data$Progression_Free_Survival)) || any(is.na(data$progression_coded))) {
      plot.new()
      text(0.5, 0.5, "No valid data for hazard functions", cex = 1.5)
      return()
    }
    
    data_durva <- subset(data, Treatment_Arm == "TTT")
    data_placebo <- subset(data, Treatment_Arm == "Placebo")
    
    if (nrow(data_durva) == 0 || nrow(data_placebo) == 0) {
      plot.new()
      text(0.5, 0.5, "Not enough data for hazard functions", cex = 1.5)
      return()
    }
  })
  
  output$coxphTestResultsProgression <- renderPrint({
    data <- data
    
    if (nrow(data) == 0 || any(is.na(data$Progression_Free_Survival)) || any(is.na(data$progression_coded))) {
      cat("No valid data for Cox PH Model\n")
      return()
    }
    
    zero_var_cols <- sapply(data, function(x) length(unique(x)) == 1)
    if (any(zero_var_cols)) {
      cat("Zero-variance predictors found:\n")
      print(names(data)[zero_var_cols])
      data <- data[, !zero_var_cols]
    }
    
    cor_matrix <- cor(data[sapply(data, is.numeric)])
    high_cor <- findCorrelation(cor_matrix, cutoff = 0.9)
    if (length(high_cor) > 0) {
      cat("Highly correlated variables removed:\n")
      print(names(data)[high_cor])
      data <- data[, -high_cor]
    }
    
  })
  
  survival_results <- reactive({
    data$Treatment_Arm <- factor(data$Treatment_Arm, levels = c("Control", "Treatment"))
    fit_overall <- survfit(Surv(Overall_Survival, Death_coded) ~ Treatment_Arm, data = data)
    strat_log_rank_overall <- survdiff(Surv(Overall_Survival, Death_coded) ~ Treatment_Arm + strata(Disease_Status, Primary_Tumor), data = data)
    p_value_log_rank_overall <- 1 - pchisq(strat_log_rank_overall$chisq, length(strat_log_rank_overall$n) - 1)
    cox_model_overall <- coxph(Surv(Overall_Survival, Death_coded) ~ Treatment_Arm + strata(Disease_Status, Primary_Tumor), ties = "efron", data = data)
    cox_summary_overall <- summary(cox_model_overall)
    
    hr_overall <- cox_summary_overall$coefficients[, "exp(coef)"]
    ci_lower_overall <- cox_summary_overall$conf.int[, "lower .95"]
    ci_upper_overall <- cox_summary_overall$conf.int[, "upper .95"]
    
    median_overall <- summary(fit_overall)$table
    
    list(
      fit_overall = fit_overall,
      p_value_log_rank_overall = p_value_log_rank_overall,
      hr_overall = hr_overall,
      ci_lower_overall = ci_lower_overall,
      ci_upper_overall = ci_upper_overall,
      median_overall = median_overall
    )
  })
  show_table <- reactiveVal(FALSE)
  
  # Toggle the table visibility on button click
  observeEvent(input$toggle_table, {
    current_state <- show_table()
    show_table(!current_state)  # Toggle the state
  })
  
  # Render UI for the table
  output$tableUI <- renderUI({
    if (show_table()) {
      tableOutput("survivalTable")
    }
  })
  
  output$combinedPlotOverall <- renderPlotly({
    results <- survival_results()
    
    # Survival plot
    # Extract survival data from the fit_overall object
    surv_data <- tidy(results$fit_overall)
    
    # Modify the labels in the strata
    plot_overall <- ggsurvplot(
      results$fit_overall, 
      data = data, 
      risk.table = TRUE, 
      pval = FALSE,  
      conf.int = TRUE, 
      xlab = "Time from Randomization (months)", 
      ylab = "Probability of Overall Survival", 
      legend.title = "Treatment", 
      legend.labs = c("Study treatment", "Control"),
      palette = c("#E7B800", "#2E9FDF"),
      ggtheme = theme_minimal()
    )
    
    plotly_plot <- ggplotly(plot_overall$plot)
    
    plotly_plot <- plotly_plot %>%
      layout(
        annotations = list(
          x = 0.5,
          y = 0.1, 
          text = paste0("Stratified Log-rank P Value: ", format.pval(results$p_value_log_rank_overall, digits = 3)),
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          font = list(size = 14, color = "black")
        )
      )
    
    return(plotly_plot)
  })
  
  # Render the table
  output$survivalTable <- renderTable({
    results <- survival_results()
    
    table_data_overall <- data.frame(
      Treatment = c("Study treatment", "Control"),
      `Median Overall Survival, mo (95% CI)` = c(
        paste0(round(results$median_overall[1, "median"], 1), " (", round(results$median_overall[1, "0.95LCL"], 1), "-", round(results$median_overall[1, "0.95UCL"], 1), ")"),
        paste0(round(results$median_overall[2, "median"], 1), " (", round(results$median_overall[2, "0.95LCL"], 1), "-", round(results$median_overall[2, "0.95UCL"], 1), ")")
      ),
      `Hazard Ratio (95% CI)` = c(paste0(round(results$hr_overall, 2), " (", round(results$ci_lower_overall, 2), "-", round(results$ci_upper_overall, 2), ")")),
      `Stratified Log-rank P Value` = format.pval(results$p_value_log_rank_overall, digits = 3)
    )
    
    table_data_overall
  })
  
  # Construct and render the interpretation text
  output$plotInterpretation <- renderUI({
    results <- survival_results()
    
    better_treatment <- "Study treatment"
    median_survival_1 <- results$median_overall[1, "median"]
    median_survival_2 <- results$median_overall[2, "median"]
    treatment_1 <- "Study treatment"
    treatment_2 <- "Control"
    
    interpretation_text <- paste0(
      "<h3>Interpretation</h3>",
      "<p>The Kaplan-Meier survival curves indicate that the study treatment group '", better_treatment,
      "' shows better survival with a median survival time of ", 
      median_survival_1, " months compared to ", median_survival_2, " months for the other group.</p>",
      "<p>The stratified log-rank test yields a p-value of ", 
      format.pval(results$p_value_log_rank_overall, digits = 3), 
      ", indicating that the difference in survival between the treatment arms is ",
      ifelse(results$p_value_log_rank_overall < 0.05, "statistically significant", "not statistically significant"), 
      " at the 5% significance level.</p>",
      "<p>The Cox proportional hazards model shows a hazard ratio of ", 
      round(results$hr_overall, 2), 
      " (95% CI: ", 
      round(results$ci_lower_overall, 2), 
      " - ", 
      round(results$ci_upper_overall, 2), 
      "), suggesting that patients in the '", treatment_1, 
      "' group have ", ifelse(results$hr_overall < 1, "a reduced", "an increased"), 
      " risk of death compared to the '", treatment_2, "' group.</p>"
    )
    
    HTML(interpretation_text)
  })
  
  
  # Reactive expression for calculating progression-related statistics
  progression_results <- reactive({
    fit_progression <- survfit(Surv(Progression_Free_Survival, progression_coded) ~ Treatment_Arm, data = data)
    strat_log_rank_progression <- survdiff(Surv(Progression_Free_Survival, progression_coded) ~ Treatment_Arm + strata(Disease_Status, Primary_Tumor), data = data)
    p_value_log_rank_progression <- 1 - pchisq(strat_log_rank_progression$chisq, length(strat_log_rank_progression$n) - 1)
    
    cox_model_progression <- coxph(Surv(Progression_Free_Survival, progression_coded) ~ Treatment_Arm + strata(Disease_Status, Primary_Tumor), ties = "efron", data = data)
    cox_summary_progression <- summary(cox_model_progression)
    
    hr_progression <- cox_summary_progression$coefficients[, "exp(coef)"]
    ci_lower_progression <- cox_summary_progression$conf.int[, "lower .95"]
    ci_upper_progression <- cox_summary_progression$conf.int[, "upper .95"]
    
    median_progression <- summary(fit_progression)$table
    
    list(
      fit_progression = fit_progression,
      p_value_log_rank_progression = p_value_log_rank_progression,
      hr_progression = hr_progression,
      ci_lower_progression = ci_lower_progression,
      ci_upper_progression = ci_upper_progression,
      median_progression = median_progression
    )
  })
  
  
  # Render the progression-free survival plot
  output$combinedPlotProgression <- renderPlotly({
    results <- progression_results()
    
    plot_progression <- ggsurvplot(
      results$fit_progression, 
      data = data, 
      risk.table = TRUE, 
      pval = FALSE,  # We will add the p-value manually
      conf.int = TRUE, 
      xlab = "Time from Randomization (months)", 
      ylab = "Probability of Progression-Free Survival", 
      legend.title = "Treatment arm", 
      legend.labs = c("Study treatment", "Control"),
      palette = c("#E7B800", "#2E9FDF"),
      ggtheme = theme_minimal()
    )
    
    # Convert the ggsurvplot to a plotly plot
    plotly_plot <- ggplotly(plot_progression$plot)
    
    # Add p-value as an annotation
    plotly_plot <- plotly_plot %>%
      layout(
        annotations = list(
          x = 0.5,  # Center the annotation
          y = 0.1,  # Adjust y position
          text = paste0("Stratified Log-rank P Value: ", format.pval(results$p_value_log_rank_progression, digits = 3)),
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          font = list(size = 14, color = "black")
        )
      )
    
    return(plotly_plot)
  })
  show_progression_table <- reactiveVal(FALSE)
  
  # Toggle the table visibility on button click
  observeEvent(input$toggle_progression_table, {
    show_progression_table(!show_progression_table())  # Toggle the state
  })
  
  # Conditional UI rendering for the progression table
  output$progressionTableUI <- renderUI({
    if (show_progression_table()) {
      tableOutput("progressionTable")
    }
  })
  
  # Render the progression-free survival table
  output$progressionTable <- renderTable({
    results <- progression_results()  # Make sure this line is used to access the reactive expression
    
    table_data_progression <- data.frame(
      Treatment = c("Study treatment", "Control"),
      `Median Progression-Free Survival, mo (95% CI)` = c(
        paste0(round(results$median_progression[1, "median"], 1), " (", round(results$median_progression[1, "0.95LCL"], 1), "-", round(results$median_progression[1, "0.95UCL"], 1), ")"),
        paste0(round(results$median_progression[2, "median"], 1), " (", round(results$median_progression[2, "0.95LCL"], 1), "-", round(results$median_progression[2, "0.95UCL"], 1), ")")
      ),
      `Hazard Ratio (95% CI)` = c(paste0(round(results$hr_progression, 2), " (", round(results$ci_lower_progression, 2), "-", round(results$ci_upper_progression, 2), ")")),
      `Stratified Log-rank P Value` = format.pval(results$p_value_log_rank_progression, digits = 3)
    )
    
    return(table_data_progression)
  })
  
  # Construct and render the interpretation text for progression
  output$plotInterpretationProgression <- renderUI({
    results <- progression_results()  # Make sure this line is used to access the reactive expression
    
    better_treatment <- ifelse(results$hr_progression < 1, "Study treatment", "Control")
    median_progression_1 <- results$median_progression[1, "median"]
    median_progression_2 <- results$median_progression[2, "median"]
    treatment_1 <- "Study treatment"
    treatment_2 <- "Control"
    
    interpretation_text <- paste0(
      "<h3>Interpretation</h3>",
      "<p>The Kaplan-Meier progression-free survival curves indicate that the study treatment group '", better_treatment,
      "' shows better progression-free survival with a median progression-free survival time of ", 
      median_progression_1, " months compared to ", median_progression_2, " months for the other group.</p>",
      "<p>The stratified log-rank test yields a p-value of ", 
      format.pval(results$p_value_log_rank_progression, digits = 3), 
      ", indicating that the difference in progression-free survival between the treatment arms is ",
      ifelse(results$p_value_log_rank_progression < 0.05, "statistically significant", "not statistically significant"), 
      " at the 5% significance level.</p>",
      "<p>The Cox proportional hazards model shows a hazard ratio of ", 
      round(results$hr_progression, 2), 
      " (95% CI: ", 
      round(results$ci_lower_progression, 2), 
      " - ", 
      round(results$ci_upper_progression, 2), 
      "), suggesting that patients in the '", treatment_1, 
      "' group have ", ifelse(results$hr_progression < 1, "a reduced", "an increased"), 
      " risk of progression compared to the '", treatment_2, "' group.</p>"
    )
    
    HTML(interpretation_text)
  })
  
  
  output$modelSummaryA <- render_gt({
    cox_model_A <- coxph(Surv(Overall_Survival, Death_coded) ~ 
                           Treatment_Arm + Disease_Status + Primary_Tumor + Gender + Age_Group + 
                           PD_L1_Expression + Disease_Classification + Virology_Status + MSI_Status + ECOG, 
                         data = data)
    tidy_cox_model <- tidy(cox_model_A, conf.int = TRUE)
    
    # Calculate Hazard Ratio and CI
    tidy_cox_model <- tidy_cox_model %>%
      mutate(Hazard_Ratio = exp(estimate),
             CI_Lower = exp(conf.low),
             CI_Upper = exp(conf.high)) %>%
      select(term, Hazard_Ratio, CI_Lower, CI_Upper, p.value)
    
    # Create a colorful gt table
    gt_table <- tidy_cox_model %>%
      gt() %>%
      fmt_number(
        columns = vars(Hazard_Ratio, CI_Lower, CI_Upper, p.value),
        decimals = 3
      ) %>%
      cols_label(
        term = "Term",
        Hazard_Ratio = "Hazard Ratio",
        CI_Lower = "95% CI Lower",
        CI_Upper = "95% CI Upper",
        p.value = "P-Value"
      ) %>%
      tab_header(
        title = "Cox Proportional Hazards Model - Overall Survival"
      ) %>%
      data_color(
        columns = vars(p.value),
        colors = scales::col_bin(
          bins = c(0, 0.05, 1),
          palette = c("green", "red")
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "lightblue"),
          cell_text(weight = "bold")
        ),
        locations = cells_body(
          columns = everything()
        )
      )
    
    gt_table
  })
  
  output$modelSummaryB <- render_gt({
    cox_model_B <- coxph(Surv(Progression_Free_Survival, progression_coded) ~ 
                           Treatment_Arm + Disease_Status + Primary_Tumor + Gender + Age_Group + 
                           PD_L1_Expression + Disease_Classification + Virology_Status + MSI_Status + ECOG, 
                         data = data)
    tidy_cox_model <- tidy(cox_model_B, conf.int = TRUE)
    
    # Calculate Hazard Ratio and CI
    tidy_cox_model <- tidy_cox_model %>%
      mutate(Hazard_Ratio = exp(estimate),
             CI_Lower = exp(conf.low),
             CI_Upper = exp(conf.high)) %>%
      select(term, Hazard_Ratio, CI_Lower, CI_Upper, p.value)
    
    # Create a colorful gt table
    gt_table <- tidy_cox_model %>%
      gt() %>%
      fmt_number(
        columns = vars(Hazard_Ratio, CI_Lower, CI_Upper, p.value),
        decimals = 3
      ) %>%
      cols_label(
        term = "Term",
        Hazard_Ratio = "Hazard Ratio",
        CI_Lower = "95% CI Lower",
        CI_Upper = "95% CI Upper",
        p.value = "P-Value"
      ) %>%
      tab_header(
        title = "Cox Proportional Hazards Model - Progression-Free Survival"
      ) %>%
      data_color(
        columns = vars(p.value),
        colors = scales::col_bin(
          bins = c(0, 0.05, 1),
          palette = c("green", "red")
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "lightblue"),
          cell_text(weight = "bold")
        ),
        locations = cells_body(
          columns = everything()
        )
      )
    
    gt_table
  })
  
  
  
  new_data <- reactive({
    data.frame(
      Treatment_Arm = input$predict_treatment_arm,
      Disease_Status = input$predict_disease_status,
      Primary_Tumor = input$predict_primary_tumor,
      Gender = input$predict_gender,
      Age_Group = input$predict_age_group,
      PD_L1_Expression = input$predict_pd_l1,
      Disease_Classification = input$predict_disease_classification,
      Virology_Status = input$predict_virology_status,
      MSI_Status = input$predict_msi_status,
      ECOG = input$predict_ecog
    )
  })
  
  cox_model_C <- reactive({
    data <- data
    
    coxph(Surv(Overall_Survival, Death_coded) ~ 
            Treatment_Arm + Disease_Status + Primary_Tumor + Gender + Age_Group + 
            PD_L1_Expression + Disease_Classification + Virology_Status + MSI_Status + ECOG, 
          data = data)
  })
  
  # Prediction
  observeEvent(input$predict, {
    predicted_survival <- predict(cox_model_C(), newdata = new_data(), type = "lp", se.fit = TRUE)
    lp <- predicted_survival$fit
    se <- predicted_survival$se.fit
    
    # Calculate the 95% confidence intervals for the hazard ratio
    ci_lower <- exp(lp - 1.96 * se)
    ci_upper <- exp(lp + 1.96 * se)
    
    # Combine results into a data frame
    results <- data.frame(
      Hazard_Ratio = exp(lp),
      CI_Lower = ci_lower,
      CI_Upper = ci_upper
    )
    
    output$predictionResult <- renderTable({
      results
    }, rownames = FALSE)
    
    output$modelExplanation <- renderText({
      hazard_ratio <- results$Hazard_Ratio
      lower_bound <- results$CI_Lower
      upper_bound <- results$CI_Upper
      
      selected_arm <- input$predict_treatment_arm
      if (selected_arm == "Control") {
        comparison_group <- "treatment"
      } else {
        comparison_group <- "control"
      }
      
      explanation <- paste(
        "The predicted hazard ratio for the specified conditions is", round(hazard_ratio, 2), 
        ". This means that, under these conditions, the risk of the event occurring is", 
        ifelse(hazard_ratio < 1, "lower", "higher"), 
        "compared to the", comparison_group, "group."
      )
      
      explanation <- paste(
        explanation, 
        "The 95% confidence interval for this hazard ratio ranges from", round(lower_bound, 2), 
        "to", round(upper_bound, 2), "."
      )
      
      if(hazard_ratio < 1) {
        explanation <- paste(
          explanation, 
          "A hazard ratio less than 1 suggests a better prognosis compared to the", comparison_group, "group."
        )
      } else {
        explanation <- paste(
          explanation, 
          "A hazard ratio greater than 1 suggests a worse prognosis compared to the", comparison_group, "group."
        )
      }
      
      explanation
    })
    output$survivalPlot <- renderPlot({
      surv_fit <- survfit(cox_model_C(), newdata = new_data())
      ggsurvplot(surv_fit, conf.int = TRUE,data=data, ggtheme = theme_minimal(), 
                 title = "Survival Curve for Predicted Data",
                 xlab = "Time (days)", ylab = "Survival Probability")
    })
  })
}
shinyApp(ui = ui, server = server)

