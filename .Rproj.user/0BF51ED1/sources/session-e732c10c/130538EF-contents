library(shiny)
library(ggplot2)
library(dplyr)

# ---- Load and prepare dataset ----
data <- read.csv("student_performance.csv", header = TRUE, sep = ",", quote = "\"", stringsAsFactors = FALSE)
colnames(data) <- gsub("\\.", "_", colnames(data))
data$average_score <- rowMeans(data[, c("math_score", "reading_score", "writing_score")])

# ---- UI ----
ui <- fluidPage(
  titlePanel("🎓 Student Performance Predictor"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Input Student Information"),
      
      selectInput("gender", "Gender:", choices = unique(data$gender)),
      selectInput("race", "Race/Ethnicity:", choices = unique(data$race_ethnicity)),
      selectInput("parent_edu", "Parental Level of Education:", choices = unique(data$parental_level_of_education)),
      selectInput("lunch", "Lunch Type:", choices = unique(data$lunch)),
      selectInput("prep", "Test Preparation Course:", choices = unique(data$test_preparation_course)),
      
      actionButton("predictBtn", "Predict Performance", class = "btn-primary")
    ),
    
    mainPanel(
      h3("📊 Predicted Student Performance"),
      verbatimTextOutput("predResult"),
      hr(),
      h3("Dataset Preview"),
      tableOutput("dataHead"),
      hr(),
      h3("Performance by Category"),
      plotOutput("plot1"),
      plotOutput("plot2")
    )
  )
)

# ---- SERVER ----
server <- function(input, output) {
  
  # Preview dataset
  output$dataHead <- renderTable({
    head(data)
  })
  
  # Model training
  model <- reactive({
    lm(average_score ~ gender + race_ethnicity + parental_level_of_education + lunch + test_preparation_course, data = data)
  })
  
  # Predict on button click
  observeEvent(input$predictBtn, {
    new_student <- data.frame(
      gender = input$gender,
      race_ethnicity = input$race,
      parental_level_of_education = input$parent_edu,
      lunch = input$lunch,
      test_preparation_course = input$prep
    )
    
    prediction <- predict(model(), new_student)
    
    output$predResult <- renderText({
      paste("Predicted Average Score:", round(prediction, 2))
    })
  })
  
  # Plot 1: Average score by gender
  output$plot1 <- renderPlot({
    ggplot(data, aes(x = gender, y = average_score, fill = gender)) +
      geom_boxplot() +
      labs(title = "Average Score by Gender", x = "Gender", y = "Average Score") +
      theme_minimal()
  })
  
  # Plot 2: Average score by parental education
  output$plot2 <- renderPlot({
    ggplot(data, aes(x = parental_level_of_education, y = average_score, fill = parental_level_of_education)) +
      geom_boxplot() +
      labs(title = "Average Score by Parental Education", x = "Parental Education", y = "Average Score") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
  })
}

# ---- Run the App ----
shinyApp(ui = ui, server = server)
