library(shiny)
library(shinydashboard)
library(ggplot2)

# Load dataset
heart <- read.csv("heart.csv")

# Train logistic regression model
model <- glm(heart_disease ~ age + gender + blood_pressure + cholesterol + smoking + diabetes,
             data = heart,
             family = "binomial")

# ---------------- UI ----------------

ui <- dashboardPage(
  
  dashboardHeader(title = "❤️ Heart Disease Predictor"),
  
  dashboardSidebar(
    
    numericInput("age","Age",45),
    
    selectInput("gender","Gender",
                choices=c("M","F")),
    
    numericInput("bp","Blood Pressure",130),
    
    numericInput("chol","Cholesterol",250),
    
    selectInput("smoking","Smoking",
                choices=c("Yes","No")),
    
    selectInput("diabetes","Diabetes",
                choices=c("Yes","No")),
    
    actionButton("predict","Predict Risk")
    
  ),
  
  dashboardBody(
    
    # ---------- ANIMATION CSS ----------
    
    tags$head(
      tags$style(HTML("
      
      .blink {
        animation: blinker 1s linear infinite;
        color: red;
        font-size: 26px;
        font-weight: bold;
        text-align:center;
      }

      @keyframes blinker {
        50% { opacity: 0; }
      }

      .heartbeat {
        animation: heartbeat 1.2s infinite;
        font-size: 60px;
        color: red;
        text-align: center;
      }

      @keyframes heartbeat {
        0% { transform: scale(1); }
        25% { transform: scale(1.2); }
        40% { transform: scale(1); }
        60% { transform: scale(1.2); }
        100% { transform: scale(1); }
      }

      "))
    ),
    
    fluidRow(
      
      valueBoxOutput("riskbox"),
      valueBoxOutput("probbox")
      
    ),
    
    fluidRow(
      
      box(
        title="📊 Risk Visualization",
        width=12,
        plotOutput("riskPlot")
      )
      
    )
    
  )
)

# ---------------- SERVER ----------------

server <- function(input, output) {
  
  observeEvent(input$predict,{
    
    newdata <- data.frame(
      age = input$age,
      gender = input$gender,
      blood_pressure = input$bp,
      cholesterol = input$chol,
      smoking = input$smoking,
      diabetes = input$diabetes
    )
    
    prediction <- predict(model, newdata, type="response")
    
    risk <- ifelse(prediction>0.5,"High Risk","Low Risk")
    
    prob <- round(prediction*100,2)
    
    # ---------- POPUP ALERT ----------
    
    if(prediction > 0.5){
      
      showModal(modalDialog(
        
        title = "🚨 HEART DISEASE ALERT",
        
        HTML("
        <div class='heartbeat'>❤️</div>
        <div class='blink'>⚠️ HIGH RISK DETECTED</div>
        <br>
        Patient shows high probability of heart disease.<br>
        Please consult a doctor immediately.
        "),
        
        easyClose = TRUE,
        footer = modalButton('OK')
        
      ))
      
    } else {
      
      showModal(modalDialog(
        
        title = "✅ Patient Status",
        
        HTML("
        <div style='font-size:50px;text-align:center;'>💚</div>
        <div style='text-align:center;font-size:22px;'>
        Patient currently shows LOW RISK
        </div>
        <br>
        Maintain a healthy lifestyle!
        "),
        
        easyClose = TRUE,
        footer = modalButton('Great!')
        
      ))
      
    }
    
    # ---------- VALUE BOXES ----------
    
    output$riskbox <- renderValueBox({
      
      valueBox(
        value = risk,
        subtitle = "Heart Disease Risk",
        color = ifelse(prediction>0.5,"red","green"),
        icon = icon("heartbeat")
      )
      
    })
    
    output$probbox <- renderValueBox({
      
      valueBox(
        value = paste(prob,"%"),
        subtitle = "Prediction Probability",
        color = "blue",
        icon = icon("chart-bar")
      )
      
    })
    
    # ---------- RISK CHART ----------
    
    output$riskPlot <- renderPlot({
      
      df <- data.frame(
        Category=c("Risk","Safe"),
        Value=c(prob,100-prob)
      )
      
      ggplot(df,aes(x=Category,y=Value,fill=Category))+
        geom_bar(stat="identity")+
        ylab("Probability %")+
        ggtitle("Heart Disease Risk Probability")+
        theme_minimal()
      
    })
    
  })
  
}

# Run App
shinyApp(ui, server)