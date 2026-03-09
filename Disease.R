# library installation and use
install.packages("shiny")
install.packages("readxl")
install.packages("dplyr")
install.packages("caret")
install.packages("randomForest")
library(shiny)
library(readxl)
library(dplyr)
library(caret)
library(randomForest)

# load dataset

data <- read_excel("C:/Users/kajal/Desktop/Disease Prediction Project/disease_dataset_4000_rows.xlsx")
head(data,10)
str(data)

#checking missing values
colSums(is.na(data))

# outliers detection
numeric_data <- data[,c("Age","Temperature","HeartRate",
                        "BloodPressure","BloodSugar")]
boxplot(numeric_data,
        main="Outliers Detection in Disease Dataset",
        col="lightblue",
        border="red")

# handling missing values
# data$Age[is.na(data$Age)] <- median(data$Age, na.rm = TRUE)
# 
# data$Temperature[is.na(data$Temperature)] <- mean(data$Temperature, na.rm = TRUE)
# 
# data$HeartRate[is.na(data$HeartRate)] <- mean(data$HeartRate, na.rm = TRUE)
# 
# data$BloodPressure[is.na(data$BloodPressure)] <- mean(data$BloodPressure, na.rm = TRUE)
# 
# data$BloodSugar[is.na(data$BloodSugar)] <- mean(data$BloodSugar, na.rm = TRUE)

# converting Yes/No to 1/0
binary_cols <- c("Fever","Cough","Fatigue","Headache",
                 "Vomiting","JointPain","Rash","BreathShort")

data[binary_cols] <- lapply(data[binary_cols], function(x){
  ifelse(x == "Yes",1,0)
})

data$Disease <- as.factor(data$Disease)

set.seed(123)

trainIndex <- createDataPartition(data$Disease,
                                  p = 0.8,
                                  list = FALSE)

trainData <- data[trainIndex, ]
testData <- data[-trainIndex, ]

preprocess <- preProcess(trainData[,1:13],
                         method=c("center","scale"))

train_scaled <- predict(preprocess, trainData)
test_scaled <- predict(preprocess, testData)


#model <- randomForest(Disease ~ ., data = trainData)
model <- randomForest(Disease ~ .,
                      data = train_scaled,
                      ntree = 200,
                      mtry = 4,
                      importance = TRUE)

predictions <- predict(model, test_scaled)
confusionMatrix(predictions, test_scaled$Disease)

varImpPlot(model)



ui <- fluidPage(
  
  titlePanel("Disease Prediction System"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      numericInput("age","Age",30),
      
      numericInput("temp","Temperature",98),
      
      numericInput("hr","Heart Rate",80),
      
      numericInput("bp","Blood Pressure",120),
      
      numericInput("sugar","Blood Sugar",100),
      
      selectInput("fever","Fever",c("No","Yes")),
      
      selectInput("cough","Cough",c("No","Yes")),
      
      selectInput("fatigue","Fatigue",c("No","Yes")),
      
      selectInput("headache","Headache",c("No","Yes")),
      
      selectInput("vomiting","Vomiting",c("No","Yes")),
      
      selectInput("joint","Joint Pain",c("No","Yes")),
      
      selectInput("rash","Skin Rash",c("No","Yes")),
      
      selectInput("breath","Breathing Problem",c("No","Yes")),
      
      actionButton("predict","Predict Disease")
      
    ),
    
    mainPanel(
      
      h3("Prediction Result"),
      
      verbatimTextOutput("result")
      
    )
    
  )
  
)

server <- function(input, output){
  
  observeEvent(input$predict,{
    
    
    newdata <- data.frame(
      
      Age=input$age,
      
      Temperature=input$temp,
      
      HeartRate=input$hr,
      
      BloodPressure=input$bp,
      
      BloodSugar=input$sugar,
      
      Fever=ifelse(input$fever=="Yes",1,0),
      
      Cough=ifelse(input$cough=="Yes",1,0),
      
      Fatigue=ifelse(input$fatigue=="Yes",1,0),
      
      Headache=ifelse(input$headache=="Yes",1,0),
      
      Vomiting=ifelse(input$vomiting=="Yes",1,0),
      
      JointPain=ifelse(input$joint=="Yes",1,0),
      
      Rash=ifelse(input$rash=="Yes",1,0),
      
      BreathShort=ifelse(input$breath=="Yes",1,0)
      
    )
    
    newdata_scaled <- predict(preprocess,newdata)
    
    prediction <- predict(model,newdata_scaled)
    
    output$result <- renderText({
      
      paste("Predicted Disease:",prediction)
      
    })
    
  })
  
}

shinyApp(ui=ui,server=server)


# new_patient <- data.frame(
#   
#   Age = 45,
#   Temperature = 101,
#   HeartRate = 95,
#   BloodPressure = 140,
#   BloodSugar = 110,
#   Fever = 1,
#   Cough = 1,
#   Fatigue = 1,
#   Headache = 0,
#   Vomiting = 0,
#   JointPain = 0,
#   Rash = 0,
#   BreathShort = 1
# )
# new_patient <- predict(preprocess, new_patient)
# predict(model, new_patient)