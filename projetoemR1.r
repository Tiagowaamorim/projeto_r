---
title: "FinalDataViz"
output: html_document
date: "2026-03-26"
---

{r}
library(readxl)
library(ggplot2)
library(dplyr)
library(caret)
library(pROC)
library(randomForest)

x <- read_xls("/Users/tiagowilliamabreuamorim/Desktop/DataViz/creditcardclients.xls") 
# this part uses the first row as column names because the file was not imported correctly
#https://pt.stackoverflow.com/questions/126900/como-alterar-o-nome-de-uma-coluna

print(x)
names(x)
colnames(x)
str(x)
head(x)

# talk about the data set, what are the variables, missing values, general problem, what what does this dat aset help us anwser, introduzir outros estudos, library, good labes on the plots. 

#Fazer o shinny app
#comment use links no screenshooting 


{r}
x <- x[-1, ]
x[] <- lapply(x, as.numeric)
x   <- na.omit(x)
x$Y <- as.factor(x$Y)


{r}
#https://stackoverflow.com/questions/25946047/how-to-prevent-scientific-notation-in-r
options(scipen = 999)

# Customers with lower credit limits defaulted more often.
# This suggests the bank already gives less credit to riskier customers,
# or that financial stress leads to both lower limits and higher default rates.

# credit limit vs default
boxplot(X1 ~ Y, data = x,
        main = "Credit Limit vs Default",
        xlab = "Default (0=No, 1=Yes)",
        ylab = "Credit Limit",
        col = c("blue", "red"))


{r}
# Default vs No Default
#About 1 in 4 customers defaulted.
# The dataset is imbalanced, meaning most clients are good payers,
# which is something the model needs to account for.
counts <- table(x$Y)
barplot(counts,
        main = "Default Count",
        xlab = "Default (0=No, 1=Yes)",
        ylab = "Number of Clients",
        col = c("blue", "red"))



{r}
# bill amount vs default

# Defaulters and non-defaulters had similar bill amounts on average.
# This tells us that how much someone owes is less important
# than whether they actually pay it or not.

boxplot(X12 ~ Y, data = x,
        main = "Bill Amount vs Default",
        xlab = "Default (0=No, 1=Yes)",
        ylab = "Bill Amount (NTD)",
        col = c("blue", "red"))


{r}
# Most customers are between 25 and 40 years old.
# The dataset is mostly female, university educated, and single.
# This gives us context on who these customers are before we look at risk.

# who are the subject
hist(x$X5, col = "blue", border = "white",
     main = "Age", xlab = "Age", breaks = 20)

barplot(table(x$X2), col = c("blue","red"),
        main = "Sex", names.arg = c("Male","Female"))

barplot(table(x$X3), col = "blue",
        main = "Education",
        names.arg = c("Unk","Grad","Uni","HS","Other","Unk2","Unk3"))

barplot(table(x$X4), col = c("blue","red","green","orange"),
        main = "Marriage",
        names.arg = c("Other","Married","Single","Divorced"))



{r}

# Customers who defaulted were already showing delayed payments months before.
# The red line climbs above zero meaning they were consistently late,
# while non-defaulters stayed near zero meaning they paid on time.
# This is one of the strongest signals in the dataset.


# payment status 6 months 

pay_cols       <- c("X6","X7","X8","X9","X10","X11")
avg_default    <- colMeans(x[x$Y == 1, pay_cols])
avg_no_default <- colMeans(x[x$Y == 0, pay_cols])

plot(1:6, avg_default, type = "b", col = "red", pch = 16, lwd = 2,
     main = "Payment Status Over 6 Months",
     xlab = "Month (1=Sep, 6=Apr)",
     ylab = "Avg Payment Status",
     ylim = c(-0.5, 1.5))




{r}

# Married customers tend to have higher credit limits than single ones.
# Higher educated customers also tend to get higher limits.
# In both cases, the non-defaulters (blue) have higher limits than defaulters (red),
# which reinforces what we saw in the first chart.

par(mfrow = c(1,2))

boxplot(X1 ~ X4, data = x,
        main = "Credit Limit by Marriage",
        xlab = "1=Married 2=Single 3=Divorced",
        ylab = "Credit Limit (NTD)",
        col = c("blue","red","green","orange"))

boxplot(X1 ~ X3, data = x,
        main = "Credit Limit by Education",
        xlab = "1=Grad 2=Uni 3=High School",
        ylab = "Credit Limit (NTD)",
        col = "blue")

par(mfrow = c(1,1))

{r}
# We had two models to predict who will default.
# Logistic Regression is simple and interpretable.
# Random Forest is more powerful and catches complex patterns.
# AUC measures how well the model separates defaulters from non-defaulters,
# 1.0 is perfect and 0.5 is just random guessing.

set.seed(42)
train_idx  <- createDataPartition(x$Y, p = 0.8, list = FALSE)
train_data <- x[train_idx, ]
test_data  <- x[-train_idx, ]

lr_model <- glm(Y ~ X1 + X5 + X6 + X7 + X8 + X12 + X18 + X3 + X4,
                data = train_data, family = binomial)
lr_probs <- predict(lr_model, newdata = test_data, type = "response")
lr_roc   <- roc(test_data$Y, lr_probs)

rf_model <- randomForest(Y ~ X1 + X5 + X6 + X7 + X8 + X12 + X18 + X3 + X4,
                         data = train_data, ntree = 100, importance = TRUE)
## type = "prob" gives us a probability instead of just yes or no
rf_probs <- predict(rf_model, newdata = test_data, type = "prob")[, 2]
rf_roc   <- roc(test_data$Y, rf_probs)

cat("Logistic Regression AUC:", round(auc(lr_roc), 3), "\n")
cat("Random Forest AUC:",       round(auc(rf_roc), 3), "\n")

#https://stackoverflow.com/questions/9260571/randomforest-for-regression-in-r 


{r}
# The ROC curve shows Random Forest performs better than Logistic Regression.
# The feature importance chart shows which variables mattered most.
# PAY_0 (most recent payment status) is by far the strongest predictor,
# confirming what we saw in the payment trend chart.

par(mfrow = c(1,2))

plot(lr_roc, col = "blue", lwd = 2, main = "ROC Curves")
plot(rf_roc, col = "red",  lwd = 2, add = TRUE)
legend("bottomright",
       legend = c(sprintf("Logistic (AUC=%.3f)", auc(lr_roc)),
                  sprintf("Random Forest (AUC=%.3f)", auc(rf_roc))),
       col = c("blue","red"), lwd = 2)

varImpPlot(rf_model, main = "Feature Importance", pch = 19)

par(mfrow = c(1,1))

#https://stackoverflow.com/questions/60886247/how-to-change-the-dots-color-or-fill-the-dots-in-varimpplot-function-to-make-it


{r}
default_by_sex <- tapply(as.numeric(x$Y) - 1, x$X2, mean) * 100

barplot(default_by_sex,
        names.arg = c("Male", "Female"),
        main = "Default Rate by Gender",
        ylab = "Default Rate (%)",
        xlab = "Gender",
        col = c("blue", "red"),
        ylim = c(0, 30))


{r}
# This is the interactive part of the project.
# The user inputs their own financial information
# and the model calculates their personal default risk in real time.
install.packages("shiny")
library(shiny)
library(shiny)

ui <- fluidPage(
  titlePanel("Default Risk Calculator"),
  numericInput("X1",  "Credit Limit",  50000),
  numericInput("X5",  "Age",           25),
  numericInput("X12", "Bill Amount",   5000),
  numericInput("X18", "Payment Made",  1000),
  selectInput("X6", "Payment Status Last Month",
              c("On time" = 0, "1 month late" = 1, "2 months late" = 2)),
  selectInput("X7", "Payment Status 2 Months Ago",
              c("On time" = 0, "1 month late" = 1, "2 months late" = 2)),
  selectInput("X8", "Payment Status 3 Months Ago",
              c("On time" = 0, "1 month late" = 1, "2 months late" = 2)),
  selectInput("X3", "Education",
              c("Graduate" = 1, "University" = 2, "High School" = 3)),
  selectInput("X4", "Marital Status",
              c("Married" = 1, "Single" = 2, "Divorced" = 3)),
  actionButton("calc", "Calculate"),
  br(), br(),
  textOutput("resultado"),
  plotOutput("gauge", height = "200px")
)

server <- function(input, output) {
  observeEvent(input$calc, {
    
#X1 = Credit Limit
#X5 = Age
#X6 = Payment status last month (Sep)
#X7 = Payment status 2 months ago (Aug)
#X8 = Payment status 3 months ago (Jul)
#X12 = Bill amount last month
#X18 = Payment amount last month
#X3 = Education
#X4 = Marital status
    
    perfil <- data.frame(
      X1  = input$X1,
      X5  = input$X5,
      X6  = as.numeric(input$X6),
      X7  = as.numeric(input$X7),
      X8  = as.numeric(input$X8),
      X12 = input$X12,
      X18 = input$X18,
      X3  = as.numeric(input$X3),
      X4  = as.numeric(input$X4)
    )
    
    chance <- predict(rf_model, newdata = perfil, type = "prob")[, 2] * 100
    
    output$resultado <- renderText(sprintf("Your default risk: %.1f%%", chance))
    
    output$gauge <- renderPlot({
      barplot(chance, ylim = c(0,100),
              col = ifelse(chance < 30, "green", ifelse(chance < 60, "orange", "red")))
      abline(h = 30, lty = 2, col = "orange")
      abline(h = 60, lty = 2, col = "red")
    })
  })
}

shinyApp(ui, server)

#https://stackoverflow.com/questions/47405714/how-to-enable-and-disable-an-actionbutton-in-rshiny
#https://stackoverflow.com/questions/32806113/r-shiny-observeevent-make-the-commands-execute-in-order-and-in-real-time