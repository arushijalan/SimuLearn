library(shiny)
library(bslib)
library(DT)
library(ggplot2)
library(shinycssloaders)
library(rpart)
library(rpart.plot)
library(randomForest)
suppressPackageStartupMessages(library(pROC))
library(MASS)
library(e1071)
library(caret)
library(gbm)
library(factoextra)
library(cluster)


# Load application modules from this folder
source("simulation.R", local = TRUE)
source("ui.R", local = TRUE)
source("server.R", local = TRUE)

shinyApp(ui = ui, server = server)
