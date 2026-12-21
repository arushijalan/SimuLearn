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

# =====================================================
# SIMULATION FUNCTION
# =====================================================

simulate_data <- function(
    n, dep_var, coeff, means, sds,
    distributions,
    intercept, error_pct, model_type,
    seed = NULL
){
  
  if(!is.null(seed)) set.seed(seed)
  
  stopifnot(
    length(dep_var)==length(coeff),
    length(dep_var)==length(means),
    length(dep_var)==length(sds)
  )
  
  data_list <- list()
  
  for(i in seq_along(dep_var)){
    
    dist_type <- distributions[i]
    
    if(dist_type == "normal"){
      data_list[[dep_var[i]]] <- rnorm(n, means[i], sds[i])
    }
    
    else if(dist_type == "uniform"){
      data_list[[dep_var[i]]] <- runif(
        n,
        means[i] - sds[i],
        means[i] + sds[i]
      )
    }
    
    else if(dist_type == "exponential"){
      data_list[[dep_var[i]]] <- rexp(
        n,
        rate = 1/max(means[i],0.01)
      )
    }
    
    else if(dist_type == "poisson"){
      data_list[[dep_var[i]]] <- rpois(
        n,
        lambda = max(means[i],1)
      )
    }
    
    else if(dist_type == "binomial"){
      data_list[[dep_var[i]]] <- rbinom(
        n,
        size = 1,
        prob = 0.5
      )
    }
  }
  
  df <- as.data.frame(data_list)
  
  eta <- intercept
  for(i in seq_along(dep_var)){
    eta <- eta + coeff[i] * df[[dep_var[i]]]
  }
  
  # ---------------- LINEAR ----------------
  
  if(model_type=="linear"){
    
    error_sd <- (error_pct/100) * sd(eta)
    
    df$Y <- eta + rnorm(n,0,error_sd)
  }
  
  # ---------------- LOGISTIC ----------------
  
  if(model_type=="logistic"){
    
    noise_sd <- (error_pct/100) * sd(eta)
    noise_sd <- max(noise_sd,0.01)
    
    eta_noisy <- eta + rnorm(n,0,noise_sd)
    
    p <- plogis(eta_noisy)
    p <- pmin(pmax(p,0.01),0.99)
    
    df$Y <- rbinom(n,1,p)
  }
  
  # ---------------- TREE REGRESSION ----------------
  
  if(model_type=="tree_reg"){
    
    if(length(dep_var) < 3){
      stop("Tree regression simulation requires at least 3 predictors")
    }
    
    x1 <- df[[dep_var[1]]]
    x2 <- df[[dep_var[2]]]
    x3 <- df[[dep_var[3]]]
    
    df$Y <- ifelse(
      x1 < quantile(x1,0.3) & x2 < quantile(x2,0.5),
      10 + rnorm(length(x1),0,2),
      
      ifelse(
        x1 < quantile(x1,0.3) & x2 >= quantile(x2,0.5),
        25 + rnorm(length(x1),0,2),
        
        ifelse(
          x1 >= quantile(x1,0.3) & x3 < quantile(x3,0.4),
          40 + rnorm(length(x1),0,2),
          
          ifelse(
            x1 >= quantile(x1,0.3) & x3 >= quantile(x3,0.4) & x2 < quantile(x2,0.7),
            60 + rnorm(length(x1),0,2),
            80 + rnorm(length(x1),0,2)
          )
        )
      )
    )
  }
  
  # ---------------- TREE CLASSIFICATION ----------------
  
  if(model_type=="tree_clf"){
    
    if(length(dep_var) < 1){
      stop("Tree classification requires at least one predictor")
    }
    
    split_var <- dep_var[1]
    
    p <- ifelse(
      df[[split_var]] < mean(df[[split_var]]),
      0.2,
      0.8
    )
    
    df$Y <- rbinom(n,1,p)
  }
  
  # ---------------- RANDOM FOREST REGRESSION ----------------
  
  if(model_type=="rf_reg"){
    
    if(length(dep_var) < 3){
      stop("Random Forest simulation requires at least 3 predictors")
    }
    
    error_sd <- (error_pct/100) * sd(eta)
    
    nonlinear <- 0.5 * df[[dep_var[1]]] * df[[dep_var[2]]] -
      0.3 * df[[dep_var[3]]]^2
    
    df$Y <- eta + nonlinear + rnorm(n,0,error_sd)
  }
  
  # ---------------- RANDOM FOREST CLASSIFICATION ----------------
  
  if(model_type=="rf_clf"){
    
    if(length(dep_var) < 3){
      stop("Random Forest simulation requires at least 3 predictors")
    }
    
    nonlinear <- 0.03 * df[[dep_var[1]]] * df[[dep_var[2]]] -
      0.02 * df[[dep_var[3]]]^2
    
    eta_rf <- eta + nonlinear
    
    p <- plogis(eta_rf)
    
    p <- pmin(pmax(p,0.01),0.99)
    
    df$Y <- rbinom(n,1,p)
  }
  
  # ---------------- LDA ----------------
  
  if(model_type=="lda"){
    
    noise_sd <- (error_pct/100) * sd(eta)
    eta_noisy <- eta + rnorm(n,0,noise_sd)
    
    p <- plogis(eta_noisy)
    p <- pmin(pmax(p,0.01),0.99)
    
    df$Y <- rbinom(n,1,p)
  }
  
  # ---------------- QDA ----------------
  
  if(model_type=="qda"){
    
    x1 <- df[[dep_var[1]]]
    x2 <- df[[dep_var[2]]]
    
    # Create NONLINEAR boundary (ellipse / quadratic)
    score <- x1^2 + 0.5*x2^2 + 0.3*x1*x2
    
    # Add noise
    score <- score + rnorm(n, 0, sd(score)*0.2)
    
    df$Y <- ifelse(score > median(score), 1, 0)
  }
  
  # ---------------- NAIVE BAYES ----------------
  
  if(model_type=="nb"){
    
    x1 <- df[[dep_var[1]]]
    x2 <- df[[dep_var[2]]]
    
    # Independent contributions (NO interaction)
    score <- 1.5*x1^2 + 1.2*x2^2
    
    # Add noise
    score <- score + rnorm(n, 0, sd(score)*0.2)
    
    df$Y <- ifelse(score > median(score), 1, 0)
  }
  
  # ---------------- SVM LINEAR ----------------
  
  if(model_type=="svm_linear"){
    
    x1 <- df[[dep_var[1]]]
    x2 <- df[[dep_var[2]]]
    
    # Linear boundary
    score <- x1 + x2 + rnorm(n,0,0.5)
    
    df$Y <- ifelse(score > median(score), 1, 0)
  }
  
  # ---------------- SVM RADIAL ----------------
  
  if(model_type=="svm_radial"){
    
    x1 <- df[[dep_var[1]]]
    x2 <- df[[dep_var[2]]]
    
    # Circular / nonlinear boundary
    r <- sqrt(x1^2 + x2^2)
    
    df$Y <- ifelse(r > median(r), 1, 0)
  }
  
  # ---------------- PCA SIMULATION ----------------
  
  if(model_type=="pca_sim"){
    
    latent1 <- rnorm(n, 50, 10)
    latent2 <- rnorm(n, 30, 5)
    
    for(i in seq_along(dep_var)){
      
      df[[dep_var[i]]] <-
        0.7 * latent1 +
        0.3 * latent2 +
        rnorm(n, 0, sds[i])
    }
  }
  
  # ---------------- CLUSTERING SIMULATION ----------------
  
  if(model_type=="cluster_sim"){
    
    k <- 3
    
    cluster_labels <- sample(1:k, n, replace=TRUE)
    
    centers <- matrix(
      c(
        20,20,
        50,50,
        80,20
      ),
      nrow=3,
      byrow=TRUE
    )
    
    df[[dep_var[1]]] <- rnorm(
      n,
      mean = centers[cluster_labels,1],
      sd = 5
    )
    
    df[[dep_var[2]]] <- rnorm(
      n,
      mean = centers[cluster_labels,2],
      sd = 5
    )
    
    if(length(dep_var) > 2){
      for(i in 3:length(dep_var)){
        df[[dep_var[i]]] <- rnorm(
          n,
          mean = cluster_labels*10,
          sd = sds[i]
        )
      }
    }
    
    df$Cluster <- cluster_labels
  }
  
  # ---------------- BOOSTING CLASSIFICATION ----------------
  
  if(model_type == "boost_clf"){
    
    x1 <- df[[dep_var[1]]]
    x2 <- df[[dep_var[2]]]
    
    score <- 0.8*x1^2 + 0.5*x2 + 0.3*x1*x2
    
    score <- score + rnorm(n, 0, sd(score)*0.2)
    
    df$Y <- ifelse(score > median(score), 1, 0)
  }
  
  return(df)
}

# =====================================================
# UI
# =====================================================

header <- div(
  style="background-color:#2C3E50;color:white;padding:15px;text-align:center;",
  
  h2("SimuLearn"),
  
  div("Version 1.0 | Dataset Simulation & Machine Learning Analysis Tool"),
  
  div("Developed by: Arushi Jalan under the guidance of Prof. R Srivatsan")
)

ui <- fluidPage(
  
  header,
  
  navbarPage(
    
    title="SimuLearn",
    id="main_nav",
    theme=bs_theme(version=5, bootswatch="flatly"),
    
    # ---------------- HOME ----------------
    
    tabPanel(
      "Home",
      
      fluidPage(
        
        br(),
        h1("SimuLearn"),
        h4("Interactive Platform for Dataset Simulation & ML Analysis"),
        
        fluidRow(
          
          column(
            4,
            
            wellPanel(
              
              h3("Simulate Dataset"),
              p("Generate synthetic regression datasets."),
              
              actionButton(
                "goSim","Open Simulator",
                class="btn-primary btn-lg"
              )
            )
          ),
          
          column(
            4,
            
            wellPanel(
              
              h3("Analyze Dataset"),
              p("Upload dataset and run ML models."),
              
              actionButton(
                "goAna","Open Analyzer",
                class="btn-success btn-lg"
              )
            )
          ),
          
          column(
            4,
            
            wellPanel(
              
              h3("Model Comparison"),
              p("Compare multiple machine learning models."),
              
              actionButton(
                "goComp",
                "Open Comparison Dashboard",
                class = "btn-warning btn-lg"
              )
            )
          )
        )
      )
    ),
    
    # ---------------- SIMULATION ----------------
    
    tabPanel(
      
      "Simulation",
      
      sidebarLayout(
        
        sidebarPanel(
          
          numericInput("n","Number of observations",1000),
          
          selectInput(
            "sim_model","Algorithm",
            
            c(
              "Linear Regression"="linear",
              "Logistic Regression"="logistic",
              "Decision Tree (Regression)"="tree_reg",
              "Decision Tree (Classification)"="tree_clf",
              "Random Forest (Regression)"="rf_reg",
              "Random Forest (Classification)"="rf_clf",
              "Linear Discriminant Analysis"="lda",
              "Quadratic Discriminant Analysis"="qda",
              "Naive Bayes"="nb",
              "Support Vector Machine (Linear)" = "svm_linear",
              "Support Vector Machine (Radial)" = "svm_radial",
              "Boosting (Classification)" = "boost_clf",
              "PCA Simulation" = "pca_sim",
              "Clustering Simulation" = "cluster_sim"
            )
          ),
          
          sliderInput(
            "split_ratio",
            "Train-Test Split (Training %)",
            min = 50,
            max = 90,
            value = 70,
            step = 5
          ),
          
          textInput("vars","Variables","bp,sugar,chol"),
          textInput("means","Means","120,85,190"),
          textInput("sds","SDs","10,8,15"),
          uiOutput("dist_inputs"),
          
          uiOutput("simulation_extra_inputs"),
          
          actionButton(
            "simulate",
            "Simulate Data",
            class="btn-primary"
          )
        ),
        
        mainPanel(
          
          h4("Preview"),
          DTOutput("sim_table"),
          
          br(),
          
          downloadButton(
            "download_sim",
            "Download CSV"
          )
        )
      )
    ),
    
    # ---------------- ANALYSIS ----------------
    
    tabPanel(
      
      "Analysis",
      
      sidebarLayout(
        
        sidebarPanel(
          
          fileInput("file","Upload CSV"),
          
          selectInput(
            "analysis_model",
            "Algorithm",
            
            c(
              "Linear Regression"="linear",
              "Logistic Regression"="logistic",
              "Decision Tree (Regression)"="tree_reg",
              "Decision Tree (Classification)"="tree_clf",
              "Random Forest (Regression)"="rf_reg",
              "Random Forest (Classification)"="rf_clf",
              "Linear Discriminant Analysis"="lda",
              "Quadratic Discriminant Analysis"="qda",
              "Naive Bayes"="nb",
              "Support Vector Machine (Linear)" = "svm_linear",
              "Support Vector Machine (Radial)" = "svm_radial",
              "Boosting (Classification)" = "boost_clf",
              "Principal Component Analysis" = "pca",
              "K-Means Clustering" = "kmeans",
              "Hierarchical Clustering" = "hclust"
            )
          ),
          
          uiOutput("var_select"),
          
          numericInput(
            "cv_folds",
            "Number of CV Folds",
            value = 5,
            min = 2,
            max = 10
          ),
          
          actionButton(
            "run_model",
            "Run Analysis",
            class="btn-success"
          )
        ),
        
        # verbatimTextOutput("split_info"),
        
        mainPanel(
          
          tabsetPanel(
            
            tabPanel(
              "Model Summary",
              verbatimTextOutput("model_summary")
            ),
            
            tabPanel(
              "Diagnostics",
              withSpinner(plotOutput("diag_plots"))
            ),
            
            tabPanel(
              "Decision Tree",
              plotOutput("tree_plot"),
              downloadButton("download_tree","Download Tree")
            ),
            
            tabPanel("CP Plot",
                     plotOutput("cp_plot")
            ),
            
            tabPanel(
              "ROC Curve",
              plotOutput("roc_plot"),
              verbatimTextOutput("conf_matrix")
            ),
            
            tabPanel(
              "RF Prediction Plot",
              plotOutput("rf_pred_plot")
            ),
            
            tabPanel(
              "LDA Decision Boundary",
              plotOutput("lda_plot")
            ),
            
            tabPanel(
              "LDA Projection",
              plotOutput("lda_proj")
            ),
            
            tabPanel(
              "QDA Decision Boundary",
              plotOutput("qda_plot")
            ),
            
            tabPanel(
              "NB Decision Boundary",
              plotOutput("nb_plot")
            ),
            
            tabPanel(
              "SVM Decision Boundary",
              plotOutput("svm_plot")
            ),
            
            tabPanel(
              "PCA Analysis",
              
              br(),
              
              h4("PCA Scree Plot"),
              plotOutput("pca_scree"),
              
              br(),
              
              h4("Eigenvalue Criterion (Kaiser Rule)"),
              tableOutput("eigen_table"),
              
              br(),
              
              verbatimTextOutput("kaiser_output"),
              
              br(),
              
              h4("PCA Biplot"),
              plotOutput("pca_biplot")
            ),
            
            tabPanel(
              "Clustering",
              
              br(),
              
              h4("Elbow Method"),
              plotOutput("elbow_plot"),
              
              br(),
              
              h4("K-Means Clusters"),
              plotOutput("cluster_plot"),
              
              br(),
              
              h4("Hierarchical Clustering Dendrogram"),
              plotOutput("dendrogram_plot")
            ),
            
            tabPanel(
              "Data Explorer",
              
              h4("Dataset Preview"),
              DTOutput("data_preview"),
              
              br(),
              
              h4("Dataset Summary"),
              verbatimTextOutput("data_summary"),
              
              br(),
              
              h4("Correlation Heatmap"),
              plotOutput("corr_plot"),
              
              br(),
              
              downloadButton("download_corr","Download Heatmap")
            ),
            
            
            tabPanel(
              "Feature Importance",
              plotOutput("feature_plot")
            ),
            
            tabPanel(
              "Random Forest Error",
              plotOutput("rf_error_plot")
            ),
            
            tabPanel(
              "Performance Metrics",
              verbatimTextOutput("metrics_output"),
              br(),
              downloadButton("download_metrics","Download Metrics")
            ),
            
            tabPanel(
              "Cross Validation",
              
              br(),
              
              h4("K-Fold Cross Validation Results"),
              
              verbatimTextOutput("cv_results")
            ),
            
            
            tabPanel(
              "Download",
              
              downloadButton("download_results","Download Model Summary"),
              
              br(), br(),
              
              downloadButton("download_plots","Download Diagnostic Plots"),
              
              br(), br(),
              
              downloadButton("download_roc","Download ROC Curve")
            )
          )
          
          
        )
        
      )
      
    ),
    
    # -----------MODEL COMPARISION------------
    
    tabPanel(
      "Model Comparison",
      
      fluidPage(
        
        br(),
        
        h2("Model Comparison Dashboard"),
        p("Select models, compare performance, and get intelligent insights."),
        
        sidebarLayout(
          
          sidebarPanel(
            
            fileInput("comp_file","Upload Dataset"),
            
            uiOutput("comp_var_select"),
            
            checkboxGroupInput(
              "comp_models",
              "Select Models to Compare",
              choices = c(
                "Logistic Regression"="logistic",
                "Decision Tree"="tree",
                "Random Forest"="rf",
                "LDA"="lda",
                "QDA"="qda",
                "Naive Bayes"="nb",
                "SVM Linear"="svm_linear",
                "SVM Radial"="svm_radial",
                "Boosting" = "boost"
              ),
              selected = c("logistic","rf","lda","boost")
            ),
            
            sliderInput(
              "comp_split",
              "Train %",
              min=50, max=90, value=70
            ),
            
            actionButton(
              "run_comp",
              "Run Comparison",
              class="btn-success btn-lg"
            )
          ),
          
          mainPanel(
            
            tabsetPanel(
              
              tabPanel(" Comparison Table",
                       DTOutput("comp_table")),
              tabPanel(
                "ROC Comparison",
                plotOutput("comp_roc_plot", height = "700px")
              ),
              
              tabPanel(" Performance Plot",
                       plotOutput("comp_plot")),
              
              tabPanel(" Best Model",
                       verbatimTextOutput("best_model")),
              
              tabPanel(" Insights",
                       verbatimTextOutput("insights"))
            )
          )
        )
      )
    )
    
  )
  
)


# =====================================================
# SERVER
# =====================================================

server <- function(input, output, session){
  
  output$comp_var_select <- renderUI({
    req(input$comp_file)
    
    df <- read.csv(input$comp_file$datapath)
    cols <- names(df)
    
    tagList(
      selectInput("comp_response","Response",choices=cols),
      selectInput("comp_predictors","Predictors",
                  choices=cols, multiple=TRUE)
    )
  })
  
  observeEvent(input$goSim,{
    updateNavbarPage(session,"main_nav",selected="Simulation")
  })
  
  observeEvent(input$goAna,{
    updateNavbarPage(session,"main_nav",selected="Analysis")
  })
  
  observeEvent(input$goComp,{
    updateNavbarPage(
      session,
      "main_nav",
      selected = "Model Comparison"
    )
  })
  
  output$dist_inputs <- renderUI({
    
    req(input$vars)
    
    vars <- trimws(strsplit(input$vars, ",")[[1]])
    
    tagList(
      lapply(seq_along(vars), function(i){
        
        selectInput(
          inputId = paste0("dist_", i),
          label = paste("Distribution for", vars[i]),
          choices = c(
            "Normal" = "normal",
            "Uniform" = "uniform",
            "Exponential" = "exponential",
            "Poisson" = "poisson",
            "Binomial" = "binomial"
          ),
          selected = "normal"
        )
      })
    )
  })
  
  # ---------------- SIMULATION ----------------
  
  sim_data <- eventReactive(input$simulate,{
    
    withProgress(message="Simulating dataset...",value=0,{
      
      incProgress(0.3,detail="Preparing variables")
      
      dep_var <- trimws(strsplit(input$vars,",")[[1]])
      coeff <- if(input$sim_model %in% c("pca_sim","cluster_sim")){
        rep(1, length(dep_var))
      } else {
        as.numeric(strsplit(input$coeff,",")[[1]])
      }
      means <- as.numeric(strsplit(input$means,",")[[1]])
      sds <- as.numeric(strsplit(input$sds,",")[[1]])
      dists <- sapply(seq_along(dep_var), function(i) {
        input[[paste0("dist_", i)]]
      })
      
      validate(
        need(length(dep_var)==length(coeff),
             "Variables and coefficients must have same length"),
        
        need(length(dep_var)==length(means),
             "Variables and means must match"),
        
        need(length(dep_var)==length(sds),
             "Variables and SDs must match"),
        
        need(length(dep_var)==length(dists),
             "Variables and distributions must match")
      )
      
      incProgress(0.7,detail="Generating dataset")
      
      data <- simulate_data(
        input$n,
        dep_var,
        coeff,
        means,
        sds,
        dists,
        input$intercept,
        input$error_pct,
        input$sim_model
      )
      
      incProgress(1,detail="Simulation complete")
      
      data
    })
  })
  
  
  output$sim_table <- renderDT({
    
    req(sim_data())
    
    datatable(head(sim_data(),20))
    
  })
  
  output$split_info <- renderText({
    
    paste(
      "Training Data:",
      input$split_ratio,"%",
      "| Test Data:",
      100-input$split_ratio,"%"
    )
  })
  
  
  output$download_sim <- downloadHandler(
    
    filename=function(){
      "simulated_dataset.csv"
    },
    
    content=function(file){
      write.csv(sim_data(),file,row.names=FALSE)
    }
  )
  
  observeEvent(sim_data(),{
    
    showNotification(
      "Simulation completed successfully!",
      type="message",
      duration=3
    )
    
  })
  
  
  # ---------------- DATA UPLOAD ----------------
  
  uploaded_data <- reactive({
    
    req(input$file)
    
    read.csv(
      input$file$datapath,
      stringsAsFactors=FALSE
    )
  })
  
  output$data_preview <- renderDT({
    
    req(uploaded_data())
    
    datatable(head(uploaded_data(),20))
  })
  
  # ---------------- VARIABLE SELECTOR ----------------
  output$simulation_extra_inputs <- renderUI({
    
    if(input$sim_model %in% c("pca_sim", "cluster_sim")){
      
      return(NULL)
      
    } else {
      
      tagList(
        
        textInput(
          "coeff",
          "Coefficients",
          "2,3,4"
        ),
        
        numericInput(
          "intercept",
          "Intercept",
          5
        ),
        
        numericInput(
          "error_pct",
          "Error Percentage (%)",
          value = 10,
          min = 0,
          max = 100
        )
      )
    }
  })
  
  output$var_select <- renderUI({
    
    req(uploaded_data())
    
    cols <- names(uploaded_data())
    
    if(input$analysis_model %in% c("pca","kmeans")){
      
      tagList(
        
        selectInput(
          "predictors",
          "Variables",
          choices = cols,
          multiple = TRUE
        )
      )
      
    } else {
      
      tagList(
        
        selectInput(
          "response",
          "Response Variable",
          choices = cols
        ),
        
        selectInput(
          "predictors",
          "Predictor Variables",
          choices = cols,
          multiple = TRUE
        )
      )
    }
  })
  
  # ---------------- CLEAN DATA ----------------
  
  analysis_data <- reactive({
    
    req(uploaded_data())
    
    df <- uploaded_data()
    
    df <- na.omit(df)
    
    if(input$analysis_model %in% c("logistic","lda")){
      
      if(length(unique(df[[input$response]])) > 2){
        
        med <- median(df[[input$response]])
        
        df[[input$response]] <- ifelse(
          df[[input$response]] > med,
          1,
          0
        )
      }
    }
    
    df
  })
  
  # ---------------- PCA DATA ----------------
  
  pca_data <- reactive({
    
    req(uploaded_data())
    
    df <- uploaded_data()
    
    num_df <- df[sapply(df, is.numeric)]
    
    validate(
      need(ncol(num_df) >= 2,
           "Need at least 2 numeric columns for PCA")
    )
    
    prcomp(num_df, scale. = TRUE)
    
  })
  
  # ---------------- K-MEANS CLUSTERING ----------------
  
  cluster_data <- reactive({
    
    req(uploaded_data())
    
    df <- uploaded_data()
    
    num_df <- df[sapply(df, is.numeric)]
    
    validate(
      need(ncol(num_df) >= 2,
           "Need at least 2 numeric columns for clustering")
    )
    
    scale(num_df)
    
  })
  
  # ---------------- HIERARCHICAL CLUSTERING ----------------
  
  hc_model <- reactive({
    
    req(cluster_data())
    
    df <- cluster_data()
    
    dist_matrix <- dist(df)
    
    hclust(
      dist_matrix,
      method = "ward.D2"
    )
  })
  
  split_data <- reactive({
    
    req(analysis_data())
    
    df <- analysis_data()
    
    set.seed(123)
    
    train_size <- floor(
      (input$split_ratio/100) * nrow(df)
    )
    
    train_index <- sample(
      1:nrow(df),
      train_size
    )
    
    list(
      train = df[train_index,],
      test = df[-train_index,]
    )
  })
  
  
  
  
  # ---------------- MODEL FIT ----------------
  
  model_fit <- eventReactive(input$run_model,{
    
    withProgress(message="Running analysis...",value=0,{
      
      incProgress(0.3,detail="Preparing dataset")
      
      data_split <- split_data()
      
      train_df <- data_split$train
      test_df <- data_split$test
      
      # Ensure classification response is factor
      if(input$analysis_model %in% c("tree_clf","rf_clf","lda","qda","nb","svm_linear","svm_radial")){
        train_df[[input$response]] <- as.factor(train_df[[input$response]])
        test_df[[input$response]]  <- as.factor(test_df[[input$response]])
      }
      
      validate(
        need(length(input$predictors)>0,
             "Please select predictors")
      )
      
      form <- as.formula(
        paste(
          input$response,
          "~",
          paste(input$predictors,collapse="+")
        )
      )
      
      incProgress(0.7,detail="Fitting model")
      
      # Ensure classification responses are factor
      if(input$analysis_model %in% c("tree_clf","rf_clf")){
        train_df[[input$response]] <- as.factor(train_df[[input$response]])
      }
      
      model <- switch( 
        
        input$analysis_model,
        
        "linear" =
          lm(form,data=train_df),
        
        "logistic" =
          glm(form,data=train_df,family=binomial),
        
        "tree_reg" =
          rpart(form,data=train_df,method="anova",
                control = rpart.control(
                  cp = 0.0005,
                  minsplit = 5,
                  maxdepth = 12
                )),
        
        "tree_clf" =
          rpart(form,data=train_df,method="class",
                control = rpart.control(
                  cp = 0.0005,
                  minsplit = 5,
                  maxdepth = 12
                )),
        
        "rf_reg" =
          randomForest(
            form,
            data=train_df,
            ntree=200,
            importance=TRUE,
            keep.forest=TRUE
          ),
        
        "rf_clf" =
          randomForest(
            form,
            data=train_df,
            ntree=200,
            importance=TRUE,
            keep.forest=TRUE
          ),
        
        "boost_clf" =
          gbm(
            form,
            data = train_df,
            distribution = "bernoulli",
            n.trees = 100,
            interaction.depth = 3,
            shrinkage = 0.05,
            verbose = FALSE
          ),
        
        "lda" =
          lda(form, data=train_df),
        
        "qda" =
          qda(form, data=train_df),
        
        "nb" =
          naiveBayes(form, data=train_df),
        
        "svm_linear" =
          svm(form, data=train_df, kernel="linear", probability=TRUE),
        
        "svm_radial" =
          svm(form, data=train_df, kernel="radial", probability=TRUE),
        
        "pca" =
          prcomp(
            train_df[, input$predictors],
            scale. = TRUE
          ),
        
        "kmeans" =
          kmeans(
            train_df[, input$predictors],
            centers = 3,
            nstart = 25
          ),
        
        "hclust" =
          hclust(
            dist(train_df[, input$predictors]),
            method = "ward.D2"
          )
      )
      
      incProgress(1,detail="Analysis complete")
      
      model
    })
  })
  
  compare <- eventReactive(input$run_comp,{
    
    req(input$comp_file, input$comp_models)
    
    df <- read.csv(input$comp_file$datapath)
    df <- na.omit(df)
    
    df[[input$comp_response]] <- as.factor(df[[input$comp_response]])
    
    set.seed(123)
    
    train_size <- floor(input$comp_split/100 * nrow(df))
    train_index <- sample(1:nrow(df), train_size)
    
    train_df <- df[train_index,]
    test_df  <- df[-train_index,]
    
    form <- as.formula(
      paste(input$comp_response,"~",
            paste(input$comp_predictors, collapse="+"))
    )
    
    results <- data.frame()
    
    for(m in input$comp_models){
      
      model <- tryCatch({
        
        switch(m,
               "logistic" = glm(form,data=train_df,family=binomial),
               "tree" = rpart(form,data=train_df,method="class"),
               "rf" = randomForest(form,data=train_df,ntree=100),
               "lda" = lda(form,data=train_df),
               "qda" = qda(form,data=train_df),
               "nb" = naiveBayes(form,data=train_df),
               "svm_linear" = svm(form,data=train_df,kernel="linear",probability=TRUE),
               "svm_radial" = svm(form,data=train_df,kernel="radial",probability=TRUE),
               "boost" = gbm(
                 form,
                 data = train_df,
                 distribution = "bernoulli",
                 n.trees = 100,
                 interaction.depth = 3,
                 shrinkage = 0.05,
                 verbose = FALSE
               )
        )
        
      }, error=function(e) return(NULL))
      
      if(is.null(model)) next
      
      probs <- tryCatch({
        
        switch(m,
               "logistic" = predict(model,test_df,type="response"),
               "tree" = predict(model,test_df,type="prob")[,2],
               "rf" = predict(model,test_df,type="prob")[,2],
               "lda" = predict(model,test_df)$posterior[,2],
               "qda" = predict(model,test_df)$posterior[,2],
               "nb" = predict(model,test_df,type="raw")[,2],
               "svm_linear" = attr(predict(model,test_df,probability=TRUE),"probabilities")[,2],
               "svm_radial" = attr(predict(model,test_df,probability=TRUE),"probabilities")[,2],
               "boost" = predict(
                 model,
                 test_df,
                 n.trees = 100,
                 type = "response"
               )
        )
        
      }, error=function(e) return(NULL))
      
      if(is.null(probs)) next
      
      pred <- ifelse(probs>0.5,1,0)
      actual <- as.numeric(as.character(test_df[[input$comp_response]]))
      
      cm <- table(factor(pred,levels=c(0,1)),
                  factor(actual,levels=c(0,1)))
      
      acc <- sum(diag(cm))/sum(cm)
      prec <- ifelse(sum(cm[2,])>0, cm[2,2]/sum(cm[2,]), NA)
      rec <- ifelse(sum(cm[,2])>0, cm[2,2]/sum(cm[,2]), NA)
      
      f1 <- ifelse(is.na(prec)|is.na(rec)|(prec+rec)==0,
                   NA, 2*(prec*rec)/(prec+rec))
      
      auc_val <- tryCatch(as.numeric(auc(roc(actual,probs))), error=function(e) NA)
      
      results <- rbind(results, data.frame(
        Model=m,
        Accuracy=acc,
        Precision=prec,
        Recall=rec,
        F1=f1,
        AUC=auc_val
      ))
    }
    
    results
  })
  
  observeEvent(model_fit(),{
    
    showNotification(
      "Model analysis completed!",
      type="message",
      duration=3
    )
    
  })
  
  output$feature_plot <- renderPlot({
    
    req(model_fit())
    
    model <- model_fit()
    
    if(input$analysis_model %in% c("tree_reg","tree_clf")){
      
      importance <- model$variable.importance
      
      if(is.null(importance)){
        plot.new()
        text(0.5,0.5,"No feature importance available",cex=1.4)
        return()
      }
      
      barplot(
        importance,
        col="steelblue",
        main="Decision Tree Feature Importance",
        ylab="Importance",
        las=2
      )
      
    }
    
    else if(input$analysis_model %in% c("rf_reg","rf_clf")){
      
      varImpPlot(
        model,
        main="Random Forest Variable Importance"
      ) 
      
    }
    
    else if(input$analysis_model=="svm_linear" || input$analysis_model=="svm_radial"){
      
      pred_obj <- predict(model, test_df, probability=TRUE)
      
      probs <- attr(pred_obj, "probabilities")[,2]
      
      pred <- ifelse(probs > 0.5, 1, 0)
    }
    
    else if(input$analysis_model == "boost_clf"){
      
      summary(model_fit())
    }
    
    else{
      
      plot.new()
      text(
        0.5,0.5,
        "Feature importance available only for Tree and Random Forest models",
        cex=1.3
      )
      
    }
  })
  
  
  #----------PREDICTIONS---------
  
  predictions <- reactive({
    
    req(model_fit())
    
    data_split <- split_data()
    test_df <- data_split$test
    model <- model_fit()
    
    if(input$analysis_model=="logistic"){
      
      probs <- predict(model,test_df,type="response")
      pred <- ifelse(probs>0.5,1,0)
      
    }
    
    else if(input$analysis_model=="tree_clf"){
      
      probs <- predict(model,test_df,type="prob")
      
      if(is.matrix(probs) || is.data.frame(probs)){
        probs <- probs[,2]
      }
      pred <- ifelse(probs>0.5,1,0)
      
    }
    
    else if(input$analysis_model=="rf_clf"){
      
      probs <- predict(model,test_df,type="prob")
      
      if(is.matrix(probs) || is.data.frame(probs)){
        probs <- probs[,2]
      }
      
      pred <- ifelse(probs>0.5,1,0)
      
    }
    
    else if(input$analysis_model=="lda"){
      
      pred_obj <- predict(model,test_df)
      
      probs <- pred_obj$posterior[,2]
      pred <- ifelse(probs > 0.5,1,0)
    }
    
    else if(input$analysis_model=="qda"){
      
      pred_obj <- predict(model, test_df)
      
      probs <- pred_obj$posterior[,2]
      
      pred <- ifelse(probs > 0.5, 1, 0)
    }
    
    else if(input$analysis_model %in% c("svm_linear","svm_radial")){
      
      pred_obj <- predict(model,test_df, probability=TRUE)
      
      probs_attr <- attr(pred_obj, "probabilities")
      
      if(is.null(probs_attr)){
        return(NULL)
      }
      
      probs <- probs_attr[,2]
      
      pred <- ifelse(probs > 0.5, 1, 0)
    }
    
    else if(input$analysis_model=="nb"){
      
      probs <- predict(model,test_df,type="raw")[,2]
      
      pred <- ifelse(probs > 0.5, 1, 0)
    }
    
    else if(input$analysis_model == "boost_clf"){
      
      probs <- predict(
        model,
        test_df,
        n.trees = 100,
        type = "response"
      )
      
      pred <- ifelse(probs > 0.5, 1, 0)
    }
    
    else{
      return(NULL)
    }
    
    list(
      pred = as.numeric(pred),
      probs = as.numeric(probs),
      actual = as.numeric(test_df[[input$response]])
    )
  })
  
  #---------PREDICTED VS ACTUAL PLOT-------
  
  output$rf_pred_plot <- renderPlot({
    
    req(model_fit())
    
    if(input$analysis_model!="rf_reg"){
      
      plot.new()
      text(
        0.5,0.5,
        "Prediction plot available only for RF Regression",
        cex=1.4
      )
      
      return()
    }
    
    data_split <- split_data()
    
    test_df <- data_split$test
    
    model <- model_fit()
    
    pred <- predict(model,newdata=test_df)
    
    actual <- test_df[[input$response]]
    
    plot(
      actual,
      pred,
      pch=19,
      col="darkgreen",
      xlab="Actual",
      ylab="Predicted",
      main="Random Forest Predictions"
    )
    
    abline(0,1,col="red",lwd=2)
    
  })
  
  # ---------------- CROSS VALIDATION ----------------
  
  cv_results <- reactive({
    
    req(analysis_data())
    
    validate(
      need(
        input$analysis_model %in% c(
          "logistic",
          "tree_clf",
          "rf_clf",
          "lda",
          "qda",
          "nb",
          "svm_linear",
          "svm_radial"
        ),
        "Cross validation available only for classification models"
      )
    )
    
    df <- analysis_data()
    
    df[[input$response]] <- as.factor(df[[input$response]])
    
    form <- as.formula(
      paste(
        input$response,
        "~",
        paste(input$predictors, collapse = "+")
      )
    )
    
    ctrl <- trainControl(
      method = "cv",
      number = input$cv_folds
    )
    
    method_used <- switch(
      input$analysis_model,
      
      "logistic" = "glm",
      "tree_clf" = "rpart",
      "rf_clf" = "rf",
      "lda" = "lda",
      "qda" = "qda",
      "nb" = "nb",
      "svm_linear" = "svmLinear",
      "svm_radial" = "svmRadial"
    )
    
    model_cv <- train(
      form,
      data = df,
      method = method_used,
      trControl = ctrl
    )
    
    model_cv
  })
  
  #---------METRICS-----------
  
  metrics <- reactive({
    
    req(predictions())
    
    pred_data <- predictions()
    
    pred <- pred_data$pred
    actual <- pred_data$actual
    
    
    
    cm <- table(factor(pred,levels=c(0,1)),
                factor(actual,levels=c(0,1)))
    
    accuracy <- sum(diag(cm))/sum(cm)
    
    precision <- ifelse(sum(cm[2,])>0, cm[2,2]/sum(cm[2,]), NA)
    
    recall <- ifelse(sum(cm[,2])>0, cm[2,2]/sum(cm[,2]), NA)
    
    f1 <- ifelse(is.na(precision) | is.na(recall) | (precision+recall)==0,
                 NA,
                 2*(precision*recall)/(precision+recall))
    
    
    
    roc_obj <- pROC::roc(actual,pred_data$probs)
    
    auc_val <- pROC::auc(roc_obj)
    
    data.frame(
      Accuracy = accuracy,
      Precision = precision,
      Recall = recall,
      F1_Score = f1,
      AUC = auc_val
    )
  })
  
  #   output$split_info <- renderPrint({
  # 
  #   data_split <- split_data()
  # 
  #   train_df <- data_split$train
  #   test_df <- data_split$test
  # 
  #   cat("Training observations :", nrow(train_df), "\n")
  #   cat("Testing observations  :", nrow(test_df))
  # 
  # })
  
  output$metrics_output <- renderPrint({
    
    if(!(input$analysis_model %in% c("logistic","tree_clf","rf_clf","lda","qda","nb","svm_linear","svm_radial","boost_clf"))){
      
      cat("Performance metrics available only for classification models")
      
      return()
    }
    
    print(metrics())
  })
  
  output$cv_results <- renderPrint({
    
    req(cv_results())
    
    print(cv_results())
  })
  
  output$data_summary <- renderPrint({
    
    req(uploaded_data())
    
    summary(uploaded_data())
    
  })
  
  output$pca_scree <- renderPlot({
    
    req(pca_data())
    
    pca <- pca_data()
    
    var_explained <- pca$sdev^2 / sum(pca$sdev^2)
    
    eigenvalues <- pca$sdev^2
    
    plot(
      eigenvalues,
      type = "b",
      pch = 19,
      xlab = "Principal Component",
      ylab = "Eigenvalue",
      main = "Scree Plot with Kaiser Criterion"
    )
    
    abline(
      h = 1,
      col = "red",
      lty = 2,
      lwd = 2
    )
  })
  
  output$eigen_table <- renderTable({
    
    req(pca_data())
    
    pca <- pca_data()
    
    eigenvalues <- pca$sdev^2
    
    data.frame(
      Component = paste0("PC", 1:length(eigenvalues)),
      Eigenvalue = round(eigenvalues, 3),
      Retain = ifelse(eigenvalues > 1, "Yes", "No")
    )
  })
  
  output$kaiser_output <- renderText({
    
    req(pca_data())
    
    pca <- pca_data()
    
    eigenvalues <- pca$sdev^2
    
    retained <- sum(eigenvalues > 1)
    
    paste(
      "According to Kaiser Criterion, retain",
      retained,
      "principal components (Eigenvalue > 1)."
    )
  })
  
  output$pca_biplot <- renderPlot({
    
    req(pca_data())
    
    biplot(
      pca_data(),
      scale = 0,
      cex = 0.7
    )
  })
  
  output$elbow_plot <- renderPlot({
    
    req(cluster_data())
    
    df <- cluster_data()
    
    wss <- sapply(1:10, function(k) {
      kmeans(df, centers = k, nstart = 10)$tot.withinss
    })
    
    plot(
      1:10,
      wss,
      type = "b",
      pch = 19,
      xlab = "Number of Clusters",
      ylab = "Within-cluster Sum of Squares",
      main = "Elbow Method"
    )
  })
  
  output$cluster_plot <- renderPlot({
    
    req(cluster_data())
    
    df <- cluster_data()
    
    km <- kmeans(df, centers = 3, nstart = 25)
    
    plot(
      df[,1:2],
      col = km$cluster,
      pch = 19,
      xlab = colnames(df)[1],
      ylab = colnames(df)[2],
      main = "K-Means Clustering"
    )
    
    points(
      km$centers[,1:2],
      pch = 8,
      cex = 2,
      lwd = 3
    )
  })
  
  output$dendrogram_plot <- renderPlot({
    
    req(hc_model())
    
    plot(
      hc_model(),
      main = "Hierarchical Clustering Dendrogram",
      xlab = "",
      sub = "",
      cex = 0.7
    )
    
    rect.hclust(
      hc_model(),
      k = 3,
      border = 2:4
    )
  })
  
  output$corr_plot <- renderPlot({
    
    req(uploaded_data())
    
    df <- uploaded_data()
    
    # Select only numeric columns
    num_df <- df[sapply(df,is.numeric)]
    
    if(ncol(num_df) < 2){
      
      plot.new()
      text(
        0.5,0.5,
        "Not enough numeric variables for correlation",
        cex=1.4
      )
      
      return()
    }
    
    corr_matrix <- cor(num_df,use="complete.obs")
    
    heatmap(
      corr_matrix,
      Colv = NA,
      Rowv = NA,
      col = colorRampPalette(c("blue","white","red"))(20),
      scale = "none",
      margins = c(8,8),
      main = "Correlation Heatmap"
    )
  })
  
  
  
  # ---------------- SUMMARY ----------------
  
  output$model_summary <- renderPrint({
    
    req(model_fit())
    
    if(input$analysis_model %in% c("kmeans", "hclust")){
      
      print(model_fit())
      
    } else {
      
      summary(model_fit())
    }
  })
  
  # -------------LDA PLOT--------------
  
  output$lda_plot <- renderPlot({
    
    req(model_fit())
    
    if(input$analysis_model != "lda"){
      
      plot.new()
      text(0.5,0.5,"LDA plot available only for LDA model",cex=1.4)
      return()
    }
    
    data_split <- split_data()
    train_df <- data_split$train
    
    model <- model_fit()
    
    # Only works for 2 predictors
    if(length(input$predictors) != 2){
      
      plot.new()
      text(0.5,0.5,"Select exactly 2 predictors for decision boundary",cex=1.3)
      return()
    }
    
    x1 <- input$predictors[1]
    x2 <- input$predictors[2]
    
    # Create grid
    grid_x <- seq(min(train_df[[x1]]), max(train_df[[x1]]), length=100)
    grid_y <- seq(min(train_df[[x2]]), max(train_df[[x2]]), length=100)
    
    grid <- expand.grid(grid_x, grid_y)
    colnames(grid) <- c(x1, x2)
    
    # Predict
    pred <- predict(model, grid)
    
    z <- matrix(pred$posterior[,2], 100, 100)
    
    # Draw probability surface
    filled.contour(
      grid_x, grid_y, z,
      color.palette = colorRampPalette(c("lightblue","white","pink")),
      xlab = x1,
      ylab = x2,
      main = "LDA Decision Boundary",
      
      plot.axes = {
        
        axis(1); axis(2)
        
        # Add decision boundary line (IMPORTANT)
        contour(
          grid_x, grid_y, z,
          levels = 0.5,
          add = TRUE,
          lwd = 3,
          col = "black"
        )
        
        # Add data points
        points(
          train_df[[x1]],
          train_df[[x2]],
          pch = 19,
          col = ifelse(train_df[[input$response]] == 1, "red", "blue")
        )
        
        legend(
          "topright",
          legend = c("Class 0","Class 1"),
          col = c("blue","red"),
          pch = 19,
          bty = "n"
        )
      }
    )
  })
  
  # -------------LDA PROJECTION--------------
  
  output$lda_proj <- renderPlot({
    
    req(model_fit())
    
    if(input$analysis_model != "lda") return()
    
    model <- model_fit()
    data_split <- split_data()
    train_df <- data_split$train
    
    pred <- predict(model, train_df)
    
    plot(
      pred$x[,1],
      col = as.numeric(as.factor(train_df[[input$response]])),
      pch = sample(c(16,17,18), nrow(train_df), replace=TRUE),
      main="LDA Projection (LD1)",
      xlab="LD1"
    )
  })
  
  # -------------QDA PLOT--------------
  
  output$qda_plot <- renderPlot({
    
    req(model_fit())
    
    if(input$analysis_model != "qda"){
      
      plot.new()
      text(0.5,0.5,"QDA plot available only for QDA model",cex=1.4)
      return()
    }
    
    if(length(input$predictors) != 2){
      
      plot.new()
      text(0.5,0.5,"Select exactly 2 predictors",cex=1.3)
      return()
    }
    
    data_split <- split_data()
    train_df <- data_split$train
    model <- model_fit()
    
    x1 <- input$predictors[1]
    x2 <- input$predictors[2]
    
    grid_x <- seq(min(train_df[[x1]]), max(train_df[[x1]]), length=100)
    grid_y <- seq(min(train_df[[x2]]), max(train_df[[x2]]), length=100)
    
    grid <- expand.grid(grid_x, grid_y)
    colnames(grid) <- c(x1, x2)
    
    pred <- predict(model, grid)
    
    z <- matrix(pred$posterior[,2], 100, 100)
    
    filled.contour(
      grid_x, grid_y, z,
      color.palette = colorRampPalette(c("lightblue","white","pink")),
      xlab = x1,
      ylab = x2,
      main = "QDA Decision Boundary",
      
      plot.axes = {
        
        axis(1); axis(2)
        
        contour(
          grid_x, grid_y, z,
          levels = 0.5,
          add = TRUE,
          col = "black",
          lwd = 3
        )
        
        points(
          train_df[[x1]],
          train_df[[x2]],
          col = ifelse(train_df[[input$response]] == 1, "red", "blue"),
          pch = 19
        )
        
        legend(
          "topright",
          legend = c("Class 0","Class 1"),
          col = c("blue","red"),
          pch = 19,
          bty = "n"
        )
      }
    )
  })
  
  
  # ---------------- NB PLOT -----------------
  
  output$nb_plot <- renderPlot({
    
    req(model_fit())
    
    if(input$analysis_model != "nb"){
      
      plot.new()
      text(0.5,0.5,"NB plot available only for Naive Bayes",cex=1.4)
      return()
    }
    
    if(length(input$predictors) != 2){
      
      plot.new()
      text(0.5,0.5,"Select exactly 2 predictors",cex=1.3)
      return()
    }
    
    data_split <- split_data()
    train_df <- data_split$train
    model <- model_fit()
    
    x1 <- input$predictors[1]
    x2 <- input$predictors[2]
    
    grid_x <- seq(min(train_df[[x1]]), max(train_df[[x1]]), length=100)
    grid_y <- seq(min(train_df[[x2]]), max(train_df[[x2]]), length=100)
    
    grid <- expand.grid(grid_x, grid_y)
    colnames(grid) <- c(x1, x2)
    
    pred <- predict(model, grid, type="raw")
    
    z <- matrix(pred[,2], 100, 100)
    
    filled.contour(
      grid_x, grid_y, z,
      color.palette = colorRampPalette(c("lightblue","white","pink")),
      xlab = x1,
      ylab = x2,
      main = "Naive Bayes Decision Boundary",
      
      plot.axes = {
        
        axis(1); axis(2)
        
        contour(
          grid_x, grid_y, z,
          levels = 0.5,
          add = TRUE,
          col = "black",
          lwd = 3
        )
        
        points(
          train_df[[x1]],
          train_df[[x2]],
          col = ifelse(train_df[[input$response]] == 1, "red", "blue"),
          pch = 19
        )
        
        legend(
          "topright",
          legend = c("Class 0","Class 1"),
          col = c("blue","red"),
          pch = 19,
          bty = "n"
        )
      }
    )
  })
  
  
  # -------------------SVM---------------------
  
  output$svm_plot <- renderPlot({
    
    req(model_fit())
    
    if(!(input$analysis_model %in% c("svm_linear","svm_radial"))){
      plot.new()
      text(0.5,0.5,"Plot available only for SVM",cex=1.4)
      return()
    }
    
    if(length(input$predictors) != 2){
      plot.new()
      text(0.5,0.5,"Select exactly 2 predictors",cex=1.3)
      return()
    }
    
    data_split <- split_data()
    train_df <- data_split$train
    
    x1 <- input$predictors[1]
    x2 <- input$predictors[2]
    
    x_seq <- seq(min(train_df[[x1]]), max(train_df[[x1]]), length.out=150)
    y_seq <- seq(min(train_df[[x2]]), max(train_df[[x2]]), length.out=150)
    
    grid <- expand.grid(x_seq, y_seq)
    colnames(grid) <- c(x1, x2)
    
    model <- model_fit()
    
    pred <- predict(model, grid, probability = TRUE)
    
    probs_attr <- attr(pred, "probabilities")
    
    if(is.null(probs_attr)){
      plot.new()
      text(0.5,0.5,"SVM probabilities not available.\nMake sure response is factor.",cex=1.3)
      return()
    }
    
    prob <- probs_attr[,2]
    
    z <- matrix(prob, length(x_seq), length(y_seq))
    
    image(
      x_seq, y_seq, z,
      col = colorRampPalette(c("lightblue","pink"))(100),
      xlab = x1, ylab = x2,
      main = "SVM Decision Boundary"
    )
    
    contour(
      x_seq, y_seq, z,
      levels = 0.5,
      add = TRUE,
      col = "black",
      lwd = 3
    )
    
    points(
      train_df[[x1]],
      train_df[[x2]],
      col = as.numeric(as.factor(train_df[[input$response]])),
      pch = 19
    )
    
    legend(
      "topright",
      legend = c("Class 0", "Class 1"),
      col = c(1, 2),
      pch = 19,
      bty = "n"
    )
    
  })
  
  # ---------------- DIAGNOSTICS ----------------
  
  output$diag_plots <- renderPlot({
    
    req(model_fit())
    
    model <- model_fit()
    
    if(input$analysis_model=="linear"){
      
      par(mfrow=c(2,2))
      plot(model)
      
    } else if(input$analysis_model=="logistic"){
      
      par(mfrow=c(2,2))
      
      # 1 Residuals vs Fitted
      plot(
        fitted(model),
        residuals(model,type="deviance"),
        pch=19,
        main="Residuals vs Fitted",
        xlab="Fitted Values",
        ylab="Deviance Residuals"
      )
      
      # 2 QQ Plot
      qqnorm(residuals(model,type="deviance"),
             main="Normal Q-Q")
      qqline(residuals(model,type="deviance"))
      
      # 3 Cook's Distance
      plot(
        cooks.distance(model),
        type="h",
        main="Cook's Distance",
        ylab="Distance"
      )
      
      # 4 Leverage
      plot(
        hatvalues(model),
        type="h",
        main="Leverage",
        ylab="Hat Values"
      )
      
      
      
    } else {
      
      plot.new()
      
      text(
        0.5,0.5,
        "Diagnostics not available for Trees",
        cex=1.4
      )
    }
  })
  
  # ---------------- TREE PLOT ----------------
  
  output$tree_plot <- renderPlot({
    
    req(model_fit())
    
    if(!(input$analysis_model %in% c("tree_reg","tree_clf"))){
      
      plot.new()
      text(
        0.5,0.5,
        "Tree plot only for Decision Tree models",
        cex=1.4
      )
      
      return()
    }
    
    if(input$analysis_model %in% c("rf_reg","rf_clf")){
      plot.new()
      text(0.5,0.5,"Random Forest contains many trees. Single tree cannot be displayed.",cex=1.3)
      return()
    }
    
    if(input$analysis_model=="tree_clf"){
      
      rpart.plot(
        model_fit(),
        type = 2,
        extra = 104,
        fallen.leaves = TRUE,
        cex = 0.6,
        tweak = 1.2
      )
      
    }
    
    if(input$analysis_model=="tree_reg"){
      
      rpart.plot(
        model_fit(),
        type = 2,
        extra = 101,
        fallen.leaves = TRUE,
        cex = 0.6,
        tweak = 1.2,
        box.palette = "Blues"
      )
      
    }
  })
  
  # ---------------- CP PLOT ----------------
  
  output$cp_plot <- renderPlot({
    
    req(model_fit())
    
    if(!(input$analysis_model %in% c("tree_reg","tree_clf"))){
      
      plot.new()
      
      text(
        0.5,0.5,
        "CP Plot available only for Decision Tree models",
        cex=1.4
      )
      
      return()
    }
    
    plotcp(model_fit())
    
  })
  
  # -------OOB ERROR PLOT---------------
  
  output$rf_error_plot <- renderPlot({
    
    req(model_fit())
    
    if(!(input$analysis_model %in% c("rf_reg","rf_clf"))){
      
      plot.new()
      text(
        0.5,0.5,
        "OOB Error plot available only for Random Forest models",
        cex=1.4
      )
      
      return()
    }
    
    model <- model_fit()
    
    plot(model,
         main="Random Forest OOB Error vs Number of Trees")
    
  })
  
  # ---------------- ROC ----------------
  
  output$roc_plot <- renderPlot({
    
    req(model_fit())
    
    if(!(input$analysis_model %in% c("logistic","tree_clf","rf_clf","lda","qda","nb","svm_linear","svm_radial","boost_clf"))){
      
      plot.new()
      
      text(
        0.5,0.5,
        "ROC available only for classification models",
        cex=1.4
      )
      
      return()
    }
    
    df <- analysis_data()
    model <- model_fit()
    
    data_split <- split_data()
    
    test_df <- data_split$test
    
    actual <- test_df[[input$response]]
    
    if(input$analysis_model=="logistic"){
      probs <- predict(model, newdata = test_df,type="response")
    }
    
    if(input$analysis_model=="tree_clf"){
      probs <- predict(model,newdata = test_df,type="prob")[,2]
    }
    
    if(input$analysis_model=="rf_clf"){
      probs <- predict(model,newdata=test_df,type="prob")[,2]
    }
    
    if(input$analysis_model=="lda"){
      probs <- predict(model, newdata=test_df)$posterior[,2]
    }
    
    if(input$analysis_model=="qda"){
      probs <- predict(model, newdata=test_df)$posterior[,2]
    }
    
    if(input$analysis_model=="nb"){
      probs <- predict(model, newdata=test_df, type="raw")[,2]
    }
    
    if(input$analysis_model=="boost_clf"){
      
      probs <- predict(
        model,
        newdata = test_df,
        n.trees = 100,
        type = "response"
      )
    }
    
    if(input$analysis_model %in% c("svm_linear","svm_radial")){
      
      pred_obj <- predict(model, newdata = test_df, probability = TRUE)
      
      probs_attr <- attr(pred_obj, "probabilities")
      
      if(is.null(probs_attr)){
        plot.new()
        text(0.5,0.5,"SVM probabilities not available",cex=1.3)
        return()
      }
      
      probs <- probs_attr[,2]
    }
    
    roc_obj <- roc(actual, probs)
    
    auc_val <- auc(roc_obj)
    
    plot(
      roc_obj,
      lwd = 3,
      main = paste("ROC Curve (AUC =", round(auc_val,3),")")
    )
    
    legend(
      "bottomright",
      legend = paste("AUC =", round(auc_val,3)),
      bty="n"
    )
    
  })
  
  # ---------------- CONFUSION MATRIX ----------------
  
  output$conf_matrix <- renderPrint({
    
    req(model_fit())
    
    if(!(input$analysis_model %in% c("logistic","tree_clf","rf_clf","lda","qda","nb","svm_linear","svm_radial","boost_clf"))) return()
    
    df <- analysis_data()
    
    data_split <- split_data()
    
    test_df <- data_split$test
    
    model <- model_fit()
    
    if(input$analysis_model=="logistic"){
      
      pred <- ifelse(
        predict(model,newdata=test_df,type="response")>0.5,
        1,
        0
      )
    }
    
    if(input$analysis_model=="tree_clf"){
      
      pred <- predict(model,newdata=test_df,type="class")
    }
    
    if(input$analysis_model=="rf_clf"){
      
      pred <- predict(model,newdata=test_df,type="response")
      
    }
    
    if(input$analysis_model=="lda"){
      pred <- predict(model, newdata=test_df)$class
    }
    
    if(input$analysis_model=="qda"){
      pred <- predict(model, newdata=test_df)$class
    }
    
    if(input$analysis_model=="nb"){
      pred <- predict(model, newdata=test_df)
    }
    
    if(input$analysis_model %in% c("svm_linear","svm_radial")){
      pred <- predict(model, newdata=test_df)
    }
    
    table(
      Predicted=pred,
      Actual=test_df[[input$response]] 
    )
    
  })
  
  # ------------COMPARISION TABLE -------
  
  output$comp_table <- renderDT({
    req(compare())
    datatable(compare(), rownames=FALSE)
  })
  
  # -----------COMPARISION PLOT ---------
  
  output$comp_plot <- renderPlot({
    
    df <- compare()
    
    barplot(
      df$AUC,
      names.arg=df$Model,
      col="steelblue",
      main="AUC Comparison",
      las=2
    )
  })
  
  # ---------BEST MODEL ----------
  
  output$best_model <- renderPrint({
    
    df <- compare()
    
    best <- df[which.max(df$AUC),]
    
    cat("Best Model:\n")
    print(best)
  })
  
  # --------INSIGHTS --------------
  
  output$insights <- renderPrint({
    
    df <- compare()
    
    best <- df[which.max(df$AUC),]
    
    cat("Insights:\n\n")
    
    cat(" Best performing model is:", best$Model, "\n")
    cat(" It achieved highest AUC of:", round(best$AUC,3), "\n\n")
    
    if(best$Model %in% c("qda","svm_radial")){
      cat("Data likely has NONLINEAR boundaries.\n")
    }
    
    if(best$Model %in% c("lda","logistic")){
      cat("Data is mostly LINEARLY separable.\n")
    }
    
    if(best$Model=="nb"){
      cat("Features seem INDEPENDENT.\n")
    }  
    
    if(best$Model=="rf"){
      cat("Complex interactions captured well.\n") 
    }
    
    cat("\n Suggestion:\n")
    cat("Try tuning hyperparameters for further improvement.") 
  })
  
  # --------ROC Comparison----------
  
  
  
  output$comp_roc_plot <- renderPlot({
    
    req(compare(), input$comp_models)
    
    df <- read.csv(input$comp_file$datapath)
    df <- na.omit(df)
    
    df[[input$comp_response]] <- as.factor(df[[input$comp_response]])
    
    set.seed(123)
    
    train_size <- floor(input$comp_split/100 * nrow(df))
    train_index <- sample(1:nrow(df), train_size)
    
    train_df <- df[train_index, ]
    test_df  <- df[-train_index, ]
    
    form <- as.formula(
      paste(
        input$comp_response, "~",
        paste(input$comp_predictors, collapse = "+")
      )
    )
    
    plot(
      c(0,1), c(0,1),
      type = "n",
      xlab = "False Positive Rate",
      ylab = "True Positive Rate",
      main = "ROC Curve Comparison"
    )
    
    abline(0,1,lty=2,col="gray")
    
    colors <- rainbow(length(input$comp_models))
    i <- 1
    
    for(m in input$comp_models){
      
      model <- tryCatch({
        
        switch(
          m,
          "logistic" = glm(form,data=train_df,family=binomial),
          "tree" = rpart(form,data=train_df,method="class"),
          "rf" = randomForest(form,data=train_df,ntree=100),
          "lda" = lda(form,data=train_df),
          "qda" = qda(form,data=train_df),
          "nb" = naiveBayes(form,data=train_df),
          "svm_linear" = svm(form,data=train_df,kernel="linear",probability=TRUE),
          "svm_radial" = svm(form,data=train_df,kernel="radial",probability=TRUE),
          "boosting" = glm(form,data=train_df,family=binomial)
        )
        
      }, error=function(e) NULL)
      
      if(is.null(model)) next
      
      probs <- tryCatch({
        
        switch(
          m,
          "logistic" = predict(model,test_df,type="response"),
          "tree" = predict(model,test_df,type="prob")[,2],
          "rf" = predict(model,test_df,type="prob")[,2],
          "lda" = predict(model,test_df)$posterior[,2],
          "qda" = predict(model,test_df)$posterior[,2],
          "nb" = predict(model,test_df,type="raw")[,2],
          "svm_linear" = attr(
            predict(model,test_df,probability=TRUE),
            "probabilities"
          )[,2],
          "svm_radial" = attr(
            predict(model,test_df,probability=TRUE),
            "probabilities"
          )[,2],
          "boosting" = predict(model,test_df,type="response")
        )
        
      }, error=function(e) NULL)
      
      if(is.null(probs)) next
      
      actual <- as.numeric(as.character(test_df[[input$comp_response]]))
      
      roc_obj <- roc(actual, probs)
      
      lines(
        roc_obj,
        col = colors[i],
        lwd = 3
      )
      
      i <- i + 1
    }
    
    legend(
      "bottomright",
      legend = input$comp_models,
      col = colors,
      lwd = 3,
      cex = 0.9
    )
  })
  
  # ---------------- TREE DOWNLOAD ----------------
  
  output$download_tree <- downloadHandler(
    
    filename=function(){
      "decision_tree.png"
    },
    
    content=function(file){
      
      if(!(input$analysis_model %in% c("tree_reg","tree_clf"))){
        stop("Download available only for tree models")
      }
      
      png(file,width=2200,height=1600,res=200)
      
      rpart.plot(
        model_fit(),
        type=2,
        fallen.leaves=TRUE
      )
      
      dev.off()
    }
  )
  # ---------------- DOWNLOAD MODEL SUMMARY ----------------
  
  output$download_results <- downloadHandler(
    
    filename = function(){
      "model_summary.txt"
    },
    
    content = function(file){
      
      sink(file)
      print(summary(model_fit()))
      sink()
      
    }
  )
  
  # ---------------- DOWNLOAD DIAGNOSTIC PLOTS ----------------
  
  output$download_plots <- downloadHandler(
    
    filename = function(){
      "diagnostic_plots.png"
    },
    
    content = function(file){
      
      png(file, width=1000, height=800)
      
      if(input$analysis_model=="linear"){
        
        par(mfrow=c(2,2))
        plot(model_fit())
        
      } else if(input$analysis_model=="logistic"){
        
        par(mfrow=c(2,2))
        
        plot(
          fitted(model_fit()),
          residuals(model_fit(),type="deviance"),
          pch=19,
          main="Residuals vs Fitted"
        )
        
        qqnorm(residuals(model_fit(),type="deviance"))
        qqline(residuals(model_fit(),type="deviance"))
        
        plot(cooks.distance(model_fit()),type="h",main="Cook's Distance")
        
        plot(hatvalues(model_fit()),type="h",main="Leverage")
        
        
      } else {
        
        plot.new()
        text(0.5,0.5,"Diagnostics not available for Tree models",cex=1.4)
        
      }
      
      dev.off()
    }
  )
  
  # ---------------- DOWNLOAD ROC ----------------
  
  output$download_roc <- downloadHandler(
    
    filename = function(){
      "roc_curve.png"
    },
    
    content = function(file){
      
      validate(
        need(input$analysis_model %in% c("logistic","tree_clf","rf_clf","lda","qda","nb","svm_linear","svm_radial","boost_clf"),
             "ROC only available for classification models")
      )
      
      df <- analysis_data()
      model <- model_fit()
      
      data_split <- split_data()
      
      test_df <- data_split$test
      
      actual <- test_df[[input$response]]
      
      if(input$analysis_model=="logistic"){
        probs <- predict(model,newdata=test_df,type="response")
      }
      
      if(input$analysis_model=="tree_clf"){
        probs <- predict(model,newdata=test_df,type="prob")[,2]
      }
      
      if(input$analysis_model=="rf_clf"){
        probs <- predict(model,newdata=test_df,type="prob")[,2]
      }
      
      roc_obj <- pROC::roc(actual, probs)
      
      png(file, width=900, height=700)
      
      auc_val <- pROC::auc(roc_obj)
      
      plot(roc_obj,lwd=3,main=paste("ROC Curve (AUC =",round(auc_val,3),")"))
      abline(a=0,b=1,lty=2,col="gray")
      legend("bottomright",legend=paste("AUC =",round(auc_val,3)),bty="n")
      
      
      dev.off()
    }
  )
  
  output$download_metrics <- downloadHandler(
    
    filename = function(){
      "model_performance_metrics.csv"
    },
    
    content = function(file){
      
      write.csv(
        metrics(),
        file,
        row.names=FALSE
      )
    }
  )
  
  output$download_corr <- downloadHandler(
    
    filename = function(){ 
      "correlation_heatmap.png"
    },
    
    content = function(file){
      
      df <- uploaded_data()
      
      num_df <- df[sapply(df,is.numeric)]
      
      corr_matrix <- cor(num_df,use="complete.obs")
      
      png(file,width=1000,height=800)
      
      image(
        1:ncol(corr_matrix),
        1:ncol(corr_matrix),
        corr_matrix,
        axes=FALSE,
        col=colorRampPalette(c("blue","white","red"))(20)
      )
      
      axis(1,1:ncol(corr_matrix),colnames(corr_matrix),las=2)
      axis(2,1:ncol(corr_matrix),colnames(corr_matrix),las=2)
      
      title("Correlation Heatmap")
      
      dev.off()
    }
  )
  
}

shinyApp(ui, server)
