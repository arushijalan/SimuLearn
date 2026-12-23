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
