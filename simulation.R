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
