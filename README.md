# Simulation-Project-Archive
#################################################
> # Chronic Traumatic Encephalopathy (CTE)
> # Football Exposure Risk Model
> #################################################
> 
> # Load libraries
> library(tidyverse)
── Attaching core tidyverse packages ───────────────────────────────────────────────────────────── tidyverse 2.0.0 ──
✔ dplyr     1.2.1     ✔ readr     2.2.0
✔ forcats   1.0.1     ✔ stringr   1.6.0
✔ ggplot2   4.0.3     ✔ tibble    3.3.1
✔ lubridate 1.9.5     ✔ tidyr     1.3.2
✔ purrr     1.2.2     
── Conflicts ─────────────────────────────────────────────────────────────────────────────── tidyverse_conflicts() ──
✖ dplyr::filter() masks stats::filter()
✖ dplyr::lag()    masks stats::lag()
ℹ Use the conflicted package to force all conflicts to become errors
> library(caret)
Loading required package: lattice

Attaching package: ‘caret’

The following object is masked from ‘package:purrr’:

    lift
> library(randomForest)
randomForest 4.7-1.2
Type rfNews() to see new features/changes/bug fixes.

Attaching package: ‘randomForest’

The following object is masked from ‘package:dplyr’:

    combine

The following object is masked from ‘package:ggplot2’:

    margin
> library(pROC)
Type 'citation("pROC")' for a citation.

Attaching package: ‘pROC’

The following objects are masked from ‘package:stats’:

    cov, smooth, var
> 
> #------------------------------------------------
> # Example Dataset Structure
> #------------------------------------------------
> # Variables:
> # age
> # years_played
> # concussions
> # sub_concussive_hits
> # position_risk
> # age_first_football
> # symptoms_score
> # CTE_risk (0 = low, 1 = high)
> 
> set.seed(123)
> 
> n <- 1000
> 
> football_data <- data.frame(
+   age = sample(25:70, n, replace = TRUE),
+   years_played = sample(1:25, n, replace = TRUE),
+   concussions = rpois(n, 4),
+   sub_concussive_hits = round(rnorm(n, 5000, 1500)),
+   position_risk = sample(c(1,2,3),
+                          n,
+                          replace = TRUE,
+                          prob = c(0.3,0.4,0.3)),
+   age_first_football = sample(5:18,
+                               n,
+                               replace = TRUE)
+ )
> 
> # Simulated symptom severity
> football_data$symptoms_score <-
+   0.4*football_data$concussions +
+   0.0005*football_data$sub_concussive_hits +
+   0.2*football_data$years_played +
+   rnorm(n,0,2)
> 
> # Generate synthetic CTE risk label
> risk_score <-
+   0.35*football_data$concussions +
+   0.003*football_data$years_played +
+   0.0002*football_data$sub_concussive_hits +
+   0.25*football_data$position_risk -
+   0.05*football_data$age_first_football
> 
> prob <- 1 / (1 + exp(-risk_score + 2))
> 
> football_data$CTE_risk <- factor(
+   ifelse(runif(n) < prob, 1, 0)
+ )
> 
> #------------------------------------------------
> # Train/Test Split
> #------------------------------------------------
> 
> train_index <- createDataPartition(
+   football_data$CTE_risk,
+   p = 0.8,
+   list = FALSE
+ )
> 
> train_data <- football_data[train_index, ]
> test_data  <- football_data[-train_index, ]
> 
> #------------------------------------------------
> # Random Forest Model
> #------------------------------------------------
> 
> rf_model <- randomForest(
+   CTE_risk ~ .,
+   data = train_data,
+   ntree = 500,
+   importance = TRUE
+ )
> 
> print(rf_model)

Call:
 randomForest(formula = CTE_risk ~ ., data = train_data, ntree = 500,      importance = TRUE) 
               Type of random forest: classification
                     Number of trees: 500
No. of variables tried at each split: 2

        OOB estimate of  error rate: 36.95%
Confusion matrix:
    0   1 class.error
0 149 177   0.5429448
1 119 356   0.2505263
> 
> #------------------------------------------------
> # Predictions
> #------------------------------------------------
> 
> pred_class <- predict(
+   rf_model,
+   test_data
+ )
> 
> pred_prob <- predict(
+   rf_model,
+   test_data,
+   type = "prob"
+ )[,2]
> 
> #------------------------------------------------
> # Evaluation
> #------------------------------------------------
> 
> confusionMatrix(
+   pred_class,
+   test_data$CTE_risk
+ )
Confusion Matrix and Statistics

          Reference
Prediction  0  1
         0 36 24
         1 45 94
                                          
               Accuracy : 0.6533          
                 95% CI : (0.5827, 0.7192)
    No Information Rate : 0.593           
    P-Value [Acc > NIR] : 0.04759         
                                          
                  Kappa : 0.2513          
                                          
 Mcnemar's Test P-Value : 0.01605         
                                          
            Sensitivity : 0.4444          
            Specificity : 0.7966          
         Pos Pred Value : 0.6000          
         Neg Pred Value : 0.6763          
             Prevalence : 0.4070          
         Detection Rate : 0.1809          
   Detection Prevalence : 0.3015          
      Balanced Accuracy : 0.6205          
                                          
       'Positive' Class : 0               
                                          
> 
> roc_obj <- roc(
+   as.numeric(test_data$CTE_risk),
+   pred_prob
+ )
Setting levels: control = 1, case = 2
Setting direction: controls < cases
> 
> auc(roc_obj)
Area under the curve: 0.6697
> 
> plot(
+   roc_obj,
+   col = "blue",
+   main = "ROC Curve for CTE Risk Model"
+ )
> 
> #------------------------------------------------
> # Variable Importance
> #------------------------------------------------
> 
> varImpPlot(
+   rf_model,
+   main = "CTE Risk Predictor Importance"
+ )
> 
> #------------------------------------------------
> # Risk Prediction Function
> #------------------------------------------------
> 
> predict_cte_risk <- function(
+   age,
+   years_played,
+   concussions,
+   sub_concussive_hits,
+   position_risk,
+   age_first_football,
+   symptoms_score
+ ){
+ 
+   new_data <- data.frame(
+     age = age,
+     years_played = years_played,
+     concussions = concussions,
+     sub_concussive_hits = sub_concussive_hits,
+     position_risk = position_risk,
+     age_first_football = age_first_football,
+     symptoms_score = symptoms_score
+   )
+ 
+   risk <- predict(
+     rf_model,
+     new_data,
+     type = "prob"
+   )[,2]
+ 
+   return(risk)
+ }
> 
> # Example
> predict_cte_risk(
+   age = 45,
+   years_played = 15,
+   concussions = 8,
+   sub_concussive_hits = 7000,
+   position_risk = 3,
+   age_first_football = 8,
+   symptoms_score = 10
+ )
[1] 0.724
