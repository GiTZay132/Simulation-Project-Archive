# Simulation-Project-Archive
#################################################
> ### Chronic Traumatic Encephalopathy (CTE)
> ### Football Exposure Risk Computational Model & RStudio GIF Viewer
> ### Script Version 3 (RStudio Viewer Optimized)
> #################################################
> 
> # --- 0. Package Installation Check ---
> # Uncomment and run if any packages are missing in your RStudio setup:
> # install.packages(c("tidyverse", "caret", "randomForest", "pROC", "gganimate", "gifski", "magick"))
> 
> # --- 1. Load Required Libraries ---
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
> library(gganimate)
> library(gifski)
> library(magick)
Linking to ImageMagick 6.9.13.29
Enabled features: cairo, freetype, fftw, ghostscript, heic, lcms, pango, raw, rsvg, webp
Disabled features: fontconfig, x11
> 
> # --- 2. Synthetic Dataset Generation ---
> set.seed(123)
> n <- 1000
> 
> football_data <- data.frame(
+     age = sample(25:70, n, replace = TRUE),
+     years_played = sample(1:25, n, replace = TRUE),
+     concussions = rpois(n, lambda = 4),
+     sub_concussive_hits = round(rnorm(n, mean = 5000, sd = 1500)),
+     position_risk = sample(c(1, 2, 3), n, replace = TRUE, prob = c(0.3, 0.4, 0.3)),
+     age_first_football = sample(5:18, n, replace = TRUE)
+ )
> 
> football_data$symptoms_score <- 
+     0.4 * football_data$concussions + 
+     0.0005 * football_data$sub_concussive_hits + 
+     0.2 * football_data$years_played + 
+     rnorm(n, mean = 0, sd = 2)
> 
> risk_score <- 0.35 * football_data$concussions + 
+     0.003 * football_data$years_played + 
+     0.0002 * football_data$sub_concussive_hits + 
+     0.25 * football_data$position_risk - 
+     0.05 * football_data$age_first_football
> 
> prob <- 1 / (1 + exp(-risk_score + 2))
> football_data$CTE_risk <- factor(ifelse(runif(n) < prob, 1, 0))
> 
> # --- 3. Data Partitioning (Train/Test Split) ---
> train_index <- createDataPartition(football_data$CTE_risk, p = 0.80, list = FALSE)
> train_data <- football_data[train_index, ]
> test_data  <- football_data[-train_index, ]
> 
> # --- 4. Train Random Forest Classification Model ---
> rf_model <- randomForest(
+     CTE_risk ~ ., 
+     data = train_data, 
+     ntree = 500, 
+     importance = TRUE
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
> # --- 5. Model Evaluation on Test Data ---
> pred_class <- predict(rf_model, test_data)
> pred_prob  <- predict(rf_model, test_data, type = "prob")[, 2]
> 
> confusionMatrix(pred_class, test_data$CTE_risk)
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
> roc_obj <- roc(as.numeric(test_data$CTE_risk), pred_prob)
Setting levels: control = 1, case = 2
Setting direction: controls < cases
> auc_val <- auc(roc_obj)
> print(paste("AUC Score:", round(auc_val, 4)))
[1] "AUC Score: 0.6697"
> 
> plot(roc_obj, col = "blue", main = "ROC Curve for CTE Risk Model")
> varImpPlot(rf_model, main = "CTE Risk Predictor Importance")
> 
> # --- 6. Risk Prediction Function ---
> predict_cte_risk <- function(age, years_played, concussions, 
+                              sub_concussive_hits, position_risk, 
+                              age_first_football, symptoms_score) {
+     new_player <- data.frame(
+         age = age,
+         years_played = years_played,
+         concussions = concussions,
+         sub_concussive_hits = sub_concussive_hits,
+         position_risk = position_risk,
+         age_first_football = age_first_football,
+         symptoms_score = symptoms_score
+     )
+     
+     risk_prob <- predict(rf_model, new_player, type = "prob")[, 2]
+     return(risk_prob)
+ }
> 
> # --- 7. Render & Display Animated GIF in RStudio Viewer Pane ---
> cat("\nGenerating and displaying Animated CTE Risk Trajectory GIF in RStudio...\n")

Generating and displaying Animated CTE Risk Trajectory GIF in RStudio...
> 
> trajectory_grid <- expand.grid(
+     years_played = 1:25,
+     position_risk = c(1, 2, 3)
+ ) %>%
+     mutate(
+         position_label = case_when(
+             position_risk == 1 ~ "Low Risk (QB / K)",
+             position_risk == 2 ~ "Med Risk (RB / DB)",
+             position_risk == 3 ~ "High Risk (Lineman / LB)"
+         ),
+         age = 20 + years_played,
+         concussions = round(0.35 * years_played),
+         sub_concussive_hits = round(320 * years_played),
+         age_first_football = 8,
+         symptoms_score = 0.4 * (0.35 * years_played) + 0.0005 * (320 * years_played) + 0.2 * years_played
+     )
> 
> trajectory_grid$risk_prob <- predict(rf_model, trajectory_grid, type = "prob")[, 2]
> 
> p_anim <- ggplot(trajectory_grid, aes(x = years_played, y = risk_prob * 100, color = position_label)) +
+     geom_line(linewidth = 1.2) +
+     geom_point(size = 3) +
+     geom_hline(yintercept = 50, linetype = "dashed", color = "gray40", linewidth = 0.8) +
+     annotate("text", x = 2, y = 53, label = "Clinical Exposure Threshold (50%)", 
+              color = "gray30", fontface = "italic", hjust = 0, size = 3.5) +
+     scale_color_manual(values = c(
+         "Low Risk (QB / K)" = "#009E73", 
+         "Med Risk (RB / DB)" = "#E69F00", 
+         "High Risk (Lineman / LB)" = "#D55E00"
+     )) +
+     scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
+     labs(
+         title = "CTE High Risk Probability Trajectory Over Football Career",
+         subtitle = "Career Progression — Years Played: {frame_along}",
+         x = "Years Played",
+         y = "High CTE Risk Probability (%)",
+         color = "Position Group",
+         caption = "Model: Random Forest Classifier | Animated via gganimate & gifski"
+     ) +
+     theme_minimal(base_size = 12) +
+     theme(
+         plot.title = element_text(face = "bold", size = 14),
+         legend.position = "bottom"
+     ) +
+     transition_reveal(years_played)
> 
> # Method 1: Render default animation object (triggers RStudio Viewer pane playback)
> cte_anim <- animate(p_anim, nframes = 50, fps = 10, width = 800, height = 500, res = 100)
`geom_line()`: Each group consists of only one observation.
ℹ Do you need to adjust the group aesthetic?
`geom_line()`: Each group consists of only one observation.
ℹ Do you need to adjust the group aesthetic?
                                                                                                                   

Inserting image 50 at 4.90s (100%)...
Encoding to gif... done!
> print(cte_anim)
> 
> # Save output GIF file to working directory
> anim_save("cte_risk_trajectory.gif", animation = cte_anim)
> 
> # Method 2 (Fail-Safe): Force playback in RStudio Viewer using 'magick'
> gif_preview <- image_read("cte_risk_trajectory.gif")
> print(gif_preview)
