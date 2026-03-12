#Model 1: Predicting Racial ID; Multinomial Logit Data 
#2 Separate Models
#H1(a): Latino; Among Latinos, darker skin increases identification as Latino or non-White and decreases identification as White.
#Mechanism: Skin tone -> ID Choice 
#Possible Identities: White, Latino, Multiracial
#Analytic Groups: White-Passing Latino; Latino; Latino Multiracial
#DV: Identity Choice: White, Latino Multiracial
#Reference: White 
#Relationship: Skin tone increases probability of identifying Latino; Skin tone increases the probabiltity of White goes down
#White Passing Latinos = low-skin tone anchor; they are cases in the Light skin tone group
---------------------------------
##Constructing the Latino DV###
  latino_model_data <- cmps_districts |>
    dplyr::filter(analytic_group %in% c(
      "White-Passing Latino",
      "Latino Multiracial Light",
      "Latino Multiracial Medium/Dark",
      "Monoracial Latino"
    )) |>
    dplyr::mutate(
      identity_choice = dplyr::case_when(
        race_prime == 1 ~ "White",
        race_prime == 2 ~ "Latino",
        TRUE ~ "Multiracial"
      )
    )
  table(latino_model_data$identity_choice)
#Latino Multiracial       White 
#2969         101         409 
-----------------------------------
#Multinomial Logit Model: Latino ID 
#Setting Reference Category
    latino_model_data <- cmps_districts |>
    dplyr::filter(analytic_group %in% c(
      "White-Passing Latino",
      "Latino Multiracial Light",
      "Latino Multiracial Medium/Dark",
      "Monoracial Latino"
    )) |>
    dplyr::mutate(
      identity_choice = dplyr::case_when(
        race_prime == 1 ~ "White",
        race_prime == 2 ~ "Latino",
        TRUE ~ "Multiracial"
      )
    )
  table(latino_model_data$identity_choice)
  table(latino_model_data$identity_choice, latino_model_data$skin_bin)
  latino_model_data$identity_choice <- relevel(
    factor(latino_model_data$identity_choice),
    ref = "White"
  )
----------#MODEL
    library(nnet)
  
  latino_identity_model <- multinom(
    identity_choice ~ skin_bin +
      gender_clean +
      age_cat +
      educ_clean +
      region_clean +
      nativity_clean,
    data = latino_model_data
  )
  summary(latino_identity_model)
#p-values
  z <- summary(latino_identity_model)$coefficients /
    summary(latino_identity_model)$standard.errors
  
  p_values <- 2 * (1 - pnorm(abs(z)))
  
  p_values
#predicted probabilities 
#Checking Factor Levels 
  levels(latino_model_data$skin_bin)
  levels(latino_model_data$gender_clean)
  levels(latino_model_data$age_cat)
  levels(latino_model_data$educ_clean)
  levels(latino_model_data$region_clean)
  levels(latino_model_data$nativity_clean)
  levels(latino_model_data$identity_choice)
#Prediction Dataset 
  latino_pred_data <- data.frame(
    skin_bin = factor(c("Light", "Medium", "Dark"),
                      levels = levels(latino_model_data$skin_bin),
                      ordered = TRUE),
    gender_clean = factor("Man", levels = levels(latino_model_data$gender_clean)),
    age_cat = factor("18-29", levels = levels(latino_model_data$age_cat), ordered = TRUE),
    educ_clean = factor("HS or less", levels = levels(latino_model_data$educ_clean), ordered = TRUE),
    region_clean = factor("South", levels = levels(latino_model_data$region_clean)),
    nativity_clean = factor("US born", levels = levels(latino_model_data$nativity_clean))
  )
  latino_pred_probs <- predict(
    latino_identity_model,
    newdata = latino_pred_data,
    type = "probs"
  )
  
  latino_pred_probs
#White    Latino Multiracial
#1 0.03380270 0.9356864  0.03051091
#2 0.08993779 0.8395218  0.07054039
#3 0.24672366 0.5951426  0.15813369
#Table 
  latino_pred_results <- cbind(latino_pred_data, as.data.frame(latino_pred_probs))
  > latino_pred_results
  #skin_bin gender_clean age_cat
  #1    Light          Man   18-29
  #2   Medium          Man   18-29
  #3     Dark          Man   18-29
  #educ_clean region_clean
  #1 HS or less        South
  #2 HS or less        South
  #3 HS or less        South
  #nativity_clean      White    Latino
  #1        US born 0.03380270 0.9356864
  #2        US born 0.08993779 0.8395218
  #3        US born 0.24672366 0.5951426
  #Multiracial
  #1  0.03051091
  #2  0.07054039
  #3  0.15813369
#-----Main effects predicted probs-------
  latino_identity_model_simple <- multinom(
    identity_choice ~ skin_bin,
    data = latino_model_data
  )
  simple_pred <- data.frame(
    skin_bin = factor(
      c("Light","Medium","Dark"),
      levels = levels(latino_model_data$skin_bin),
      ordered = TRUE
    )
  )
  
  simple_probs <- predict(
    latino_identity_model_simple,
    newdata = simple_pred,
    type = "probs"
  )
  
  cbind(simple_pred, simple_probs)
# skin_bin      White    Latino
#1    Light 0.06232427 0.9203374
#2   Medium 0.16343490 0.7996307
#3     Dark 0.37786265 0.5305343
#Multiracial
#1  0.01733833
#2  0.03693445
#3  0.09160303
#----Robustness: 4 category test (Appendix)
  latino_model_data_4cat <- cmps_districts |>
    dplyr::filter(analytic_group %in% c(
      "White-Passing Latino",
      "Latino Multiracial Light",
      "Latino Multiracial Medium/Dark",
      "Monoracial Latino"
    )) |>
    dplyr::mutate(
      identity_choice_4cat = dplyr::case_when(
        race_prime == 1 ~ "White",
        race_prime == 2 ~ "Latino",
        race_prime == 3 ~ "Black",
        TRUE ~ "Multiracial/Other"
      )
    )
  table(latino_model_data_4cat$identity_choice_4cat)
#Black            Latino 
#84                2969 
#Multiracial/Other White 
#17                 409 
  latino_model_data_4cat$identity_choice_4cat <- relevel(
    factor(latino_model_data_4cat$identity_choice_4cat),
    ref = "White"
  )
  library(nnet)
  
  latino_identity_model_4cat <- multinom(
    identity_choice_4cat ~ skin_bin +
      gender_clean +
      age_cat +
      educ_clean +
      region_clean +
      nativity_clean,
    data = latino_model_data_4cat
  )
  summary(latino_identity_model_4cat)
#Call:
#multinom(formula = identity_choice_4cat ~ skin_bin + gender_clean + 
             age_cat + educ_clean + region_clean + nativity_clean, data = latino_model_data_4cat)
  
#Coefficients:
#(Intercept)
  #Black               0.2069113
  #Latino              1.5135171
  #Multiracial/Other  -3.9576896
  #skin_bin.L
  #Black             -0.3817897
  #Latino            -1.7272727
  #Multiracial/Other  0.5300530
  #skin_bin.Q
  #Black              0.0157979
  #Latino            -0.1090721
  #Multiracial/Other -0.3849233
  #gender_cleanWoman
  #Black                   -0.40603550
  #Latino                  -0.17042290
  #Multiracial/Other        0.01495229
  #gender_cleanNon-binary/Other
  #Black                              -11.7106819
  #Latino                              -1.2384359
  #Multiracial/Other                    0.9776716
  #age_cat30-39
  #Black              -0.38393656
  #Latino              0.01804157
  #Multiracial/Other  -0.42892576
  #age_cat40-49
  #Black               -0.6926430
  #Latino              -0.2106829
  #Multiracial/Other   -1.3426265
  #age_cat50-59
  #Black               -1.0689714
  #Latino              -0.3435161
  #Multiracial/Other   -0.2198303
  #age_cat60-69
  #Black               -2.0220943
  #Latino              -0.6974896
  #Multiracial/Other   -0.5745474
  #age_cat70+
  #Black             -24.4467079
  #Latino             -0.9888964
  #Multiracial/Other  -0.1424104
  #educ_clean.L
  #Black               -0.5469020
  #Latino              -0.7833129
  #Multiracial/Other   -0.1033325
  #educ_clean.Q
  #Black               0.09418592
  #Latino              0.06840659
  #Multiracial/Other   0.41155413
  #educ_clean.C
  #Black               0.38582424
  #Latino              0.06493067
  #Multiracial/Other   0.65357369
  #region_cleanMidwest
  #Black                     -0.79700032
  #Latino                     0.03424299
  #Multiracial/Other          0.35811969
  #region_cleanSouth
  #Black                   -0.80648220
  #Latino                   0.09092279
  #Multiracial/Other        0.67151025
  #region_cleanWest
  #Black                    -1.573538
  #Latino                    0.270350
  #Multiracial/Other         1.596771
  #nativity_cleanForeign born
  #Black                            -1.30074025
  #Latino                            0.66482555
  #Multiracial/Other                 0.09000527
  #nativity_cleanPuerto Rico
  #Black                             0.2957163
  #Latino                            1.2120986
  #Multiracial/Other               -21.5758307
  
  #Std. Errors:
  #(Intercept)
  #Black               0.3272578
  #Latino              0.2032137
  #Multiracial/Other   1.1580088
  #skin_bin.L
  #Black              0.2370228
  #Latino             0.1191631
  #Multiracial/Other  0.5345922
  #skin_bin.Q
  #Black              0.2139519
  #Latino             0.0973589
  #Multiracial/Other  0.4189088
  #gender_cleanWoman
  #Black                     0.2508249
  #Latino                    0.1168187
  #Multiracial/Other         0.5264191
  #gender_cleanNon-binary/Other
  #Black                              187.0963389
  #Latino                               0.5405855
  #Multiracial/Other                    1.2253232
  #age_cat30-39
  #Black                0.3339799
  #Latino               0.1854301
  #Multiracial/Other    0.7821763
  #age_cat40-49
  #Black                0.3857126
  #Latino               0.1960722
  #Multiracial/Other    1.1394367
  #age_cat50-59
  #Black                0.4133275
  #Latino               0.1996918
  #Multiracial/Other    0.8087299
  #age_cat60-69
  #Black                0.5208110
  #Latino               0.1898718
  #Multiracial/Other    0.8002698
  #age_cat70+
  #Black                    NaN
  #Latino             0.2399683
 # Multiracial/Other  0.9145763
  #educ_clean.L
  #Black                0.3054549
  #Latino               0.1329865
  #Multiracial/Other    0.5634739
  #educ_clean.Q
  #Black                0.2746528
  #Latino               0.1172761
  #Multiracial/Other    0.5554555
  #educ_clean.C
  #Black                0.2550559
  #Latino               0.1059861
  #Multiracial/Other    0.5726704
  #region_cleanMidwest
  #Black                       0.4534657
  #Latino                      0.2268419
  #Multiracial/Other           1.4358811
  #region_cleanSouth
  #Black                     0.3007383
  #Latino                    0.1663967
  #Multiracial/Other         1.1112227
  #region_cleanWest
  #Black                    0.3717389
  #Latino                   0.1747935
  #Multiracial/Other        1.0641700
  #nativity_cleanForeign born
  #Black                              0.4843439
  #Latino                             0.1422828
  #Multiracial/Other                  0.6611924
  #nativity_cleanPuerto Rico
  #Black                          6.740459e-01
  #Latino                         3.207970e-01
  #Multiracial/Other              1.200733e-10
  
  #Residual Deviance: 2994.965 
  #AIC: 3102.965 
#-----z-scores & p-value--------
z_4cat <- summary(latino_identity_model_4cat)$coefficients /
  summary(latino_identity_model_4cat)$standard.errors

p_values_4cat <- 2 * (1 - pnorm(abs(z_4cat)))

p_values_4cat
#(Intercept)
#Black             5.272185e-01
#Latino            9.481305e-14
#Multiracial/Other 6.316011e-04
#skin_bin.L
#Black              0.1072294
#Latino             0.0000000
#Multiracial/Other  0.3214371
#skin_bin.Q
#Black              0.9411389
#Latino             0.2625819
#Multiracial/Other  0.3581629
#gender_cleanWoman
#Black                     0.1054901
#Latino                    0.1446019
#Multiracial/Other         0.9773401
#gender_cleanNon-binary/Other
#Black                               0.95009162
#Latino                              0.02196827
#Multiracial/Other                   0.42493502
#age_cat30-39
#Black                0.2503170
#Latino               0.9224915
#Multiracial/Other    0.5834346
#age_cat40-49
#Black               0.07253447
#Latino              0.28259100
#Multiracial/Other   0.23866717
#age_cat50-59
#Black               0.00970244
#Latino              0.08539038
#Multiracial/Other   0.78575919
#age_cat60-69
#Black             0.0001033509
#Latino            0.0002392736
#Multiracial/Other 0.4727929857
#age_cat70+
#Black                      NaN
#Latino            3.773189e-05
#Multiracial/Other 8.762601e-01
#educ_clean.L
#Black             7.338152e-02
#Latino            3.857973e-09
#Multiracial/Other 8.544962e-01
#educ_clean.Q
#Black                0.7316532
#Latino               0.5596946
#Multiracial/Other    0.4587353
#educ_clean.C
#Black                0.1303547
#Latino               0.5401185
#Multiracial/Other    0.2537560
#region_cleanMidwest
#Black                       0.0788197
#Latino                      0.8800109
#Multiracial/Other           0.8030455
#region_cleanSouth
#Black                   0.007325477
#Latino                  0.584775999
#Multiracial/Other       0.545645175
#region_cleanWest
#Black                 2.306862e-05
#Latino                1.219398e-01
#Multiracial/Other     1.334889e-01
#nativity_cleanForeign born
#Black                           7.240584e-03
#Latino                          2.974625e-06
#Multiracial/Other               8.917219e-01
#nativity_cleanPuerto Rico
#Black                          0.6608656040
#Latino                         0.0001578409
#Multiracial/Other              0.0000000000
#-----Predicted Probs 4 Category--------
latino_pred_data_4cat <- data.frame(
  skin_bin = factor(c("Light", "Medium", "Dark"),
                    levels = levels(latino_model_data_4cat$skin_bin),
                    ordered = TRUE),
  gender_clean = factor("Man", levels = levels(latino_model_data_4cat$gender_clean)),
  age_cat = factor("18-29", levels = levels(latino_model_data_4cat$age_cat), ordered = TRUE),
  educ_clean = factor("HS or less", levels = levels(latino_model_data_4cat$educ_clean), ordered = TRUE),
  region_clean = factor("South", levels = levels(latino_model_data_4cat$region_clean)),
  nativity_clean = factor("US born", levels = levels(latino_model_data_4cat$nativity_clean))
)
latino_pred_probs_4cat <- predict(
  latino_identity_model_4cat,
  newdata = latino_pred_data_4cat,
  type = "probs"
)

latino_pred_results_4cat <- cbind(
  latino_pred_data_4cat,
  as.data.frame(latino_pred_probs_4cat)
)

latino_pred_results_4cat
#skin_bin gender_clean age_cat
#1    Light          Man   18-29
#2   Medium          Man   18-29
#3     Dark          Man   18-29
#educ_clean region_clean
#1 HS or less        South
#2 HS or less        South
#3 HS or less        South
#nativity_clean      White      Black
#1        US born 0.03348047 0.03363274
#2        US born 0.08935724 0.06721292
#3        US born 0.24641809 0.14426258
#Latino Multiracial/Other
#1 0.9320500       0.000836763
#2 0.8382244       0.005205431
#3 0.5962866       0.013032695
------------------------
#Creating Figure 1
  simple_pred_data <- data.frame(
    skin_bin = factor(
      c("Light", "Medium", "Dark"),
      levels = levels(latino_model_data$skin_bin),
      ordered = TRUE
    )
  )

simple_pred_probs <- predict(
  latino_identity_model_simple,
  newdata = simple_pred_data,
  type = "probs"
)

simple_pred_results <- cbind(
  simple_pred_data,
  as.data.frame(simple_pred_probs)
)

simple_pred_results
library(tidyverse)

simple_pred_long <- simple_pred_results |>
  tidyr::pivot_longer(
    cols = c("White", "Latino", "Multiracial"),
    names_to = "identity_choice",
    values_to = "predicted_probability"
  )

simple_pred_long
library(ggplot2)

figure1 <- ggplot(
  simple_pred_long,
  aes(x = skin_bin, y = predicted_probability, group = identity_choice, linetype = identity_choice)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  labs(
    title = "Figure 1. Predicted Probability of Racial Identification Across Skin Tone",
    subtitle = "Latino respondents",
    x = "Skin Tone",
    y = "Predicted Probability",
    linetype = "Identity"
  ) +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )

figure1
#----4catpredictedprob----
library(tidyverse)

figure1a_data <- latino_pred_results_4cat |>
  dplyr::select(skin_bin, White, Black, Latino, `Multiracial/Other`) |>
  tidyr::pivot_longer(
    cols = c(White, Black, Latino, `Multiracial/Other`),
    names_to = "identity_choice",
    values_to = "predicted_probability"
  )

figure1a_data
> figure1a_data
# A tibble: 12 × 3
#skin_bin identity_choice   predicted_probability
#<ord>    <chr>                             <dbl>
#1 Light    White                          0.0335  
#2 Light    Black                          0.0336  
#3 Light    Latino                         0.932   
#4 Light    Multiracial/Other              0.000837
#5 Medium   White                          0.0894  
#6 Medium   Black                          0.0672  
#7 Medium   Latino                         0.838   
#8 Medium   Multiracial/Other              0.00521 
#9 Dark     White                          0.246   
#10 Dark     Black                          0.144   
#11 Dark     Latino                         0.596   
#12 Dark     Multiracial/Other              0.0130 


