#H1(b): BW Biracials; Skin tone → racial identification choice
#Mechanism: Skin tone -> ID Choice 
#Possible Identities: Black, White, Multiracial 
#DV: Black, White, Multiracial
#Reference: White 
#Relationship: darker skin = higher likelihood of identifying as black and a lower likelihood are identfiying as White 
#Black-White biracial ID dataset
bw_identity_data <- cmps_districts |>
  dplyr::filter(analytic_group == "Black-White Biracial") |>
  dplyr::mutate(
    identity_choice = dplyr::case_when(
      race_prime == 1 ~ "White",
      race_prime == 3 ~ "Black",
      TRUE ~ "Multiracial"
    )
  )
table(bw_identity_data$identity_choice)
table(bw_identity_data$identity_choice, bw_identity_data$skin_bin)
bw_identity_data$identity_choice <- relevel(
  factor(bw_identity_data$identity_choice),
  ref = "White"
)
-------------------
#Simple Model (no controls)
  library(nnet)

bw_identity_model_simple <- multinom(
  identity_choice ~ skin_bin,
  data = bw_identity_data
)
summary(bw_identity_model_simple)
#Call:
#multinom(formula = identity_choice ~ skin_bin, data = bw_identity_data)

#Coefficients:
#(Intercept) skin_bin.L  skin_bin.Q
#Black         0.5830712 -2.3304986 -0.08269258
#Multiracial  -0.3414976 -0.1468315 -0.60704403

#Std. Errors:
#(Intercept) skin_bin.L skin_bin.Q
#Black         0.2462186  0.4576029  0.3928629
#Multiracial   0.2596331  0.4753537  0.4224868
#Residual Deviance: 293.0245 
#AIC: 305.0245 
--------------------------
#Full Model 
  bw_identity_model <- multinom(
    identity_choice ~ skin_bin +
      gender_clean +
      age_cat +
      educ_clean +
      region_clean,
    data = bw_identity_data
  )
summary(bw_identity_model)
#Call:
#multinom(formula = identity_choice ~ skin_bin + gender_clean + 
             age_cat + educ_clean + region_clean, data = bw_identity_data)

Coefficients:
  (Intercept) skin_bin.L  skin_bin.Q
Black         0.4638185 -2.5699002 -0.09597809
Multiracial  -1.7340734 -0.3255517 -0.62529349
gender_cleanWoman gender_cleanNon-binary/Other
Black              -0.6785241                   -0.5076062
Multiracial         0.5620882                  -14.1556446
age_cat30-39 age_cat40-49 age_cat50-59
Black         0.34197272    0.5819647  -0.81631644
Multiracial  -0.03870602    1.0946708   0.08934573
age_cat60-69 age_cat70+ age_cat16-17 educ_clean.L
Black          0.2053233   1.093266            0   -0.9499728
Multiracial    1.2683728 -15.252511            0    0.2729039
educ_clean.Q educ_clean.C region_cleanMidwest
Black         -0.6220863   -0.2271497            1.671343
Multiracial    0.7945399   -0.2679523            1.127768
region_cleanSouth region_cleanWest
Black              0.07058967         0.144233
Multiracial        0.64785374         1.245152

Std. Errors:
  (Intercept) skin_bin.L skin_bin.Q
Black         0.6451085  0.5112267  0.4428105
Multiracial   0.8901365  0.5627530  0.4815363
gender_cleanWoman gender_cleanNon-binary/Other
Black               0.4722286                 1.205956e+00
Multiracial         0.6253456                 6.077435e-07
age_cat30-39 age_cat40-49 age_cat50-59
Black          0.6777992    0.7476470    0.6879893
Multiracial    0.8902927    0.8809658    0.9238723
age_cat60-69   age_cat70+ age_cat16-17
Black          0.8283800 1.325463e+00 4.852058e-16
Multiracial    0.9287508 5.662966e-07          NaN
educ_clean.L educ_clean.Q educ_clean.C
Black          0.5177576    0.4778563    0.4605044
Multiracial    0.6397033    0.5907088    0.5845536
region_cleanMidwest region_cleanSouth
Black                  1.003623         0.5753107
Multiracial            1.238754         0.7702059
region_cleanWest
Black              0.6306257
Multiracial        0.7748364

Residual Deviance: 256.8593 
AIC: 320.8593 
----------------------
#P-values-------------
z_bw <- summary(bw_identity_model)$coefficients /
  summary(bw_identity_model)$standard.errors

p_values_bw <- 2 * (1 - pnorm(abs(z_bw)))

p_values_bw
(Intercept)   skin_bin.L skin_bin.Q
Black        0.47215482 4.983976e-07  0.8284051
Multiracial  0.05140319 5.629277e-01  0.1941024
gender_cleanWoman gender_cleanNon-binary/Other
Black               0.1507591                    0.6738164
Multiracial         0.3687357                    0.0000000
age_cat30-39 age_cat40-49 age_cat50-59
Black          0.6138862    0.4363361    0.2354151
Multiracial    0.9653224    0.2140225    0.9229584
age_cat60-69 age_cat70+ age_cat16-17 educ_clean.L
Black          0.8042418  0.4094747            1   0.06653783
Multiracial    0.1720407  0.0000000          NaN   0.66966336
educ_clean.Q educ_clean.C region_cleanMidwest
Black          0.1929755    0.6218269          0.09585115
Multiracial    0.1786052    0.6466738          0.36260908
region_cleanSouth region_cleanWest
Black               0.9023460        0.8190912
Multiracial         0.4002675        0.1080573
----------------------
#Predicted Probabilities: Simple 
  bw_pred_data <- data.frame(
    skin_bin = factor(
      c("Light","Medium","Dark"),
      levels = levels(bw_identity_data$skin_bin),
      ordered = TRUE
    )
  )

bw_pred_probs <- predict(
  bw_identity_model_simple,
  newdata = bw_pred_data,
  type = "probs"
)

bw_pred_results <- cbind(
  bw_pred_data,
  as.data.frame(bw_pred_probs)
)

bw_pred_results
#skin_bin      White     Black Multiracial
#1    Light 0.09420293 0.8478254  0.05797167
#2   Medium 0.24489767 0.4693881  0.28571426
#3     Dark 0.54545335 0.1818202  0.27272649
----------------------------
#Figure 2
  figure2 <- ggplot(
    figure2_data,
    aes(
      x = skin_bin,
      y = predicted_probability,
      color = identity_choice,
      linetype = identity_choice,
      shape = identity_choice,
      group = identity_choice
    )
  ) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  scale_color_manual(values = c(
    "Black" = "black",
    "White" = "gray40",
    "Multiracial" = "gray70"
  )) +
  
  scale_linetype_manual(values = c(
    "Black" = "solid",
    "White" = "dashed",
    "Multiracial" = "dotdash"
  )) +
  
  scale_shape_manual(values = c(
    "Black" = 16,
    "White" = 17,
    "Multiracial" = 15
  )) +
  
  labs(
    title = "Figure 2. Predicted Probability of Racial Identification Across Skin Tone",
    subtitle = "Black–White Biracial Respondents",
    x = "Skin Tone",
    y = "Predicted Probability",
    color = "Identity",
    linetype = "Identity",
    shape = "Identity"
  ) +
  
  scale_y_continuous(limits = c(0,1)) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )

figure2
-----
