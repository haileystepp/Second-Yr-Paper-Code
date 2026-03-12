#Pooled Comparison Model: Pooled Multinomial Model + Group Interaction
#Main models are still separate, this larger comparison model will help show if there is shaered logic of phenotype across groups
#It will also test the direction and magnitude of skin tone effects across groups 
#Comparison Dataset 
library(dplyr)
library(nnet)
library(tidyr)
library(ggplot2)
library(dplyr)
library(haven)
comparison_identity_data <- cmps_districts |>
  dplyr::filter(
    analytic_group %in% c(
      "Black-White Biracial",
      "White-Passing Latino",
      "Latino Multiracial Light",
      "Latino Multiracial Medium/Dark",
      "Monoracial Latino"
    )
  ) |>
  dplyr::mutate(
    race_prime_num = haven::zap_labels(race_prime),
    
    constrained_group = dplyr::case_when(
      analytic_group == "Black-White Biracial" ~ "BW Biracial",
      analytic_group %in% c(
        "White-Passing Latino",
        "Latino Multiracial Light",
        "Latino Multiracial Medium/Dark",
        "Monoracial Latino"
      ) ~ "Latino",
      TRUE ~ NA_character_
    ),
    
    pooled_identity = dplyr::case_when(
      constrained_group == "BW Biracial" & race_prime_num == 1 ~ "White",
      constrained_group == "BW Biracial" & race_prime_num == 3 ~ "Non-White Identity",
      constrained_group == "BW Biracial" ~ "Multiracial",
      
      constrained_group == "Latino" & race_prime_num == 1 ~ "White",
      constrained_group == "Latino" & race_prime_num == 2 ~ "Non-White Identity",
      constrained_group == "Latino" ~ "Multiracial",
      
      TRUE ~ NA_character_
    )
  )
table(comparison_identity_data$pooled_identity)

table(
  comparison_identity_data$constrained_group,
  comparison_identity_data$pooled_identity
)
#Multiracial Non-White Identity              White 
#129               3113                446 
                 #Multiracial Non-White Identity White
#BW Biracial          28                144       37
#Latino              101               2969       409
------------------
#Setting Factors 
  comparison_identity_data$pooled_identity <- relevel(
    factor(comparison_identity_data$pooled_identity),
    ref = "White"
  )

comparison_identity_data$constrained_group <- factor(
  comparison_identity_data$constrained_group,
  levels = c("Latino", "BW Biracial")
)

comparison_identity_data$skin_bin <- factor(
  comparison_identity_data$skin_bin,
  levels = c("Light", "Medium", "Dark"),
  ordered = TRUE
)
--------------#Pooled Model No Controls--------
library(nnet)

comparison_identity_model_simple <- multinom(
  pooled_identity ~ skin_bin * constrained_group,
  data = comparison_identity_data
)
summary(comparison_identity_model_simple)
#P-values--------
z_comp_simple <- summary(comparison_identity_model_simple)$coefficients /
  summary(comparison_identity_model_simple)$standard.errors

p_values_comp_simple <- 2 * (1 - pnorm(abs(z_comp_simple)))

p_values_comp_simple
#----Simple Pooled Figure------
comparison_pred_data <- expand.grid(
  skin_bin = factor(
    c("Light", "Medium", "Dark"),
    levels = levels(comparison_identity_data$skin_bin),
    ordered = TRUE
  ),
  constrained_group = factor(
    c("Latino", "BW Biracial"),
    levels = levels(comparison_identity_data$constrained_group)
  )
)
comparison_pred_probs <- predict(
  comparison_identity_model_simple,
  newdata = comparison_pred_data,
  type = "probs"
)

comparison_pred_results <- cbind(
  comparison_pred_data,
  as.data.frame(comparison_pred_probs)
)

comparison_pred_results
comparison_pred_table <- comparison_pred_results |>
  dplyr::mutate(
    White = round(White, 3),
    `Non-White Identity` = round(`Non-White Identity`, 3),
    Multiracial = round(Multiracial, 3)
  )

comparison_pred_table
library(tidyr)
library(ggplot2)

comparison_figure_data <- comparison_pred_results |>
  tidyr::pivot_longer(
    cols = c("White", "Non-White Identity", "Multiracial"),
    names_to = "identity_choice",
    values_to = "predicted_probability"
  )
comparison_identity_figure <- ggplot(
  comparison_figure_data,
  aes(
    x = skin_bin,
    y = predicted_probability,
    color = identity_choice,
    linetype = identity_choice,
    shape = identity_choice,
    group = identity_choice
  )
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
  facet_wrap(~ constrained_group) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Predicted Probability of Racial Identification Across Skin Tone",
    subtitle = "Pooled multinomial model",
    x = "Skin Tone",
    y = "Predicted Probability",
    color = "Identity",
    linetype = "Identity",
    shape = "Identity"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

comparison_identity_figure
-----------#Marginal Effects Plot--------
marginal_identity_plot_data <- comparison_pred_results |>
  dplyr::select(
    skin_bin,
    constrained_group,
    `Non-White Identity`
  ) |>
  dplyr::rename(
    group_identity_prob = `Non-White Identity`
  )
marginal_identity_plot_data
#Figure
library(ggplot2)

marginal_identity_figure <- ggplot(
  marginal_identity_plot_data,
  aes(
    x = skin_bin,
    y = group_identity_prob,
    group = constrained_group,
    color = constrained_group,
    shape = constrained_group,
    linetype = constrained_group
  )
) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.5) +
  scale_y_continuous(limits = c(0,1)) +
  labs(
    title = "Skin Tone and Group-Aligned Racial Identification",
    subtitle = "Predicted probability of identifying with the group-aligned identity",
    x = "Skin Tone",
    y = "Predicted Probability",
    color = "Population",
    shape = "Population",
    linetype = "Population"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

marginal_identity_figure