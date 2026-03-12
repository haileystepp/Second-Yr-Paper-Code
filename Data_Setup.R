#Script 1: Setting up Data and Variables- CMPS
library(tidyverse)
library(haven)
library(janitor)
cmps_districts <- CMPS_2020_withDistricts
saveRDS(cmps_districts, "data_raw/cmps_districts.rds")
cmps_districts <- readRDS("data_raw/cmps_districts.rds")
------------------------
#Renaming variables 
  cmps_districts <- cmps_districts |>
  dplyr::rename(
    race_prime = S2_Race_Prime,
    mixed_race = S2_M,
    skin_tone5 = Q267,
    skin_tone10 = Q261,
    skin_importance = Q269,
    race_importance = Q271,
    party = Q21,
    party_strength = Q22,
    linked_black = Q551_Q559r1,
    linked_latino = Q551_Q559r2,
    linked_white = Q551_Q559r4
  )
------------------------
#Constructing Groups 
#1. BW Biracials 
#2. Latino Multiracials; White Passing Latinos 
#3. Monoracial Comparison 
-------------------
#Mixed Respondents: 3390 (mixed_race = 1) 
table(cmps_districts$mixed_race)
-------------------
#Monoracial Respondents 
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    
    white_mono  = ifelse(race_prime == 1 & mixed_race == 2, 1, 0),
    
    black_mono  = ifelse(race_prime == 3 & mixed_race == 2, 1, 0),
    
    latino_mono = ifelse(race_prime == 2 & mixed_race == 2, 1, 0)
    
  )
##Counts##
#white_mono: 3083
#black_mono: 3203
#latino_mono: 2024
##These groups are created under the following logic##
#white_mono = 1 if, Primary race = White AND Not mixed race
#black_mono = 2 if, Primary race = Black AND Not mixed race 
#latino_mono = 3 if, Primary race = Latino AND Not mixed race
##This coding ensures that: Monoracial respondents → baseline comparison;Multiracial respondents → treated as analytically distinct
-----------------------------
##Multiracial sample##
##Sample Definition##
#selected Black + selected White AND mixed_race == 1
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    
    bw_biracial =
      ifelse(
        S2_Racer1 == 1 &
          S2_Racer3 == 1,
        1, 0
      )
    
  )
table(cmps_districts$bw_biracial)
##Count##
#209
--------------------
##For later robustness checks,tracking those who are explicitly mixed##
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    
    bw_mixed_identifier =
      ifelse(
        S2_Racer1 == 1 &
          S2_Racer3 == 1 &
          mixed_race == 1,
        1, 0
      )
    
  )
table(cmps_districts$bw_mixed_identifier)
##Count##
#1 203
#This proves that the rule to classify anyone who selected Black + White as biracial is very safe. The two almost overlap
------------------
#How do BW biracials primarily identify
  cmps_districts |>
  dplyr::filter(bw_biracial == 1) |>
  dplyr::count(race_prime)
# A tibble: 6 × 2
#race_prime                             n
#<dbl+lbl>                            <int>
#1 1 [White]                            37
#2 2 [Hispanic or Latino]               17
#3 3 [Black or African American]       144
#4 4 [Asian American]                    5
#5 5 [American Indian/Native Americ…     2
#6 6 [Arab, Middle Eastern or North…     4
#Most biracials still engage with hypodescent 
#144 / 209 ≈ 69%
#This maybe indicates that some are choosing 3 races##
###How does skin tone vary across primary identities within the biracial group##
#bw_biracial by race_prime and skin_tone5
#Very light: 70
#Light:      83
#Medium:     49
#Dark:        3
##So the distribution is heavily skewed toward lighter tones.
##White Identifers##
#Very light = 21
#Light      = 12
#Medium     = 4
##Black Identifers##
#Very light = 42
#Light      = 61
#Medium     = 38
#Dark       = 3
##Limitations##
#Dark skin tone = only 3 respondents; This means the darkest category will be unstable in models.
---------------
#Skin tone: The 5-point scale (skin_tone5) is already a simplified version of the Massey–Martin scale.
#Q261 = 10-point scale
#Q268 = 5-point collapsed scale
---------------
#Creating Skin Tone Bins#
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    
    skin_bin = dplyr::case_when(
      Q268 %in% c(1,2) ~ "Light",
      Q268 == 3 ~ "Medium",
      Q268 %in% c(4,5) ~ "Dark",
      TRUE ~ NA_character_
    )
    
  )
##Making this an Ordered Factor##
cmps_districts$skin_bin <- factor(
  cmps_districts$skin_bin,
  levels = c("Light","Medium","Dark"),
  ordered = TRUE
)
##This makes: Light < Medium < Dark which reflects the ordinal nature of the Massey–Martin scale.
###creating my race groups for later##
cmps_districts <- cmps_districts |>
  dplyr::mutate(
    race_group = dplyr::case_when(
      white_mono == 1 ~ "White",
      black_mono == 1 ~ "Black",
      latino_mono == 1 ~ "Latino",
      bw_biracial == 1 ~ "Black-White Biracial",
      TRUE ~ "Other"
    )
  )
----------
##Distribution of skintone
table(cmps_districts$skin_bin)
#Light Medium   Dark 
#5926   6982   2085
#Light  ≈ 40%
#Medium ≈ 47%
#Dark   ≈ 14%
--------------
##Counts in Skin Bin 
# A tibble: 20 × 3
#race_group           skin_bin     n
#<chr>                <ord>    <int>
#1 Black                Light      862
#2 Black                Medium    1656
#3 Black                Dark       668
#4 Black                NA          17

#5 Black-White Biracial Light      135
#6 Black-White Biracial Medium      46
#7 Black-White Biracial Dark        22

#8 Latino               Light     1155
#9 Latino               Medium     760
#10 Latino               Dark       109

#11 Latino Multiracial   Light      370
#12 Latino Multiracial   Medium     213
#13 Latino Multiracial   Dark       100

#14 Other                Light     2138
#15 Other                Medium    2763
#16 Other                Dark       913
#17 Other                NA        1624

#18 White                Light     1266
#19 White                Medium    1544
#20 White                Dark       273
---------------------
#Latino Multiracial Groups 
#Latino Multracial: selected Latino AND selected black or white 
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    
    latino_multiracial =
      ifelse(
        S2_Racer2 == 1 &
          (S2_Racer1 == 1 | S2_Racer3 == 1),
        1, 0
      )
    
  )
#Size of the group#
> cmps_districts |>
  +     dplyr::filter(latino_multiracial == 1) |>
  +     nrow()
#[1] 1389
##Checking Primary ID 
cmps_districts |>
  dplyr::filter(latino_multiracial == 1) |>
  dplyr::count(race_prime)
## A tibble: 6 × 2
#race_prime                             n
#<dbl+lbl>                          <int>
#1 1 [White]                            414
#2 2 [Hispanic or Latino]               866
#3 3 [Black or African American]         90
#4 4 [Asian American]                    13
#5 5 [American Indian/Native America…     4
#6 6 [Arab, Middle Eastern or North …     2
##Adding them to race_group##
cmps_districts <- cmps_districts |>
  dplyr::mutate(
    race_group = dplyr::case_when(
      white_mono == 1 ~ "White",
      black_mono == 1 ~ "Black",
      latino_mono == 1 ~ "Latino",
      bw_biracial == 1 ~ "Black-White Biracial",
      latino_multiracial == 1 ~ "Latino Multiracial",
      TRUE ~ "Other"
    )
  )
cmps_districts |>
  dplyr::count(race_group)
##A tibble: 6 × 2
#race_group               n
#<chr>                <int>
#1 Black                 3203
#2 Black-White Biracial   203
#3 Latino                2024
#4 Latino Multiracial     683
#5 Other                 7438
#6 White                 3083
--------------
#Most Latino multiracials identify as Latino 
#866 / 1389 ≈ 62%
#Large minority identifies as White 
#414 / 1389 ≈ 30%
------------------
#White passing latinos 
#Respondents who: 
  #1:Identify as Latino (race_prime = 2)
  #2:Do not identify as Black or another non-White group
  #3:Have lighter skin tones (Light category) 
#So “white-passing” = Light (1).
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    white_passing_latino = ifelse(race_prime == 2 & skin_bin == "Light", 1, 0)
  )
#White-passing Latinos 
table(cmps_districts$white_passing_latino)
#0     1 
#13047 1968 
---------#Optional (I didn't do this); including Latino multiracials who are light-skinned##
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    white_passing_latino = ifelse(
      (race_prime == 2 | latino_multiracial == 1) & skin_bin == "Light", 1, 0
    )
  )
table(cmps_districts$white_passing_latino)
--------------
#For comparative purposes: Medium/Dark Latino = respondents who: Identify as Latino (race_prime == 2) Are not white-passing → skin_bin == "Medium" or skin_bin == "Dark"
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    medium_dark_latino = ifelse(race_prime == 2 & skin_bin %in% c("Medium", "Dark"), 1, 0)
  )
table(cmps_districts$medium_dark_latino)
# 0     1 
#15070  1564 
---------#Optional including Latino multiracials ( latino_multiracial == 1) with medium or dark skin:
  cmps_districts <- cmps_districts |>
  dplyr::mutate(
    medium_dark_latino = ifelse(
      (race_prime == 2 | latino_multiracial == 1) & skin_bin %in% c("Medium", "Dark"),
      1, 0
    )
  )
table(cmps_districts$medium_dark_latino)
----------------
##Creating Final Analytical Groups Variable##
#This does the following: 
#1. Keeps Black-White biracials separate.
#2. Separates Latinos by multiracial status and skin tone (Light vs. Medium/Dark).
#3. White-passing Latinos are explicitly labeled.
#4. Monoracial controls are kept for comparisons.
#5. Other” catches any remaining cases.
#6. Factor ordering for plotting/predictions
  library(dplyr)

cmps_districts <- cmps_districts %>%
  mutate(
    # Analytic group
    analytic_group = case_when(
      bw_biracial == 1 ~ "Black-White Biracial",
      latino_multiracial == 1 & skin_bin %in% c("Medium", "Dark") ~ "Latino Multiracial Medium/Dark",
      latino_multiracial == 1 & skin_bin == "Light" ~ "Latino Multiracial Light",
      white_passing_latino == 1 ~ "White-Passing Latino",
      black_mono == 1 ~ "Monoracial Black",
      latino_mono == 1 ~ "Monoracial Latino",
      white_mono == 1 ~ "Monoracial White",
      TRUE ~ "Other"
    )
  )
# Make factor with ordered levels for plots/regressions
cmps_districts$analytic_group <- factor(
  cmps_districts$analytic_group,
  levels = c(
    "Monoracial White",
    "White-Passing Latino",
    "Latino Multiracial Light",
    "Latino Multiracial Medium/Dark",
    "Monoracial Latino",
    "Monoracial Black",
    "Black-White Biracial",
    "Other"
  ),
  ordered = TRUE
)
##Counts##
# A tibble: 20 × 3
#analytic_group           skin_bin     n
#<ord>                      <ord>    <int>
#1 Monoracial White         Light     1195
#2 Monoracial White         Medium    1435
#3 Monoracial White         Dark       224

#4 White-Passing Latino     Light     1394

#5 Latino Multiracial Light Light      740
#6 Latino Multiracial Medi… Medium     452
#7 Latino Multiracial Medi… Dark       167

#8 Monoracial Latino        Medium     631
#9 Monoracial Latino        Dark        95

#10 Monoracial Black         Light      859
#11 Monoracial Black         Medium    1652
#12 Monoracial Black         Dark       664
#13 Monoracial Black         NA          17

#14 Black-White Biracial     Light      138
#15 Black-White Biracial     Medium      49
#16 Black-White Biracial     Dark        22

#17 Other                    Light     1600
#18 Other                    Medium    2763
#19 Other                    Dark       913
#20 Other                    NA        1624
-------------------------
###Analytic Subsets## 
#Captures: key distinctions: White-passing vs. Medium/Dark Latinos, Light vs. Medium/Dark Latino multiracials, Black-White biracials, etc.
##Once the groups are defined, later can still use a factor for skin tone within each analytic group for regression
##Can also merge can still use a factor for skin tone within each analytic group for regression

