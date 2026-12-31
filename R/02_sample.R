total <- data.frame(sui)
name_dat <- c("demo", "victim", "fight", "smoke", "drink", "mari", "drug", "sex", "ori", "health")

for (i in 1:length(name_dat)){
  df <- get(name_dat[i])
  stopifnot(!anyDuplicated(total$id), !anyDuplicated(df$id), setequal(total$id, df$id))
  total <- merge(total, df, by = "id")
}
final <- total %>%
  select(id, weight, psu, stratum,
         sex_ori_re,
         sui_idea, sui_plan, sui_attpt, hopeless,
         year, age, female, race, grade, bodyweight,
         threat_school, date_phy_re, bullied, bullied_elec,
         force_sex, sex_vio, date_sex_re,
         phy_fight_3, weapon_school, seatbelt_nouse, ride_drinkdrive,
         ride_drink, ride_text,
         smoke_ever_bin, smokeless_30d_bin, cigar_30d_bin, evapor_ever_bin, smoke_30d_bin,
         evapor_30d_bin, smoke_nostop, smoke_before_13,
         drink_30d_bin, binge_30d_bin, # drink_before_13,
         mari_ever_bin, mari_30d_bin,
         pre_ever_bin, coca_ever_bin, inhal_ever_bin, heroin_ever_bin, meth_ever_bin,
         ecst_ever_bin, inject_ever_bin,
         sex_bin, early_sex, sex_drug, risky_sex, HIV_test,
         sleep_poor, insufficient_breakfast, poor_exercise
         ) %>%
  mutate(
    sex_ori_final = ifelse(sex_ori_re == "Other", "Unsure", sex_ori_re)
  ) %>%
  mutate(
    sex_ori_final = factor(sex_ori_final, levels = c("Heterosexual", "Bisexual", "Homosexual", "Unsure")),
    race = factor(race, levels = c("White",
                                   "Black",
                                   "Hispanic",
                                   "Asian",
                                  "American Indian/Alaskan Native",
                                  "Native Hawaiian or Other Pacific Islander",
                                  "Multiple")),
    bodyweight = factor(bodyweight,
                        levels = c("underweight",
                                   "healthyweight",
                                   "overweight",
                                   "obesity")),
    age_re = case_when(
      age == 1 ~ "13 years old",
      age == 2 ~ "14 years old",
      age == 3 ~ "15 years old",
      age == 4 ~ "16 years old",
      age == 5 ~ "17 years old",
      age == 6 ~ "18 years old"
    ),
    grade_re = case_when(
      grade == 0 ~ "not graded",
      grade == 1 ~ "9 th",
      grade == 2 ~ "10 th",
      grade == 3 ~ "11 th",
      grade == 4 ~ "12 th"
    ),
    year_re = case_when(
      year == 2015 ~ "year 2015",
      year == 2017 ~ "year 2017",
      year == 2019 ~ "year 2019",
      year == 2021 ~ "year 2021",
      year == 2023 ~ "year 2023"
    )
  ) %>%
  mutate(
    grade_re = factor(grade_re,
                      levels = c("not graded",
                                 "9 th",
                                 "10 th",
                                 "11 th",
                                 "12 th"))
  ) %>%
  select(-c(age, year, grade))
final_na <- na.omit(final)

final_na <- final_na %>%
  mutate(date_phy_full0 = ifelse(date_phy_re == "no dating", "0", date_phy_re),
         date_sex_full0 = ifelse(date_sex_re == "no dating", "0", date_sex_re)) %>%
  mutate(date_phy_full0 = as.numeric(date_phy_full0),
         date_sex_full0 = as.numeric(date_sex_full0)
         ) %>%
  mutate(
    victim_total = rowSums(across(c(threat_school, date_phy_full0, bullied, bullied_elec, force_sex, sex_vio, date_sex_full0)), na.rm = TRUE),
    phy_vic_total = rowSums(across(c(threat_school, date_phy_full0, bullied, bullied_elec)), na.rm = TRUE),
    sex_vic_total = rowSums(across(c(force_sex, sex_vio, date_sex_full0)), na.rm = TRUE)
  )
