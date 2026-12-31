## Demographic features
for (i in 1:length(year)) {
  df <- get(name[i]) %>%
    mutate(
      id = paste0(year, no, raceeth),
      age = ifelse(Q1 <= 2, 1, Q1-1),# 1 now represent 13 years old or younger, 6 represent 18 years old or older
      female = ifelse(Q2 == 1, 1, 0),
      grade = ifelse(Q3 == 5, 0, Q3),
      race = case_when(
        raceeth == 5 ~ "White",
        raceeth == 3 ~ "Black",
        raceeth == 2 ~ "Asian",
        raceeth == 6 ~ "Hispanic",
        raceeth == 1 ~ "American Indian/Alaskan Native",
        raceeth == 4 ~ "Native Hawaiian or Other Pacific Islander",
        raceeth == 7 ~ "Multiple",
        raceeth == 8 ~ "Multiple"
      ),
      bodyweight = case_when( # BMI-for-age percentile
        bmipct < 5 ~ "underweight",
        bmipct >= 5 & bmipct <85 ~ "healthyweight",
        bmipct >= 85 & bmipct < 95 ~ "overweight",
        bmipct >= 95 ~ "obesity"
      ),
      heights = Q6,
      weights = Q7
    )

  assign(name[i], df)
}

#subset dataset
name_demo <- c()
for (i in 1:length(year)) {
  name_demo <- c(name_demo, paste0("demo", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]), select = c(id, year, age, female, race, grade, bodyweight, heights, weights))

  assign(name_demo[i], df)
}

### combine dataset
demo <- rbind(demo2015, demo2017, demo2019, demo2021, demo2023)

# Missing detection
demo_no_design <- demo |>
  dplyr::select(-c(id, year))

na_percent <- sapply(demo_no_design, function(x) mean(is.na(x)) * 100)

na_percent_df <- data.frame(
  variable   = names(na_percent),
  na_percent = round(na_percent, 2)
)

na_percent_df

## BMI missing detection
### the missing is due to the missing of height and weight, instead of age and sex.
### If either feet or inches is not filled in or is unreadable, then Height is set to missing
### If Weight is missing or set to missing, then Height is set to missing.
### If Height is missing or set to missing, then Weight is set to missing.
### If Height or Weight are missing, BMI is set to missing
### If age or sex is missing, Height, Weight, and BMI are set to missing because the biologically implausible limits (see next section) are based on age and sex.

bmi_missing <- demo %>%
  mutate(height_na = ifelse(is.na(heights), 1, 0),
         weight_na = ifelse(is.na(weights), 1, 0),
         bmi_na = ifelse(is.na(bodyweight), 1, 0))

table(bmi_missing$height_na, bmi_missing$weight_na, useNA = "always")

## Victimization
# physical victimization
yrbs2023 <- yrbs2023 %>%
  mutate(
    threat_school = ifelse(QN15 == 1, 1, 0),
    date_phy = ifelse(QN22 == 1, 1, 0),
    date_phy_re = case_when(Q22 == 1 ~ "no dating",
                            Q22 == 2 ~ "0",
                            Q22 >= 3 ~ "1",
                            TRUE ~ NA_character_),
    bullied = ifelse(QN24 == 1, 1, 0),
    bullied_elec = ifelse(QN25 == 1, 1, 0),
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    threat_school = ifelse(QN15 == 1, 1, 0),
    date_phy = ifelse(QN22 == 1, 1, 0),
    date_phy_re = case_when(Q22 == 1 ~ "no dating",
                        Q22 == 2 ~ "0",
                        Q22 >= 3 ~ "1",
                        TRUE ~ NA_character_),
    bullied = ifelse(QN23 == 1, 1, 0),
    bullied_elec = ifelse(QN24 == 1, 1, 0),
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    threat_school = ifelse(QN16 == 1, 1, 0),
    date_phy = ifelse(QN22 == 1, 1, 0),
    date_phy_re = case_when(Q22 == 1 ~ "no dating",
                            Q22 == 2 ~ "0",
                            Q22 >= 3 ~ "1",
                            TRUE ~ NA_character_),
    bullied = ifelse(QN23 == 1, 1, 0),
    bullied_elec = ifelse(QN24 == 1, 1, 0),
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    threat_school = ifelse(QN16 == 1, 1, 0),
    date_phy = ifelse(QN22 == 1, 1, 0),
    date_phy_re = case_when(Q22 == 1 ~ "no dating",
                            Q22 == 2 ~ "0",
                            Q22 >= 3 ~ "1",
                            TRUE ~ NA_character_),
    bullied = ifelse(QN23 == 1, 1, 0),
    bullied_elec = ifelse(QN24 == 1, 1, 0),
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    threat_school = ifelse(QN17 == 1, 1, 0),
    date_phy = ifelse(QN22 == 1, 1, 0),
    date_phy_re = case_when(Q22 == 1 ~ "no dating",
                            Q22 == 2 ~ "0",
                            Q22 >= 3 ~ "1",
                            TRUE ~ NA_character_),
    bullied = ifelse(QN24 == 1, 1, 0),
    bullied_elec = ifelse(QN25 == 1, 1, 0),
  )

# sexual victimization
yrbs2023 <- yrbs2023 %>%
  mutate(
    force_sex = ifelse(QN19 == 1, 1, 0),
    sex_vio = ifelse(QN20 == 1, 1, 0),
    date_sex = ifelse(QN21 == 1, 1, 0),
    date_sex_re = case_when(Q21 == 1 ~ "no dating",
                            Q21 == 2 ~ "0",
                            Q21 >= 3 ~ "1",
                            TRUE ~ NA_character_)
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    force_sex = ifelse(QN19 == 1, 1, 0),
    sex_vio = ifelse(QN20 == 1, 1, 0),
    date_sex = ifelse(QN21 == 1, 1, 0),
    date_sex_re = case_when(Q21 == 1 ~ "no dating",
                            Q21 == 2 ~ "0",
                            Q21 >= 3 ~ "1",
                            TRUE ~ NA_character_)
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    force_sex = ifelse(QN19 == 1, 1, 0),
    sex_vio = ifelse(QN20 == 1, 1, 0),
    date_sex = ifelse(QN21 == 1, 1, 0),
    date_sex_re = case_when(Q21 == 1 ~ "no dating",
                            Q21 == 2 ~ "0",
                            Q21 >= 3 ~ "1",
                            TRUE ~ NA_character_)
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    force_sex = ifelse(QN19 == 1, 1, 0),
    sex_vio = ifelse(QN20 == 1, 1, 0),
    date_sex = ifelse(QN21 == 1, 1, 0),
    date_sex_re = case_when(Q21 == 1 ~ "no dating",
                            Q21 == 2 ~ "0",
                            Q21 >= 3 ~ "1",
                            TRUE ~ NA_character_)
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    force_sex = ifelse(QN21 == 1, 1, 0),
    sex_vio = ifelse(QN20 == 1, 1, 0),
    date_sex = ifelse(QN23 == 1, 1, 0),
    date_sex_re = case_when(Q21 == 1 ~ "no dating",
                        Q21 == 2 ~ "0",
                        Q21 >= 3 ~ "1",
                        TRUE ~ NA_character_)
  )

#combine data
name_victim <- c()
for (i in 1:length(year)) {
  name_victim <- c(name_victim, paste0("victim", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, threat_school, date_phy, bullied, bullied_elec, force_sex, sex_vio, date_sex, date_phy_re, date_sex_re))

  assign(name_victim[i], df)
}

### combine dataset
victim <- rbind(victim2015, victim2017, victim2019, victim2021, victim2023)

# Missing detection
#The majority of the edit criteria compare two questions at a time to ensure logical consistency. If responses from two questions conflict logically, both questions are set to blank.

## Dating violence missing detection

date_missing <- victim %>%
  mutate(phy_all_na = ifelse(is.na(date_phy), 1, 0),
         sex_all_na = ifelse(is.na(date_sex), 1, 0),
         phy_struc_na = ifelse(date_phy_re == "no dating", 1, 0),
         sex_struc_na = ifelse(date_sex_re == "no dating", 1, 0)
         )

table(date_missing$phy_all_na, date_missing$sex_all_na, useNA = "always")
table(date_missing$date_phy_re, date_missing$date_sex_re, useNA = "always")
table(date_missing$phy_struc_na, date_missing$sex_struc_na, useNA = "always")

### recoded these variables for sensitivity checks
victim <- victim %>%
  mutate(
    # Strategy 1: Only recode when BOTH say "no dating";
    # recode single "no dating" conflicts to NA
    date_phy_struc_re1 = case_when(
      date_phy_re == "no dating" & date_sex_re == "no dating" ~ "no dating",
      date_phy_re == "no dating" & date_sex_re != "no dating" ~ NA_character_,
      TRUE ~ date_phy_re
    ),
    date_sex_struc_re1 = case_when(
      date_phy_re == "no dating" & date_sex_re == "no dating" ~ "no dating",
      date_phy_re == "no dating" & date_sex_re != "no dating" ~ NA_character_,
      TRUE ~ date_sex_re
    ),
    # Strategy 2: Recode all structural missings to "no dating"
    # (if EITHER variable says "no dating", assume no dating)
    date_phy_struc_re2 = case_when(
      date_phy_re == "no dating" | date_sex_re == "no dating" ~ "no dating",
      TRUE ~ date_phy_re
    ),
    date_sex_struc_re2 = case_when(
      date_phy_re == "no dating" | date_sex_re == "no dating" ~ "no dating",
      TRUE ~ date_sex_re
    ),

    # Strategy 3: Recode all structural missings to NA
    # (any "no dating" response creates missing data)
    date_phy_struc_re3 = case_when(
      date_phy_re == "no dating" | date_sex_re == "no dating" ~ NA_character_,
      TRUE ~ date_phy_re
    ),
    date_sex_struc_re3 = case_when(
      date_phy_re == "no dating" | date_sex_re == "no dating" ~ NA_character_,
      TRUE ~ date_sex_re
    )
  )

victim_no_design <- victim |>
  dplyr::select(-c(id))

na_percent <- sapply(victim_no_design, function(x) mean(is.na(x)) * 100)

na_percent_df <- data.frame(
  variable   = names(na_percent),
  na_percent = round(na_percent, 2)
)

na_percent_df

# The complete-case model in 02_sample.R uses date_phy_re and date_sex_re directly.
## Violence
yrbs2023 <- yrbs2023 %>%
  mutate(
    fight = ifelse(QN16 == 1, 1, 0),
    fight_school = ifelse(QN17 == 1, 1, 0),
    weapon_school = ifelse(QN12 == 1, 1, 0),
    seatbelt_nouse = ifelse(Q8 <= 2, 1, 0),
    ride_drinkdrive = ifelse(QN9 == 1, 1, 0),
    ride_drink = case_when(
      Q10 == 1 ~ "No driving",
      Q10 == 2 ~ "0",
      Q10 >= 3 ~ "1"
    ),
    ride_text = case_when(
      Q11 == 1 ~ "No driving",
      Q11 == 2 ~ "0",
      Q11 >=3 ~ "1"
    )
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    fight = ifelse(QN16 == 1, 1, 0),
    fight_school = ifelse(QN17 == 1, 1, 0),
    weapon_school = ifelse(QN12 == 1, 1, 0),
    seatbelt_nouse = ifelse(QN8 == 1, 1, 0),
    ride_drinkdrive = ifelse(QN9 == 1, 1, 0),
    ride_drink = case_when(
      Q10 == 1 ~ "No driving",
      Q10 == 2 ~ "0",
      Q10 >=3 ~ "1"
    ),
    ride_text = case_when(
      Q11 == 1 ~ "No driving",
      Q11 == 2 ~ "0",
      Q11 >=3 ~ "1"
    )
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    fight = ifelse(QN17 == 1, 1, 0),
    fight_school = ifelse(QN18 == 1, 1, 0),
    weapon_school = ifelse(QN14 ==1, 1, 0),
    seatbelt_nouse = ifelse(QN8 == 1, 1, 0),
    ride_drinkdrive = ifelse(QN9 == 1, 1, 0),
    ride_drink = case_when(
      Q10 == 1 ~ "No driving",
      Q10 == 2 ~ "0",
      Q10 >= 3 ~ "1"
    ),
    ride_text = case_when(
      Q11 == 1 ~ "No driving",
      Q11 == 2 ~ "0",
      Q11 >= 3 ~ "1"
    )
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    fight = ifelse(QN17 == 1, 1, 0),
    fight_school = ifelse(QN18 == 1, 1, 0),
    weapon_school = ifelse(QN14 ==1, 1, 0),
    seatbelt_nouse = ifelse(QN8 == 1, 1, 0),
    ride_drinkdrive = ifelse(QN9 == 1, 1, 0),
    ride_drink = case_when(
      Q10 == 1 ~ "No driving",
      Q10 == 2 ~ "0",
      Q10 >= 3 ~ "1"
    ),
    ride_text = case_when(
      Q11 == 1 ~ "No driving",
      Q11 == 2 ~ "0",
      Q11 >=3 ~ "1"
    )
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    fight = ifelse(QN18 == 1, 1, 0),
    fight_school = ifelse(QN20 == 1, 1, 0),
    fight_injury = ifelse(QN19 == 1, 1, 0),
    weapon_school = ifelse(QN13 ==1, 1, 0),
    seatbelt_nouse = ifelse(QN9 == 1, 1, 0), # never or rarely
    ride_drinkdrive = ifelse(QN10 == 1, 1, 0),
    ride_drink = case_when(
      Q11 == 1 ~ "No driving",
      Q11 == 2 ~ "0",
      Q11 >=3 ~ "1"
    ),
    ride_text = case_when(
      Q12 == 1 ~ "No driving",
      Q12 == 2 ~ "0",
      Q12 >=3 ~ "1"
    )
  )

#subset
name_fight <- c()
for (i in 1:length(year)) {
  name_fight <- c(name_fight, paste0("fight", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, fight, fight_school, weapon_school, seatbelt_nouse, ride_drinkdrive, ride_drink, ride_text))

  assign(name_fight[i], df)
}

### combine dataset
fight <- rbind(fight2015, fight2017, fight2019, fight2021, fight2023)

### Missing pattern in physical fighting
fight_na <- fight %>%
  mutate(
    fight_na = ifelse(is.na(fight), 1, 0),
    fight_school_na = ifelse(is.na(fight_school), 1, 0)
  )

table(fight_na$fight_na, fight_na$fight_school_na, useNA = "always")

fight <- fight %>%
  mutate(
    # Strategy 1: 1 if ANY fighting; 0 if BOTH are "no";
    # missing only if BOTH are missing
    phy_fight_1 = case_when(
      is.na(fight) & is.na(fight_school) ~ NA_real_,
      fight == 1 | fight_school == 1 ~ 1,
      fight == 0 & fight_school == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    # Strategy 2: 1 if ANY fighting; 0 if BOTH are "no";
    # missing if EITHER is missing
    phy_fight_2 = case_when(
      is.na(fight) | is.na(fight_school) ~ NA_real_,
      fight == 1 | fight_school == 1 ~ 1,
      fight == 0 & fight_school == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    # Strategy 3 follows the missingness of the school fighting item.
    phy_fight_3 = case_when(
      is.na(fight_school) ~ NA_real_,
      fight == 1 | fight_school == 1 ~ 1,
      TRUE ~ 0
    )
  )

# To maximise sample size, combined general fighting and fighting in school in one variable and use the missing from school fighting.

fight_no_design <- fight |>
  dplyr::select(-c(id))

na_percent <- sapply(fight_no_design, function(x) mean(is.na(x)) * 100)

na_percent_df <- data.frame(
  variable   = names(na_percent),
  na_percent = round(na_percent, 2)
)

na_percent_df

## Smoking
yrbs2023 <- yrbs2023 %>%
  mutate(
    smoke_ever_bin = ifelse(QN31 == 1, 1, 0),
    smoke_age = ifelse(Q32 == 1, NA, Q32 - 1),
    smoke_before_13 = case_when(
      Q32 == 1 ~ "No smoking",
      QN32 == 1 ~ "1",
      Q32 >= 5 ~ "0"
    ),
    smoke_nostop = case_when(
      Q40 == 1 ~ "No smoking",
      Q40 == 2 ~ "0",
      Q40 == 3 ~ "1"
    ),
    smoke_30d_bin = ifelse(QN33 == 1, 1, 0), #30d
    smoke_10cigar = ifelse(QN34 == 1, 1, 0),
    evapor_ever_bin = ifelse(QN35 == 1, 1, 0),
    evapor_30d_bin = ifelse(QN36 == 1, 1, 0),
    smokeless_30d_bin = ifelse(QN38 == 1, 1, 0),
    cigar_30d_bin = ifelse(QN39 == 1, 1, 0),
    smoke_quit = ifelse(QN40 == 1, 1, 0)
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    smoke_ever_bin = ifelse(QN30 == 1, 1, 0),
    smoke_age = ifelse(Q31 == 1, NA, Q31 - 1),
    smoke_before_13 = case_when(
      Q31 == 1 ~ "No smoking",
      QN31 == 1 ~ "1",
      Q31 >= 5 ~ "0"
    ),
    smoke_nostop = case_when(
      Q39 == 1 ~ "No smoking",
      Q39 == 2 ~ "0",
      Q39 == 3 ~ "1"
    ),
    smoke_30d_bin = ifelse(QN32 == 1, 1, 0),
    evapor_ever_bin = ifelse(QN34 == 1, 1, 0),
    evapor_30d_bin = ifelse(QN35 == 1, 1, 0),
    smokeless_30d_bin = ifelse(QN37 == 1, 1, 0),
    cigar_30d_bin = ifelse(QN38 == 1, 1, 0),
    smoke_quit = ifelse(QN39 == 1, 1, 0)
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    smoke_ever_bin = ifelse(QN30 == 1, 1, 0),
    smoke_age = ifelse(Q31 == 1, NA, Q31 - 1),
    smoke_before_13 = case_when(
      Q31 == 1 ~ "No smoking",
      QN31 == 1 ~ "1",
      Q31 >= 5 ~ "0"
    ),
    smoke_nostop = case_when(
      Q39 == 1 ~ "No smoking",
      Q39 == 2 ~ "0",
      Q39 == 3 ~ "1"
    ),
    smoke_30d_bin = ifelse(QN32 == 1, 1, 0),
    evapor_ever_bin = ifelse(QN34 == 1, 1, 0),
    evapor_30d_bin = ifelse(QN35 == 1, 1, 0),
    smokeless_30d_bin = ifelse(QN37 == 1, 1, 0),
    cigar_30d_bin = ifelse(QN38 == 1, 1, 0),
    smoke_quit = ifelse(QN39 == 1, 1, 0)
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    smoke_ever_bin = ifelse(QN30 == 1, 1, 0),
    smoke_age = ifelse(Q31 == 1, NA, Q31 - 1),
    smoke_before_13 = case_when(
      Q31 == 1 ~ "No smoking",
      QN31 == 1 ~ "1",
      Q31 >= 5 ~ "0"
    ),
    smoke_nostop = case_when(
      Q39 == 1 ~ "No smoking",
      Q39 == 2 ~ "0",
      Q39 == 3 ~ "1"
    ),
    smoke_30d_bin = ifelse(QN32 == 1, 1, 0),
    evapor_ever_bin = ifelse(QN34 == 1, 1, 0),
    evapor_30d_bin = ifelse(QN35 == 1, 1, 0),
    smokeless_30d_bin = ifelse(QN37 == 1, 1, 0),
    cigar_30d_bin = ifelse(QN38 == 1, 1, 0),
    smoke_quit = ifelse(QN39 == 1, 1, 0)
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    smoke_ever_bin = ifelse(QN31 == 1, 1, 0),
    smoke_age = ifelse(Q32 == 1, NA, Q32 - 1),
    smoke_before_13 = case_when(
      Q32 == 1 ~ "No smoking",
      QN32 == 1 ~ "1",
      Q32 >= 5 ~ "0"
    ),
    smoke_nostop = case_when(
      Q36 == 1 ~ "No smoking",
      Q36 == 2 ~ "0",
      Q36 == 3 ~ "1" # didn't quit smoking
    ),
    smoke_30d_bin = ifelse(QN33 == 1, 1, 0),
    evapor_ever_bin = ifelse(QN39 == 1, 1, 0),
    evapor_30d_bin = ifelse(QN40 == 1, 1, 0),
    smokeless_30d_bin = ifelse(QN37 == 1, 1, 0),
    cigar_30d_bin = ifelse(QN38 == 1, 1, 0),
    smoke_quit = ifelse(QN36 == 1, 1, 0)
  )

#subset
name_smoke <- c()
for (i in 1:length(year)) {
  name_smoke <- c(name_smoke, paste0("smoke", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, smoke_ever_bin, smokeless_30d_bin, cigar_30d_bin, evapor_ever_bin, smoke_30d_bin, evapor_30d_bin, smoke_before_13, smoke_nostop))

  assign(name_smoke[i], df)
}

### combine dataset
smoke <- rbind(smoke2015, smoke2017, smoke2019, smoke2021, smoke2023)

### Conflict pattern in missing

cigarette_na <- smoke %>%
  mutate(
    smoke_ever_bin_na = ifelse(is.na(smoke_ever_bin), 1, 0),
    smoke_30d_bin_na = ifelse(is.na(smoke_30d_bin), 1, 0),
    smoke_before_13_na = ifelse(is.na(smoke_before_13), 1, 0),
    smoke_nostop_na = ifelse(is.na(smoke_nostop), 1, 0)
  )

table(cigarette_na$smoke_ever_bin_na, cigarette_na$smoke_30d_bin_na)
table(cigarette_na$smoke_ever_bin_na, cigarette_na$smoke_before_13_na)
table(cigarette_na$smoke_ever_bin_na, cigarette_na$smoke_nostop_na)

### recode to maximise sample size
smoke <- smoke %>%
  mutate(
    smoke_ever_bin_re = case_when(
      # Code as 1 (ever smoked) if ANY indicator suggests smoking
      smoke_30d_bin == 1 ~ 1,
      smoke_ever_bin == 1 ~ 1,
      smoke_before_13 == "1" | smoke_before_13 == "0" ~ 1,  # Any answer to age questions = smoking
      smoke_nostop == "1" | smoke_nostop == "0" ~ 1,        # Any answer to quit questions = smoking
      smoke_ever_bin == 0 ~ 0,
      smoke_before_13 == "No smoking" | smoke_nostop == "No smoking" ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  mutate(
    smoke_before_13_re = case_when(
      smoke_before_13 == "1" ~ "1",
      smoke_before_13 == "0" ~ "0",
      smoke_before_13 == "No smoking" ~ "No smoking",
      smoke_ever_bin_re == 0 ~ "No smoking",
      TRUE ~ NA_character_
    ),
    smoke_nostop_re = case_when(
      smoke_nostop == "1" ~ "1",
      smoke_nostop == "0" ~ "0",
      smoke_nostop == "No smoking" ~ "No smoking",
      smoke_ever_bin_re == 0 ~ "No smoking",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(
    smoke_30d_bin_re = case_when(
      smoke_ever_bin_re == 0 ~ 0,
      TRUE ~ smoke_30d_bin
    )
  ) %>%
  mutate(
    evapor_ever_bin_re = case_when(
      evapor_30d_bin == 1 ~ 1,
      TRUE ~ evapor_ever_bin
    ),
    evapor_30d_bin_re = case_when(
      evapor_30d_bin == 0 | evapor_ever_bin == 0 ~ 0,
      evapor_30d_bin == 1 ~ 1,
      TRUE ~ NA_real_
    )
  )

# Missing pattern detect
smoke_no_design <- smoke |>
  dplyr::select(-c(id))

na_percent <- sapply(smoke_no_design, function(x) mean(is.na(x)) * 100)

na_percent_df <- data.frame(
  variable   = names(na_percent),
  na_percent = round(na_percent, 2)
)

na_percent_df

## Alcohol
yrbs2023 <- yrbs2023 %>%
  mutate(
    drink_age = ifelse(Q41 == 1, NA, Q41 - 1),
    drink_before_13 = case_when(
      Q41 == 1 ~ "no drinking",
      Q41 == 2 ~ "1",
      Q41 == 3 ~ "0"
    ),
    drink_30d_bin = ifelse(QN42 == 1, 1, 0),
    drink_30d_fre = Q42 - 1,
    binge_30d_bin = ifelse(QN43 == 1, 1, 0),
    binge_30d_fre = Q43 - 1
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    drink_age = ifelse(Q40 == 1, NA, Q40 - 1),
    drink_before_13 = case_when(
      Q40 == 1 ~ "no drinking",
      Q40 == 2 ~ "1",
      Q40 == 3 ~ "0"
    ),
    drink_30d_bin = ifelse(QN41 == 1, 1, 0),
    drink_30d_fre = Q41 - 1,
    binge_30d_bin = ifelse(QN42 == 1, 1, 0),
    binge_30d_fre = Q42 - 1
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    drink_age = ifelse(Q40 == 1, NA, Q40 - 1),
    drink_before_13 = case_when(
      Q40 == 1 ~ "no drinking",
      Q40 == 2 ~ "1",
      Q40 == 3 ~ "0"
    ),
    drink_30d_bin = ifelse(QN41 == 1, 1, 0),
    drink_30d_fre = Q41 - 1,
    binge_30d_bin = ifelse(QN42 == 1, 1, 0),
    binge_30d_fre = Q42 - 1
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    drink_ever_bin = ifelse(QN40 == 1, 1, 0),
    drink_age = ifelse(Q41 == 1, NA, Q41 - 1),
    drink_before_13 = case_when(
      Q41 == 1 ~ "no drinking",
      Q41 == 2 ~ "1",
      Q41 == 3 ~ "0"
    ),
    drink_30d_bin = ifelse(QN42 == 1, 1, 0),
    drink_30d_fre = Q42 - 1,
    binge_30d_bin = ifelse(QN43 == 1, 1, 0),
    binge_30d_fre = Q44 - 1
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    drink_ever_bin = ifelse(QN41 == 1, 1, 0),
    drink_age = ifelse(Q42 == 1, NA, Q42 - 1),
    drink_before_13 = case_when(
      Q42 == 1 ~ "no drinking",
      Q42 == 2 ~ "1",
      Q42 == 3 ~ "0"
    ),
    drink_30d_bin = ifelse(QN43 == 1, 1, 0),
    drink_30d_fre = Q43 - 1,
    binge_30d_bin = ifelse(QN44 == 1, 1, 0),
    binge_30d_fre = Q44 - 1
  )

name_drink <- c()
for (i in 1:length(year)) {
  name_drink <- c(name_drink, paste0("drink", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, drink_30d_bin, binge_30d_bin, drink_before_13))

  assign(name_drink[i], df)
}

### combine dataset
drink <- rbind(drink2015, drink2017, drink2019, drink2021, drink2023)

### maximize sample size
drink <- drink %>%
  mutate(
    drink_30d_bin_re = case_when(
      # Code as 1 if ANY indicator suggests drinking
      drink_30d_bin == 1 ~ 1,
      binge_30d_bin == "0" | binge_30d_bin == "1" ~ 1,  # Any binge answer = drinking

      # Code as 0 if indicators show no drinking
      drink_30d_bin == 0 ~ 0,
      binge_30d_bin == "no drinking" ~ 0,

      # Missing only if both are missing
      TRUE ~ NA_real_
    ),
    binge_30d_bin_re = case_when(
      drink_30d_bin_re == 0 ~ "no drinking",
      binge_30d_bin == "0" ~ "0",
      binge_30d_bin == "1" ~ "1",
      TRUE ~ NA_character_
    )
  )
# Missing pattern detect
drink_no_design <- drink |>
  dplyr::select(-c(id))

na_percent <- sapply(drink_no_design, function(x) mean(is.na(x)) * 100)

na_percent_df <- data.frame(
  variable   = names(na_percent),
  na_percent = round(na_percent, 2)
)

na_percent_df

## Marijuana use
yrbs2023 <- yrbs2023 %>%
  mutate(
    mari_ever_bin = ifelse(QN46 == 1, 1, 0),
    mari_ever_fre = Q46 - 1,
    mari_30d_bin = ifelse(QN48 == 1, 1, 0),
    mari_30d_fre = Q48 - 1,
    mari_age = ifelse(Q47 == 1, NA, Q47 - 1),
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    mari_ever_bin = ifelse(QN45 == 1, 1, 0),
    mari_ever_fre = Q45 - 1,
    mari_30d_bin = ifelse(QN47 == 1, 1, 0),
    mari_30d_fre = Q47 - 1,
    mari_age = ifelse(Q46 == 1, NA, Q46 - 1),
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    mari_ever_bin = ifelse(QN45 == 1, 1, 0),
    mari_ever_fre = Q45 - 1,
    mari_30d_bin = ifelse(QN47 == 1, 1, 0),
    mari_30d_fre = Q47 - 1,
    mari_age = ifelse(Q46 == 1, NA, Q46 - 1),
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    mari_ever_bin = ifelse(QN46 == 1, 1, 0),
    mari_ever_fre = Q46 - 1,
    mari_30d_bin = ifelse(QN48 == 1, 1, 0),
    mari_30d_fre = Q48 - 1,
    mari_age = ifelse(Q47 == 1, NA, Q47 - 1),
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    mari_ever_bin = ifelse(QN47 == 1, 1, 0),
    mari_ever_fre = Q47 - 1,
    mari_30d_bin = ifelse(QN49 == 1, 1, 0),
    mari_30d_fre = Q49 - 1,
    mari_age = ifelse(Q48 == 1, NA, Q48 - 1),
  )

name_mari <- c()
for (i in 1:length(year)) {
  name_mari <- c(name_mari, paste0("mari", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, mari_ever_bin, mari_30d_bin)
    )

  assign(name_mari[i], df)
}
### combine dataset
mari<- rbind(mari2015, mari2017, mari2019, mari2021, mari2023)

## Recode missing
mari <- mari %>%
  mutate(
    mari_ever_bin_re = case_when(
      # Code as 1 if ANY indicator suggests marijuana use
      mari_30d_bin == 1 ~ 1,
      mari_ever_bin == 1 ~ 1,

      # Code as 0 if any indicator shows no use
      mari_ever_bin == 0 ~ 0,
      mari_30d_bin == 0 ~ 0,

      # Missing only if both are missing
      TRUE ~ NA_real_
    ),
    mari_30d_bin_re = case_when(
      # Preserve valid mari_30d_bin data
      mari_30d_bin == 1 ~ 1,
      mari_30d_bin == 0 ~ 0,

      # If mari_30d is missing but mari_ever shows no use, code as 0
      mari_ever_bin_re == 0 ~ 0,

      # Missing if mari_30d missing and ever use is positive or missing
      TRUE ~ NA_real_
    )
  )

# Missing pattern detect
mari_no_design <- mari |>
  dplyr::select(-c(id))

na_percent <- sapply(mari_no_design, function(x) mean(is.na(x)) * 100)

na_percent_df <- data.frame(
  variable   = names(na_percent),
  na_percent = round(na_percent, 2)
)

na_percent_df

## Illegal use
yrbs2023 <- yrbs2023 %>%
  mutate(
    pre_ever_bin = ifelse(QN49 == 1, 1, 0),
    pre_ever_fre = Q49 - 1,
    coca_ever_bin = ifelse(QN50 == 1, 1, 0),
    coca_ever_fre = Q50 - 1,
    inhal_ever_bin = ifelse(QN51 == 1, 1, 0),
    inhal_ever_fre = Q51 - 1,
    heroin_ever_bin = ifelse(QN52 == 1, 1, 0),
    heroin_ever_fre = Q52 - 1,
    meth_ever_bin = ifelse(QN53 == 1, 1, 0),
    meth_ever_fre = Q53 - 1,
    ecst_ever_bin = ifelse(QN54 == 1, 1, 0),
    ecst_ever_fre = Q54 - 1,
    inject_ever_bin = ifelse(QN55 == 1, 1, 0)
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    pre_ever_bin = ifelse(QN49 == 1, 1, 0),
    pre_ever_fre = Q49 - 1,
    coca_ever_bin = ifelse(QN50 == 1, 1, 0),
    coca_ever_fre = Q50 - 1,
    inhal_ever_bin = ifelse(QN51 == 1, 1, 0),
    inhal_ever_fre = Q51 - 1,
    heroin_ever_bin = ifelse(QN52 == 1, 1, 0),
    heroin_ever_fre = Q52 - 1,
    meth_ever_bin = ifelse(QN53 == 1, 1, 0),
    meth_ever_fre = Q53 - 1,
    ecst_ever_bin = ifelse(QN54 == 1, 1, 0),
    ecst_ever_fre = Q54 - 1,
    inject_ever_bin = ifelse(QN55 == 1, 1, 0)
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    pre_ever_bin = ifelse(QN49 == 1, 1, 0),
    pre_ever_fre = Q49 - 1,
    coca_ever_bin = ifelse(QN50 == 1, 1, 0),
    coca_ever_fre = Q50 - 1,
    inhal_ever_bin = ifelse(QN51 == 1, 1, 0),
    inhal_ever_fre = Q51 - 1,
    heroin_ever_bin = ifelse(QN52 == 1, 1, 0),
    heroin_ever_fre = Q52 - 1,
    meth_ever_bin = ifelse(QN53 == 1, 1, 0),
    meth_ever_fre = Q53 - 1,
    ecst_ever_bin = ifelse(QN54 == 1, 1, 0),
    ecst_ever_fre = Q54 - 1,
    steroid_ever_bin = ifelse(QN55 == 1, 1, 0),
    steroid_ever_fre = Q55 - 1,
    inject_ever_bin = ifelse(QN56 == 1, 1, 0)
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    pre_ever_bin = ifelse(QN56 == 1, 1, 0),
    pre_ever_fre = Q56 - 1,
    coca_ever_bin = ifelse(QN49 == 1, 1, 0),
    coca_ever_fre = Q49 - 1,
    inhal_ever_bin = ifelse(QN50 == 1, 1, 0),
    inhal_ever_fre = Q50 - 1,
    heroin_ever_bin = ifelse(QN51 == 1, 1, 0),
    heroin_ever_fre = Q51 - 1,
    meth_ever_bin = ifelse(QN52 == 1, 1, 0),
    meth_ever_fre = Q52 - 1,
    ecst_ever_bin = ifelse(QN53 == 1, 1, 0),
    ecst_ever_fre = Q53 - 1,
    steroid_ever_bin = ifelse(QN55 == 1, 1, 0),
    steroid_ever_fre = Q55 - 1,
    inject_ever_bin = ifelse(QN57 == 1, 1, 0)
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    pre_ever_bin = ifelse(QN57 == 1, 1, 0),
    pre_ever_fre = Q57 - 1,
    coca_ever_bin = ifelse(QN50 == 1, 1, 0),
    coca_ever_fre = Q50 - 1,
    inhal_ever_bin = ifelse(QN51 == 1, 1, 0),
    inhal_ever_fre = Q51 - 1,
    heroin_ever_bin = ifelse(QN52 == 1, 1, 0),
    heroin_ever_fre = Q52 - 1,
    meth_ever_bin = ifelse(QN53 == 1, 1, 0),
    meth_ever_fre = Q53 - 1,
    ecst_ever_bin = ifelse(QN54 == 1, 1, 0),
    ecst_ever_fre = Q54 - 1,
    steroid_ever_bin = ifelse(QN56 == 1, 1, 0),
    steroid_ever_fre = Q56 - 1,
    inject_ever_bin = ifelse(QN58 == 1, 1, 0)
  )

#subset
name_drug <- c()
for (i in 1:length(year)) {
  name_drug <- c(name_drug, paste0("drug", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, pre_ever_bin, coca_ever_bin, inhal_ever_bin, heroin_ever_bin, meth_ever_bin, ecst_ever_bin, inject_ever_bin))

  assign(name_drug[i], df)
}
### combine dataset
drug<- rbind(drug2015, drug2017, drug2019, drug2021, drug2023)
## Risky sex
yrbs2023 <- yrbs2023 %>%
  mutate(
    sex_bin = ifelse(QN56 == 1, 1, 0),
    early_sex = case_when(
      Q57 == 1 ~ "no sex",
      Q57 %in% c(2, 3) ~ "1",
      Q57 >= 4 ~ "0",
      TRUE ~ NA_character_
    ),
    multi_total = case_when(
      # Had sexual intercourse with four or more persons during their life
      Q58 == 1 ~ "no sex",
      Q58 %in% c(5:7) ~ "1",
      Q58 %in% c(2:4) ~ "0",
      TRUE ~ NA_character_
    ),
    multi_3m = case_when(
      # had sexual intercourse with at least one person, during the 3 months before the survey
      Q59 == 1 ~ "no sex entire life",
      Q59 == 2 ~ "None during past 3 months",
      Q59 %in% c(3:8) ~ "1",
      TRUE ~ NA_character_
    ),
    sex_drug = case_when(
      Q60 == 1 ~ "no sex",
      Q60 == 2 ~ "1",
      Q60 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    sex_condomn = case_when(
      Q61 == 1 ~ "no sex",
      Q61 == 2 ~ "1",
      Q61 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    HIV_test = case_when(
      Q81 == 1 ~ 1,
      Q81 == 2 ~ 0,
      TRUE ~ NA_real_
    )
    )

yrbs2021 <- yrbs2021 %>%
  mutate(
    sex_bin = ifelse(QN57 == 1, 1, 0),
    early_sex = case_when( # Had sexual intercourse for the first time before age 13 years
      Q58 == 1 ~ "no sex",
      Q58 %in% c(2, 3) ~ "1",
      Q58 >= 4 ~ "0",
      TRUE ~ NA_character_
    ),
    multi_total = case_when(
      # Had sexual intercourse with four or more persons during their life
      Q59 == 1 ~ "no sex",
      Q59 %in% c(5:7) ~ "1",
      Q59 %in% c(2:4) ~ "0",
      TRUE ~ NA_character_
    ),
    multi_3m = case_when(
      # had sexual intercourse with at least one person, during the 3 months before the survey
      Q60 == 1 ~ "no sex entire life",
      Q60 == 2 ~ "None during past 3 months",
      Q60 %in% c(3:8) ~ "1",
      TRUE ~ NA_character_
    ),
    sex_drug = case_when(
      Q61 == 1 ~ "no sex",
      Q61 == 2 ~ "1",
      Q61 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    sex_condomn = case_when(
      Q62 == 1 ~ "no sex",
      Q62 == 2 ~ "1",
      Q62 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    HIV_test = case_when(
      Q82 == 1 ~ 1,
      Q82 == 2 ~ 0,
      TRUE ~ NA_real_
    )
    )

yrbs2019 <- yrbs2019 %>%
  mutate(
    sex_bin = ifelse(QN58 == 1, 1, 0),
    early_sex = case_when( # Had sexual intercourse for the first time before age 13 years
      Q59 == 1 ~ "no sex",
      Q59 %in% c(2, 3) ~ "1",
      Q59 >= 4 ~ "0",
      TRUE ~ NA_character_
    ),
    multi_total = case_when(
      # Had sexual intercourse with four or more persons during their life
      Q60 == 1 ~ "no sex",
      Q60 %in% c(5:7) ~ "1",
      Q60 %in% c(2:4) ~ "0",
      TRUE ~ NA_character_
    ),
    multi_3m = case_when(
      # had sexual intercourse with at least one person, during the 3 months before the survey
      Q61 == 1 ~ "no sex entire life",
      Q61 == 2 ~ "None during past 3 months",
      Q61 %in% c(3:8) ~ "1",
      TRUE ~ NA_character_
    ),
    sex_drug = case_when(
      Q62 == 1 ~ "no sex",
      Q62 == 2 ~ "1",
      Q62 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    sex_condomn = case_when(
      Q63 == 1 ~ "no sex",
      Q63 == 2 ~ "1",
      Q63 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    HIV_test = case_when(
      Q84 == 1 ~ 1,
      Q84 == 2 ~ 0,
      TRUE ~ NA_real_
    )
    )

yrbs2017 <- yrbs2017 %>%
  mutate(
    sex_bin = ifelse(QN59 == 1, 1, 0),
    early_sex = case_when( # Had sexual intercourse for the first time before age 13 years
      Q60 == 1 ~ "no sex",
      Q60 %in% c(2, 3) ~ "1",
      Q60 >= 4 ~ "0",
      TRUE ~ NA_character_
    ),
    multi_total = case_when(
      # Had sexual intercourse with four or more persons during their life
      Q61 == 1 ~ "no sex",
      Q61 %in% c(5:7) ~ "1",
      Q61 %in% c(2:4) ~ "0",
      TRUE ~ NA_character_
    ),
    multi_3m = case_when(
      # had sexual intercourse with at least one person, during the 3 months before the survey
      Q62 == 1 ~ "no sex entire life",
      Q62 == 2 ~ "None during past 3 months",
      Q62 %in% c(3:8) ~ "1",
      TRUE ~ NA_character_
    ),
    sex_drug = case_when(
      Q63 == 1 ~ "no sex",
      Q63 == 2 ~ "1",
      Q63 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    sex_condomn = case_when(
      Q64 == 1 ~ "no sex",
      Q64 == 2 ~ "1",
      Q64 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    HIV_test = case_when(
      Q85 == 1 ~ 1,
      Q85 == 2 ~ 0,
      TRUE ~ NA_real_
    )
    )

yrbs2015 <- yrbs2015 %>%
  mutate(
    sex_bin = ifelse(QN60 == 1, 1, 0),
    early_sex = case_when( # Had sexual intercourse for the first time before age 13 years
      Q61 == 1 ~ "no sex",
      Q61 %in% c(2, 3) ~ "1",
      Q61 >= 4 ~ "0",
      TRUE ~ NA_character_
    ),
    multi_total = case_when(
      # Had sexual intercourse with four or more persons during their life
      Q62 == 1 ~ "no sex",
      Q62 %in% c(5:7) ~ "1",
      Q62 %in% c(2:4) ~ "0",
      TRUE ~ NA_character_
    ),
    multi_3m = case_when(
      # had sexual intercourse with at least one person, during the 3 months before the survey
      Q63 == 1 ~ "no sex entire life",
      Q63 == 2 ~ "None during past 3 months",
      Q63 %in% c(3:8) ~ "1",
      TRUE ~ NA_character_
    ),
    sex_drug = case_when(
      Q64 == 1 ~ "no sex",
      Q64 == 2 ~ "1",
      Q64 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    sex_condomn = case_when(
      Q65 == 1 ~ "no sex",
      Q65 == 2 ~ "1",
      Q65 == 3 ~ "0",
      TRUE ~ NA_character_
    ),
    HIV_test = case_when(
      Q85 == 1 ~ 1,
      Q85 == 2 ~ 0,
      TRUE ~ NA_real_
    )
    )

#subset
name_sex <- c()
for (i in 1:length(year)) {
  name_sex <- c(name_sex, paste0("sex", year[i]))
}

library(dplyr)
for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, sex_bin, multi_total, multi_3m, sex_drug, sex_condomn, early_sex, HIV_test))

  assign(name_sex[i], df)
}
### combine dataset
sex<- rbind(sex2015, sex2017, sex2019, sex2021, sex2023)

### maximize sample size
sex <- sex %>%
  mutate(
    sex_bin_re = case_when(
      # Code as 1 if ANY indicator suggests sexual activity
      sex_bin == 1 ~ 1,
      multi_total %in% c("0", "1") ~ 1,
      multi_3m %in% c("None during past 3 months", "1") ~ 1,
      sex_drug %in% c("0", "1") ~ 1,
      sex_condomn %in% c("0", "1") ~ 1,
      early_sex %in% c("0", "1") ~ 1,

      # Code as 0 if all available indicators show no sexual activity
      sex_bin == 0 ~ 0,
      (multi_total == "no sex" | is.na(multi_total)) &
      (multi_3m == "no sex entire life" | is.na(multi_3m)) &
      (sex_drug == "no sex" | is.na(sex_drug)) &
      (sex_condomn == "no sex" | is.na(sex_condomn)) &
      (early_sex == "no sex" | is.na(early_sex)) ~ 0,

      # Missing only if all variables are missing
      TRUE ~ NA_real_
    )
  ) %>%
  mutate(
    multi_total_re = case_when(
      multi_total %in% c("0", "1") ~ multi_total,
      multi_total == "no sex" ~ "no sex",
      sex_bin_re == 0 ~ "no sex",
      TRUE ~ NA_character_
    ),
    multi_3m_re = case_when(
      multi_3m %in% c("None during past 3 months", "1") ~ multi_3m,
      multi_3m == "no sex entire life" ~ "no sex entire life",
      sex_bin_re == 0 ~ "no sex entire life",
      TRUE ~ NA_character_
    ),
    sex_drug_re = case_when(
      sex_drug %in% c("0", "1") ~ sex_drug,
      sex_drug == "no sex" ~ "no sex",
      sex_bin_re == 0 ~ "no sex",
      TRUE ~ NA_character_
    ),
    sex_condomn_re = case_when(
      sex_condomn %in% c("0", "1") ~ sex_condomn,
      sex_condomn == "no sex" ~ "no sex",
      sex_bin_re == 0 ~ "no sex",
      TRUE ~ NA_character_
    ),

    # Early sexual initiation
    early_sex_re = case_when(
      early_sex %in% c("0", "1") ~ early_sex,
      early_sex == "no sex" ~ "no sex",
      sex_bin_re == 0 ~ "no sex",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(
    risky_sex = case_when(
       (multi_3m == "1" | multi_total == "1") & sex_condomn_re == "1" ~ "1",
      # Not risky: Sexually active but doesn't meet both risk criteria
      multi_3m == "None during past 3 months" ~"0",
      multi_total_re == "1" & sex_condomn_re == "0" ~ "0",
      multi_3m == "no sex entire life" ~ "no sex",
      multi_total_re == "no sex" ~ "no sex",
      sex_bin == 0 ~ "no sex",
      # Missing
      TRUE ~ NA_character_
  ),
    risky_sex_re = case_when(
      # Risky: Multiple partners AND didn't use condom
      (multi_3m_re == "1" | multi_total_re == "1") & sex_condomn_re == "1" ~ 1,
      # Not risky: Sexually active but doesn't meet both risk criteria
      sex_bin_re == 1 ~ 0,
      # No sexual activity
      sex_bin_re == 0 ~ 0,
      # Missing
      TRUE ~ NA_real_
  )
)

# Missing pattern detect
sex_no_design <- sex |>
  dplyr::select(-c(id))

na_percent <- sapply(sex_no_design, function(x) mean(is.na(x)) * 100)

na_percent_df <- data.frame(
  variable   = names(na_percent),
  na_percent = round(na_percent, 2)
)

na_percent_df

## Poor Health
yrbs2023 <- yrbs2023 %>%
  mutate(
    sleep_poor = ifelse(QN85 == 1, 0, 1), # less than 8 hour sleep
    academic_poor = case_when(
      Q87 <= 5 & Q87 >= 4 ~ "1", # Mostly D or F
      Q87 <= 3 ~ "0", # Mostly A to C
      Q87 >= 6 ~ "No applicable"
    ),
    insufficient_breakfast = ifelse(Q75 < 8, 1, 0), # Not everyday breakfast
    poor_exercise = ifelse(Q76 <= 5, 1, 0) # less than 5 days 60 min per day physical exercise
    )

yrbs2021 <- yrbs2021 %>%
  mutate(
    sleep_poor = ifelse(QN86 == 1, 0, 1), # less than 8 hour sleep
    insufficient_breakfast = ifelse(Q76 < 8, 1, 0), # Not everyday breakfast
    poor_exercise = ifelse(Q77 <= 5, 1, 0) # less than 5 days 60 min per day physical exercise
    )

yrbs2019 <- yrbs2019 %>%
  mutate(
    sleep_poor = ifelse(QN88 == 1, 0, 1), # less than 8 hour sleep
    academic_poor = case_when(
      Q89 <= 5 & Q87 >= 4 ~ "1", # Mostly D or F
      Q89 <= 3 ~ "0", # Mostly A to C
      Q89 >= 6 ~ "No applicable"
    ),
    insufficient_breakfast = ifelse(Q77 < 8, 1, 0), # Not everyday breakfast
    poor_exercise = ifelse(Q78 <= 5, 1, 0) # less than 5 days 60 min per day physical exercise
    )

yrbs2017 <- yrbs2017 %>%
  mutate(
    sleep_poor = ifelse(QN88 == 1, 0, 1), # less than 8 hour sleep
    academic_poor = case_when(
      Q89 <= 5 & Q87 >= 4 ~ "1", # Mostly D or F
      Q89 <= 3 ~ "0", # Mostly A to C
      Q89 >= 6 ~ "No applicable"
    ),
    insufficient_breakfast = ifelse(Q78 < 8, 1, 0), # Not everyday breakfast
    poor_exercise = ifelse(Q79 <= 5, 1, 0) # less than 5 days 60 min per day physical exercise
    )

yrbs2015 <- yrbs2015 %>%
  mutate(
    sleep_poor = ifelse(QN88 == 1, 0, 1), # less than 8 hour sleep
    academic_poor = case_when(
      Q89 <= 5 & Q87 >= 4 ~ "1", # Mostly D or F
      Q89 <= 3 ~ "0", # Mostly A to C
      Q89 >= 6 ~ "No applicable"
    ),
    insufficient_breakfast = ifelse(Q79 < 8, 1, 0), # Not everyday breakfast
    poor_exercise = ifelse(Q80 <= 5, 1, 0) # less than 5 days 60 min per day physical exercise
    )

#subset
name_health <- c()
for (i in 1:length(year)) {
  name_health <- c(name_health, paste0("health", year[i]))
}

library(dplyr)
for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, sleep_poor, insufficient_breakfast, poor_exercise))

  assign(name_health[i], df)
}
### combine dataset
health<- rbind(health2015, health2017, health2019, health2021, health2023)
## Sexual orientation
yrbs2023 <- yrbs2023 %>%
  mutate(
    sex_contact = case_when(Q63 == 2 & female == 0 ~ "hetero sex",
                            Q63 == 2 & female == 1 ~ "female sex",
                            Q63 == 3 & female == 0 ~ "male sex",
                            Q63 == 3 & female == 1 ~ "hetero sex",
                            Q63 == 4 ~ "bi sex",
                            Q63 == 1 ~ "No sex"),
    sex_ori = case_when(Q64 == 1 ~"Heterosexual",
                        Q64 == 2 & female == 1 ~ "Les",
                        Q64 == 2 & female == 0 ~ "Gay",
                        Q64 == 3 ~ "Bisexual",
                        Q64 == 5 ~ "Other")
  )

yrbs2021 <- yrbs2021 %>%
  mutate(
    sex_contact = case_when(Q64 == 2 & female == 0 ~ "hetero sex",
                            Q64 == 2 & female == 1 ~ "female sex",
                            Q64 == 3 & female == 0 ~ "male sex",
                            Q64 == 3 & female == 1 ~ "hetero sex",
                            Q64 == 4 ~ "bi sex",
                            Q64 == 1 ~ "No sex"),
    sex_ori = case_when(Q65 == 1 ~"Heterosexual",
                        Q65 == 2 & female == 1 ~ "Les",
                        Q65 == 2 & female == 0 ~ "Gay",
                        Q65 == 3 ~ "Bisexual",
                        Q65 == 5 ~ "Other")
  )

yrbs2019 <- yrbs2019 %>%
  mutate(
    sex_contact = case_when(Q65 == 2 & female == 0 ~ "hetero sex",
                            Q65 == 2 & female == 1 ~ "female sex",
                            Q65 == 3 & female == 0 ~ "male sex",
                            Q65 == 3 & female == 1 ~ "hetero sex",
                            Q65 == 4 ~ "bi sex",
                            Q65 == 1 ~ "No sex"),
    sex_ori = case_when(Q66 == 1 ~"Heterosexual",
                        Q66 == 2 & female == 1 ~ "Les",
                        Q66 == 2 & female == 0 ~ "Gay",
                        Q66 == 3 ~ "Bisexual",
                        Q66 == 4 ~ "Other")
  )

yrbs2017 <- yrbs2017 %>%
  mutate(
    sex_contact = case_when(Q66 == 2 & female == 0 ~ "hetero sex",
                            Q66 == 2 & female == 1 ~ "female sex",
                            Q66 == 3 & female == 0 ~ "male sex",
                            Q66 == 3 & female == 1 ~ "hetero sex",
                            Q66 == 4 ~ "bi sex",
                            Q66 == 1 ~ "No sex"),
    sex_ori = case_when(Q67 == 1 ~"Heterosexual",
                        Q67 == 2 & female == 1 ~ "Les",
                        Q67 == 2 & female == 0 ~ "Gay",
                        Q67 == 3 ~ "Bisexual",
                        Q67 == 4 ~ "Other")
  )

yrbs2015 <- yrbs2015 %>%
  mutate(
    sex_contact = case_when(Q67 == 2 & female == 0 ~ "hetero sex",
                            Q67 == 2 & female == 1 ~ "female sex",
                            Q67 == 3 & female == 0 ~ "male sex",
                            Q67 == 3 & female == 1 ~ "hetero sex",
                            Q67 == 4 ~ "bi sex",
                            Q67 == 1 ~ "No sex"),
    sex_ori = case_when(Q68 == 1 ~"Heterosexual",
                        Q68 == 2 & female == 1 ~ "Les",
                        Q68 == 2 & female == 0 ~ "Gay",
                        Q68 == 3 ~ "Bisexual",
                        Q68 == 4 ~ "Other")
  )

#subset
name_ori <- c()
for (i in 1:length(year)) {
  name_ori <- c(name_ori, paste0("ori", year[i]))
}

library(dplyr)
for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, sex_ori, sex_contact))

  assign(name_ori[i], df)
}
### combine dataset
ori<- rbind(ori2015, ori2017, ori2019, ori2021, ori2023)

ori <- ori %>%
  mutate(sex_ori_re = ifelse(sex_ori == "Gay" | sex_ori == "Les", "Homosexual", sex_ori),
         sex_contact_re = ifelse(sex_contact == "male sex" | sex_contact == "female sex", "homo sex", sex_contact))
## Suicide 12month
yrbs2023 <- yrbs2023 %>%
  mutate(hopeless = ifelse(Q25 == 1, 1, 0),
         sui_idea = ifelse(Q26 == 1, 1, 0),
         sui_plan = ifelse(Q27 == 1, 1, 0),
         sui_attpt = ifelse(Q28 >= 2, 1, 0),
         sui_injry = ifelse(Q29 == 2, 1, 0),
         sui_fre = Q28 -1)

yrbs2021 <- yrbs2021 %>%
  mutate(hopeless = ifelse(Q25 == 1, 1, 0),
         sui_idea = ifelse(Q26 == 1, 1, 0),
         sui_plan = ifelse(Q27 == 1, 1, 0),
         sui_attpt = ifelse(Q28 >= 2, 1, 0),
         sui_injry = ifelse(Q29 == 2, 1, 0),
         sui_fre = Q28 -1)

yrbs2019 <- yrbs2019 %>%
  mutate(hopeless = ifelse(Q25 == 1, 1, 0),
         sui_idea = ifelse(Q26==1, 1, 0),
         sui_plan = ifelse(Q27==1, 1, 0),
         sui_attpt = ifelse(Q28>=2 & Q28<=5, 1, 0),
         sui_injry = ifelse(Q29==2, 1, 0),
         sui_fre = Q28-1)

yrbs2017 <- yrbs2017 %>%
  mutate(hopeless = ifelse(Q25 == 1, 1, 0),
         sui_idea = ifelse(Q26==1, 1, 0),
         sui_plan = ifelse(Q27==1, 1, 0),
         sui_attpt = ifelse(Q28>=2 & Q28<=5, 1, 0),
         sui_injry = ifelse(Q29==2, 1, 0),
         sui_fre = Q28-1)

yrbs2015 <- yrbs2015 %>%
  mutate(hopeless = ifelse(Q26 == 1, 1, 0),
         sui_idea = ifelse(Q27==1, 1, 0),
         sui_plan = ifelse(Q28==1, 1, 0),
         sui_attpt = ifelse(Q29>=2 & Q29<=5, 1, 0),
         sui_injry = ifelse(Q30==2, 1, 0),
         sui_fre = Q29-1)

#subset
name_sui <- c()
for (i in 1:length(year)) {
  name_sui <- c(name_sui, paste0("sui", year[i]))
}

for (i in 1:length(year)) {
  df <- subset(get(name[i]),
    select = c(id, weight, psu,stratum, sui_fre, sui_idea, sui_plan, sui_attpt, sui_injry, hopeless))

  assign(name_sui[i], df)
}

### combine dataset
sui <- rbind(sui2015, sui2017, sui2019, sui2021, sui2023)
