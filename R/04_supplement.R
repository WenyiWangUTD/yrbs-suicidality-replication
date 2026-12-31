# Table 3. Preserve the 2023 grouping rule and weighting from comparison.qmd.
# The scope of the combined grouping variable is limited to this analysis.
trans23 <- yrbs2023 %>%
  mutate(transgender = ifelse(Q65 == 2, 1, 0)) %>%
  select(id, transgender)

final_trans <- merge(final, trans23, by = "id")
final_na_trans <- final_trans %>%
  mutate(ori_trans = case_when(transgender == 1 ~ "Transgender",
                               sex_ori_final == "Heterosexual" ~ "Heterosexual",
                               sex_ori_final == "Bisexual" ~ "Bisexual",
                               sex_ori_final == "Homosexual" ~ "Homosexual",
                               sex_ori_final == "Unsure" ~ "Unsure",
                               TRUE ~ NA_character_)
         ) %>%
  mutate(ori_trans = factor(ori_trans, levels = c("Heterosexual", "Bisexual", "Homosexual", "Unsure", "Transgender"))) %>%
  select(-c(transgender, sex_ori_re, sex_ori_final)) %>%
  na.omit()

# Sex Orientation Simple
ps_formula <- ori_trans ~  age_re + female + race + grade_re + bodyweight +
         phy_fight_3 + weapon_school + seatbelt_nouse + ride_drinkdrive + ride_drink + ride_text +
         smoke_ever_bin + smokeless_30d_bin + cigar_30d_bin + evapor_ever_bin + smoke_30d_bin + evapor_30d_bin + smoke_nostop + smoke_before_13 +
         drink_30d_bin + binge_30d_bin +
         mari_ever_bin + mari_30d_bin +
         pre_ever_bin + coca_ever_bin + inhal_ever_bin + heroin_ever_bin + meth_ever_bin +
         ecst_ever_bin + inject_ever_bin +
         sex_bin + early_sex + sex_drug + risky_sex + HIV_test +
        sleep_poor + insufficient_breakfast + poor_exercise
message("2023 sample: ", nrow(final_na_trans))
stopifnot(nrow(final_na_trans) == 5819L)
balance_check <- SumStat(
  ps.formula = ps_formula,
  data = final_na_trans,
  weight = c("IPW","overlap","treated","entropy","matching"),
  trtgrp = "Heterosexual"
)
matched_data <- final_na_trans %>%
  mutate(psweight = balance_check$ps.weights$overlap) %>%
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

library(survey)
options(survey.lonely.psu = "adjust")

design <- svydesign(ids = ~psu, weights = ~weight*psweight, data = matched_data, strata = ~stratum, nest = TRUE)


mod1 <- svyglm(
  sui_idea ~ ori_trans * victim_total + ori_trans * hopeless,
  design = design,
  family = quasibinomial()
)
mod2 <- svyglm(
  sui_plan ~ ori_trans * victim_total + ori_trans * hopeless,
  design = design,
  family = quasibinomial()
)
mod3 <- svyglm(
  sui_attpt ~ ori_trans * victim_total + ori_trans * hopeless,
  design = design,
  family = quasibinomial()
)

table3 <- tidy_models(list(mod1, mod2, mod3), "T3")
write.csv(table3, "output/table3.csv", row.names = FALSE)
