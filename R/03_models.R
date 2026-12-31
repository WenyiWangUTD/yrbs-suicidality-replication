# Table 2. Overlap weights and survey-weighted models.
ps_formula <- sex_ori_final ~ year_re + age_re + female + race + grade_re + bodyweight +
         phy_fight_3 + weapon_school + seatbelt_nouse + ride_drinkdrive + ride_drink + ride_text +
         smoke_ever_bin + smokeless_30d_bin + cigar_30d_bin + evapor_ever_bin + smoke_30d_bin + evapor_30d_bin + smoke_nostop + smoke_before_13 +
         drink_30d_bin + binge_30d_bin +
         mari_ever_bin + mari_30d_bin +
         pre_ever_bin + coca_ever_bin + inhal_ever_bin + heroin_ever_bin + meth_ever_bin +
         ecst_ever_bin + inject_ever_bin +
         sex_bin + early_sex + sex_drug + risky_sex + HIV_test +
        sleep_poor + insufficient_breakfast + poor_exercise


final_na$survey.weight <- final_na$weight

balance_check <- SumStat_SW(
    ps.formula = ps_formula,
    data = final_na,
    weight = c("IPW","overlap","treated","entropy","matching"),
    trtgrp = "Heterosexual",
    survey.indicator = TRUE,
    svywtname = "survey.weight",
    survey.design = "Independent"
)
matched_data <- final_na %>%
  mutate(psweight = balance_check$ps.weights$overlap)


library(survey)
design <- svydesign(ids = ~psu, weights = ~weight*psweight, data = matched_data, strata = ~stratum, nest = TRUE)

mod1 <- svyglm(
  sui_idea ~ sex_ori_final * victim_total + sex_ori_final*hopeless,
  design = design,
  family = quasibinomial()
)
mod2 <- svyglm(
  sui_plan ~ sex_ori_final * victim_total + sex_ori_final*hopeless,
  design = design,
  family = quasibinomial()
)
mod3 <- svyglm(
  sui_attpt ~ sex_ori_final * victim_total + sex_ori_final*hopeless,
  design = design,
  family = quasibinomial()
)
mod4 <- svyglm(
  sui_idea ~ sex_ori_final * phy_vic_total + sex_ori_final * sex_vic_total + sex_ori_final*hopeless,
  design = design,
  family = quasibinomial()
)
mod5 <- svyglm(
  sui_plan ~ sex_ori_final * phy_vic_total + sex_ori_final * sex_vic_total + sex_ori_final*hopeless,
  design = design,
  family = quasibinomial()
)
mod6 <- svyglm(
  sui_attpt ~ sex_ori_final * phy_vic_total + sex_ori_final * sex_vic_total + sex_ori_final*hopeless,
  design = design,
  family = quasibinomial()
)

table2 <- bind_rows(tidy_models(list(mod1, mod2, mod3), "T2_M1"),
                    tidy_models(list(mod4, mod5, mod6), "T2_M2"))
write.csv(table2, "output/table2.csv", row.names = FALSE)
