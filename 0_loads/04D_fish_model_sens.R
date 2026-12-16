# Script to refit models under different y / x methods

load('results/mod_planktivore_metabolic.rds')

mod_noTidal <- update(m2_plank, newdata = new_df)
mod_setSST <- update(m2_plank, newdata = new_df)
mod_realBathy <- update(m2_plank, newdata = new_df)