library(sjPlot)
library(ggstatsplot)
library(ggridges)
library(meta)
library(datawizard)

source("analysis/analysis_utility_fun.R")
source("configurations/path_config.R")

# Initialize data frame to store OR values, 95% CI bounds, and p-values
data_main <- read.csv("~/Library/CloudStorage/Box-Box/2. Barzi Lab - Restricted Access/2-ABCD/Projects/Psych_resilience_trajectories/data/data_with_classmembership/data_wide_4bins_class.csv")
df_2class_main = data_main %>% 
  mutate_at(c("sex_br","risk"),as.factor) %>%
  filter(class_name != "Chronic")

scalable_vars <- c("fes_y_ss_fc_preCovid","pmq_y_ss_mean_preCovid",
                   "psb_y_ss_mean_preCovid","wps_ss_sum_preCovid")
df_2class_main[,scalable_vars] <- scale(df_2class_main[,scalable_vars])
base_covars = "age_Mar2020 + sex_br + depression_main__0"

logistic_models_run <- function(added_covar) {
  or_df <- data.frame(
    model = character(),
    mean = numeric(),
    lower = numeric(),
    upper = numeric(),
    pval = numeric(),
    model_type = character()
  )
  
  puberty_sex <- run_logmodel(IV="late_pubertal",FE = paste0("sex_br + depression_main__0 + ",added_covar),
                              data = df_2class_main)
  
  # Add odds ratio, confidence intervals, and p-value to table for plotting figure 4
  or_df[nrow(or_df) + 1,] <- c(add_or(puberty_sex,"late_pubertal"),"Bio")
  
  covars = paste0(base_covars,"+",added_covar)
  
  # Trait resilience: prosocial behaviors, problem-solving skills
  prosocial <- run_logmodel(IV="psb_y_ss_mean_preCovid",FE = covars,data = df_2class_main)
  problemsolve <- run_logmodel(IV="wps_ss_sum_preCovid",FE = covars,data = df_2class_main)
  
  or_df[nrow(or_df) + 1,] <- c(add_or(prosocial,"psb_y_ss_mean_preCovid"),"Trait")
  or_df[nrow(or_df) + 1,] <- c(add_or(problemsolve,"wps_ss_sum_preCovid"),"Trait")
  
  # Family conflict & parental monitoring
  conflict <- run_logmodel(IV="fes_y_ss_fc_preCovid",FE = covars,data = df_2class_main)
  monitoring <- run_logmodel(IV="pmq_y_ss_mean_preCovid",FE = covars,data = df_2class_main)
  
  or_df[nrow(or_df) + 1,] <- c(add_or(conflict,"fes_y_ss_fc_preCovid"),"Home environment")
  or_df[nrow(or_df) + 1,] <- c(add_or(monitoring,"pmq_y_ss_mean_preCovid"),"Home environment")
  
  # General SES variables: Household income, ADI, exposome score
  household_SES <- run_logmodel(IV="household_income",FE = covars,data = df_2class_main)
  adi <- run_logmodel(IV="reshist_addr1_adi_wsum_preCovid",FE = covars,data = df_2class_main)
  exposome <- run_logmodel(IV="exposome_score_1y_preCovid",FE = covars,data = df_2class_main)
  
  or_df[nrow(or_df) + 1,] <- c(add_or(household_SES,"household_income"),"SES")
  or_df[nrow(or_df) + 1,] <- c(add_or(adi,"reshist_addr1_adi_wsum_preCovid"),"SES")
  or_df[nrow(or_df) + 1,] <- c(add_or(exposome,"exposome_score_1y_preCovid"),"General adversity")
  
  # Social environment: (cyber)bullying
  cyber <- run_logmodel(IV="cybb_phenx_harm_preCovid",FE = covars,data = df_2class_main)
  peer_victimz <- run_logmodel(IV="bully_vic_90_q_preCovid",FE = covars,data = df_2class_main)
  
  or_df[nrow(or_df) + 1,] <- c(add_or(cyber,"cybb_phenx_harm_preCovid"),"Peers")
  or_df[nrow(or_df) + 1,] <- c(add_or(peer_victimz,"bully_vic_90_q_preCovid"),"Peers")
  
  
  # Parental history of depression
  motherhx_mdd <- run_logmodel(IV="famhx_ss_moth_prob_dprs_p_preCovid",FE = covars,data = df_2class_main)
  fatherhx_mdd <- run_logmodel(IV="famhx_ss_fath_prob_dprs_p_preCovid",FE = covars,data = df_2class_main)
  
  or_df[nrow(or_df) + 1,] <- c(add_or(motherhx_mdd, "famhx_ss_moth_prob_dprs_p_preCovid"),"Family history")
  or_df[nrow(or_df) + 1,] <- c(add_or(fatherhx_mdd, "famhx_ss_fath_prob_dprs_p_preCovid"),"Family history")
  
  # MDD polygenic risk for European (EUR) and African (AFR) genetic ancestry separately
  mdd_prs_eur <- run_logmodel(IV="MDD_PRS",FE = covars,data = df_2class_main)
  mdd_prs_afr <- run_logmodel(IV="MVP_MDD_PRS",FE = covars,data = df_2class_main %>% dplyr::filter(genetic_afr == 1))
  
  or_df[nrow(or_df) + 1,] <- c(add_or(mdd_prs_eur,"MDD_PRS"),"Bio") # check
  or_df[nrow(or_df) + 1,] <- c(add_or(mdd_prs_afr,"MVP_MDD_PRS"),"Bio")
  
  or_df[,c(2:5)] <- lapply(or_df[,c(2:5)], as.numeric)
  or_df$model_type = factor(or_df$model_type,levels = c("Trait","Family history","Peers","Home environment","SES","General adversity","Bio"))
  or_df <- or_df %>% arrange(model_type)
  or_df$model <- factor(or_df$model, levels = or_df$model)
  
  or_df$model <- c("Prosocial (z)",
                   "Problem-solving (z)",
                   "Mother MDD (Y/N)",
                   "Father MDD (Y/N)",
                   "Cyberbullying (Y/N)",
                   "Victimization (Y/N)",
                   "Conflict (z)",
                   "Monitoring (z)",
                   "Income (decile)",
                   "ADI (raw)",
                   "Exposome (z)",
                   "Late puberty",
                   "MDD PRS [EUR]",
                   "MDD PRS [AFR]")
  return(or_df)
}

overallconflict_factors <- logistic_models_run(added_covar="scale(increased_conflict_cv_mean)")
overallfinstrain_factors <- logistic_models_run(added_covar="scale(fam_exp_tot_cv_mean)")

# eFigures 4 & 5: risk & resilience factors covaried for family conflict and financial strain
efig_4 <- forestplotter_function(overallconflict_factors)
efig_5 <- forestplotter_function(overallfinstrain_factors)
ggsave(filename="results/efigure4.png",efig_4,width=8,height=11)
ggsave(filename="results/efigure5.png",efig_5,width=8,height=11)

# Supplementary analysis for reviewer (including screen time)
screentime <- run_logmodel(IV="screentime_wknd_hr_cv_mean",FE = base_covars,data = df_2class_main)
tab_model(screentime,file="results/screentime_supplementary_review.xls")
