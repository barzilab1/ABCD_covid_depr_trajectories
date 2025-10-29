library(sjPlot)
library(ggstatsplot)
library(ggridges)

source("analysis/analysis_utility_fun.R")
source("configurations/path_config.R")

# Initialize data frame to store OR values, 95% CI bounds, and p-values
or_df <- data.frame(
  model = character(),
  mean = numeric(),
  lower = numeric(),
  upper = numeric(),
  pval = numeric(),
  model_type = character()
)

# data_main <- read.csv(file.path("outputs","data_wide_4bins_class.csv"))
data_main <- read.csv("~/Library/CloudStorage/Box-Box/2. Barzi Lab - Restricted Access/2-ABCD/Projects/Psych_resilience_trajectories/data/data_with_classmembership/data_wide_4bins_class.csv")
# data_main_old <- read.csv(file.path("outputs","data_wide_4bins_class_old.csv")) # data in previous pipeline latest paper submission before Kate changes

df_2class_main = data_main %>% 
  mutate_at(c("sex_br","risk"),as.factor) %>%
  filter(class_name != "Chronic")

# Logistic mixed effects models
# Z-scoring individual-level continuous raw scores
scalable_vars <- c("fes_y_ss_fc_preCovid","pmq_y_ss_mean_preCovid",
                   "psb_y_ss_mean_preCovid","wps_ss_sum_preCovid")
df_2class_main[,scalable_vars] <- scale(df_2class_main[,scalable_vars])
# covars = "age_Mar2020 + sex_br"
covars = "age_Mar2020 + sex_br + depression_main__0" # add baseline depression score # if accepted then need to adapt all models to include both set of covariates

# Puberty models: late puberty, youth-reported pubertal stage
## eTable 8
puberty <- run_logmodel(IV="late_pubertal",FE = NA, data = df_2class_main)
puberty_sex <- run_logmodel(IV="late_pubertal",FE = "sex_br + depression_main__0",data = df_2class_main)
puberty_sex_intx <- run_logmodel(IV="late_pubertal * sex_br",FE = "depression_main__0", data = df_2class_main)

## eTable 9
ctn_puberty <- run_logmodel(IV="puberty_both_sexes",FE = NA, data = df_2class_main)
ctn_puberty_sex <- run_logmodel(IV="puberty_both_sexes",FE = "sex_br + depression_main__0",data = df_2class_main)
ctn_puberty_sex_intx <- run_logmodel(IV="puberty_both_sexes * sex_br",FE = "depression_main__0", data = df_2class_main)

tab_model(puberty,puberty_sex,puberty_sex_intx,
          file="results/Supplemental_Table8_puberty_sex.xls")
tab_model(ctn_puberty,ctn_puberty_sex,ctn_puberty_sex_intx,
          file="results/Supplemental_Table9_continuousvar_puberty_sex.xls")

# Add odds ratio, confidence intervals, and p-value to table for plotting figure 4
or_df[nrow(or_df) + 1,] <- c(add_or(puberty_sex,"late_pubertal"),"Bio")

# Trait resilience: prosocial behaviors, problem-solving skills
prosocial <- run_logmodel(IV="psb_y_ss_mean_preCovid",FE = covars,data = df_2class_main)
problemsolve <- run_logmodel(IV="wps_ss_sum_preCovid",FE = covars,data = df_2class_main)

tab_model(prosocial,problemsolve,
          file="results/Supplemental_Table11_trait.xls")

or_df[nrow(or_df) + 1,] <- c(add_or(prosocial,"psb_y_ss_mean_preCovid"),"Trait")
or_df[nrow(or_df) + 1,] <- c(add_or(problemsolve,"wps_ss_sum_preCovid"),"Trait")

# Family conflict & parental monitoring
conflict <- run_logmodel(IV="fes_y_ss_fc_preCovid",FE = covars,data = df_2class_main)
monitoring <- run_logmodel(IV="pmq_y_ss_mean_preCovid",FE = covars,data = df_2class_main)

or_df[nrow(or_df) + 1,] <- c(add_or(conflict,"fes_y_ss_fc_preCovid"),"Home environment")
or_df[nrow(or_df) + 1,] <- c(add_or(monitoring,"pmq_y_ss_mean_preCovid"),"Home environment")

tab_model(conflict,monitoring,
          file="results/Supplemental_Table12_homeenv.xls")


# General SES variables: Household income, ADI, exposome score
household_SES <- run_logmodel(IV="household_income",FE = covars,data = df_2class_main)
adi <- run_logmodel(IV="reshist_addr1_adi_wsum_preCovid",FE = covars,data = df_2class_main)
exposome <- run_logmodel(IV="exposome_score_1y_preCovid",FE = covars,data = df_2class_main)
exposome_added <- run_logmodel(IV="exposome_score_1y_preCovid", FE = "household_income + reshist_addr1_adi_wsum_preCovid + age_Mar2020 + sex_br + depression_main__0",data = df_2class_main)
tab_model(household_SES,adi,exposome,exposome_added,
          file="results/Supplemental_Table13_exposome.xls")

or_df[nrow(or_df) + 1,] <- c(add_or(household_SES,"household_income"),"SES")
or_df[nrow(or_df) + 1,] <- c(add_or(adi,"reshist_addr1_adi_wsum_preCovid"),"SES")
or_df[nrow(or_df) + 1,] <- c(add_or(exposome,"exposome_score_1y_preCovid"),"General adversity")


# Social environment: (cyber)bullying
cyber <- run_logmodel(IV="cybb_phenx_harm_preCovid",FE = covars,data = df_2class_main)
peer_victimz <- run_logmodel(IV="bully_vic_90_q_preCovid",FE = covars,data = df_2class_main)
cyber_bully <- run_logmodel(IV="cybb_phenx_harm_preCovid",FE = "bully_vic_90_q_preCovid + age_Mar2020 + sex_br + depression_main__0",data = df_2class_main)

tab_model(cyber,peer_victimz,cyber_bully,
          file="results/Supplemental_Table14_bullying.xls")

or_df[nrow(or_df) + 1,] <- c(add_or(cyber,"cybb_phenx_harm_preCovid"),"Peers")
or_df[nrow(or_df) + 1,] <- c(add_or(peer_victimz,"bully_vic_90_q_preCovid"),"Peers")


# Parental history of depression
motherhx_mdd <- run_logmodel(IV="famhx_ss_moth_prob_dprs_p_preCovid",FE = covars,data = df_2class_main)
fatherhx_mdd <- run_logmodel(IV="famhx_ss_fath_prob_dprs_p_preCovid",FE = covars,data = df_2class_main)
tab_model(motherhx_mdd,fatherhx_mdd,file="results/Supplemental_Table15_parent_mh_hx.xls")

or_df[nrow(or_df) + 1,] <- c(add_or(motherhx_mdd, "famhx_ss_moth_prob_dprs_p_preCovid"),"Family history")
or_df[nrow(or_df) + 1,] <- c(add_or(fatherhx_mdd, "famhx_ss_fath_prob_dprs_p_preCovid"),"Family history")

# MDD polygenic risk for European (EUR) and African (AFR) genetic ancestry separately
mdd_prs_eur <- run_logmodel(IV="MDD_PRS",FE = covars,data = df_2class_main)
mdd_prs_afr <- run_logmodel(IV="MVP_MDD_PRS",FE = covars,data = df_2class_main %>% dplyr::filter(genetic_afr == 1))

tab_model(mdd_prs_eur,mdd_prs_afr,
          file="results/Supplemental_Table16_genetics.xls")

or_df[nrow(or_df) + 1,] <- c(add_or(mdd_prs_eur,"MDD_PRS"),"Bio") # check
or_df[nrow(or_df) + 1,] <- c(add_or(mdd_prs_afr,"MVP_MDD_PRS"),"Bio")


# Interaction analyses: figure 4C
# Filtering EUR and AFR ancestry for additive and interaction analyses
eur_genetic_main <- df_2class_main %>% filter(!is.na(MDD_PRS) & genetic_afr == 0 & !is.na(exposome_score_1y_preCovid))
afr_genetic_main <- df_2class_main %>% filter(!is.na(MVP_MDD_PRS) & genetic_afr == 1 & !is.na(exposome_score_1y_preCovid))

# G, G+E, E, GxE model (saving models as tables for supplement reporting)
eur_mdd <- gxe_analysis(PRS = "MDD_PRS",df=eur_genetic_main, FE = covars) # if accepted, then need to update this covars into the new name
tab_model(eur_mdd$genetic_model,eur_mdd$exp_model,eur_mdd$genexp_model,eur_mdd$intx_model,
          file="results/Supplemental_Table17_mdd_eur.xls")

afr_mdd <- gxe_analysis(PRS = "MVP_MDD_PRS",df=afr_genetic_main, FE = covars)
tab_model(afr_mdd$genetic_model,afr_mdd$exp_model,afr_mdd$genexp_model,afr_mdd$intx_model,
          file="results/Supplemental_Table18_mdd_afr.xls")

# Figure 4A & B: Environmental and biological contributors to probability of risk
# Colorblindness friendly palette for visualizing multiple IV types
cbb_palette <- cbbPalette <- c("#000000", "#E69F00", "#56B4E9", "#009E73", "#D55E00", "#0072B2", "#CC79A7")

# Prepare OR table (with data extracted from each relevant LMEM)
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

fig3 <- forestplotter_function(or_df)
ggsave(filename="results/figure3.png",fig3,width=8,height=11)

# Figure 4: G-by-E interaction
fig4 <- plot_model(eur_mdd$intx_model, type = "pred", terms = c("MDD_PRS [all]","exposome_score_1y_preCovid [meansd]"),
                   show.values = TRUE, show.intercept = FALSE, ci.lvl=0.95,
                   legend.title = "Exposomic burden", line.size=1.25) + # Prediction probability plot, stratified by exposome burden
  scale_color_manual(labels = c("Low (-1 SD)", "Medium (mean)", "High (+1 SD)"), # Strata of exposome score (mean+/-SD)
                     values = cbb_palette[c(4,6,8)]) +
  theme_minimal() +
  theme(legend.position = "top",
        axis.text = element_text(size=12,color="black"),
        axis.title = element_text(size=14,color="black"),
        legend.title = element_text(size=11,color="black"),
        legend.text = element_text(size=10,color="black"),
        title = element_blank()) +
  labs(x = "MDD polygenic risk", y = "% probability of risk")
ggsave(filename="results/figure4.png",fig4,width=6,height=5)
