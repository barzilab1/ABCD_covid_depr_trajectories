source("analysis/analysis_utility_fun.R")
source("configurations/path_config.R")

# Load cleaned risk and resilience factor dataset
data_main <- read.csv(file.path("outputs","data_wide_4bins_class.csv"))

# Reformat the data, factorize categorical vars, filter out "chronic" class
binary_cols = c(grep("race_",colnames(data_main), value = T),"sex_br","resilient","risk")
factor_cols = c("household_income")
data_main = data_main %>%
  mutate_at(c(binary_cols,factor_cols),as.factor)

df_2class_main = data_main[data_main$class_name != "Chronic",]

# eFigure 1, Panel A: Contingency table of puberty status comparisons
efig1a <- ggbarstats(data = df_2class_main, y = class_name, x = late_pubertal, label = "both",
                    bf.message = FALSE, results.subtitle = FALSE, xlab = "", legend.title = "Pubertal Stage") +
  labs(subtitle = NULL) +
  scale_fill_discrete(labels = c("Late","Early")) +
  theme(legend.position = "bottom",
        text = element_text(size = 14),
        axis.text.x = element_text(size = 14, color = "black"),
        axis.text.y = element_blank(),
        axis.ticks = element_blank())

# Chi-square comparison test
chisq.test(df_2class_main$class_name, df_2class_main$class_name)

# eFigure 1, Panel B & C: Trajectories stratified by puberty (post-COVID early puberty/pre-COVID late puberty)
path_efig1b <- file.path(project_path, "mplus_outputs/4bins_postC_3_classes_no_covar_random_int_depm05_NOTign_PrP_PoC_121724.gh5")
path_efig1c <- file.path(project_path, "mplus_outputs/4bins_postC_3_classes_no_covar_random_int_depm05_NOTign_PoP_PrC_121724.gh5")

efig1b <- trajectory_plot(filepath = path_efig1b, order = c("Resilient","Chronic","Susceptible"))
efig1c <- trajectory_plot(filepath = path_efig1c, order = c("Resilient","Chronic","Susceptible"))

Post_pub_pre_COVID_N <- read_csv("data/b4_NOTign_PoP_PrC.csv") %>% nrow()
Pre_pub_post_COVID_N <- read_csv("data/b4_NOTign_PrP_PoC.csv") %>% nrow()

# Add title to trajectory plot of panel B
efig1b_trajectories <- efig1b$trajectories +
  ggtitle(paste0("Early pubertal post-July 2021 [N = ", Pre_pub_post_COVID_N, "]")) +
  theme(plot.title = element_text(hjust = 0.5, size=15)) +
  guides(color = "none")

efig1b_prop <- efig1b$prop +
  theme(legend.key = element_rect(color="black",linewidth = 1))

# Merge with bar graph
efig1b_merged <- ggarrange(plotlist = list(efig1b_trajectories,efig1b_prop),widths=c(2,1),
                          common.legend=TRUE,legend = "bottom")

# Add title to trajectory plot of panel C
efig1c_trajectories <- efig1c$trajectories +
  ggtitle(paste0("Late pubertal pre-March 2020 [N = ", Post_pub_pre_COVID_N, "]")) +
  theme(plot.title = element_text(hjust = 0.5, size=15)) +
  guides(color = "none")

# Merge with bar graph
efig1c_merged <- ggarrange(plotlist = list(efig1c_trajectories,efig1c$prop),widths=c(2,1),
                          common.legend=TRUE,legend = "none")

# Merge panels B & C
efig1bc <- ggarrange(efig1b_merged,efig1c_merged,ncol=1,labels=c("B","C"))

# Fully arrange panels A with panels B & C, save
efig1 <- ggarrange(efig1a,efig1bc,ncol=2,widths=c(1,2),labels=c("A",""))
ggsave(filename="results/efigure1.pdf",width=12,height=10,plot=efig1)

# eTable 10 # Bottom
sjPlot::tab_model(lm(data = efig1b$plot_data %>% filter(group == "Resilient"), value ~ bins_num),
                  lm(data = efig1b$plot_data %>% filter(group == "Susceptible"), value ~ bins_num),
                  lm(data = efig1b$plot_data %>% filter(group == "Chronic"), value ~ bins_num),
                  show.se = T, show.ci = F)

# eTable 10 # Top
sjPlot::tab_model(lm(data = efig1c$plot_data %>% filter(group == "Resilient"), value ~ bins_num),
                  lm(data = efig1c$plot_data %>% filter(group == "Susceptible"), value ~ bins_num),
                  lm(data = efig1c$plot_data %>% filter(group == "Chronic"), value ~ bins_num),
                  show.se = T, show.ci = F)

