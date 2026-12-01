##  ----------------------------Title-------------------------------------------
#   Power Calculation Analysis

##  --------------------------Description---------------------------------------
#   Project: SCRM Ag Water

#   Script description: Analyzing and plotting the outcome of the power calculation

##  --------------------------Packages------------------------------------------
library(dplyr); library(ggplot2); library(RColorBrewer)

##  --------------------------Reading in data-----------------------------------

b_norm_100_hv <- read.csv("norm_highvar/outputs/norm_outcome_for_baseline_100iter_2026_03_13.csv", header = TRUE)
s1_norm_100_hv <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario1_100iter_2026_03_13.csv", header = TRUE)
s2_norm_100_hv <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario2_100iter_2026_03_13.csv", header = TRUE)
s3_norm_100_hv <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario3_100iter_2026_03_13.csv", header = TRUE)
s4_norm_100_hv <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario4_100iter_2026_03_13.csv", header = TRUE)
s5a_norm_100_hv <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5a_100iter_2026_03_13.csv", header = TRUE)
s5b_norm_100_hv <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5b_100iter_2026_03_13.csv", header = TRUE)

b_norm_100_lv <- read.csv("norm_lowvar/output/norm_0.49s_outcome_for_baseline_100iter_2026_03_13.csv", header = TRUE)
s1_norm_100_lv <- read.csv("norm_lowvar/output/norm_0.49s_outcome_for_scenario1_100iter_2026_03_13.csv", header = TRUE)
s2_norm_100_lv <- read.csv("norm_lowvar/output/norm_0.49s_outcome_for_scenario2_100iter_2026_03_13.csv", header = TRUE)
s3_norm_100_lv <- read.csv("norm_lowvar/output/norm_0.49s_outcome_for_scenario3_100iter_2026_03_13.csv", header = TRUE)
s4_norm_100_lv <- read.csv("norm_lowvar/output/norm_0.49s_outcome_for_scenario4_100iter_2026_03_13.csv", header = TRUE)
s5a_norm_100_lv <- read.csv("norm_lowvar/output/norm_0.49s_outcome_for_scenario5a_100iter_2026_03_13.csv", header = TRUE)
s5b_norm_100_lv <- read.csv("norm_lowvar/output/norm_0.49s_outcome_for_scenario5b_100iter_2026_03_13.csv", header = TRUE)

##  --------------------------Data Wrangling------------------------------------

hv_df <- bind_rows(b_norm_100_hv, s1_norm_100_hv, s2_norm_100_hv,
                   s3_norm_100_hv, s4_norm_100_hv, s5a_norm_100_hv,
                   s5b_norm_100_hv)
rm(b_norm_100_hv, s1_norm_100_hv, s2_norm_100_hv,
   s3_norm_100_hv, s4_norm_100_hv, s5a_norm_100_hv,
   s5b_norm_100_hv)

lv_df <- bind_rows(b_norm_100_lv, s1_norm_100_lv, s2_norm_100_lv,
                   s3_norm_100_lv, s4_norm_100_lv, s5a_norm_100_lv,
                   s5b_norm_100_lv)
rm(b_norm_100_lv, s1_norm_100_lv, s2_norm_100_lv,
   s3_norm_100_lv, s4_norm_100_lv, s5a_norm_100_lv,
   s5b_norm_100_lv)

hv_df <- hv_df %>%
  mutate(var = "hv")
lv_df <- lv_df %>%
  mutate(var = "lv")

df <- bind_rows(hv_df, lv_df)

outcome <- df %>%
  group_by(var, scenario, contam) %>%
  summarize(median_det_per = median(det_per),
            median_fail_det_per = median(fail_det_per),
            q5 = quantile(det_per, probs = 0.05),
            q95 = quantile(det_per, probs = 0.95)
            ) %>%
  ungroup()

median_80over <- outcome %>%
  filter(median_det_per == 0.8) %>%
  group_by(var,scenario) %>%
  arrange(contam) %>%
  slice(1) %>%
  mutate(contam_L = 10^(contam)*1000) %>%
  ungroup() %>%
  group_by(scenario) %>% 
  mutate(ch_contam_l = 100*(contam_L - lag(contam_L))/lag(contam_L))


##  --------------------------Plotting------------------------------------------

plotting_data <- outcome %>%
  mutate(contam_L = 10^(contam)*1000,
         det_percent = median_det_per*100) %>%
  ungroup()

colnames(plotting_data)[1] <- "Variability"

plotting_data <- plotting_data %>%
  mutate(Variability = case_when(
    Variability == "hv" ~ 'High',
    Variability == "lv" ~ 'Low',
    )) %>%
  mutate(scenario = case_when(
    scenario == "baseline" ~ 'Current',
    scenario == "scenario1" ~ 'Alternative 1',
    scenario == "scenario2" ~ 'Alternative 2',
    scenario == "scenario3" ~ 'Alternative 3',
    scenario == "scenario4" ~ 'Alternative 4',
    scenario == "scenario5a" ~ 'Alternative 5a',
    scenario == "scenario5b" ~ 'Alternative 5b',
  ))

plotting_data$scenario <- factor(plotting_data$scenario,
                                 levels = c("Current", "Alternative 1",
                                            "Alternative 2", "Alternative 3",
                                            "Alternative 4", "Alternative 5a",
                                            "Alternative 5b"))

plot1 <- ggplot(data = plotting_data, aes(x = contam_L, y = det_percent)) + 
  geom_line(aes(y = 80), color = "grey70") + 
  geom_ribbon(aes(x = contam_L, ymax = q95*100, ymin = q5*100, fill = Variability), alpha = 0.3) +
  geom_line(aes(color = Variability), linewidth = 0.11) +
  facet_grid(rows = vars(scenario)) + 
  labs(y = "Probability of rejection, percentage",
       x = expression("Concentration of generic " * italic("E. coli") * ", CFU/L")) +
  scale_fill_manual(values = c("#66c2a5", "#8da0cb")) +
  scale_color_manual(values = c("#66c2a5", "#8da0cb")) +
  scale_x_continuous(limits=c(0, 30), expand = c(0, 0)) + 
  scale_y_continuous(breaks = seq(0, 100, by = 20)) +
  theme_bw() +
  theme(axis.text.y = element_text(face = c("plain", "plain", "plain",
                                            "plain", "bold", "plain"))) 
plot1

ggsave(plot1, file = "power_calc_figure.tiff", dpi = 1200)

plot2 <- ggplot(data = plotting_data, aes(x = contam_L, y = det_percent)) + 
  geom_line(aes(y = 80), color = "grey70") + 
  geom_ribbon(aes(x = contam_L, ymax = q95*100, ymin = q5*100, fill = Variability), alpha = 0.3) +
  geom_line(aes(color = Variability), linewidth = 0.11) +
  scale_x_log10() +
  facet_grid(rows = vars(scenario)) + 
  labs(y = "Probability of rejection, percentage",
       x = expression("Concentration of generic " * italic("E. coli") * ", CFU/L")) +
  scale_fill_manual(values = c("#66c2a5", "#8da0cb")) +
  scale_color_manual(values = c("#66c2a5", "#8da0cb")) +
  scale_y_continuous(breaks = seq(0, 100, by = 20)) +
  theme_bw() +
  theme(axis.text.y = element_text(face = c("plain", "plain", "plain",
                                            "plain", "bold", "plain"))) 
plot2
ggsave(plot2, file = "log_scale_power_calc_figure.tiff", dpi = 1200)

ticks <- 2:9
ooms <- 10^seq(0, 2)
ticks %o% ooms
breaks <- as.vector(ticks %o% ooms)

plot3 <- ggplot(data = plotting_data, aes(x = contam_L, y = det_percent)) + 
  geom_line(aes(y = 80), color = "grey70") + 
  geom_ribbon(aes(x = contam_L, ymax = q95*100, ymin = q5*100, fill = Variability), alpha = 0.3) +
  geom_line(aes(color = Variability), linewidth = 0.11) +
  scale_x_log10(minor_breaks = scales::minor_breaks_n(10),
                limits = c(0.1, 35)) +
  facet_grid(rows = vars(scenario), scales = "free") + 
  labs(y = "Probability of rejection, percentage",
       x = expression("Concentration of generic " * italic("E. coli") * ", CFU/L")) +
  scale_fill_manual(values = c("#66c2a5", "#8da0cb")) +
  scale_color_manual(values = c("#66c2a5", "#8da0cb")) +
  ylim(0, 100) +
  scale_y_continuous(breaks = seq(20, 100, by = 20)) +
  theme_bw() +
  theme(axis.text.y = element_text(face = c("plain", "plain", "plain",
                                            "bold", "plain"))) 
plot3
ggsave(plot3, file = "log_scale_opt2_power_calc_figure.tiff", dpi = 1200)
