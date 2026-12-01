##  ----------------------------Title-------------------------------------------
#   Assessing the effect of the number of iterations on the outcome of the 
#   power calculation

##  --------------------------Description---------------------------------------
#   Project: SCRM Ag Water

#   Script description: Assessing the impact of iteration number on the 
#   outcome of the power calculation

##  --------------------------Packages------------------------------------------
library(dplyr); library(ggplot2)

##  --------------------------Reading in data-----------------------------------

b_norm_25 <- read.csv("norm_highvar/outputs/norm_outcome_for_baseline_25iter_2026_03_13.csv", header = TRUE)
b_norm_50 <- read.csv("norm_highvar/outputs/norm_outcome_for_baseline_50iter_2026_03_13.csv", header = TRUE)
b_norm_75 <- read.csv("norm_highvar/outputs/norm_outcome_for_baseline_75iter_2026_03_13.csv", header = TRUE)
b_norm_100 <- read.csv("norm_highvar/outputs/norm_outcome_for_baseline_100iter_2026_03_13.csv", header = TRUE)
b_norm_125 <- read.csv("norm_highvar/outputs/norm_outcome_for_baseline_125iter_2026_03_13.csv", header = TRUE)
b_norm_150 <- read.csv("norm_highvar/outputs/norm_outcome_for_baseline_150iter_2026_03_13.csv", header = TRUE)

s1_norm_25 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario1_25iter_2026_03_13.csv", header = TRUE)
s1_norm_50 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario1_50iter_2026_03_13.csv", header = TRUE)
s1_norm_75 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario1_75iter_2026_03_13.csv", header = TRUE)
s1_norm_100 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario1_100iter_2026_03_13.csv", header = TRUE)
s1_norm_125 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario1_125iter_2026_03_13.csv", header = TRUE)
s1_norm_150 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario1_150iter_2026_03_13.csv", header = TRUE)

s2_norm_25 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario2_25iter_2026_03_13.csv", header = TRUE)
s2_norm_50 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario2_50iter_2026_03_13.csv", header = TRUE)
s2_norm_75 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario2_75iter_2026_03_13.csv", header = TRUE)
s2_norm_100 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario2_100iter_2026_03_13.csv", header = TRUE)
s2_norm_125 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario2_125iter_2026_03_13.csv", header = TRUE)
s2_norm_150 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario2_150iter_2026_03_13.csv", header = TRUE)

s3_norm_25 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario3_25iter_2026_03_13.csv", header = TRUE)
s3_norm_50 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario3_50iter_2026_03_13.csv", header = TRUE)
s3_norm_75 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario3_75iter_2026_03_13.csv", header = TRUE)
s3_norm_100 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario3_100iter_2026_03_13.csv", header = TRUE)
s3_norm_125 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario3_125iter_2026_03_13.csv", header = TRUE)
s3_norm_150 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario3_150iter_2026_03_13.csv", header = TRUE)

s4_norm_25 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario4_25iter_2026_03_13.csv", header = TRUE)
s4_norm_50 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario4_50iter_2026_03_13.csv", header = TRUE)
s4_norm_75 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario4_75iter_2026_03_13.csv", header = TRUE)
s4_norm_100 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario4_100iter_2026_03_13.csv", header = TRUE)
s4_norm_125 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario4_125iter_2026_03_13.csv", header = TRUE)
s4_norm_150 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario4_150iter_2026_03_13.csv", header = TRUE)

s5a_norm_25 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5a_25iter_2026_03_13.csv", header = TRUE)
s5a_norm_50 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5a_50iter_2026_03_13.csv", header = TRUE)
s5a_norm_75 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5a_75iter_2026_03_13.csv", header = TRUE)
s5a_norm_100 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5a_100iter_2026_03_13.csv", header = TRUE)
s5a_norm_125 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5a_125iter_2026_03_13.csv", header = TRUE)
s5a_norm_150 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5a_150iter_2026_03_13.csv", header = TRUE)

s5b_norm_25 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5b_25iter_2026_03_13.csv", header = TRUE)
s5b_norm_50 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5b_50iter_2026_03_13.csv", header = TRUE)
s5b_norm_75 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5b_75iter_2026_03_13.csv", header = TRUE)
s5b_norm_100 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5b_100iter_2026_03_13.csv", header = TRUE)
s5b_norm_125 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5b_125iter_2026_03_13.csv", header = TRUE)
s5b_norm_150 <- read.csv("norm_highvar/outputs/norm_outcome_for_scenario5b_150iter_2026_03_13.csv", header = TRUE)

##  --------------------------Data Wrangling------------------------------------

b_norm_25 <- b_norm_25 %>%
  mutate(iter_no = 25)
b_norm_50 <- b_norm_50 %>%
  mutate(iter_no = 50)
b_norm_75 <- b_norm_75 %>%
  mutate(iter_no = 75)
b_norm_100 <- b_norm_100 %>%
  mutate(iter_no = 100)
b_norm_125 <- b_norm_125 %>%
  mutate(iter_no = 125)
b_norm_150 <- b_norm_150 %>%
  mutate(iter_no = 150)
b_norm <- bind_rows(b_norm_25, b_norm_50, b_norm_75, 
                    b_norm_100, b_norm_125, b_norm_150)
rm(b_norm_25, b_norm_50, b_norm_75,
   b_norm_100, b_norm_125, b_norm_150)

s1_norm_25 <- s1_norm_25 %>%
  mutate(iter_no = 25)
s1_norm_50 <- s1_norm_50 %>%
  mutate(iter_no = 50)
s1_norm_75 <- s1_norm_75 %>%
  mutate(iter_no = 75)
s1_norm_100 <- s1_norm_100 %>%
  mutate(iter_no = 100)
s1_norm_125 <- s1_norm_125 %>%
  mutate(iter_no = 125)
s1_norm_150 <- s1_norm_150 %>%
  mutate(iter_no = 150)
s1_norm <- bind_rows(s1_norm_25, s1_norm_50, s1_norm_75, 
                     s1_norm_100, s1_norm_125, s1_norm_150)
rm(s1_norm_25, s1_norm_50, s1_norm_75,
   s1_norm_100, s1_norm_125, s1_norm_150)

s2_norm_25 <- s2_norm_25 %>%
  mutate(iter_no = 25)
s2_norm_50 <- s2_norm_50 %>%
  mutate(iter_no = 50)
s2_norm_75 <- s2_norm_75 %>%
  mutate(iter_no = 75)
s2_norm_100 <- s2_norm_100 %>%
  mutate(iter_no = 100)
s2_norm_125 <- s2_norm_125 %>%
  mutate(iter_no = 125)
s2_norm_150 <- s2_norm_150 %>%
  mutate(iter_no = 150)
s2_norm <- bind_rows(s2_norm_25, s2_norm_50, s2_norm_75, 
                     s2_norm_100, s2_norm_125, s2_norm_150)
rm(s2_norm_25, s2_norm_50, s2_norm_75,
   s2_norm_100, s2_norm_125, s2_norm_150)

s3_norm_25 <- s3_norm_25 %>%
  mutate(iter_no = 25)
s3_norm_50 <- s3_norm_50 %>%
  mutate(iter_no = 50)
s3_norm_75 <- s3_norm_75 %>%
  mutate(iter_no = 75)
s3_norm_100 <- s3_norm_100 %>%
  mutate(iter_no = 100)
s3_norm_125 <- s3_norm_125 %>%
  mutate(iter_no = 125)
s3_norm_150 <- s3_norm_150 %>%
  mutate(iter_no = 150)
s3_norm <- bind_rows(s3_norm_25, s3_norm_50, s3_norm_75, 
                     s3_norm_100, s3_norm_125, s3_norm_150)
rm(s3_norm_25, s3_norm_50, s3_norm_75, 
   s3_norm_100, s3_norm_125, s3_norm_150)

s4_norm_25 <- s4_norm_25 %>%
  mutate(iter_no = 25)
s4_norm_50 <- s4_norm_50 %>%
  mutate(iter_no = 50)
s4_norm_75 <- s4_norm_75 %>%
  mutate(iter_no = 75)
s4_norm_100 <- s4_norm_100 %>%
  mutate(iter_no = 100)
s4_norm_125 <- s4_norm_125 %>%
  mutate(iter_no = 125)
s4_norm_150 <- s4_norm_150 %>%
  mutate(iter_no = 150)
s4_norm <- bind_rows(s4_norm_25, s4_norm_50, s4_norm_75, 
                     s4_norm_100, s4_norm_125, s4_norm_150)
rm(s4_norm_25, s4_norm_50, s4_norm_75,
   s4_norm_100, s4_norm_125, s4_norm_150)

s5a_norm_25 <- s5a_norm_25 %>%
  mutate(iter_no = 25)
s5a_norm_50 <- s5a_norm_50 %>%
  mutate(iter_no = 50)
s5a_norm_75 <- s5a_norm_75 %>%
  mutate(iter_no = 75)
s5a_norm_100 <- s5a_norm_100 %>%
  mutate(iter_no = 100)
s5a_norm_125 <- s5a_norm_125 %>%
  mutate(iter_no = 125)
s5a_norm_150 <- s5a_norm_150 %>%
  mutate(iter_no = 150)
s5a_norm <- bind_rows(s5a_norm_25, s5a_norm_50, s5a_norm_75, 
                      s5a_norm_100, s5a_norm_125, s5a_norm_150)
rm(s5a_norm_25, s5a_norm_50, s5a_norm_75,
   s5a_norm_100, s5a_norm_125, s5a_norm_150)

s5b_norm_25 <- s5b_norm_25 %>%
  mutate(iter_no = 25)
s5b_norm_50 <- s5b_norm_50 %>%
  mutate(iter_no = 50)
s5b_norm_75 <- s5b_norm_75 %>%
  mutate(iter_no = 75)
s5b_norm_100 <- s5b_norm_100 %>%
  mutate(iter_no = 100)
s5b_norm_125 <- s5b_norm_125 %>%
  mutate(iter_no = 125)
s5b_norm_150 <- s5b_norm_150 %>%
  mutate(iter_no = 150)
s5b_norm <- bind_rows(s5b_norm_25, s5b_norm_50, s5b_norm_75, 
                      s5b_norm_100, s5b_norm_125, s5b_norm_150)
rm(s5b_norm_25, s5b_norm_50, s5b_norm_75,
   s5b_norm_100, s5b_norm_125, s5b_norm_150)

comb <- bind_rows(b_norm, s1_norm, s2_norm, 
                  s3_norm, s4_norm, s5a_norm, s5b_norm)


check <- comb %>%
  group_by(scenario, iter_no) %>%
  distinct(seed) %>% 
  summarize(n())

analysis <- comb %>%
  group_by(scenario, iter_no, contam) %>%
  summarize(mean_det_per = mean(det_per), median_det_per = median(det_per),
            mean_fail_det_per = mean(fail_det_per), median_fail_det_per = median(fail_det_per),
            q5 = quantile(det_per, probs = 0.05),
            q95 = quantile(det_per, probs = 0.95)) %>%
  ungroup()


mean_80over <- analysis %>%
  filter(mean_det_per >= 0.8) %>%
  group_by(scenario, iter_no) %>%
  arrange(contam) %>%
  slice(1) %>%
  mutate(contam_L = 10^(contam)*1000) %>%
  ungroup() %>%
  group_by(scenario) %>% 
  arrange(iter_no) %>%
  mutate(ch_contam_l = 100*(contam_L - lag(contam_L))/lag(contam_L))

mean_80over$contam <- round(mean_80over$contam, 2)


cv <- analysis %>%
  group_by(scenario, iter_no) %>%
  filter(mean_det_per >= 0.79 & mean_det_per <= 0.81) %>%
  summarize(cv = sd(mean_det_per)/mean(mean_det_per)*100) %>%
  ungroup() %>%
  group_by(scenario) %>% 
  arrange(iter_no) %>%
  mutate(ch_cv = 100*(cv - lag(cv))/lag(cv))

  



  

