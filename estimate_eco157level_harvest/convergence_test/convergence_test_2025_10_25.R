library(dplyr); library(ggplot2); library(RColorBrewer)

#----------Reading in the data----------

b <- read.csv("output_baseline_2026_12_01.csv", header= TRUE)
s1 <- read.csv("output_scenario1_2026_12_01.csv", header= TRUE)
s2 <- read.csv("output_scenario2_2026_12_01.csv", header= TRUE)
s3 <- read.csv("output_scenario3_2026_12_01.csv", header= TRUE)
s4 <- read.csv("output_scenario4_2026_12_01.csv", header= TRUE)
s5a <- read.csv("output_scenario5a_2026_12_01.csv", header= TRUE)
s5b <- read.csv("output_scenario5b_2026_12_01.csv", header= TRUE)

#----------Analysis----------

df1 <- bind_rows(b, s1, s2, s3, s4, s5a, s5b)

df1 <- df1 %>%
  filter(current_e.coli_conc != "current_e.coli_conc")


df1$current_e.coli_conc <- as.numeric(df1$current_e.coli_conc) 

df1 <- df1 %>%
  filter(seed != "seed")

summary_obs_n <- df1 %>%
  group_by(scenario, j, iterations) %>%
  summarize(n())

summary <- df1 %>%
  group_by(scenario, iterations, seed) %>%
  summarize(sd = sd(current_e.coli_conc), 
            median = median(current_e.coli_conc), 
            mean = mean(current_e.coli_conc))

summary2 <- summary %>%
  arrange(median) %>%
  slice(3) %>%
  mutate(median = round(median, 2),
         sd = round(sd, 2))

cv <- df1 %>%
  group_by(scenario, iterations, seed) %>%
  summarize(cv = sd(current_e.coli_conc)/mean(current_e.coli_conc))

cv_summary <- df1 %>%
  group_by(scenario, iterations, seed) %>%
  summarize(cv = sd(current_e.coli_conc)/mean(current_e.coli_conc))  %>%
  ungroup() %>%
  group_by(scenario, iterations) %>%
  summarize(min = round(min(cv), 3), max = round(max(cv), 3), 
            mean = mean(cv), median = median(cv))

#----------Plotting----------

ggplot(data = cv, aes(x = iterations, y = cv)) +
  geom_point() +
  theme_bw() +
  ylab("Coefficient of variation of the baseline scenario") +
  xlab("Iterations")

#----------Exporting----------

date <- "2026_02_19" #Sys.Date()
date <- gsub("-", "_", date)

write.table(summary, file = paste0("overall_summary", date, ".csv", sep = ""), 
            sep = ",", col.names = TRUE, qmethod = "double",
            append = FALSE, row.names = FALSE)

write.table(cv_summary, file = paste0("cv_summary", date, ".csv", sep = ""), 
            sep = ",", col.names = TRUE, qmethod = "double",
            append = FALSE, row.names = FALSE)
