#----Loading libraries----

library(dplyr); library(ggplot2); library(modeest)
library(freedom); library(mc2d); library(Metrics)
library(fitdistrplus); library(ggpubr); library(grid)

#----Reading in data----

df1 <- read.csv("outputs/irrigation_sim_output.csv", header = TRUE)

#----Wrangling data----

df1 <- df1 %>%
  filter(scenario != "scenario")
df1$current_e.coli_conc <- as.numeric(df1$current_e.coli_conc)
df1$current_e.coli_conc <- round(df1$current_e.coli_conc, 2)

num_obs <- df1 %>%
  group_by(scenario) %>%
  summarize(n = n())

#----Plotting data----

baseline_data <- filter(df1, scenario == "baseline")
baseline_plot <- ggplot(data = baseline_data, aes(x = current_e.coli_conc)) +
  geom_histogram(color = "white", fill = "lightgrey") + labs(title = "Baseline") + theme_bw()
baseline_plot

scenario1_data <- filter(df1, scenario == "scenario1")
scenario1_plot <- ggplot(data = scenario1_data, aes(x = current_e.coli_conc)) +
  geom_histogram(color = "white", fill = "lightgrey") + labs(title = "Scenario 1") + theme_bw()
scenario1_plot

scenario2_data <- filter(df1, scenario == "scenario2")
scenario2_plot <- ggplot(data = scenario2_data, aes(x = current_e.coli_conc)) +
  geom_histogram(color = "white", fill = "lightgrey") + labs(title = "Scenario 2") + theme_bw()
scenario2_plot

scenario3_data <- filter(df1, scenario == "scenario3")
scenario3_plot <- ggplot(data = scenario3_data, aes(x = current_e.coli_conc)) +
  geom_histogram(color = "white", fill = "lightgrey") + labs(title = "Scenario 3") + theme_bw()
scenario3_plot

scenario4_data <- filter(df1, scenario == "scenario4")
scenario4_plot <- ggplot(data = scenario4_data, aes(x = current_e.coli_conc)) +
  geom_histogram(color = "white", fill = "lightgrey") + labs(title = "Scenario 4") + theme_bw()
scenario4_plot

scenario5a_data <- filter(df1, scenario == "scenario5a")
scenario5a_plot <- ggplot(data = scenario5a_data, aes(x = current_e.coli_conc)) +
  geom_histogram(color = "white", fill = "lightgrey") + labs(title = "Scenario 5a") + theme_bw()
scenario5a_plot

scenario5b_data <- filter(df1, scenario == "scenario5b")
scenario5b_plot <- ggplot(data = scenario5b_data, aes(x = current_e.coli_conc)) +
  geom_histogram(color = "white", fill = "lightgrey") + labs(title = "Scenario 5b") + theme_bw()
scenario5b_plot


ggplot(data = df1, aes(y = current_e.coli_conc, x = scenario)) + geom_boxplot() +
  theme_bw() +
  scale_x_discrete(labels = c("baseline" = "Current plan",
                              "scenario1" = "Alternative 1",
                              "scenario2" = "Alternative 2",
                              "scenario3" = "Alternative 3",
                              "scenario4" = "Alternative 4",
                              "scenario5a" = "Alternative 5a",
                              "scenario5b" = "Alternative 5b")) +
  theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust=1),
        axis.title.x = element_text(margin = margin(t = 20))) +
  xlab("Scenario") + ylab(expression("STEC Concentration, log"[10]*"CFU/g"))
  

#----Fitting distributions----

dist_df <- data.frame(
  scenario = vector(mode = "logical", length = 21),
  dist = vector(mode = "logical", length = 21),
  min = vector(mode = "logical", length = 21),
  max = vector(mode = "logical", length = 21),
  mode = vector(mode = "logical", length = 21),
  mean = vector(mode = "logical", length = 21),
  sd = vector(mode = "logical", length = 21),
  mae = vector(mode = "logical", length = 21),
  mbe = vector(mode = "logical", length = 21),
  mae_ut = vector(mode = "logical", length = 21),
  mbe_ut = vector(mode = "logical", length = 21),
  aic = vector(mode = "logical", length = 21),
  bic = vector(mode = "logical", length = 21),
  note = vector(mode = "logical", length = 21)
)

#Baseline scenario

scenario_list <- c("baseline", 
                   "scenario1",
                   "scenario2",
                   "scenario3",
                   "scenario4",
                   "scenario5a",
                   "scenario5b")
dist_list <-  c("pert", "triang", "norm")


dist_df$scenario <- rep(scenario_list, each = 3)

dist_df$dist <- rep(dist_list,
                    times = 7)

dist_initial_param_df <- dist_df %>%
  dplyr::select(scenario, min, max, mode, mean, sd) %>%
  group_by(scenario) %>%
  slice(1) %>%
  ungroup()

for(i in 1:21){
  scen <- dist_df$scenario[i]
  dis <- dist_df$dist[i]
  
  loopdf <- filter(df1, scen == scenario)
  
  min <- round(min(loopdf$current_e.coli_conc), 2)
  max <- round(max(loopdf$current_e.coli_conc), 2)
  mode <- round(mfv(loopdf$current_e.coli_conc), 2)
  mean <- round(mean(loopdf$current_e.coli_conc), 2)
  sd <- round(sd(loopdf$current_e.coli_conc), 2)
  
  index <- which(dist_initial_param_df$scenario == scen)
  dist_initial_param_df$min[index] <- min
  dist_initial_param_df$max[index] <- max
  dist_initial_param_df$mode[index] <- paste0(as.character(mode), collapse = ",")
  dist_initial_param_df$mean[index] <- mean
  dist_initial_param_df$sd[index] <- sd
  
  if(length(mode) > 1){
    print(i)
    diff <- mode - mean
    ans <- mode[(abs(diff) == min(abs(diff)))]
    mode <- ans
  }
  
  quan_o <- quantile(loopdf$current_e.coli_conc, probs = c(0.1, 0.2, 0.3, 0.4, 
                                                                    0.5, 0.6, 0.7, 0.8, 
                                                                    0.9),
                       names = FALSE)
  quan_o_ut <- quantile(loopdf$current_e.coli_conc, probs = c(0.9, 0.925, 0.95, 0.975, 1),
                          names = FALSE)
  
  if(dis == "pert" | dis == "triang"){
    start <- list(min=min, mode=mode,max=max)
  } else if (dis == "norm"){
    start <- list(mean = mean, sd = sd)
  }
  
  param <- fitdist(loopdf$current_e.coli_conc, distr = dis, 
                   start = start)
  
  if(dis == "pert"){
    
    o <- mc2d::rpert(n = 10000, min = param$estimate[[1]], 
                     max = param$estimate[[3]],
                     mode = param$estimate[[2]])
    
  } else if(dis == "triang"){
    
    o <- mc2d::rtriang(n = 10000, min = param$estimate[[1]], 
                     max = param$estimate[[3]],
                     mode = param$estimate[[2]])
  } else if(dis == "norm"){
    
    o <- rnorm(n = 10000, mean = param$estimate[[1]],
                     sd = param$estimate[[2]])
  }
  

  
  quan_p <- quantile(o, probs = c(0.1, 0.2, 0.3, 0.4, 
                                  0.5, 0.6, 0.7, 0.8, 
                                  0.9),
                     names = FALSE)
  quan_p_ut <- quantile(o, probs = c(0.9, 0.925, 0.95, 0.975, 1),
                        names = FALSE)
  
  ks_output <- ks.test(loopdf$current_e.coli_conc, 
                       o,
                       simulate.p.value = TRUE)
  
  mae <- mae(quan_o, quan_p)
  mbe <- bias(quan_o, quan_p)
  
  mae_ut <- mae(quan_o_ut, quan_p_ut)
  mbe_ut <- bias(quan_o_ut, quan_p_ut)
  
  if(dis == "pert" | dis == "triang"){
    dist_df$min[i] <- param$estimate[[1]]
    dist_df$max[i] <- param$estimate[[3]]
    dist_df$mode[i] <- param$estimate[[2]]
  } else if (dis == "norm"){
    dist_df$mean[i] <- param$estimate[[1]]
    dist_df$sd[i] <- param$estimate[[2]]
  }
  dist_df$ks_pval[i] <- ks_output$p.value
  dist_df$mae[i] <- mae
  dist_df$mbe[i] <- mbe
  dist_df$mae_ut[i] <- mae_ut
  dist_df$mbe_ut[i] <- mbe_ut
  dist_df$aic[i] <- AIC(param)
  dist_df$aic[i] <- BIC(param)
  
rm(scen, dis, loopdf, min, max, mode, mean, sd, quan_o, quan_o_ut,
   param, o, quan_p, quan_p_ut, ks_output, mae, mbe, mae_ut, mbe_ut,
   start)
}


write.csv(dist_df, file = "outputs/fitted_distribution_estimates.csv",  row.names = FALSE)


#----Plotting fitted distributions----

pred_df <- data.frame(
  scenario = vector(mode = "logical", length = 21*10000),
  dist = vector(mode = "logical", length = 21*10000)
)

pred_df$pred <- NA

pred_df$scenario <- rep(scenario_list, each = 3*10000)

pred_df$dist <- rep(dist_list,
                    times = 7*10000)

for(i in 1:7){
  scen <- scenario_list[i]
  for(j in 1:3){
    
    dist <- dist_list[j]
    param_index <- which(dist_df$scenario == scen & 
                     dist_df$dist == dist)
    pred_index <- which(pred_df$scenario == scen & 
                          pred_df$dist == dist)
    
    if(dist == "pert"){
      
      o <- mc2d::rpert(n = 10000,
                       min = dist_df$min[param_index],
                       max = dist_df$max[param_index],
                       mode = dist_df$mode[param_index])
      
      pred_df$pred[pred_index] <- o
      
      
    } else if (dist == "triang"){
      
      o <- mc2d::rtriang(n = 10000,
                       min = dist_df$min[param_index],
                       max = dist_df$max[param_index],
                       mode = dist_df$mode[param_index])
      
      pred_df$pred[pred_index] <- o
      
      
    } else if (dist == "norm"){
      
      o <- rnorm(n = 10000,
                         mean = dist_df$mean[param_index],
                         sd = dist_df$sd[param_index])
      
      pred_df$pred[pred_index] <- o
      
    }
    rm(dist, param_index, pred_index, o)
  }
  rm(scen)
}

obs <- df1 %>%
  dplyr::select(c("scenario", "current_e.coli_conc")) %>%
  mutate(dist = "observed")

colnames(obs)[2] <- "pred"

plotting_data <- bind_rows(pred_df, obs)

plotting_data$dist <- as.factor(plotting_data$dist)

#Baseline

b_0.9 <- quantile(baseline_data$current_e.coli_conc, c(0.9))
b_pert <- ggplot(filter(plotting_data, scenario == "baseline" &
                          dist %in% c("observed", "pert"))) +
  geom_density(aes(x = pred, fill = dist), 
                 color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = b_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
    values = c("lightgrey", "lightblue"),
    labels = c("Observed data", "Predicted data")
  ) +
  labs(title = "Pert") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

b_triang <- ggplot(filter(plotting_data, scenario == "baseline" &
                          dist %in% c("observed", "triang"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = b_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Triangular") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

b_norm <- ggplot(filter(plotting_data, scenario == "baseline" &
                            dist %in% c("observed", "norm"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = b_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Normal") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

b <- ggarrange(
  b_pert + rremove("xlab") + rremove("ylab"), 
  b_triang + rremove("xlab") + rremove("ylab"), 
  b_norm + rremove("xlab") + rremove("ylab"),  
  ncol = 3,
  common.legend = TRUE,
  legend = "none", labels = "A")


#Scenario 1

s1_0.9 <- quantile(scenario1_data$current_e.coli_conc, c(0.9))
s1_pert <- ggplot(filter(plotting_data, scenario == "scenario1" &
                          dist %in% c("observed", "pert"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s1_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  ) +
  labs(title = "Pert") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s1_triang <- ggplot(filter(plotting_data, scenario == "scenario1" &
                            dist %in% c("observed", "triang"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s1_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Triangular") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s1_norm <- ggplot(filter(plotting_data, scenario == "scenario1" &
                          dist %in% c("observed", "norm"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s1_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Normal") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s1 <- ggarrange(
  s1_pert + rremove("xlab") + rremove("ylab"), 
  s1_triang + rremove("xlab") + rremove("ylab"), 
  s1_norm + rremove("xlab") + rremove("ylab"),  
  ncol = 3,
  common.legend = TRUE,
  legend = "none", labels = "B")

#Scenario 2

s2_0.9 <- quantile(scenario2_data$current_e.coli_conc, c(0.9))
s2_pert <- ggplot(filter(plotting_data, scenario == "scenario2" &
                          dist %in% c("observed", "pert"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s2_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  ) +
  labs(title = "Pert") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s2_triang <- ggplot(filter(plotting_data, scenario == "scenario2" &
                            dist %in% c("observed", "triang"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s2_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Triangular") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s2_norm <- ggplot(filter(plotting_data, scenario == "scenario2" &
                          dist %in% c("observed", "norm"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s2_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Normal") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s2 <- ggarrange(
  s2_pert + rremove("xlab") + rremove("ylab"), 
  s2_triang + rremove("xlab") + rremove("ylab"), 
  s2_norm + rremove("xlab") + rremove("ylab"),  
  ncol = 3,
  common.legend = TRUE,
  legend = "none", labels = "C")

#Scenario 3

s3_0.9 <- quantile(scenario3_data$current_e.coli_conc, c(0.9))
s3_pert <- ggplot(filter(plotting_data, scenario == "scenario3" &
                           dist %in% c("observed", "pert"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s3_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  ) +
  labs(title = "Pert") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s3_triang <- ggplot(filter(plotting_data, scenario == "scenario3" &
                             dist %in% c("observed", "triang"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s3_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Triangular") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s3_norm <- ggplot(filter(plotting_data, scenario == "scenario3" &
                           dist %in% c("observed", "norm"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s3_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Normal") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s3 <- ggarrange(
  s3_pert + rremove("xlab") + rremove("ylab"), 
  s3_triang + rremove("xlab") + rremove("ylab"), 
  s3_norm + rremove("xlab") + rremove("ylab"),  
  ncol = 3,
  common.legend = TRUE,
  legend = "none", labels = "D")

#Scenario 4

s4_0.9 <- quantile(scenario4_data$current_e.coli_conc, c(0.9))
s4_pert <- ggplot(filter(plotting_data, scenario == "scenario4" &
                           dist %in% c("observed", "pert"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s4_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  ) +
  labs(title = "Pert") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s4_triang <- ggplot(filter(plotting_data, scenario == "scenario4" &
                             dist %in% c("observed", "triang"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s4_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Triangular") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s4_norm <- ggplot(filter(plotting_data, scenario == "scenario4" &
                           dist %in% c("observed", "norm"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s4_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Normal") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s4 <- ggarrange(
  s4_pert + rremove("xlab") + rremove("ylab"), 
  s4_triang + rremove("xlab") + rremove("ylab"), 
  s4_norm + rremove("xlab") + rremove("ylab"),  
  ncol = 3,
  common.legend = TRUE,
  legend = "none", labels = "E")

#Scenario 5a

s5a_0.9 <- quantile(scenario5a_data$current_e.coli_conc, c(0.9))
s5a_pert <- ggplot(filter(plotting_data, scenario == "scenario5a" &
                           dist %in% c("observed", "pert"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s5a_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  ) +
  labs(title = "Pert") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s5a_triang <- ggplot(filter(plotting_data, scenario == "scenario5a" &
                             dist %in% c("observed", "triang"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s5a_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Triangular") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s5a_norm <- ggplot(filter(plotting_data, scenario == "scenario5a" &
                           dist %in% c("observed", "norm"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s5a_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Normal") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s5a <- ggarrange(
  s5a_pert + rremove("xlab") + rremove("ylab"), 
  s5a_triang + rremove("xlab") + rremove("ylab"), 
  s5a_norm + rremove("xlab") + rremove("ylab"),  
  ncol = 3,
  common.legend = TRUE,
  legend = "none", labels = "F")

#Scenario 5b

s5b_0.9 <- quantile(scenario5b_data$current_e.coli_conc, c(0.9))
s5b_pert <- ggplot(filter(plotting_data, scenario == "scenario5b" &
                            dist %in% c("observed", "pert"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s5b_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  ) +
  labs(title = "Pert") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s5b_triang <- ggplot(filter(plotting_data, scenario == "scenario5b" &
                              dist %in% c("observed", "triang"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s5b_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Triangular") + theme(plot.title = element_text(size=10)) + xlim(c(-8.2, -2))

s5b_norm <- ggplot(filter(plotting_data, scenario == "scenario5b" &
                            dist %in% c("observed", "norm"))) +
  geom_density(aes(x = pred, fill = dist), 
               color = "black", alpha = 0.4)  + 
  geom_vline(xintercept = s5b_0.9, linetype = "dashed") + theme_bw() +
  xlab("STEC concentration on plants at harvest, log10 CFU/g")+
  ylab("Density") + labs(fill = "Legend") +
  scale_fill_manual(name ="Legend",
                    values = c("lightgrey", "lightblue"),
                    labels = c("Observed data", "Predicted data")
  )+
  labs(title = "Normal") + theme(plot.title = element_text(size=10), 
                                 legend.position = "bottom") + xlim(c(-8.2, -2))

s5b <- ggarrange(
  s5b_pert + rremove("xlab") + rremove("ylab"), 
  s5b_triang + rremove("xlab") + rremove("ylab"), 
  s5b_norm + rremove("xlab") + rremove("ylab"),  
  ncol = 3,
  common.legend = TRUE,
  legend = "none", labels = "G")

leg <- get_legend(s5b_norm)

fin <- ggarrange(
  b, 
  s1, 
  s2,
  s3, 
  s4, 
  s5a,
  s5b, 
  ncol = 1, nrow = 8,
  as_ggplot(leg))


fig <- annotate_figure(fin, 
                left = textGrob("Density", rot = 90, vjust = 0.5, hjust = -1),
                bottom = textGrob("STEC concentration on plants at harvest, log10 CFU/g",
                                  hjust = 0.5, vjust = -2))

ggsave(fig, file = "outputs/fitted_dist.tiff", dpi = 1200)
