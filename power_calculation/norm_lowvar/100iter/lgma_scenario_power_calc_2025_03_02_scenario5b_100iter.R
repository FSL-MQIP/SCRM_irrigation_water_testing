library(dplyr); library(progressr); library(ggplot2)

set.seed(1)

seed <- sample(1:1000, size = 100, replace = FALSE)

contam <- seq(0.0001, 0.03, by = 0.00001) #Contamination level in water, CFU/mL

contam <- log10(contam)

scenario_list <- c("scenario5b") #List of LGMA testing scenarios

iter <- 1:100 #Number of iterations, used to evaluate each scenario at each contamination level

samp_outcome <- vector(mode = "numeric", length = length(scenario_list)*length(iter)*length(contam))
       
df_s1 <- bind_cols(rep(scenario_list, each = length(iter)*length(contam)), 
                rep(iter, times = length(scenario_list)*length(contam)),
                rep(contam, times = length(scenario_list), each = length(iter)),
                samp_outcome, samp_outcome, samp_outcome, 
                samp_outcome, samp_outcome, samp_outcome, 
                samp_outcome, samp_outcome, samp_outcome, 
                samp_outcome)

names(df_s1) <- c("scenario", "iter", "contam", "samp1", "samp2", "samp3", 
                    "samp4", "samp5", "samp6",  "samp7", "samp8", "samp9",
                    "samp10")

#Sampling is conducted from a normal distribution 
#n = number of samples collected (i.e., 3 samples in the baseline scenario)
#size = sample volume, in mL (i.e., 100 mL in the baseline scenario)
#prob = contamination level in the water, in mL (varies, depending on the contam vector above)

pb3 <- txtProgressBar(min = 1, max = length(seed), style = 3)

for(k in 1:length(seed)){
set.seed(seed[k]) 
  
  df_s1.5 <- df_s1
  
index_df_s1.5 <- df_s1.5 %>%
   distinct(scenario, contam)

pb1 <- txtProgressBar(min = 1, max = nrow(index_df_s1.5), style = 3)

for(i in 1:nrow(index_df_s1.5)){
  index <- which(df_s1.5$scenario == index_df_s1.5$scenario[i] &
                   df_s1.5$contam ==index_df_s1.5$contam[i])
  check <- length(index)/length(iter)
  
  if(check == 1 & index_df_s1.5$scenario[i] %in% c("baseline", "scenario1")){
    
    dat <- replicate(length(iter), rnorm(3, mean = index_df_s1.5$contam[i], sd = 0.495)) 
    t_dat <- as.data.frame(t(dat))
    df_s1.5[index,c("samp1", "samp2", "samp3")] <- t_dat[,]
    
  } else if(check == 1 & index_df_s1.5$scenario[i] %in% c("scenario2", "scenario3",
                                                      "scenario4")){
    
    dat <- replicate(length(iter), rnorm(3, mean = index_df_s1.5$contam[i], sd = 0.495))
    t_dat <- as.data.frame(t(dat))
    df_s1.5[index,c("samp1", "samp2", "samp3")] <- t_dat[,]
    
  } else if(check == 1 & index_df_s1.5$scenario[i] == "scenario5a"){
    
    dat <- replicate(length(iter), rnorm(5, mean = index_df_s1.5$contam[i], sd = 0.495))
    t_dat <- as.data.frame(t(dat))
    df_s1.5[index,c("samp1", "samp2", "samp3", "samp4", "samp5")] <- t_dat[,]
    
  } else if(check == 1 & index_df_s1.5$scenario[i] == "scenario5b"){
    
    dat <- replicate(length(iter), rnorm(10, mean = index_df_s1.5$contam[i], sd = 0.495))
    t_dat <- as.data.frame(t(dat))
    df_s1.5[index,c("samp1", "samp2", "samp3", "samp4", "samp5",
                    "samp6", "samp7", "samp8", "samp9", "samp10")] <- t_dat[,]
    
  } else{
    print(c('error, iter', i))
    break
    
  }
  rm(dat)
  setTxtProgressBar(pb1, i)
}

close(pb1)

df_s1.5 <- df_s1.5 %>%
  mutate(pass = NA)

#The for loop below calculates whether each iteration of sampling results
#in a pass or fail, depending on the acceptance criteria for each scenario

pb2 <- txtProgressBar(min = 1, max = nrow(df_s1.5), style = 3)

for(i in 1:nrow(df_s1.5)){
  
  below_lod <- vector(mode = "logical")
  
  conc <- vector(mode = "logical")
  
  if(df_s1.5$scenario[i] %in% c("baseline", "scenario1", "scenario2", "scenario3",
                                "scenario4")){
    conc <- df_s1.5[i, c("samp1", "samp2", "samp3")]
    
  } else if (df_s1.5$scenario[i] == "scenario5a"){
    conc <- df_s1.5[i, c("samp1", "samp2", "samp3", "samp4", "samp5")]
    
  } else if (df_s1.5$scenario[i] == "scenario5b"){
    conc <- df_s1.5[i, c("samp1", "samp2", "samp3", "samp4", "samp5",
                         "samp6", "samp7", "samp8", "samp9", "samp10")]
    
  } else {
    print(c("error in conc, iter", i))
  }
  
  
  if(df_s1.5$scenario[i] %in% c("baseline", "scenario1")){
    conc <- round((10^conc)*100, 0)

  } else if (df_s1.5$scenario[i] %in% c("scenario2", "scenario3", "scenario4")){
    
    conc <- round((10^conc)*1000, 0)
 
  } else if (df_s1.5$scenario[i]  =="scenario5a"){
 
    conc <- round((10^conc)*100, 0)
 
  } else if (df_s1.5$scenario[i]  =="scenario5b"){
    
    conc <- round((10^conc)*100, 0)
    
  } else {
    print(c("error in conc, iter", i))
  }
  
  below_lod <- ifelse(conc <= 0, TRUE, FALSE)
  
  if(df_s1.5$scenario[i] == "baseline"){
    
    df_s1.5$pass[i] <- ifelse((sum(below_lod) >= 2 & sum(conc) <= 10), 
                              "Y", 
                              "N")
  
    
  } else if (df_s1.5$scenario[i] == "scenario1"){
    
    df_s1.5$pass[i] <- ifelse(sum(below_lod) == 3, 
                           "Y", 
                           "N")
    
  } else if (df_s1.5$scenario[i] == "scenario2"){
    
    df_s1.5$pass[i] <- ifelse((sum(below_lod) >= 2 & sum(conc) <= 10), 
                              "Y", 
                              "N")
    
  } else if (df_s1.5$scenario[i] == "scenario3"){
    
    below_lod <- ifelse(conc < 10, TRUE, FALSE)
    
    conc <- unlist(ifelse(conc < 10, 0, conc))
    
    df_s1.5$pass[i] <- ifelse((sum(below_lod) >= 2 & sum(conc) <= 100), 
                              "Y", 
                              "N")
    
  } else if (df_s1.5$scenario[i] == "scenario4"){
    
    df_s1.5$pass[i] <- ifelse(sum(below_lod) == 3, 
                              "Y", 
                              "N")
    
  } else if (df_s1.5$scenario[i] == "scenario5a"){
    
    df_s1.5$pass[i] <- ifelse((sum(below_lod) >=  4 &  sum(conc) <= 10), 
                              "Y", 
                              "N")
    
  } else if (df_s1.5$scenario[i] == "scenario5b"){
    
    df_s1.5$pass[i] <- ifelse((sum(below_lod) >=  9 &  sum(conc) <= 10), 
                              "Y", 
                              "N")
    
  } else {
    print(c("error, iter", i, "pass_fail"))
  }
  
  rm(below_lod, conc)
  setTxtProgressBar(pb2, i)
  
}

close(pb2)

df_s1.5$pass <- ifelse(df_s1.5$pass == "Y", TRUE, FALSE)

summary <- df_s1.5 %>%
  group_by(scenario, contam) %>%
  summarize(fail_det_per = sum(pass)/n()) %>%
  ungroup() %>%
  mutate(det_per = 1 - fail_det_per) %>%
  mutate(seed = seed[k], iter_no = 100)

summary_80over_1 <- summary %>%
  filter(det_per >= 0.8) %>%
  group_by(scenario) %>%
  arrange(contam) 

summary_80over <- summary %>%
  filter(det_per >= 0.8) %>%
  group_by(scenario) %>%
  arrange(contam) %>%
  slice(1) %>%
  mutate(contam_L = (10^contam)*1000)


date <- "2026_03_13" #as.Date(Sys.time())
#date <- gsub("-", "_", date)


if(k == 1){
  write.table(summary, paste0("norm_0.49s_outcome_for_", scenario_list, "_100iter_", date, ".csv"), 
              sep = ",", dec = ".", 
              row.names = FALSE)
  
} else {
  write.table(summary, paste0("norm_0.49s_outcome_for_", scenario_list, "_100iter_", date, ".csv"), 
              sep = ",", dec = ".",
              append = TRUE, 
              row.names = FALSE, col.names = FALSE)
  
}
print(k)

rm(df_s1.5, summary)
setTxtProgressBar(pb3, k)

}

