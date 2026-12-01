library(dplyr); library(freedom)

###------Parameterization--------

#Field level parameters


days_of_irrigation <- function(n){
  
  for(i in 1:n){
    irrig <- vector(mode = "logical")
    first_irrig <- c(sample(15:21, 1))
    irrig <- rbind(first_irrig, irrig)
    sub_irrig <- first_irrig
    sub_irrig <- while(sub_irrig > 7){
      sub_irrig <- sub_irrig - 7
    irrig <- rbind(irrig, sub_irrig)
    }
  }
  ans <- irrig
  return(ans)
}

#Water related parameters 
source("water_conc_2026_10_25.R")

stec_genec_ratio <- 20 #Percent of STEC to all E. coli in irrigation water

#STEC transferred to g of lettuce due to irrigation

transfer_frac <- 0.011 #Fraction of microbes transferred from irrigation water to produce
irrigation_ml_per_g_lettuce <- function(n){
  ans <- runif(n, 1.8, 21.6)
  return(ans)
}

#Die-off of STEC on plants, after irrigation

sun_hours_d <- function(n){
  ans <- rpert(1, x.min = 5, x.mode = 10.4, x.max = 12)
}

stec_decay_d <- function(n){
  ans <- -0.52*(n/24)
  return(ans)
}

#---------------------Setting up data frames------------------------------------

df1 <- list()

scenario_to_run = "scenario5b_compliant"
iterations_list <- c(2500, 5000, 7500, 10000)


for(k in 1:length(iterations_list)){

iterations = iterations_list[k]

for(j in 1:5){

seed <- sample(1:1000, size = 1)
set.seed(seed)

df2 <- data.frame(iter = integer(),
                  day = integer(),
                  past_sun_hour_d = double(),
                  e.coli_start_conc = double(),
                  die_off_e.coli_conc = double(),
                  inc_e.coli_conc = double(),
                  current_e.coli_conc = double())


for(i in 1:iterations){

  #Assigning parameters for the current iteration
  day_irrig <- days_of_irrigation(1)
  day_irrig <- sort(day_irrig, decreasing = TRUE)
  genec_conc <- water_conc_compliant(n = length(day_irrig), scenario = scenario_to_run)
  irrig_vol <- irrigation_ml_per_g_lettuce(length(day_irrig))
  
  genec_trans_mL <- genec_conc*transfer_frac
  stec_trans_mL <- genec_trans_mL*(stec_genec_ratio/100)
  stec_trans_plant <- log10(stec_trans_mL*irrig_vol)
  
  iter <- list(i,genec_conc,max(day_irrig),
               day_irrig, irrig_vol,stec_trans_plant)
  
  list <- append(list, iter)
  
  
  ans <- data.frame(iter = i, day = max(day_irrig), past_sun_hour_d = NA, 
                    e.coli_start_conc = stec_trans_plant[1], die_off_e.coli_conc = NA, 
                    inc_e.coli_conc = NA, current_e.coli_conc = stec_trans_plant[1],
                    seed = seed, j = j)
  
  df2 <- bind_rows(df2, ans)
  past_sun_d <- sun_hours_d(1)
  
  #Calculating the conc of STEC on plants
  
  if(length(day_irrig) == 1){
    
    die_off_e.coli_conc_1 <- stec_decay_d(past_sun_d)*day_irrig[1]
    
    current_e.coli_conc_1 <- stec_trans_plant[1] + die_off_e.coli_conc_1
    
    ans_1_1 <- data.frame(iter = i, day = 0, past_sun_hour_d = past_sun_d, 
                      e.coli_start_conc = stec_trans_plant[1], 
                      die_off_e.coli_conc = die_off_e.coli_conc_1, 
                      inc_e.coli_conc = NA, current_e.coli_conc = current_e.coli_conc_1,
                      seed = seed, j = j)
    
    df2 <- bind_rows(df2, ans_1_1)
      
  } else if (length(day_irrig) == 2){
    
    past_days_2_1 <- day_irrig[1] - day_irrig[2]
    
    die_off_e.coli_conc_2_1 <- stec_decay_d(past_sun_d)*past_days_2_1
    
    inc_e.coli_conc_2_1 <- stec_trans_plant[2]
    
    current_e.coli_conc_2_1 <- log10(10^(stec_trans_plant[1] + die_off_e.coli_conc_2_1) + (10^stec_trans_plant[2]))
    
    
    ans_2_1 <- data.frame(iter = i, day = day_irrig[2], past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_2_1, 
                          inc_e.coli_conc = inc_e.coli_conc_2_1, current_e.coli_conc = current_e.coli_conc_2_1,
                          seed = seed, j = j)
    df2 <- bind_rows(df2, ans_2_1)
    
    past_days_2_2 <-  day_irrig[2]
    
    die_off_e.coli_conc_2_2 <- stec_decay_d(past_sun_d)*past_days_2_2
    
    current_e.coli_conc_2_2 <- current_e.coli_conc_2_1 + die_off_e.coli_conc_2_2
    
    
    ans_2_2 <- data.frame(iter = i, day = day_irrig[0], past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_2_2, 
                          inc_e.coli_conc = NA, current_e.coli_conc = current_e.coli_conc_2_2,
                          seed = seed, j = j)
    
    df2 <- bind_rows(df2, ans_2_2)
    
  } else if (length(day_irrig) == 3){
    
    past_days_3_1 <- day_irrig[1] - day_irrig[2]
    
    die_off_e.coli_conc_3_1 <- stec_decay_d(past_sun_d)*past_days_3_1
    
    inc_e.coli_conc_3_1 <- stec_trans_plant[2]
    
    current_e.coli_conc_3_1 <- log10(10^(stec_trans_plant[1] + die_off_e.coli_conc_3_1) + (10^stec_trans_plant[2]))
    
    
    ans_3_1 <- data.frame(iter = i, day = day_irrig[2], past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_3_1, 
                          inc_e.coli_conc = inc_e.coli_conc_3_1, current_e.coli_conc = current_e.coli_conc_3_1,
                          seed = seed, j = j)
    
    df2 <- bind_rows(df2, ans_3_1)
    
    past_days_3_2 <- day_irrig[2] - day_irrig[3]
    
    die_off_e.coli_conc_3_2 <- stec_decay_d(past_sun_d)*past_days_3_2
    
    inc_e.coli_conc_3_2 <- stec_trans_plant[3]
    
    current_e.coli_conc_3_2 <- log10(10^(current_e.coli_conc_3_1[1] + die_off_e.coli_conc_3_2) + (10^stec_trans_plant[3]))
    
    ans_3_2 <- data.frame(iter = i, day = day_irrig[3], past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_3_2, 
                          inc_e.coli_conc = inc_e.coli_conc_3_2, current_e.coli_conc = current_e.coli_conc_3_2,
                          seed = seed, j = j)
    
    df2 <- bind_rows(df2, ans_3_2)
    
    past_days_3_3 <-  day_irrig[3]
    
    die_off_e.coli_conc_3_3 <- stec_decay_d(past_sun_d)*past_days_3_3
    
    current_e.coli_conc_3_3 <- current_e.coli_conc_3_2 + die_off_e.coli_conc_3_3
    
    ans_3_3 <- data.frame(iter = i, day = 0, past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_3_3, 
                          inc_e.coli_conc = NA, current_e.coli_conc = current_e.coli_conc_3_3,
                          seed = seed, j = j)
    df2 <- bind_rows(df2, ans_3_3)
  } else if (length(day_irrig) == 4){
    
    past_days_4_1 <- day_irrig[1] - day_irrig[2]
    
    die_off_e.coli_conc_4_1 <- stec_decay_d(past_sun_d)*past_days_4_1
    
    inc_e.coli_conc_4_1 <- stec_trans_plant[2]
    
    current_e.coli_conc_4_1 <- log10(10^(stec_trans_plant[1] + die_off_e.coli_conc_4_1) + (10^stec_trans_plant[2]))
    
    
    ans_4_1 <- data.frame(iter = i, day = day_irrig[2], past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_4_1, 
                          inc_e.coli_conc = inc_e.coli_conc_4_1, current_e.coli_conc = current_e.coli_conc_4_1,
                          seed = seed, j = j)
    
    df2 <- bind_rows(df2, ans_4_1)
    
    past_days_4_2 <- day_irrig[2] - day_irrig[3]
    
    die_off_e.coli_conc_4_2 <- stec_decay_d(past_sun_d)*past_days_4_2
    
    inc_e.coli_conc_4_2 <- stec_trans_plant[3]
    
    current_e.coli_conc_4_2 <- log10(10^(current_e.coli_conc_4_1[1] + die_off_e.coli_conc_4_2) + (10^stec_trans_plant[3]))
    
    ans_4_2 <- data.frame(iter = i, day = day_irrig[3], past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_4_2, 
                          inc_e.coli_conc = inc_e.coli_conc_4_2, current_e.coli_conc = current_e.coli_conc_4_2,
                          seed = seed, j = j)
    
    df2 <- bind_rows(df2, ans_4_2)
    
    past_days_4_3 <-  day_irrig[3] - day_irrig[4]
    
    die_off_e.coli_conc_4_3 <- stec_decay_d(past_sun_d)*past_days_4_3
    
    inc_e.coli_conc_4_3 <- stec_trans_plant[3]
    
    current_e.coli_conc_4_3 <- log10(10^(current_e.coli_conc_4_2[1] + die_off_e.coli_conc_4_3) + (10^stec_trans_plant[3]))
    
    ans_4_3 <- data.frame(iter = i, day = day_irrig[3], past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_4_3, 
                          inc_e.coli_conc = inc_e.coli_conc_4_3, current_e.coli_conc = current_e.coli_conc_4_3,
                          seed = seed, j = j)
    df2 <- bind_rows(df2, ans_4_3)
    
    past_days_4_4 <-  day_irrig[4]
    
    die_off_e.coli_conc_4_4 <- stec_decay_d(past_sun_d)*past_days_4_4
    
    current_e.coli_conc_4_4 <- current_e.coli_conc_4_3 + die_off_e.coli_conc_4_4
    
    ans_4_4 <- data.frame(iter = i, day = 0, past_sun_hour_d = past_sun_d, 
                          e.coli_start_conc = stec_trans_plant[1], 
                          die_off_e.coli_conc = die_off_e.coli_conc_4_4, 
                          inc_e.coli_conc = NA, current_e.coli_conc = current_e.coli_conc_4_4,
                          seed = seed, j = j)
    df2 <- bind_rows(df2, ans_4_4)
    setTxtProgressBar(pb, (j*iterations + i))
  }
  
}
df3 <- df2 %>%
  filter(day == 0) %>%
  mutate(scenario = scenario_to_run) %>%
  mutate(iterations = iterations)

date <- Sys.Date()
date <- gsub("-", "_", date)

write.table(df3, file = paste0("output_scenario5b_", date, ".csv", sep = ""), 
            sep = ",", col.names = TRUE, qmethod = "double",
            append = TRUE, row.names = FALSE)
rm(df2, df3)
print(paste("k=", k, "j =", j, "i = ", i))

}
}




