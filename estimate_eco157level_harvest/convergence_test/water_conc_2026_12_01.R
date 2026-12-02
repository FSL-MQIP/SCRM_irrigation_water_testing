#Functions for water concentration

baseline_compliant <- function(n){
  ans <- vector(mode = "logical", length = n)
  for(i in 1:length(ans)){
    a <- rnorm(1, mean = -2.8, sd = 0.99)
    a_un <- 10^a
    ans[i] <- a_un
  }
  return(ans)
}


scenario1_compliant <- function(n){
  ans <- vector(mode = "logical", length = n)
  for(i in 1:length(ans)){
    a <- rnorm(1, mean = -3.4, sd = 0.99)
    a_un <- 10^a
    ans[i] <- a_un
  }
  return(ans)
}

scenario2_compliant <- function(n){
  ans <- vector(mode = "logical", length = n)
  for(i in 1:length(ans)){
    a <- rnorm(1, mean = -3.7, sd = 0.99)
    a_un <- 10^a
    ans[i] <- a_un
  }
  return(ans)
}

scenario3_compliant <- function(n){
  ans <- vector(mode = "logical", length = n)
  for(i in 1:length(ans)){
    a <- rnorm(1, mean = -2.6, sd = 0.99)
    a_un <- 10^a
    ans[i] <- a_un
  }
  return(ans)
}
  
scenario4_compliant <- function(n){
  ans <- vector(mode = "logical", length = n)
  for(i in 1:length(ans)){
    a <- rnorm(1, mean = -4.4, sd = 0.99)
    a_un <- 10^a
    ans[i] <- a_un
  }
  return(ans)
}

scenario5a_compliant <- function(n){
  ans <- vector(mode = "logical", length = n)
  for(i in 1:length(ans)){
    a <- rnorm(1, mean = -3.3, sd = 0.99)
    a_un <- 10^a
    ans[i] <- a_un
  }
  return(ans)
}

scenario5b_compliant <- function(n){
  ans <- vector(mode = "logical", length = n)
  for(i in 1:length(ans)){
    a <- rnorm(1, mean = -3.8, sd = 0.99)
    a_un <- 10^a
    ans[i] <- a_un
  }
  return(ans)
}

water_conc_compliant <- function(n, scenario){
  if(scenario == "baseline_compliant"){
    return(baseline_compliant(n))
  } else if(scenario == "scenario1_compliant"){
    return(scenario1_compliant(n))
  } else if(scenario == "scenario2_compliant"){
    return(scenario2_compliant(n))
  } else if(scenario == "scenario3_compliant"){
    return(scenario3_compliant(n))
  } else if(scenario == "scenario4_compliant"){
    return(scenario4_compliant(n))
  } else if(scenario == "scenario5a_compliant"){
    return(scenario5a_compliant(n))
  } else if(scenario == "scenario5b_compliant"){
    return(scenario5b_compliant(n))
  } else {
    print("Not a valid scenario")
  }
}

