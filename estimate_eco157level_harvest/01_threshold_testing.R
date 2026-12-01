library(dplyr)

contam <- seq(-5, -0.5, by = 0.001) 

baseline_threshold <- log10(12.4/1000)
s1_threshold <- log10(2.8/1000)
s2_threshold <- log10(1.3/1000)
s3_threshold <- log10(19.6/1000)
s4_threshold <- log10(0.3/1000)
s5a_threshold <- log10(3.9/1000)
s5b_threshold <- log10(1.1/1000)

output <- vector(mode = "logical", length = 7)
output_vals <- c("baseline", "scenario1", "scenario2", "scenario3",
                 "scenario4", "scenario5a", "scenario5b")
output_threshold <- c(baseline_threshold, s1_threshold, s2_threshold,
                       s3_threshold, s4_threshold, s5a_threshold, s5b_threshold)

df <- bind_cols(output_vals, output_threshold, output)
colnames(df) <- c("scenario", "threshold", "output")

for(j in 1:nrow(df)){
threshold <- df$threshold[j]

for(i in 1:length(contam)){
    output <- rnorm(n = 10000, mean = contam[i], sd = 0.99)
    quantile80 = round(quantile(output, probs = 0.8), 2)
    ans <- quantile80 == round(threshold, 2)
    if(ans == TRUE){
      df$output[j] <- round(contam[i], 1)
      break
    }  
} 
}

