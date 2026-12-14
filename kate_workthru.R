## Script to work through bits that Kate added re importance weights from svy
## 14-12-2026

# Survey data should be kept in OneDrive for now. 
# Asssign this:
raw_data_location <- "SET-location-on-your-drive"

# Clean survey data as downloaded from JISC (.csv). 
source("clean_survey_data.R", echo = TRUE, max.deparse.length = Inf) # replace imp_wts_survey/svy_dat_prelim.csv if need by
  # but no new responses since I last checked (n=10)
  # It saves and timestamped version. 

# Extract various dfs of the weight groups. Calc Scotlandindex with original 
# weights and also with the means of our responses, to see that it works. 
source("produce_importance_weights.R", echo = TRUE, max.deparse.length = Inf)

# Do some describing of the variability of the weights:
source("analyse_importance_weights.R", echo = TRUE, max.deparse.length = Inf)
