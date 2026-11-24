#This code is fairly self-explanatory
library(dplyr)

sales_data = read.csv("data/sales_statistics.csv") #read data

safe_data <- sales_data %>%
  filter(safe_flag == TRUE) %>%
  select(!c(X, safe_flag, med_price_per_m2, SE_price_per_m2))

write.csv(safe_data, file = "data/sales_safe.csv")