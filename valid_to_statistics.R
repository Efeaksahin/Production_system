#Notes about the output
# districtcode Code of the district string WK + 6 digits
# districtname Name of the district string free text
# municipalitycode Code of the municipality string GM + 4 digits
# municipalityname Name of the municipality string free text
# n_sales Number of valid sales in the district integer >= 0
# averagehousingprice Mean sales price, unsuppressed integer EUR; > 0, or NA if n_sales = 0
# median_price Median sales price, to check whether outliers drive the mean integer EUR; > 0, or NA if n_sales = 0
# se_price Standard error of the mean numeric >= 0, or NA if n_sales < 2

library(dplyr)
source("Functions.R")

dfs = get_all_data()

dfs$maps_data$wk_2025 <- dfs$maps_data$wk_2025 %>%
  mutate(wijk = statcode)

sales_data = read.csv("data/sales_valid.csv") #read data

#Join the data
statistics_df <- left_join(sales_data, dfs$maps_data$wk_2025, by=c("wijk")) %>%
  select(!c(X, gebruiksdoel,edit_flag, status, pandstatus, n_candidates, one_district,
            statcode, jrstatcode, WK2025, GM2025, geom)) %>%
  #Rename some columns
  rename(municipality_id = gm_code,
         municipality_name = GM_NAAM,
         district_id = wijk,
         district_name = statnaam) %>%
  #Summarize it by district
  summarize(n_sales = n(),
            mean_price_per_m2 = mean(price*1000/floor_area),
            med_price_per_m2 = median(price*1000/floor_area),
            SE_price_per_m2 = sd(price*1000/floor_area),
            .by = c(district_id, district_name, municipality_id, municipality_name)) %>%
  #Set the safe flag to be false if it has 2 or less people
  mutate(safe_flag = n_sales > 2)

write.csv(statistics_df, file = "data/sales_statistics.csv")
