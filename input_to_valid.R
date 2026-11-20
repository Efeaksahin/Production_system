library(dplyr)


sales_data = read.csv("data/sales_input.csv") #read data

sapply(sales_data, class) # check classes and we see saledate is a character again so we can fix that

sales_data$sale_date = as.Date(sales_data$sale_date)

sales_data <- sales_data |>
  filter(!is.na(vbo_id),                    # unlinked sales
         gebruiksdoel == "woonfunctie")     # not dwellings
# rows removed here: 6

# We kept status variables and said we would remove the invalid sales, here we write a new csv of
# rows we remove
rejects <- sales_data |>
  mutate(reject_reason = case_when(
    is.na(vbo_id)                                  ~ "unlinked",
    gebruiksdoel != "woonfunctie"                  ~ "not a dwelling",
    status     == "Niet gerealiseerd verblijfsobject" ~ "dwelling never built",
    pandstatus == "Niet gerealiseerd pand"         ~ "building never built",
  )) |>
  filter(!is.na(reject_reason))

sales_data <- sales_data |> anti_join(rejects, by = "sale_id")

write.csv(rejects, "data/sales_rejected.csv", row.names = FALSE)

#Here, we present some problems we found in the remaining data

summary(sales_data) 
############## DATA PROBLEMS ###################################
################################################################
# bouwjaar has 9999 as max, probably missing impute

# In our exploratory analyses, we found that some saleprices were inflated and stored in full euros
# Here, we see this again

###########################################################
# Here, we fix these problems

# We also want to add an edit_flag column that describes if we have done an edit in that row.

sales_data <- sales_data |>
  mutate(
    wrong_price  = price > 20000,
    year_unknown  = bouwjaar >= 9999 | bouwjaar > 2024,
    
    price      = if_else(wrong_price,   round(price / 1000), price),
    bouwjaar   = if_else(year_unknown,  NA_integer_, bouwjaar),
    
    edit_flag = paste(
      if_else(wrong_price,    "price_unit", ""),
      if_else(year_unknown,   "year_na",    "")
    ) |> trimws()
  ) |>
  select(-wrong_price, -year_unknown)

# check
any(sales_data$price >20000)


# we write the valid data csv

write.csv(sales_data, file = "sales_valid.csv")

