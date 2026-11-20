library(dplyr)

source("Functions.R")


# get all of the data to then extract what we need
dfs = get_all_data()

# datasets of adresses and sales to merge we also import the verblijfsobjecten for the purpose of use and m2
adresses = dfs$data$nummeraanduidingen
sales = dfs$data$sales
vbo = dfs$data$verblijfsobjecten


####################################################################
######################## DATA CLEANING #############################
####################################################################

# making column for sale id
sales$sale_id <- seq_len(nrow(sales))  
head(sales$sale_id)
sum(sales$postcode == "" | sales$postcode == " " | is.na(sales$postcode))  # 74 empty postcodes, we should discard them for the merge



sales = sales[-which(sales$postcode == "" | sales$postcode == " " | is.na(sales$postcode)),]


# Seperate the adress column from sales dataset to match house number and addition as keys

sep_addresses = seperate_adresses(sales$address) # use the function we made
sales = cbind(sales, sep_addresses) # bind the columns

# make the additions in the adresses dataset also lowercase to match

adresses$huisnummertoevoeging = str_to_lower(adresses$huisnummertoevoeging)

# make sale date datetime
sales$sale_date = as.Date(as.character(sales$sale_date), format = "%Y%m%d")


####################################################################
######################## DATA MERGING ##############################
####################################################################

# check if the classes match for the merge
sapply(c(sales[,c("postcode", "huisnummer","huisnummertoevoeging")],
         adresses[, c("postcode", "huisnummer","huisnummertoevoeging")]), class)

sales$huisnummer = as.integer(sales$huisnummer) # fix class for sales dataset


# merge the two datasets using the house number and postcode. This combination ends up with unique homes in NL
adress_sales = left_join(sales, adresses, by = c("postcode", "huisnummer","huisnummertoevoeging"))


# here we notice that the merged dataset has almost double the rows, thus, we filter for only valid apartments

# new columns for dates as Date and sale date as date as well
adress_sales = adress_sales |> mutate(begin = as.Date(begin_geldigheid), eind = as.Date(eind_geldigheid))


#filter for valid sales
adress_sales = adress_sales |> filter(begin <= sale_date, is.na(eind) | eind > sale_date)


sum(duplicated(adress_sales)) # check for duplicates

# Still we have the problem of increased row numbers without a proper diagnosis, we will merge this data with 
# the vbo as the problem was diagnosed as many duplicate adresses in BAG (many units sharing an adress)

#prepare the vbo data so the identical colnames do not get renamed by dplyr

vbo = vbo |> select(vbo_id = id, 
                    gebruiksdoel, 
                    oppervlakte, 
                    status, 
                    hoofdadres, 
                    pand, 
                    vbo_begin = begin_geldigheid,
                    vbo_eind = eind_geldigheid) # contrary to previous suggestion we decided to drop coordinates x,y

#save date columns as date
vbo$vbo_begin = as.Date(vbo$vbo_begin)
vbo$vbo_eind = as.Date(vbo$vbo_eind)

# join vbo through the id in adresses and hoofdadres in vbo (clue in the data description)

adress_sales <- adress_sales |> rename(address_id = id) # rename id because every dataset has them

adress_sales_vbo = adress_sales |>
  left_join(vbo, by = c("address_id" = "hoofdadres")) |> 
  filter(sale_date >= vbo_begin, is.na(vbo_eind)| vbo_eind > sale_date ) # filter invalid matches and sales once again



# Now we link panden to the use the bouwjaar variable

panden = dfs$data$panden |>
  select(pand_id = id,
         bouwjaar,
         pandstatus,
         pandbegin = begin_geldigheid,
         pandeind = eind_geldigheid) |> mutate(pandbegin = as.Date(pandbegin), pandeind = as.Date(pandeind))

adress_sales_vbo_panden = adress_sales_vbo|> left_join(panden, by = c("pand" = "pand_id")) |>
  filter(is.na(bouwjaar) |(pandbegin <= sale_date & (is.na(pandeind) | pandeind > sale_date)))

# Finally we link adress_neighbourhood for the district code variable
nb <- dfs$data$adress_neighbourhood |> 
  distinct(hoofdadres, buurt) # make sure we have individual id, neighbourhood combinations

maindf = adress_sales_vbo_panden |> 
  left_join(nb, by = c("address_id" = "hoofdadres" )) |>
  mutate(wijk = paste0("WK",str_sub(buurt,3,8)))


# As a last step before valid data status, we select the relevant columns we planned
maindf = maindf |> 
  select(sale_id,
         address_id,
         vbo_id,
         price = sales_price,
         sale_date,
         gebruiksdoel,
         status,
         floor_area = oppervlakte,
         bouwjaar,
         pandstatus,
         wijk,
         )

# Many sales have mixed candidate sales -> same adress same district. with slice(1) we only take the first
# of those many sales
maindf <- maindf |>
  group_by(sale_id) |>
  mutate(any_woon = any(gebruiksdoel == "woonfunctie", na.rm = TRUE)) |>
  filter(!any_woon | gebruiksdoel == "woonfunctie") |>
  
  mutate(n_candidates = n(), # we keep n candidates as like an edit flag, since we made a choice here.
         # if this is bigger than one, it means that it had more than one sales in exact same adress
         one_district = n_distinct(wijk) == 1) |> # whether these same adresses belonged to the same district
  slice(1) |> 
  ungroup() |>
  select(-any_woon)

# check it, for quality, we promise each sale corresponds to a single adress
stopifnot(nrow(maindf) == n_distinct(maindf$sale_id))

dir.create("data", showWarnings = FALSE)

class(maindf$vbo_id) # numeric rn, save as strings to be safe and keep 16 digits

maindf$vbo_id = as.character(maindf$vbo_id)
maindf$address_id = as.character(maindf$vbo_id)

# create input data csv

write.csv(maindf, file = "data/sales_input.csv", row.names = FALSE)
