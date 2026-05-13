install.packages(c("dplyr", "tidyr", "readr", "readxl"))
library(tidyverse)
library(readxl)
dpath<-file.choose()
doc<-read_excel(dpath)
datapath0<-file.choose()
data<-read_csv(datapath)
datapath<-file.choose()
data0<-read_excel(datapath)
read_bug<-problems(data)
error_rate<-length(unique(read_bug$row))/nrow(data)*100
#chance of me failing to read right
print(paste0("Chance of parser dieing",round(error_rate,2),"%"))

#Keeping useful data
juicy_set <- data %>%  select(region= DB040,
                              salaried_inc = PY010N,
                              freelance_inc = PY050N,
                              total_eq_inc = EQ_INC20,
                              personal_weight = PB040,
                              household_id = HID, #<- here id take DB030 as per documentation but it isnt
                              household_weight = DB090 #inside the dataset so i will just use HID and PID
)                          #Im guessing HID is DB030 even if its not in the
#Documentation 

#Pretty spatial package and weight thing
library(convey)
library(survey)
clean_juice <- juicy_set %>% 
  mutate(
    salaried_inc = as.numeric(salaried_inc),
    freelance_inc = as.numeric(freelance_inc),
    total_eq_inc = as.numeric(total_eq_inc),
    personal_weight = as.numeric(personal_weight),
    household_weight = as.numeric(household_weight),
    household_id = as.numeric(household_id) # IDs usually don't have commas
  )
# Step 1: Filtering out zeroes AND the NAs
salaried_clean <- clean_juice %>%
  filter(
    salaried_inc > 0,           # Keeping only people making money
    !is.na(salaried_inc),       # Droping missing incomes
    !is.na(personal_weight)#  Dropping missing weights
  )

# Step 2: Building the survey design and preparing it for convey
salaried_design <- svydesign(
  ids = ~household_id,
  strata = ~region, # add when region is fixed 
  weights = ~personal_weight, 
  data = salaried_clean
) %>% convey_prep()

# Step 3: Run the National Inequality Indices!
nat_gini_salaried <- svygini(~salaried_inc, design = salaried_design)
nat_theil_salaried <- svygei(~salaried_inc, design = salaried_design, epsilon = 1)
nat_atk_salaried <- svyatk(~salaried_inc, design = salaried_design, epsilon = 0.5)

#  Print results.
nat_gini_salaried
nat_theil_salaried
nat_atk_salaried
#grouping he results
index_nat_sal<-c(nat_gini_salaried,nat_theil_salaried,nat_atk_salaried)

#for freelancers
freelance_clean <- clean_juice %>%
  filter(
    freelance_inc > 0,           # Keep only people making money
    !is.na(freelance_inc),       # Drop missing incomes
    !is.na(personal_weight)
  )
freelance_design <- svydesign(
  ids = ~household_id,
  strata = ~region, # add when region is fixed
  weights = ~personal_weight, 
  data = freelance_clean
) %>% convey_prep()
nat_gini_freelance <- svygini(~freelance_inc, design = freelance_design)
nat_theil_freelance <- svygei(~freelance_inc, design = freelance_design, epsilon = 1)
nat_atk_freelance <- svyatk(~freelance_inc, design = freelance_design, epsilon = 0.5)

nat_gini_freelance
nat_theil_freelance
nat_atk_freelance
index_nat_free<-c(nat_gini_freelance,nat_theil_freelance,nat_atk_freelance)

#For total
total_clean <-clean_juice %>% 
  filter(total_eq_inc>0,
         !is.na(total_eq_inc),
         !is.na(household_weight))

total_design <- svydesign(
  ids = ~household_id,
  strata = ~region, #add when region is fixed
  weights = ~household_weight, 
  data = total_clean
) %>% convey_prep()
nat_gini_total <- svygini(~total_eq_inc, design = total_design)
nat_theil_total <- svygei(~total_eq_inc, design = total_design, epsilon = 1)
nat_atk_total <- svyatk(~total_eq_inc, design = total_design, epsilon = 0.5)
nat_gini_total
nat_theil_total
nat_atk_total
index_nat_total<-c(nat_gini_total,nat_theil_total,nat_atk_total)
#"Because EU-SILC is a complex survey, 
#i applied the official household and personal 
#weights to ensure the indices accurately reflect the national population
#also add nest=true to all indexes designs after the data error is fixed
#rest under here lock in ok?
#strata just reduces the margin of error to ensure nothign was left out
#svyby version of group_by from dplyr dont go wild on me
#svyquantile jsut finds the medean on the 50th quantile but respects 
#the weight i previously put
# REGIONAL-LEVEL ANALYSIS (Within-Region)
# ---------------------------------------------------------

# 1. Calculating Regional Medians
# svyquantile with quantiles=0.5 gives the median
regional_medians_salaried <- svyby(~salaried_inc, ~region, design = salaried_design, svyquantile, quantiles=0.5, keep.var=FALSE)
regional_medians_freelance <- svyby(~freelance_inc, ~region, design = freelance_design, svyquantile, quantiles=0.5, keep.var=FALSE)
regional_medians_total <- svyby(~total_eq_inc, ~region, design = total_design, svyquantile, quantiles=0.5, keep.var=FALSE)

# 2. Calculating Regional Inequality Indices 
regional_gini_salaried <- svyby(~salaried_inc, ~region, design = salaried_design, svygini)
regional_theil_salaried <- svyby(~salaried_inc, ~region, design = salaried_design, svygei, epsilon=1)

# 3. Identifying regions with the highest inequality
# Sorting the dataframe to see the highest gini at the top
highest_inequality_regions <- regional_gini_salaried %>%
  arrange(desc(salaried_inc)) 
print(highest_inequality_regions)

# ---------------------------------------------------------
# BETWEEN-REGION ANALYSIS (Decomposition)
# ---------------------------------------------------------

# The convey package has svygeidec() which perfectly decomposes the Theil index (GEI with epsilon=1) 
# into "within-group" and "between-group" inequalities

# Salaried Decomposition
theil_decomp_salaried <- svygeidec(~salaried_inc, ~region, design = salaried_design, epsilon = 1)
print("Between-Region Theil (Salaried):")
print(theil_decomp_salaried$between)

# Total Income Decomposition
theil_decomp_total <- svygeidec(~total_eq_inc, ~region, design = total_design, epsilon = 1)
print("Between-Region Theil (Total Eq Income):")
print(theil_decomp_total$between)
