library(tidyverse)
library(readxl)

data<-read_excel(file.choose())
read_bug<-problems(data)
error_rate<-length(unique(read_bug$row))/nrow(data)*100
print("chance of parser dieing is :")
print(error_rate)
#keeping the useful data in one smaller data frame
juicy_set <- data %>%  select(region= DB040,
                              salaried_inc = PY010N,
                              freelance_inc = PY050N,
                              total_eq_inc = EQ_INC20,
                              personal_weight = PB040,
                              household_id = HID, #<- here id take DB030 as per documentation but it isnt
                              household_weight = DB090 #inside the dataset so i will just use HID and PID
)                          #Im guessing HID is DB030 even if its not in the
#doc

#Making sure the data is clean
clean_juice <- juicy_set %>% 
  mutate(
    salaried_inc = as.numeric(salaried_inc),
    freelance_inc = as.numeric(freelance_inc),
    total_eq_inc = as.numeric(total_eq_inc),
    personal_weight = as.numeric(personal_weight),
    household_weight = as.numeric(household_weight),
    household_id = as.numeric(household_id)) # IDs usually don't have commas

#Lifesaver libraries
#Pretty spatial packages and weight things
library(convey)
library(survey)
#In the previous script we had some spagheti which is aadmitedly hard for even
#myself to follow and track so i turned the spagheti into a function
# The Ultimate Design Builder
clean_auto_designer <- function(dataset, income_col, weight_col) {
  
  # 1. The filtering pipeline (using .data[[]] to read the text strings as columns)
  #Sources jhu r software development course
  clean_data <- dataset %>%
    filter(
      .data[[income_col]] > 0,
      !is.na(.data[[income_col]]),
      !is.na(.data[[weight_col]])
    )
  
  # 2. Dynamically create the weight formula (e.g., "~personal_weight")
  weight_formula <- as.formula(paste0("~", weight_col))
  
  # 3. Build and return the prepped survey design
  final_design <- svydesign(
    ids = ~household_id,
    # strata = ~region,  <-- Uncomment if your prof wants stratified designs later!
    weights = weight_formula,
    data = clean_data
  ) %>% convey_prep()
  
  return(final_design)
}
#Also dummy the inputs except data set are bloody strings!

#Building a function that calculates the indices unlike the previous slop live
#script
calculator_indices <- function(income_formula, survey_design, income_name) {
  
  # Run all the metrics inside the function
  gini <- svygini(income_formula, design = survey_design)
  theil <- svygei(income_formula, design = survey_design, epsilon = 1)
  atk_chill <- svyatk(income_formula, design = survey_design, epsilon = 0.2)
  atk_norm <- svyatk(income_formula, design = survey_design, epsilon = 0.5)
  atk_sens <- svyatk(income_formula, design = survey_design, epsilon = 1.5)
  
  # Calculate SV Index (Coefficient of Variation)
  mean_val <- coef(svymean(income_formula, design = survey_design))
  var_val <- coef(svyvar(income_formula, design = survey_design))
  sv_index <- sqrt(var_val) / mean_val
  
  # Bundle it all up into a clean, single row dataframe
  data.frame(
    Income_Type = income_name,
    Gini = round(coef(gini)[1], 4),
    Theil_1.0 = round(coef(theil)[1], 4),
    Atkinson_0.2 = round(coef(atk_chill)[1], 4),
    Atkinson_0.5 = round(coef(atk_norm)[1], 4),
    Atkinson_1.5 = round(coef(atk_sens)[1], 4),
    CV_Index = round(sv_index[1], 4)
  )
}
#Also little idiot the income name expects a string
salaried_design<-clean_auto_designer(clean_juice,"salaried_inc","personal_weight")
freelance_design<-clean_auto_designer(clean_juice,"freelance_inc","personal_weight")
total_design<-clean_auto_designer(clean_juice,"total_eq_inc","household_weight")

national_results <- bind_rows(
  calculator_indices(~salaried_inc, salaried_design, "Salaried Income"),
  calculator_indices(~freelance_inc, freelance_design, "Freelance Income"),
  calculator_indices(~total_eq_inc, total_design, "Total Equivalent Income")
)

#  Print the masterpiece
print(national_results)
#removing the row names before the visualization box
rownames(national_results) <- NULL
print(national_results)
#library for box visuals
library(knitr)
knitr::kable(national_results, format = "markdown")
#Good old graph for the visuals libraries
library(tidyr)
library(ggplot2)
long_results <- national_results %>%
  pivot_longer(
    cols = -Income_Type,          # Keep Income_Type as is
    names_to = "Index_Name",      # Put column names here
    values_to = "Value"           # Putting the numbers here
  )
#dodge for side by side
ggplot(long_results,aes(x=Index_Name,y=Value,fill=Income_Type))+
  geom_bar(stat = "identity", position = "dodge", color = "black", alpha = 0.8) +
  theme_minimal() +
  labs(
    title = "National Inequality Indices in Greece",
    subtitle = "Comparing Salaried, Freelance, and Total Equivalent Income",
    x = "Inequality Index",
    y = "Index Value",
    fill = "Income Category"
  ) +
  scale_fill_brewer(palette = "Set2") + # A clean, professional color palette
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
    plot.title = element_text(face = "bold", size = 14)
  )

#=============================================================================
#Regional saga
# The Regional Master Function
calculator_regional_indices <- function(income_formula, survey_design, income_name) {
  
  # 1. Calculate each metric across all 13 regions simultaneously
  reg_gini <- svyby(income_formula, ~region, design = survey_design, svygini)
  reg_theil <- svyby(income_formula, ~region, design = survey_design, svygei, epsilon = 1)
  reg_atk_chill <- svyby(income_formula, ~region, design = survey_design, svyatk, epsilon = 0.2)
  reg_atk_norm <- svyby(income_formula, ~region, design = survey_design, svyatk, epsilon = 0.5)
  reg_atk_sens <- svyby(income_formula, ~region, design = survey_design, svyatk, epsilon = 1.5)
  
  # 2. Get Means and Variances for the SV Index (Συντελεστής Μεταβλητότητας)
  reg_mean <- svyby(income_formula, ~region, design = survey_design, svymean)
  reg_var <- svyby(income_formula, ~region, design = survey_design, svyvar)
  
  # Extract the dynamic column name (e.g., "salaried_inc")
  inc_col <- as.character(income_formula)[2]
  
  # 3. Bundle it into a flawless dataframe
  regional_df <- data.frame(
    Region = reg_gini$region,
    Income_Type = income_name,
    Gini = round(reg_gini[[inc_col]], 4),
    Theil = round(reg_theil[[inc_col]], 4),
    Atkinson_0.2 = round(reg_atk_chill[[inc_col]], 4),
    Atkinson_0.5 = round(reg_atk_norm[[inc_col]], 4),
    Atkinson_1.5 = round(reg_atk_sens[[inc_col]], 4),
    SV_Index = round(sqrt(reg_var[[inc_col]]) / reg_mean[[inc_col]], 4)
  )
  
  # Sort by highest Gini coefficient by default
  regional_df <- regional_df %>% arrange(desc(Gini))
  
  # Wipe row names for pure aesthetic beauty
  rownames(regional_df) <- NULL
  
  return(regional_df)
}
#last varriable is a string also this function unlicke the previous one
#Does the row name removal inside while also having the income types categories
regional_salaried <- calculator_regional_indices(~salaried_inc, salaried_design, "Salaried Income")
regional_freelance <- calculator_regional_indices(~freelance_inc, freelance_design, "Freelance Income")
regional_total <- calculator_regional_indices(~total_eq_inc, total_design, "Total Equivalent Income")

# Printing the tables masterfully
knitr::kable(regional_salaried, format = "markdown")
knitr::kable(regional_freelance, format = "markdown")
knitr::kable(regional_total, format = "markdown")

#Putting the regional results in one dataframe to prep for the graph
all_regional_results <- bind_rows(
  regional_salaried, 
  regional_freelance, 
  regional_total
)

#  the Regional Grouped Bar Chart (Focusing on Gini)
ggplot(all_regional_results, aes(x = reorder(Region, -Gini), y = Gini, fill = Income_Type)) +
  geom_bar(stat = "identity", position = "dodge", color = "black", alpha = 0.85) +
  theme_minimal() +
  labs(
    title = "Regional Inequality in Greece (NUTS-2)",
    subtitle = "Gini Coefficient Comparison: Salaried vs. Freelance vs. Total Income",
    x = "Region (Sorted by Highest Inequality)",
    y = "Gini Coefficient",
    fill = "Income Category"
  ) +
  scale_fill_brewer(palette = "Set1") + # Swapped to "Set1" for punchier regional colors!
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold", size = 10),
    plot.title = element_text(face = "bold", size = 15),
    legend.position = "top",
    panel.grid.major.x = element_blank() # Removes vertical lines to make bars pop
  )
#Graph above isnt very great at presenting due to the EL41 and yada yada shenanigan
#So we will google and paste the EL replacements


# The Translation Dictionary
# This creates a new column with the actual names
all_regional_results <- all_regional_results %>%
  mutate(Region_Name = case_when(
    Region == "EL30" ~ "Attica",
    Region == "EL41" ~ "North Aegean",
    Region == "EL42" ~ "South Aegean",
    Region == "EL43" ~ "Crete",
    Region == "EL51" ~ "East Macedonia & Thrace",
    Region == "EL52" ~ "Central Macedonia",
    Region == "EL53" ~ "Western Macedonia",
    Region == "EL54" ~ "Epirus",
    Region == "EL61" ~ "Thessaly",
    Region == "EL62" ~ "Ionian Islands",
    Region == "EL63" ~ "Western Greece",
    Region == "EL64" ~ "Central Greece",
    Region == "EL65" ~ "Peloponnese",
    TRUE ~ Region # Fallback just in case
  ))

# Building the Plot (Now using 'Region_Name')
ggplot(all_regional_results, aes(x = reorder(Region_Name, -Gini), y = Gini, fill = Income_Type)) +
  geom_bar(stat = "identity", position = "dodge", color = "black", alpha = 0.85) +
  theme_minimal() +
  labs(
    title = "Regional Inequality in Greece",
    subtitle = "Gini Coefficient Comparison: Salaried vs. Freelance vs. Total Income",
    x = "Region (Sorted by Highest Inequality)",
    y = "Gini Coefficient",
    fill = "Income Category"
  ) +
  scale_fill_brewer(palette = "Set1") + 
  theme(
    # I increased the text size and bolded it so the names are super easy to read
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold", size = 11, color = "black"),
    plot.title = element_text(face = "bold", size = 15),
    legend.position = "top",
    panel.grid.major.x = element_blank() 
  )
#==========================
#inbetween regional analysis
# The Bulletproof Between-Region Master Function
calculator_inbetween_indices <- function(income_formula, survey_design, income_name) {
  
  # 1. Get the TRUE Mean Income for each region (Perfect Additivity!)
  reg_means <- svyby(income_formula, ~region, design = survey_design, svymean, keep.var = FALSE)
  
  # KEEP THE VARIABLE NAME THE SAME so you don't have to rewrite the rest of your function!
  colnames(reg_means)[2] <- "median_inc" 
  reg_medians <- reg_means # Quick bridge so downstream code doesn't break
  # 2. Get the Total Population size for each region
  reg_pops <- as.data.frame(svytable(~region, design = survey_design))
  colnames(reg_pops) <- c("region", "pop_weight")
  
  # 3. Merge them into our 13-citizen "Mini-Greece" dataset
  between_df <- merge(reg_medians, reg_pops, by = "region")
  
  # 4. Build the new "Between" Survey Design using our forced column name
  between_design <- svydesign(
    ids = ~1, 
    weights = ~pop_weight, 
    data = between_df
  ) %>% convey_prep()
  
  # 5. Run the indices explicitly on ~median_inc!
  gini <- svygini(~median_inc, design = between_design)
  theil <- svygei(~median_inc, design = between_design, epsilon = 1)
  atk <- svyatk(~median_inc, design = between_design, epsilon = 0.5)
  
  # 6. Bundle it into a clean row
  data.frame(
    Income_Type = income_name,
    Between_Gini = round(coef(gini)[1], 4),
    Between_Theil = round(coef(theil)[1], 4),
    Between_Atkinson = round(coef(atk)[1], 4)
  )
}
# Run the magic for the Between-Region analysis
between_results <- bind_rows(
  calculator_inbetween_indices(~salaried_inc, salaried_design, "Salaried Income"),
  calculator_inbetween_indices(~freelance_inc, freelance_design, "Freelance Income"),
  calculator_inbetween_indices(~total_eq_inc, total_design, "Total Equivalent Income")
)

# Wipe row names and print the final masterpiece
rownames(between_results) <- NULL
knitr::kable(between_results, format = "markdown")

# Create the data for the decomposition donut chart
decomp_data <- data.frame(
  Category = c("Within-Region Inequality (95.2%)", "Between-Region Inequality (4.8%)"),
  Value = c(0.1805, 0.0091) # Theil Index Values
  #Within Theil = Total Theil - Between Theil is how we found the first the
  #other came from the function ready to go,also hardcoded bcs im dumb 
  #True Mean-Anchored Theil Index Values bcs i was retarded and used median
)

# Build a sleek Donut Chart
ggplot(decomp_data, aes(x = 2, y = Value, fill = Category)) +
  geom_bar(stat = "identity", color = "white", linewidth = 1)+
  coord_polar(theta = "y", start = 0) +
  xlim(0.5, 2.5) + # This turns the pie chart into a donut!
  theme_void() +   # Removes all axes and gridlines for a clean look
  labs(
    title = "Decomposition of Income Inequality in Greece",
    subtitle = "Based on the Theil Index for Total Equivalent Income"
  ) +
  scale_fill_manual(values = c("#E41A1C", "#377EB8")) + # Crisp Red and Blue
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 11)
  )
#Final saga trying to qgis :P
# 1. Reshape the data to wide format
qgis_export <- all_regional_results %>%
  select(Region, Region_Name, Income_Type, Gini) %>%
  pivot_wider(names_from = Income_Type, values_from = Gini)

# 2. Rename columns to be QGIS-friendly (no spaces allowed!)
colnames(qgis_export) <- c("Region", "Region_Name", "Gini_Salaried", "Gini_Freelance", "Gini_Total")

# 3. Export the payload to your hard drive
write.csv(qgis_export, "Greece_Master_Map_Data.csv", row.names = FALSE)


