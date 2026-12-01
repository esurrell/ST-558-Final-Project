#load in all required libraries
library(tidyverse)
library(dplyr)
library(tidymodels)
library(ranger)
library(rpart.plot)
library(plumber)

#read in cleaned data
CDC <- readRDS("data/Cleaned CDC data.rds")

#final cleaning for modeling
modeldata <- CDC |>
  #get log of Total Cycles
  mutate(logCycles = log(`Total cycles`)) |>
  #limit data to variables relevant for modeling
  select (ClinicId, logCycles, Year, `Donated embryo services`, `Total infants born`) |> 
  #drop records with missing values
  drop_na(everything()) |> 
  #create variable for strata in data splitting step
  mutate(stratavar = as.factor(paste(Year, `Donated embryo services`, sep = "_"))) |> 
  #rename for easier programming
  rename(DonatedEmbryo = `Donated embryo services`,
         Infants = `Total infants born`)

### Model Fit ###

#set seed for reproducibility
set.seed(10)

#create recipe
#set total infants born as the outcome
recipe <- recipe(Infants ~ ., data = modeldata) |> 
  #ignore ClinicId variable in modeling
  update_role(ClinicId, new_role = "ID") |> 
  #ignore stratavar variable in modeling
  update_role(stratavar, new_role = "ID") |> 
  #normalize log of Total cycles
  step_normalize(all_numeric_predictors()) |> 
  #create dummy variables for factor variables (year and donated embryo services)
  step_dummy(all_nominal_predictors()) |> 
  #create interactions between year and donated embryo services
  step_interact(terms = ~ starts_with("Year"):starts_with("DonatedEmbryo"))

#define model
#mtry = 6 was determined to be the best in our modeling file
rand_forest_mod <- rand_forest(mtry = 6) |>
  set_engine("ranger", importance = "impurity") |>
  set_mode("regression")

#add model & recipe to workflow
rand_forest_wkf <- workflow()|>
  add_recipe(recipe)|>
  add_model(rand_forest_mod)

#fit to entire data set
final_rf_model <- rand_forest_wkf |>
  fit(data = modeldata)

### Create API Endpoints ###

#find default values for pred endpoint
default_logcycles <- mean(modeldata$logCycles)
default_cycles <- exp(default_logcycles) #undo the natural log
default_year <- names(which.max(table(modeldata$Year)))
default_DonatedEmbryo <- names(which.max(table(modeldata$DonatedEmbryo)))

#begin API
#* @apiTitle Fertility Clinics in the United States 2020 - 2022
#* @apiDescription Using CDC data about Assisted Reproductive Technology (ART), available at data.cdc.gov. Predict total infants born in one fertility clinic in one year based on year, total cycles in that year, and whether the clinic offers donated embryo services.

#create pred endpoint
#* Predict total infants born in one clinic in one year.
#* @param Cycles Total cycles for that clinic in that year.
#* @param Year Year (2020, 2021, or 2022).
#* @param DonatedEmbryo "Yes" if the clinic offers donated embryo services. "No" if not.
#* @get /pred
function(Cycles = default_cycles,
         Year = default_year,
         DonatedEmbryo = default_DonatedEmbryo){
  
  if (!(Year %in% c("2020", "2021", "2022"))){
    "ERROR: Year must be 2020, 2021, or 2022."
  }
  else if (!(DonatedEmbryo %in% c("Yes", "No"))){
    "ERROR: DonatedEmbryo must be Yes or No"
  }
  else {
    predict(final_rf_model,
            new_data = data.frame(
              ClinicId = 0, #ID variable, does not matter for the prediction
              logCycles = log(as.numeric(Cycles)),
              Year = Year,
              DonatedEmbryo = DonatedEmbryo,
              stratavar = paste(Year, DonatedEmbryo, sep = "_") #ID variable, does not matter for the prediction
            )
    )
  }
  
}

#EXAMPLES:

#http://127.0.0.1:18837/pred?Cycles=470.7235&Year=2022&DonatedEmbryo=Yes
#http://127.0.0.1:18837/pred?Cycles=300&Year=2020&DonatedEmbryo=Yes
#http://127.0.0.1:18837/pred?Cycles=500&Year=2022&DonatedEmbryo=No

#EXAMPLES WITH INVALID INPUTS:

#http://127.0.0.1:18837/pred?Cycles=470.7235&Year=2019&DonatedEmbryo=Yes
#http://127.0.0.1:18837/pred?Cycles=300&Year=2020&DonatedEmbryo=Y

#create info endpoint
#* @get /info
function(){
  list(name = "Emily Surrell",
       page = "https://esurrell.github.io/ST-558-Final-Project/Modeling.html")
}

#EXAMPLE:

#http://127.0.0.1:18837/info