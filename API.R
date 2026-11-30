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