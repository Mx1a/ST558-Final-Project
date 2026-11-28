
# ---- Packages ----
library(plumber)
library(tidyverse)
library(tidymodels)

# ---- Read and clean data 
housing <- read_csv("Melbourne_housing_FULL.csv", na = c("", "NA", "#N/A"),
                    show_col_types = FALSE)

housing_clean <- housing |>
  filter(!is.na(Price), !is.na(Regionname)) |>
  mutate(
    Type = factor(Type,
                  levels = c("h", "t", "u"),
                  labels = c("House", "Townhouse", "Unit")),
    Regionname = if_else(
      Regionname %in% c("Eastern Victoria", "Northern Victoria", "Western Victoria"),
      "Regional Victoria",
      Regionname
    ),
    Regionname = factor(Regionname)
  ) |>
  select(Price, Rooms, Distance, Type, Regionname)

# ---- Fit the best model to the full data 
housing_rec <- recipe(Price ~ Rooms + Distance + Type + Regionname,
                      data = housing_clean)

rf_spec <- rand_forest(mtry = 3, trees = 300) |>
  set_engine("ranger") |>
  set_mode("regression")

set.seed(558)
final_model <- workflow() |>
  add_recipe(housing_rec) |>
  add_model(rf_spec) |>
  fit(data = housing_clean)

#* Information about this API
#* @serializer unboxedJSON
#* @get /info
function() {
  list(
    name = "Maab Aldulimy",
    site = "https://mx1a.github.io/ST558-Final-Project/",
    message = "Happy holidays from The Tree Lot! This API predicts Melbourne home prices using a random forest."
  )
}

#* Predict the sale price of a Melbourne home
#* @param Rooms Number of rooms (default: mean, 2.992365)
#* @param Distance Distance from the CBD in km (default: mean, 11.28063)
#* @param Type House, Townhouse, or Unit (default: most common, House)
#* @param Regionname Region of Melbourne (default: most common, Southern Metropolitan)
#* @serializer unboxedJSON
#* @get /pred
function(Rooms = 2.992365, Distance = 11.28063,
         Type = "House", Regionname = "Southern Metropolitan") {
  
  new_home <- tibble(
    Rooms = as.numeric(Rooms),
    Distance = as.numeric(Distance),
    Type = factor(Type, levels = levels(housing_clean$Type)),
    Regionname = factor(Regionname, levels = levels(housing_clean$Regionname))
  )
  
  pred <- predict(final_model, new_data = new_home)
  
  list(home = new_home,
       predicted_price = round(pred$.pred))
}

# ---- Example calls to the API ----
# These use port 8000, the port the API runs on inside the Docker container.
#
# 1. All defaults (about 3 rooms, 11.3 km from the CBD, a House in Southern Metropolitan):
# http://127.0.0.1:8000/pred
# >>>>> should return a predicted price of about $1,724,530
#
# 2. A 2 room unit in Western Metropolitan, 14 km from the CBD:
# http://127.0.0.1:8000/pred?Rooms=2&Distance=14&Type=Unit&Regionname=Western%20Metropolitan
# >>>>> should return a predicted price of about $432,862
#
# 3. A 5 room house in Southern Metropolitan, 4 km from the CBD:
# http://127.0.0.1:8000/pred?Rooms=5&Distance=4&Type=House&Regionname=Southern%20Metropolitan
# >>>>> should return a predicted price of about $3,578,515
#
# Info endpoint:
# http://127.0.0.1:8000/info
# >>>>> should return my name, the URL for my GitHub Pages site, and a holiday greeting

