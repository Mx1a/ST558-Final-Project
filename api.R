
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