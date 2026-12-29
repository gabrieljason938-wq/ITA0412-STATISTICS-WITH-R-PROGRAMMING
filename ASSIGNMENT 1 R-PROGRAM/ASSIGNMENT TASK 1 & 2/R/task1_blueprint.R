# TASK 1: Platform Enquiry and Data Architecture Blueprint
# Base R only. All data is synthetic.

enquiry <- data.frame(
  id = paste0("Q", 1:6),
  question = c("Which farms and fields are registered, and how large are they?",
               "Which crop is in each field and at what growth stage?",
               "Which fields have soil moisture below the crop threshold?",
               "Is soil pH suitable for the crop grown?",
               "How does soil moisture change from week to week?",
               "What is the cultivated area by district and crop?"),
  user = c("Administrator", "Farmer", "Farmer", "Agronomist", "Agronomist", "Planner"),
  entities = c("Farm, Field", "Field, Crop", "Field, Crop, Observation",
               "Field, Crop", "Field, Observation", "Farm, Field, Crop"),
  stringsAsFactors = FALSE
)

blueprint <- data.frame(
  entity = c("Farm", "Field", "Crop", "Observation"),
  primary_key = c("farm_id", "field_id", "crop", "field_id + week"),
  foreign_key = c("-", "farm_id, crop", "-", "field_id"),
  r_structure = c("data.frame", "data.frame", "data.frame", "matrix"),
  update_cycle = c("On registration", "Each season", "Rarely", "Weekly"),
  stringsAsFactors = FALSE
)
