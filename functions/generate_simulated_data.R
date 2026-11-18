# generate_simulated_data.R
#
# Create a vector of Michigan county names
library(tidyverse)
library(tigris)

options(tigris_use_cache = TRUE)

mi_county_names <- counties(state = "MI", cb = TRUE, year = 2023) |>
  sf::st_drop_geometry() |>
  pull(NAME)


# Generate simulated data for an STI report dashboard
set.seed(123)

rows <- 2000

# Simulate disease 1 data
disease1_data <- tibble(
  # Investigation ID is a sequential number from 1 to number of rows
  `InvestigationID` = 1:rows,
  # Sample random referral date in 1800 and 1801
  `Referral_Date` = format(sample(seq(
    from = as.Date("01/01/1800", format = "%m/%d/%Y"),
    to = as.Date("12/31/1801", format = "%m/%d/%Y"),
    by = "day"
  ), rows, replace = TRUE), format = "%m/%d/%Y"),
  # Sample random zip codes
  `pt_zip` = sample(
    c(
      48103:48105, 48107, 48108, 48109, 48111, 48118, 48130,
      48137, 48158, 48160, 48167:48170, 48175, 48176, 48178,
      48189:48191, 48197, 48198, 49240
    ), 
    rows, 
    replace = TRUE
    ),
  # Sample random Michigan counties
  `pt_county` = sample(
    mi_county_names,
    rows,
    replace = TRUE
  ),
  # Sample random ages between 1-70
  `Age` = sample(1:70, rows, replace = TRUE),
  # Age units are years
  `Age_Units` = sample("YEARS", rows, replace = TRUE),
  # Sample random race
  `Race` = sample(
    c("White", "Black or African American", "Asian", 
      "American Indian or Alaska Native", "Other Race",
      "Native Hawaiian or Other Pacific Islander"), 
    rows, 
    replace = TRUE
  ),
  # Sample Arab ethnicity
  `Arab_Ethnicity` = sample(
    c("Not Arab", "Arab", "Unknown", "Refused to Answer"), 
    rows, 
    replace = TRUE, prob = c(0.8, 0.1, 0.05, 0.05)
  ),
  # Sample Hispanic ethnicity
  `Hispanic_Ethnicity` = sample(
    c("Hispanic or Latino", "Not Hispanic or Latino", "Unknown", "Refused to Answer"), 
    rows, 
    replace = TRUE, prob = c(0.8, 0.1, 0.05, 0.05)
  ),
  # Sample if patient has been treated
  `Has_pt_been_treated` = sample(
    c("Yes", "No"), rows, replace = TRUE, prob = c(0.2, 0.8)
  ),
  # Sample INV last name
  `INV_Last_Name` = sample(word(state.name, -1), rows, replace = TRUE),
  # Leave information source blank
  `Information_Source` = sample(" ", rows, replace = TRUE),
  # Sample sex at birth
  `Sex_at_Birth` = sample(
    c("Female", "Male"), rows, replace = TRUE, prob = c(0.5, 0.5)
  ),
  # If sex at birth = Female, sample if patient is pregnant
  # Unsure if I am simulating this variable correctly
  `Is_the_patient_pregnant` = case_when(
    `Sex_at_Birth` == "Female" ~ sample(
      c(0, 1, 2), rows, replace = TRUE, prob = c(0.8, 0.15, 0.05)
    ),
    `Sex_at_Birth` == "Male" ~ 0
  ),
  `Gender_Identity` = case_when(
    `Sex_at_Birth` == "Female" ~ sample(
      c("F", "FTM", "R", "UNK", "NONBINARY"), 
      rows, replace = TRUE, prob = c(0.7, 0.1, 0.05, 0.05, 0.1)
    ),
    `Sex_at_Birth` == "Male" ~ sample(
      c("M", "MTF", "R", "UNK", "NONBINARY"), 
      rows, replace = TRUE, prob = c(0.7, 0.1, 0.05, 0.05, 0.1)
    )
  ),
  # Investigation status is completed
  `Investigation_Status` = "Completed",
  # Sample whether case status is unknown
  `Case_Status` = sample(
    c("Unknown", ""), rows, replace = TRUE, prob = c(0.1, 0.9)
  ),
  `Outbreak_Name` = sample(
    c("Blueberries", "Pears", "Apples", "Bananas", ""),
    rows,
    replace = TRUE
  )
)


# Simulate disease 2 data
disease2_data <- tibble(
  # Investigation ID is a sequential number from 1 to number of rows
  `InvestigationID` = 1:rows,
  # Sample random referral date in the year 1800
  `Referral_Date` = format(sample(seq(
    from = as.Date("01/01/1800", format = "%m/%d/%Y"),
    to = as.Date("12/31/1800", format = "%m/%d/%Y"),
    by = "day"
  ), rows, replace = TRUE), format = "%m/%d/%Y"),
  # Sample random Michigan-ish zip codes
  `pt_zip` = sample(48100:48150, rows, replace = TRUE),
  # Sample random Michigan counties
  `pt_county` = sample(
    mi_county_names,
    rows,
    replace = TRUE
  ),
  # Sample random ages between 1-70
  `Age` = sample(1:70, rows, replace = TRUE),
  # Age units are years
  `Age_Units` = sample("YEARS", rows, replace = TRUE),
  # Sample random race
  `Race` = sample(
    c("White", "Black or African American", "Asian", 
      "American Indian or Alaska Native", "Other Race",
      "Native Hawaiian or Other Pacific Islander"), 
    rows, 
    replace = TRUE
  ),
  # Sample Arab ethnicity
  `Arab_Ethnicity` = sample(
    c("Not Arab", "Arab", "Unknown", "Refused to Answer"), 
    rows, 
    replace = TRUE, prob = c(0.8, 0.1, 0.05, 0.05)
  ),
  # Sample Hispanic ethnicity
  `Hispanic_Ethnicity` = sample(
    c("Hispanic or Latino", "Not Hispanic or Latino", "Unknown", "Refused to Answer"), 
    rows, 
    replace = TRUE, prob = c(0.8, 0.1, 0.05, 0.05)
  ),
  # Sample if patient has been treated
  `Has_pt_been_treated` = sample(
    c("Yes", "No"), rows, replace = TRUE, prob = c(0.2, 0.8)
  ),
  # Sample INV last name
  `INV_Last_Name` = sample(word(state.name, -1), rows, replace = TRUE),
  # Leave information source blank
  `Information_Source` = sample(" ", rows, replace = TRUE),
  # Sample sex at birth
  `Sex_at_Birth` = sample(
    c("Female", "Male"), rows, replace = TRUE, prob = c(0.5, 0.5)
  ),
  # If sex at birth = Female, sample if patient is pregnant
  # Unsure if I am simulating this variable correctly
  `Is_the_patient_pregnant` = case_when(
    `Sex_at_Birth` == "Female" ~ sample(
      c(0, 1, 2), rows, replace = TRUE, prob = c(0.8, 0.15, 0.05)
    ),
    `Sex_at_Birth` == "Male" ~ 0
  ),
  `Gender_Identity` = case_when(
    `Sex_at_Birth` == "Female" ~ sample(
      c("F", "FTM", "R", "UNK", "NONBINARY"), 
      rows, replace = TRUE, prob = c(0.7, 0.1, 0.05, 0.05, 0.1)
    ),
    `Sex_at_Birth` == "Male" ~ sample(
      c("M", "MTF", "R", "UNK", "NONBINARY"), 
      rows, replace = TRUE, prob = c(0.7, 0.1, 0.05, 0.05, 0.1)
    )
  ),
  # Investigation status is completed
  `Investigation_Status` = "Completed",
  # Sample whether case status is unknown
  `Case_Status` = sample(
    c("Unknown", ""), rows, replace = TRUE, prob = c(0.1, 0.9)
  ),
  `Outbreak_Name` = sample(
    c("Blueberries", "Pears", "Apples", "Bananas", ""),
    rows,
    replace = TRUE
  )
)
