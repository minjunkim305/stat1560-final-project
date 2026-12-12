library(dplyr)

#' Clean NHIS Data (Data Processing)
#'
#' @description Cleans the NHIS dataset for adults surveyed from
#' 2021 to 2024 by selecting the relevant variables, recoding variables,
#' creating the necessary categorical groups, and adjusting any survey weights.
#'
#' @param raw_data A data frame containing the original NHIS survey data
#' @return A cleaned data frame with selected variables and adjusted
#' survey weights for statistical analysis
clean_nhis_data <- function(raw_data) {
  
  clean_data <- raw_data %>%
    
    # subsetting the dataset to adults surveyed from 2021-2024
    filter(YEAR %in% 2021:2024, AGE >= 18) %>%
    
    # selecting the relevant variables
      select(
      NHISPID, YEAR, AGE, SEX, DELAYCOST,
      HINOTCOVE, HIMCAID, HIPRIVATE, FSSTAT, POVERTY,
      HEALTH, HYPERTENEV, CHOLHIGHEV, DIABETICEV,
      DEPRESSEV, ANXIETYEV, SAMPWEIGHT, STRATA, PSU
        ) %>%
    
      mutate(
      
      # convert delayed care into a binary outcome
       delay = case_when(
          DELAYCOST == "Yes" ~ 1,
          DELAYCOST == "No" ~ 0,
          TRUE ~ NA_real_
      ),
      
      # determining whether an individual is insured or not -> creating a
      # binary variable 
      insured = case_when(
        HINOTCOVE == "No" ~ 1,
        HINOTCOVE == "Yes" ~ 0,
        TRUE ~ NA_real_
      ),
      
      # categorizing the individuals by insurance type (properly covers all cases)
      insurance_type = case_when(
        insured == 0 ~ "Uninsured",
        insured == 1 & HIMCAID == "Yes" ~ "Medicaid",
        insured == 1 & HIPRIVATE == "Yes" ~ "Private",
        insured == 1 & HIMCAID == "No" & HIPRIVATE == "No" ~ "Other insured",
        TRUE ~ NA_character_
      ),
      
      # just simplifying the food_security labels here for readability
      # and display purposes
      food_security = case_when(
        FSSTAT == "Food secure (raw score 0-2)" ~ "Food secure",
        FSSTAT == "Low food security (raw score 3-5)" ~ "Low food security",
        FSSTAT == "Very low food security (raw score 6-10)" ~ 
        "Very low food security",
        TRUE ~ NA_character_
      ),
      
      # combining the poverty categories into four groups based on their FPL
      poverty_group = case_when(
        POVERTY %in% c(
          "Under 0.50", "0.50 to 0.74", "0.75 to 0.99") ~ "Below 1.0",
        
        POVERTY %in% c(
          "1.00 to 1.99", "1.00 to 1.24",
          "1.25 to 1.49", "1.50 to 1.74", "1.75 to 1.99") ~ "1.0-1.99",
        
        POVERTY %in% c(
          "2.00 to 2.49", "2.50 to 2.99",
          "3.00 to 3.49", "3.50 to 3.99") ~ "2.0-3.99",
        
        POVERTY %in% c(
          "4.00 to 4.49", "4.50 to 4.99", "5.00 and over") ~ "4.0+",
        
        TRUE ~ NA_character_
      ),
      
      # creating a general health variable
      health_status = HEALTH,
      
      # categorizing individuals by age
      age_group = case_when(
        AGE < 35 ~ "18-34",
        AGE < 50 ~ "35-49",
        AGE < 65 ~ "50-64",
        AGE >= 65 ~ "65+",
        TRUE ~ NA_character_
      ),
      
      sex = SEX,
      
      # calculate the number of chronic conditions by summing the distinct 
      # conditions listed in the dataset, addresses NA scenario with ifelse
      chronic_count = ifelse(HYPERTENEV == "Yes", 1, 0) +
        ifelse(CHOLHIGHEV == "Yes", 1, 0) +
        ifelse(DIABETICEV == "Yes", 1, 0) +
        ifelse(DEPRESSEV == "Yes", 1, 0) +
        ifelse(ANXIETYEV == "Yes", 1, 0),
              
      # adjusting the survey weights for four pooled years by dividing by 4
      adjusted_weight = SAMPWEIGHT / 4
    ) %>%
    
    # converting each categorical variables into factors with its specific 
    # levels
    mutate(
      insurance_type = factor(
        insurance_type,
        levels = c("Private", "Medicaid",
                   "Other insured", "Uninsured")
      ),
      
      food_security = factor(
        food_security,
        levels = c("Food secure", "Low food security",
                   "Very low food security")
      ),
      
      poverty_group = factor(
        poverty_group,
        levels = c("4.0+", "2.0-3.99",
                   "1.0-1.99", "Below 1.0")
      ),
      
      age_group = factor(
        age_group,
        levels = c("18-34", "35-49", "50-64", "65+")
      ),
      
      health_status = factor(
        health_status,
        levels = c("Excellent", "Very Good",
                   "Good", "Fair", "Poor")
      )
    ) %>%
    
    # removing the observations with invalid survey design information 
    filter(
      !is.na(adjusted_weight),
      adjusted_weight > 0,
      !is.na(STRATA),
      !is.na(PSU)
    )
  
  return(clean_data)
}