# name=fetch_and_format_data.R

# Required libraries
library(tidyverse)
library(pdftools)
library(dplyr)
library(stringr)
library(readr)

# Create output directory if it doesn't exist
if (!dir.exists("model_input/data")) {
  dir.create("model_input/data", recursive = TRUE)
}

################################################################################
# 1. Total and age-specific populations (DONE by Josh)

################################################################################
# 2. High-risk proportions of population by age. 

################################################################################
# 2. Age Infection Fatality Ratios (IFRs) (Split high risk / low risk)
# Sources: Riedmann 2025 (https://onlinelibrary.wiley.com/doi/full/10.1111/eci.70135)
# Open downloaded PDF

# 1. Load required libraries
library(pdftools)
library(dplyr)
library(stringr)
library(readr)

# 2. Establish local target path
pdf_path <- "model_input/PMC12820916.pdf"
pdf_pages <- pdf_text(pdf_path)

# 3. Pinpoint Table 3 page index dynamically
table_3_page_idx <- which(str_detect(pdf_pages, "(?i)TABLE 3"))[1]
if (is.na(table_3_page_idx)) stop("Table 3 label could not be found dynamically.")

# 4. Flatten the entire page text into individual words/tokens
# This completely bypasses line breaks (\n) and stray quotes
page_tokens <- pdf_pages[table_3_page_idx] %>%
  str_replace_all("[\r\n]+", " ") %>% 
  str_remove_all('"') %>%             
  str_split("\\s+|\\,") %>%           
  unlist() %>%
  .[. != ""]                           

# 5. Define target age categories using regex to handle en/em-dashes (–) universally
age_groups <- c("0-19", "20-39", "40-59", "60-74", "75-84", "85+")
age_patterns <- c("^0[-–—]19", "^20[-–—]39", "^40[-–—]59", "^60[-–—]74", "^75[-–—]84", "^85\\+")

cleaned_rows <- list()

for (i in seq_along(age_groups)) {
  age_label <- age_groups[i]
  pattern   <- age_patterns[i]
  
  # Find all token indexes matching this age pattern on the page
  all_matches <- which(str_detect(page_tokens, pattern))
  
  # To completely ignore Table 1, we pull the match that occurs in the 
  # second half of the page tokens vector (where Table 3 strictly resides)
  idx <- all_matches[all_matches > (length(page_tokens) * 0.55)][1]
  
  if (!is.na(idx)) {
    # Younger cohorts (0-19 to 40-59) have 4 numeric values following the age label token:
    # [idx+1]: Comm_Unvac, [idx+2]: Comm_Vac, [idx+3]: Total_Unvac, [idx+4]: Total_Vac
    if (age_label %in% c("0-19", "20-39", "40-59")) {
      cleaned_rows[[age_label]] <- tibble(
        Age_Group              = age_label,
        Comm_Dweller_Unvac_IFR = as.numeric(page_tokens[idx + 1]),
        Comm_Dweller_Vac_IFR   = as.numeric(page_tokens[idx + 2]),
        Nursing_Home_Unvac_IFR = NA_real_,
        Nursing_Home_Vac_IFR   = NA_real_,
        Total_Unvac_IFR        = as.numeric(page_tokens[idx + 3]),
        Total_Vac_IFR          = as.numeric(page_tokens[idx + 4])
      )
    } else {
      # Older cohorts (60-74, 75-84, 85+) have 6 numeric values following the age label token:
      # Due to vertical line wrapping in the PDF table block:
      # [idx+1]: Comm_Unvac, [idx+2]: Comm_Vac
      # [idx+3]: Nursing_Unvac, [idx+4]: Nursing_Vac
      # [idx+5]: Total_Unvac, [idx+6]: Total_Vac
      cleaned_rows[[age_label]] <- tibble(
        Age_Group              = age_label,
        Comm_Dweller_Unvac_IFR = as.numeric(page_tokens[idx + 1]),
        Comm_Dweller_Vac_IFR   = as.numeric(page_tokens[idx + 2]),
        Nursing_Home_Unvac_IFR = as.numeric(page_tokens[idx + 3]),
        Nursing_Home_Vac_IFR   = as.numeric(page_tokens[idx + 4]),
        Total_Unvac_IFR        = as.numeric(page_tokens[idx + 5]),
        Total_Vac_IFR          = as.numeric(page_tokens[idx + 6])
      )
    }
  }
}

# 6. Combine all matched slices into the clean structural matrix
table_3_clean <- bind_rows(cleaned_rows)

# Print the final result
print(table_3_clean)
################################################################################
# 3. Age Infection Hospitalization (IHRs) (Split high risk / low risk)

################################################################################
# 4. Vaccination effects on IFR and IHR
## 4a. IFR 
#? How to measure this? The paper uses numbers needed to vaccinate to prevent one COVID-19 death (NNV)
#? what about previous round?
#? IFR on vaccined (versus 2 is IFR on unvaccinated?)
## 4b. IHR
################################################################################
# 5. Vaccination - Prior seasons

################################################################################
# 6. Vaccination - Current season (from SMH)

################################################################################
# 7. Initial Conditions from Round 18 runs

################################################################################
# 8. NHSN/Other age stratified hospitalization data

################################################################################
# 9. NHSN/Other age stratified mortality data


##########################
# Done!
cat("Data processing complete.\n")