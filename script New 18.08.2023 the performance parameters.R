
library(tidyverse)
library(openxlsx)
library(inti) 
library(shiny)
library(tibble)
library(strex)
library(summarytools) 

# data importing ----------------------------------------------------------
data1 <- read_excel("data_23.08.2023_VDMI_200.xlsx", sheet = "126data")
data2 <- data1   
# data importing ----------------------------------------------------------
# create columns
data2 <- data1  %>%  
  select(No,ANIMAL.ID , Breed, Breedtyp, Sex, Farms,
         MEI, MF, MP, Age, LW, MYO, GS,DP, LL, ADG, VDMI, Mediet) %>%  
  mutate(Breedname = case_when(Breed == "Arsi" ~ "ar",
                               Breed == "Holestien" ~ "HF",
                               Breed == "1/2Fresian x 1/2Boran" ~ "HFbor",
                               Breed == "½ Fresin x ½ Arsi"~ "HFar",
                               Breed == "Boran" ~  "bor",
                               Breed == "Horo" ~ "hor",
                               Breed == "1/2Fresian x 1/2Horo" ~ "HFhor",
                               Breed == "Jersey" ~ "jer",
                               Breed == "1/2Jersey x 1/2Boran" ~ "jerbor")) %>%

data3e <- subset(data2,!(FLuta > 199.999)) 
data3f1 <- subset(data3e, !(Breedname %in% c("HF", "HFbor")))
data3e %>% web_table()
data3f1 %>% web_table()
data4 <- subset(data3f1, !(FLuta > 199.999))
# for the <200gnV VDMI descriptive stat
variables <- c("LW", "LL", "GL", "MYO", "GS", "MF", "MP", "ADG", "VDMI", "DP", "ME_milk", "Age", "Mediet", "MEI") %>% 
summary_list <- list()
for (var in variables) {
  summary_result <- summary(data4[[var]])
  sd_result <- sd(data1[[var]])
  
  summary_list[[var]] <- list(summary_result = summary_result, sd_result = sd_result)
}
# Create the summary table
summary_table <- data.frame()
for (var in variables) {
  row <- unlist(summary_list[[var]])
  summary_table <- rbind(summary_table, row)
}
colnames(summary_table) <- c("Min", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max", "Std.Dev.")
rownames(summary_table) <- variables

summary_table
# Save the summary table to an Excel file
write.xlsx(summary_table, "summary_table.xlsx", rowNames = TRUE)
web_table(summary_table)



# Load required packages
library(tidyverse)
library(openxlsx)
library(inti) 
library(shiny)
library(tibble)
library(strex)
library(summarytools) 

# Data importing ----------------------------------------------------------
# Read data from Excel sheet named "unscreened"
data1 <- read_excel("data_23.08.2023_VDMI_200.xlsx", sheet = "126data")

# List of variables to analyze
variables <- c("LW", "LL", "GL", "MYO", "GS", "MF", "MP", "ADG", "VDMI", "DP", "ME_milk", "Age", "Mediet", "MEI")

# List of breeds to compare
breeds <- c("Arsi",
            "½ Fresin x ½ Arsi",
            "Boran",
            "horo",
            "1/2Fresian x 1/2Horo",
            "Jersey",
            "1/2Jersey x 1/2Boran")

# Initialize an empty list to store breed-specific summary results
breed_summary_list <- list()

# Loop through each breed
for (breed in breeds) {
  # Subset data for the current breed
  breed_data <- subset(data1, breed == breed)
  
  # Initialize a list for the breed's variable-specific summary results
  breed_variable_summary <- list()
  
  # Loop through each variable and calculate summary statistics
  for (var in variables) {
    summary_result <- summary(breed_data[[var]])
    sd_result <- sd(breed_data[[var]])
    
    # Store variable-specific summary results in the breed's list
    breed_variable_summary[[var]] <- list(summary_result = summary_result, sd_result = sd_result)
  }
  
  # Store breed's variable-specific summary list in the main list
  breed_summary_list[[breed]] <- breed_variable_summary
}

# Display summary statistics for each variable among different breeds
for (var in variables) {
  cat("Variable:", var, "\n")
  for (breed in breeds) {
    cat("Breed:", breed, "\n")
    print(breed_summary_list[[breed]][[var]])
  }
  cat("\n")
}


# Load required packages
library(tidyverse)
library(openxlsx)
library(inti) 
library(shiny)
library(tibble)
library(strex)
library(summarytools) 

# Data importing ----------------------------------------------------------
# Read data from Excel sheet named "126data"
data1 <- read_excel("data_23.08.2023_VDMI_200.xlsx", sheet = "126data")

# List of variables to analyze
variables <- c("LW", "LL", "GL", "MYO", "GS", "MF", "MP", "ADG", "VDMI", "DP", "ME_milk", "Age", "Mediet", "MEI")

# List of breeds to compare
breeds <- c("local", "crossbred", "pure")

# Create a new workbook
summary_wb <- createWorkbook()

# Loop through each breed
for (breed in breeds) {
  # Subset data for the current breed
  breed_data <- subset(data1, breed == breed)
  
  # Initialize a data frame for the breed's summary results
  breed_summary_df <- data.frame()
  
  # Loop through each variable and calculate summary statistics
  for (var in variables) {
    summary_result <- summary(breed_data[[var]])
    sd_result <- sd(breed_data[[var]])
    
    # Create a row for the variable's summary results
    summary_row <- c("Min" = summary_result["Min"],
                     "1st Qu." = summary_result["1st Qu."],
                     "Median" = summary_result["Median"],
                     "Mean" = summary_result["Mean"],
                     "3rd Qu." = summary_result["3rd Qu."],
                     "Max" = summary_result["Max"],
                     "Std.Dev." = sd_result)
    
    # Append the row to the breed's summary dataframe
    breed_summary_df <- rbind(breed_summary_df, summary_row)
  }
  
  # Add row names for each variable
  rownames(breed_summary_df) <- variables
  
  # Add the breed's summary table to the workbook
  addWorksheet(summary_wb, breed)
  writeData(summary_wb, breed, breed_summary_df)
}

# Save the workbook to an Excel file
saveWorkbook(summary_wb, "breed_summary.xlsx", overwrite = TRUE)


# Load required packages
library(tidyverse)
library(openxlsx)
library(inti) 
library(shiny)
library(tibble)
library(strex)
library(summarytools) 

# Data importing ----------------------------------------------------------
# Read data from Excel sheet named "126data"
data1 <- read_excel("data_23.08.2023_VDMI_200.xlsx", sheet = "126data")

# List of variables to analyze
variables <- c("LW", "LL", "GL", "MYO", "GS", "MF", "MP", "ADG", "VDMI", "DP", "ME_milk", "Age", "Mediet", "MEI")

# List of breeds to compare
breeds <- c("local", "crossbred", "pure")

# Create a new workbook
summary_wb <- createWorkbook()

# Loop through each breed
for (breed in breeds) {
  # Subset data for the current breed
  breed_data <- subset(data1, breed == breed)
  
  # Initialize a data frame for the breed's summary results
  breed_summary_df <- data.frame()
  
  # Loop through each variable and calculate summary statistics
  for (var in variables) {
    summary_result <- summary(breed_data[[var]])
    sd_result <- sd(breed_data[[var]])
    
    # Create a row for the variable's summary results
    summary_row <- c("Variable" = var,
                     "Min" = summary_result["Min"],
                     "1st Qu." = summary_result["1st Qu."],
                     "Median" = summary_result["Median"],
                     "Mean" = summary_result["Mean"],
                     "3rd Qu." = summary_result["3rd Qu."],
                     "Max" = summary_result["Max"],
                     "Std.Dev." = sd_result)
    
    # Append the row to the breed's summary dataframe
    breed_summary_df <- rbind(breed_summary_df, summary_row)
  }
  
  # Add the breed's summary table to the workbook with column names
  addWorksheet(summary_wb, breed)
  writeData(summary_wb, breed, breed_summary_df, startCol = 1, startRow = 1, colNames = TRUE)
}

# Save the workbook to an Excel file
saveWorkbook(summary_wb, "breed_summary2.xlsx", overwrite = TRUE)


# Load required packages
library(tidyverse)
library(openxlsx)
library(inti) 
library(shiny)
library(tibble)
library(strex)
library(summarytools) 

# Data importing ----------------------------------------------------------
# Read data from Excel sheet named "126data"
data1 <- read_excel("data_23.08.2023_VDMI_200.xlsx", sheet = "126data")

# List of variables to analyze
variables <- c("LW", "LL", "GL", "MYO", "GS", "MF", "MP", "ADG", "VDMI", "DP", "ME_milk", "Age", "Mediet", "MEI")

# List of breeds to compare
breeds <- c("local", "crossbred", "pure")

# Create a new workbook
summary_wb <- createWorkbook()

# Loop through each breed
for (breed in breeds) {
  # Subset data for the current breed
  breed_data <- subset(data1, breed == breed)
  
  # Initialize a data frame for the breed's summary results
  breed_summary_df <- data.frame()
  
  # Loop through each variable and calculate summary statistics
  for (var in variables) {
    summary_result <- summary(breed_data[[var]])
    sd_result <- sd(breed_data[[var]])
    
    # Create a row for the variable's summary results
    summary_row <- c("Variable" = var,
                     "Min" = summary_result["Min"],
                     "1st Qu." = summary_result["1st Qu."],
                     "Median" = summary_result["Median"],
                     "Mean" = summary_result["Mean"],
                     "3rd Qu." = summary_result["3rd Qu."],
                     "Max" = summary_result["Max"],
                     "Std.Dev." = sd_result)
    
    # Append the row to the breed's summary dataframe
    breed_summary_df <- rbind(breed_summary_df, summary_row)
  }
  
  # Add the breed's summary table to the workbook with column names
  addWorksheet(summary_wb, breed)
  writeData(summary_wb, breed, breed_summary_df, startCol = 1, startRow = 1, colNames = TRUE)
}

# Save the workbook to an Excel file
saveWorkbook(summary_wb, "breed_summary3.xlsx", overwrite = TRUE)


# Load required packages
library(tidyverse)
library(openxlsx)
library(inti) 
library(shiny)
library(tibble)
library(strex)
library(summarytools) 
library(multcomp)

# Data importing ----------------------------------------------------------
# Read data from Excel sheet named "unscreened"
data1 <- read_excel("data_23.08.2023_VDMI_200.xlsx", sheet = "126data")

# List of variables to analyze
variables <- c("LW", "LL", "GL", "MYO", "GS", "MF", "MP", "ADG", "VDMI", "DP", "ME_milk", "Age", "Mediet", "MEI")

# List of breeds to compare
breeds <- c("Arsi",
            "½ Fresin x ½ Arsi",
            "Boran",
            "horo",
            "1/2Fresian x 1/2Horo",
            "Jersey",
            "1/2Jersey x 1/2Boran")

# Create a data frame with selected breeds and variables
data_subset <- data1 %>%
  filter(Breed %in% breeds) %>%
  select(one_of(variables), Breed)

# Perform Tukey's test for each variable
tukey_results <- list()
for (var in variables) {
  # Perform Tukey's test on the variable with Breed as the grouping variable
  tukey_result <- glht(aov(as.formula(paste(var, "~ Breed")), data = data_subset),
                       linfct = mcp(Breed = "Tukey"))
  
  # Store the Tukey's test result in the list
  tukey_results[[var]] <- tukey_result
}

# Display Tukey's test results for each variable
for (var in variables) {
  cat("Variable:", var, "\n")
  print(summary(tukey_results[[var]]))
  cat("\n")
}

