#############

# Description of code function:
#This script analyses 90 insects bodies mass over 21 days under three treatments by: checking and cleaning the data, producing a summary of body mass per treatment per day (mean, SD, n and SEM), percentage growth from day 0 to 21 per insect, summary of the growth per treatment and then reshaping the mean body masses before printing the two summaries and exporting as 6 CSV files.

#Not all notes are pointed out mistakes, this Script is also scattered with definitions of specific lines to help myself understand and reference to when writing scripts

# Suggested improvements:
# 1. The tables, when produced, go High, Low and moderate instead of going by dose order. 
# 2. Although its a test, there is no author and date labelled anyway which helps with presentation 
# 3. The transposed matrix line is very long and complicated for what it does, pivot_wider could be used instead to get treatments as rows and days as columns
# 4. Not an error as such but reshaped tables are saved withoiut being printed. There is no way of knowing they are wrong without finding and opening the file


#############

library(dplyr)
library(tidyr) 

INPUT_CSV <- "insect_growth.csv"

OUTPUT_LONG <- "insect_growth_long.csv"
OUTPUT_SUMMARY <- "growth_summary.csv"
OUTPUT_GROWTH <- "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY <- "percentage_growth_summary.csv"
OUTPUT_WIDE <- "growth_summary_wide.csv"
OUTPUT_TRANSPOSED <- "growth_summary_transposed.csv"

TREATMENTS <- c("Low", "Moderate", "High")
MEASUREMENT_DAYS <- c(0, 7, 14, 21)

load_data <- function(filename) {
  
  df <- read.csv(filename)
  
  required_columns <- c(
    "individual",
    "treatment",
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )
  
  missing <- setdiff(required_columns, names(df)) #setdiff = things in required_columns that are not in names
  
  if (length(missing) > 0) { 
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }
  
  if (any(duplicated(df$individual))) {
    stop("Duplicate individual identifiers found")
  }
  
  mass_columns <- c(
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )
  
  if (!all(sapply(df[mass_columns], is.numeric))) { #asks re any measurements in the mass column not numbers?
    stop("Body mass columns must contain numeric values")
  }
  
  return(df)
}


reshape_data <- function(df) {
  
  long_data <- df %>%
    pivot_longer(
      cols = starts_with("mass_day"),
      names_to = "day",
      values_to = "mass_mg" #changed from mass to mass_mg as it prevented script from running once it reached clean_data. Names the column "mass" when the script searches for "mass_mg" multiple times after this point. Data has now been reshaped from one row per insect into one row per insect PER DAY with the new column being called mass_mg.
    )
  
  long_data$day <- as.numeric( #mass_day in mass_day14 becomes nothing, leaving 14. 'as.numeric" converts it into interpretable number
    sub("mass_day", "", long_data$day)
  ) 
  
  return(long_data)
}

clean_data <- function(df) {
  
  df <- df %>%
    filter(treatment %in% TREATMENTS)
  
 # df <- df %>%
    #filter(treatment ="High") #!=, means not equal to and this command has just thrown away all the HIGH rows. Probable printing of false results ahead. Whole line been removed, following missing data after running code
  
  df <- df %>%
    filter(day %in% MEASUREMENT_DAYS)
  
  df <- df %>%
    filter(!is.na(mass_mg)) 
  
  df <- df %>%
    filter(mass_mg > 0)
  
  df <- df %>%
    arrange(treatment, individual, day) #arrange goes high,low, moderate. But dose order was low, moderate, high 
  
  return(df)
}

calculate_summary <- function(df) {
  
  summary <- df %>%
    group_by(treatment, day) %>%
    summarise(
      mean_mass = mean(mass_mg),
      sd_mass = sd(mass_mg),
      n = n(),
      .groups = "drop"
    )
  
  summary$sem <- summary$sd_mass / sqrt(summary$n)
  
  summary <- summary %>%
    arrange(treatment, day)
  
  return(summary)
}


calculate_growth <- function(df) {
  
    growth_data <- df %>%
    filter(day %in% c(0, 21))
  
  growth_data <- growth_data %>%
    pivot_wider(
      id_cols = c(individual, treatment),
      names_from = day,
      values_from = mass_mg,
      names_prefix = "day" #puts day before the new columns called "numbers". Removed mass_day earlier just to add day again seems uneccessary 
    )
  
  growth_data <- growth_data %>%
    filter(!is.na(day0) & !is.na(day21)) #removes insects with no day 21 mass
  
  growth_data <- growth_data %>%
    mutate(  
      percentage_growth = ((day21 - day0) / day0) * 100 #multiplied by 1000 instead of 100 to get a percentage. All values 10 times too big
    )
  
  growth_data <- growth_data %>%
    arrange(treatment, individual)
  
  return(growth_data)
}


summarise_growth <- function(df) {
  
  growth_summary <- df %>%
    group_by(treatment) %>%
    summarise(
      mean_growth = mean(percentage_growth),
      sd_growth = sd(percentage_growth),
      n = n(), #nn causes a crash as not a function in R or dplyr. one n removed to create n = n()
      .groups = "drop"
    )
 
  growth_summary$sem <- growth_summary$sd_growth /
    sqrt(growth_summary$n)
  
  return(growth_summary)
}



reshape_summary <- function(summary) { #Reshapes table from each mean having its own row to each row being the days and the treatments having their own column
  
  mean_data <- summary %>%
    select(treatment, day, mean_mass)
  
  wide_summary <- mean_data %>%
    pivot_wider(
      names_from = treatment,
      values_from = mean_mass
    )
  
  wide_summary <- wide_summary %>%
    arrange(day)
  
  mass_matrix <- as.matrix(
    wide_summary[, TREATMENTS]
  )
  
  transposed <- t(mass_matrix) 
  
  transposed <- as.data.frame(transposed)
  
  names(transposed) <- paste0(
    "day",
    wide_summary$day
  )
  
  transposed$treatment <- rownames(transposed)
  
  transposed <- transposed %>%
    select(treatment, everything())
  
  return( #very complicated, pivot_wider not be used instead?
    list(
      wide = wide_summary,
      transposed = transposed
    )
  )
}

export_results <- function(long_data,
                           summary,
                           growth_data,
                           growth_summary,
                           reshaped) {
  
  write.csv(
    long_data,
    OUTPUT_LONG,
    row.names = FALSE
  )
  
  write.csv(
    summary,
    OUTPUT_SUMMARY,
    row.names = FALSE #All other files say false? doesnt affect data but adds extra first column with no heading. Has been changed to = FALSE 
  )
  
  write.csv(
    growth_data,
    OUTPUT_GROWTH,
    row.names = FALSE
  )
  
  write.csv(
    growth_summary,
    OUTPUT_GROWTH_SUMMARY,
    row.names = FALSE
  )
  
  write.csv(
    reshaped$wide,
    OUTPUT_WIDE,
    row.names = FALSE
  )
  
  write.csv(
    reshaped$transposed,
    OUTPUT_TRANSPOSED,
    row.names = FALSE
  )

  cat("All results exported successfully.\n") #prints the text in the brackets
}



df <- load_data(INPUT_CSV)

long_data <- reshape_data(df)

long_data <- clean_data(long_data)

summary <- calculate_summary(long_data)

growth_data <- calculate_growth(long_data)

growth_summary <- summarise_growth(growth_data)

reshaped <- reshape_summary(summary)

cat("\nBody mass summary:\n")
print(summary)

cat("\nPercentage growth summary:\n")
print(growth_summary)

#nothing is called yet export_results was defined so no files will appear in ones folder

export_results(long_data, summary, growth_data, growth_summary, reshaped) #added command
