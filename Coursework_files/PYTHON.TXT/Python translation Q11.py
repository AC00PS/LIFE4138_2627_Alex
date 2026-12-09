#Python translation of insect_growth R script

#!/usr/bin/env python3

import csv

import numpy as np
import pandas as pd

INPUT_CSV = "insect_growth.csv"

OUTPUT_LONG = "insect_growth_long.csv"
OUTPUT_SUMMARY = "growth_summary.csv"
OUTPUT_GROWTH = "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY = "percentage_growth_summary.csv"
OUTPUT_WIDE = "growth_summary_wide.csv"
OUTPUT_TRANSPOSED = "growth_summary_transposed.csv"

TREATMENTS = ["Low", "Moderate", "High"]
MEASUREMENT_DAYS = [0, 7, 14, 21]

#Reads the CSV and stop with error if it has repeated IDs, missing columns or non_number masses

def load_data(filename):
df = pd.read_csv(filename)
Required_columns = ["individual",  #setting variable to equal all required columns
                    "treatment",
                    "mass_day0",
                    "mass_day7",
                    "mass_day14",
                    "mass_day21"]
missing = set(Required_columns) - set(df.columns) #subtracting set columns(whats currently in the data), from what is needed from the data
if missing:
    raise ValueError(f"Missing required columns: {missing}") #if so, raise this error followed by whats missing

if df["individual"].nunique() != len(df): #nunique counts how many different individual measurements there are, then if this total doesn't equal the total number of rows of the dataset then raise a value error.
    raise ValueError("Duplicate individual found")

Mass_columns = ["mass_day0", 
                "mass_day7",
                "mass_day14",
                "mass_day21"]
#struggling to write command checking if these columns are numbers, my first attempt below:
#df[Mass_columns] = pd.t_numeric(df[Mass_columns])
 #except ValueError:
 #raise ValueError("Mass columns must be numeric values")
for column in Mass_columns:
    df[column] = pd.to_numeric(df[column], errors = "raise") #tried to learn commands from the python growth_script

return df
#reshaping data so one row per insect becomes one row per insect per day

def Reshape_data(df):
    individuals = list(df["individual"])
    treatments = list(df["treatment"])
Long_data = {"individual": individuals + individuals + individuals + individuals, #4 columns for 4 record treatments
             "treatment": treatments + treatments + treatments + treatments, 
             "day": [0] * len(df) + [7] * len(df) + [14] * len(df) + [21] * len(df), #All data points multiplied by all the days
             "mass_mg": list(df["mass_day0"]) + list(df["mass_day7"]) + list(df["mass_day14"]) + list(df["mass_day21"]) }#All 90 masses for each treatment day are made into seperate lists joined end to end
Long_data = pd.DataFrame(Long_data)
return Long_data


#Cleaning data
def clean_data(df):
df = df.dropna(subset=["mass_mg"])
df = df[df["mass_mg"] > 0]
df = df.sort_values(["treatment", "individual", "day"])
return df

def calculate_summary(df): #creating the body mass table 
summary = (df.groupby(["treatment", "day"]).agg(mean_mass = ("mass_mg", "mean"),
                                                sd_mass = ("mass_mg", "std"),
                                                n = ("mass_mg", "count")).reset_index())
summary["sem"] = summary["sd_mass"] / np.sqrt(summary["n"]) #standard error calculation
summary = summary.sort_values(["treatment", "day"])
return summary


#Percentage growth and aligning day 0 and 21
def calculate_growth(df):
    growth_data = pd.DataFrame({"individual": df["individual"], #copy individual across to new table called growth_data
                                "treatment": df["treatment"],   #copy treatment across like above
                                "day0": df["mass_day0"], #copy mass_day0 and rename it to day0
                                "day21": df["mass_day21"]}) #copy mass_day21 and rename it to day21
    growth_data["percentage_growth"] = ((growth_data["day21"] - growth_data["day0"]) / growth_data["day0"]) * 100 #makes new column called percentage growth and works out the percentage increase from day 0 to 21
    growth_data = growth_data.sort_values(["individual"]) #sort by ID number, treatmemnt removed as alphabetical order is not the order the treatment is given.
    return growth_data


#The mean, Standard deviation, n and standard error of mean for the percentage growth
def summarise_growth(df):
    growth_summary = (df.groupby("treatment").agg(mean_growth = ("percentage_growth", "mean"), #groupby sorts insects into high, moderate, low and then .agg allows the calculations to happen in the lines below
                                                  sd_growth = ("percentage_growth", "std"),
                                                  n = ("percentage_growth", "count")).reset_index())#save_csv saved without treatment names as they were rows still, reset_index makes treatment into a column again.
    growth_summary["sem"] = growth_summary["sd_growth"] / np.sqrt(growth_summary["n"])
    return growth_summary

def reshape_summary(summary): #taking the the 12 row body mass table from before
    mean_data = summary[["treatment", "day", "mean_mass"]] #creating new table with 3 columns (dropping 
    wide_summary_data = pd.DataFrame({"day": MEASUREMENT_DAYS}) #new wide reshaped table, 4 rows of the different treatment days and one column called day. Used [ isntead of { which stopped produced a syntax error

for treatment in TREATMENTS:
        treatment_means = mean_data[mean_data["treatment"] == treatment]
        wide_summary_data[treatment] = treatment_means["mean_mass"].values #needed to add .values as it added row numbers

transposed = pd.DataFrame({"treatment": TREATMENTS})
#got very stuck here, was not sure how to input the data in and label correctly.
#for day in df: was an attempt, as I am unfamiliar with setting variables at the beginning of the script to make life easier like the R script did so keep forgetting to use them (MEASUREMENT_DAYS). Wrote all commands out as couldn't make a for loop work.
day_row = wide_summary_data[wide_summary_data["day"] == 0]     #day 0, its 3 means become the day 0 column and so on for the other days
transposed["day0"] = day_row[TREATMENTS].values[0]

day_row = wide_summary_data[wide_summary_data["day"] == 7]     
transposed["day7"] = day_row[TREATMENTS].values[0]

day_row = wide_summary_data[wide_summary_data["day"] == 14]    
transposed["day14"] = day_row[TREATMENTS].values[0]

day_row = wide_summary_data[wide_summary_data["day"] == 21]    
transposed["day21"] = day_row[TREATMENTS].values[0]
    
    
#Gone through each days row from the wide table and writes all their 3 means in a new column
return{"wide": wide_summary_data, "transposed": transposed}

#Writing one table to a CSV file
#Function below adapted from python week 2 lesson 
def save_csv(table, filename): #give function a table and a file and saves the table in the file
    with open(filename, "w") as csvfile: #open the file ready to write in("w") with = open file for lines below then close automatically
        writer = csv.writer(csvfile) #attaches a tool for writing to the file
        writer.writerow(table.columns) #grab the columns name and WRITE them as one line
        for row in table.values: #for every row in table, write each row as one line (.values gives rows in order they sit)
         writer.writerow(row) #the command that does the writing

#saving the tables as CSV files
def export_results(long_data, summary, growth_data, growth_summary, reshaped):
save_csv(long_data, OUTPUT_LONG)
save_csv(summary, OUTPUT_SUMMARY)
save_csv(growth_data, OUTPUT_GROWTH)
save_csv(growth_summary, OUTPUT_GROWTH_SUMMARY)
save_csv(reshaped["wide"], OUTPUT_WIDE)
save_csv(reshaped["transposed"], OUTPUT_TRANSPOSED)
print("All results exported successfully.")

#runnig every step in order
def main(): #run whole script in order
    df = load_data(INPUT_CSV) #read the csv and check it and stop if there are erros
    long_data = Reshape_data(df) #one row per insect becomes one row per insect per day
    long_data = clean_data(long_data) #remove faulty masses
    summary = calculate_summary(long_data) #mean, SD, n and SEM of body mass per treatment day
    growth_data = calculate_growth(df)  #wide table of percentage growth per insect
    growth_summary = summarise_growth(growth_data) #mean, sd, n and SEM of percentage growth
    reshaped = reshape_summary(summary) #wide table(days as rows) and flipped table(treatments as rows)

    print("Body mass summary:")
    print(summary)

    print("Percentage growth summary:")
    print(growth_summary)

    export_results(long_data, summary, growth_data, growth_summary, reshaped)


 #start the script
    main() 

#I had not realised how import a space is in coding language until I wrote this python script, I had an indentation error on nearly every command line from top to bottom