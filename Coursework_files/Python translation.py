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

def (load_data(filename):
df = pd.read_csv(filename)
Required_columns = ["individial", 
                    "treatment",
                    "mass_day0",
                    "mass_day7",
                    "mass_day14",
                    "mass_day21"]
missing = set(required_columns) - set(df.columns)
if missing:
    raise ValueError(f"Missing required columns: {missing}")

if df[["individual"].nuniq() != len(df:
    raise ValueError("Duplicate individual found")

Mass_columns = ["mass_day0",
                "mass_day7",
                "mass_da