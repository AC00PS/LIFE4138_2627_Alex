#!/usr/bin/env python3

"""
Description of code function:
This script analyses and plots growth data for two groups, control and pesticide, to compare how they grew in the different conditions.
It reads in a csv file, with 4 columns: group, individual, time and length, with each row being an 1 individual.

Once loading the data it checks:
- The four required columns are present and stops if any are missing
- ensures columns "time" and "length" are numbers
- Sorts the data by "group", "individual" and "time"

calculate_summary - finds the mean length, standard deviation, number of measurements and standard error of the mean after grouping the data by "group" and "time".

plot_growth - shows each individuals growth over time as a faint line, then the mean length of each group (control, pesticide) being a thicker line with standard error bars

main() - prints number of measurements, how many measurements each group has and the summary_stats table

#this script also contains noted defining code for my own benefit to use elsewhere

Suggested Improvements:
1. Add a statisitcal test that compares the groups and explains whether differences are statistically significant 
2. Save the summary table so the script doesn't need to be run to view it every time
3.If the script is required for a different data set and in case another data set isn't clean, use "errors="coerce"". This way, the script will still run and the non-numbers become NaN instead of stopping the script. (At line 53 & 54).
4. Start the y axis at 0 as it currently starts at around 3mm, use "ax.set_ylim(bottom=0)".
5. Not neccessary but could make each line easier to see by increasing the alpha. As outliers are quite prominant in this dataset
6. In plot growth, the group_df.empty is calculated after group_summary. It doesn't affect the ouput but group summary has already made its table before the code can realise if its empty or not.
"""

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt


INPUT_CSV = "growth_data.csv"
OUTPUT_PNG = "growth_plot.png"

GROUP_ORDER = ["Control", "Pesticide"]

COLOURS = {
    "Control": "tab:blue",
    "Pesticide": "tab:orange"
}

FIGURE_SIZE = (11, 7)
DPI = 300

SHOW_INDIVIDUALS = True
INDIVIDUAL_ALPHA = 0.15

ERROR_BAR_CAPSIZE = 5


def load_data(filename):
    df = pd.read_csv(filename)

    required_columns = {
        "group",
        "individual",
        "time",
        "length"
    }

    missing = required_columns - set(df.columns)

    if missing:
        raise ValueError(
            f"Missing required columns: {missing}"
        )

    df["time"] = pd.to_numeric(df["time"], errors="raise")
    df["length"] = pd.to_numeric(df["length"], errors="raise")

    df = df.sort_values(
        ["group", "individual", "time"]
    )

    return df



def calculate_summary(df):
    summary = (
        df.groupby(["group", "time"])
        .agg(
            mean=("length", "mean"), #There is no growth column in the data so script will crash and its calculating median when column is called mean. The data is very varied so will make a visisble difference. Changed to length 
            sd=("length", "std"),
            n=("length", "count")
        )
        .reset_index()
    )

    summary["sem"] = (
        summary["sd"] / np.sqrt(summary["n"]) #Silent error - standard error is standard deviation/square root of n not just n. So error bars are smaller than they should be. Changed with "np.sqrt"
    )

    return summary


def plot_growth(df, summary):
    fig, ax = plt.subplots(figsize=FIGURE_SIZE)

    for group in GROUP_ORDER:

        group_df = df[df["group"] == group]

        group_summary = summary[
            summary["group"] == group
        ].sort_values("time")

        if group_df.empty:
            print(f"Warning: No data for group '{group}'")
            continue

        colour = COLOURS.get(group, "grey") #any group not drawn in colours is coloured in grey


        if SHOW_INDIVIDUALS:

            for individual, individual_df in group_df.groupby(
                "individual"
            ):

                ax.plot(
                    individual_df["time"],
                    individual_df["length"],
                    color=colour,
                    alpha=INDIVIDUAL_ALPHA,
                    linewidth=1
                )


        ax.errorbar(
            group_summary["time"],
            group_summary["mean"],
            yerr=group_summary["sem"], #---script stops here, matplot has no setting called "error" but still needs the y axis error bars so "yerr" is used isntead shown in 'help(plt.errorbar)'can 
            fmt="o-",
            color=colour, 
            linewidth=2.5,
            markersize=5,
            capsize=ERROR_BAR_CAPSIZE,
            capthick=1.5,
            elinewidth=1.5,
            label=f"{group} (mean ± SEM)",
            zorder=10
        )


    ax.set_title(
        "Growth: Control vs Pesticide", #title wrong?
        fontsize=16
    )

    ax.set_xlabel("Time (days)", fontsize=13)
    ax.set_ylabel("Length (mm)", fontsize=13)

    ax.grid(True, alpha=0.25)

    ax.legend(fontsize=12)

    plt.tight_layout()

    plt.savefig(
        OUTPUT_PNG,
        dpi=DPI,
        bbox_inches="tight"
    )

    plt.show()


def main(): 
    df = load_data(INPUT_CSV)

    print(f"Loaded {len(df)} measurements")

    print("\nGroups:")
    print(df["group"].value_counts())

    summary = calculate_summary(df)

    print("\nSummary statistics:")
    print(summary)

    plot_growth(df, summary)

    print(f"\nFigure saved to: {OUTPUT_PNG}")

#This last function has been defined but not called so no data is produced so following line has been added to run the code
if __name__ == "__main__":
    main() 