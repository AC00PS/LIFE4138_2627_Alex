#1

import pandas as pd
import seaborn as sns
import matplotlib.pyplot as plt

df = pd.read_csv("pumpkins_11.csv") #import the data

#2

df_weight = df['weight_lbs']
Heaviest_Pumpkin = max(df_weight) #Identify the heaviest and give it a label
print(Heaviest_Pumpkin)

Result = df[df['weight_lbs'] == Heaviest_Pumpkin] #Find out which row its on and label this

Result_df = Result[['weight_lbs', 'id', 'country', 'state_prov', 'city', 'variety']] #filter for the rows that you want 
print(Result_df)

#3

def Weight_kg(a):
    return(a*0.45359237) #Function to convert pounds to kg

df['weight_kg'] = Weight_kg(df['weight_lbs']) #Applying function to dataset and making column
print(df['weight_kg'])

#4

#Small, medium and large ranges taken from lower, median and upper quartile

def weight(x):
    if x >= 1108:
        return "Heavy"
    elif x >= 714:
        return "Medium"
    else:
        return "Light"

weight_F = [] #empty list labeled weight_F

for weight_lbs in df['weight_lbs']:    #
    weight_F.append(weight(weight_lbs)) #inside weight_F, add the product of the function for each pumpkin onto the end

df['weight_class'] = weight_F

df[['weight_lbs', 'weight_class']].head()

#So the list is weight_F, which is going to store the 'HEAVY, MEDIUM, LIGHT' data. 
#The next command says for each weight in this column (weight_lbs) in the dataset(df), add the product of the function with this product to end of the list (weight_F).

#5

Filtered_df = df[df['est_weight'] > 0] #removes data that has no estimated weight
sns.set_theme(style="whitegrid")
plt.figure(figsize=(15, 12))
sns.scatterplot(data=Filtered_df, x="est_weight", y="weight_lbs", hue="weight_class",
                hue_order=["Light", "Medium", "Heavy"], alpha=0.8, s=300) #creates scatter of estimated weight against actual weight
    
plt.xlabel("Estimated weight(lbs)", fontsize=19)
plt.xlim(0, 3000)
plt.xticks(range(0, 3000 + 250, 250), fontsize=18)
plt.ylabel("Actual weight(lbs)", fontsize=19)
plt.ylim(0, 3000)
plt.yticks(range(0, 3000 + 250, 250), fontsize=18)
plt.title("Estimated vs actual pumpkin weights", fontsize=30)
plt.legend(title="Weight class", fontsize=18, title_fontsize=20, markerscale=1)

plt.savefig("Estimated_vs_actual_weight.png")
plt.show()
#3185 pumpkins had missing data or 0 for estimated weight and were excluded from the graph 

#6

def keep_country(cntry):
    """Return True if the country is one of the 3 chosen"""
    if cntry == "Canada" or cntry == "Germany" or cntry == "Italy": #if the function comes acrosd these countries then keep them
        return True
    else:
        return False

keep = [] #for every country found in the coutnry column in the dataset, store it in the empty list called "keep"
  
for country in df['country']:
    keep.append(keep_country(country))
  
Chosen = df[keep]
Chosen.to_csv("pumpkins_filtered.csv", index=False) #index=False removes pythons automatic column that counts the columns
print(Chosen)
#7

mean_weight_country = Chosen.groupby('country')['weight_lbs'].mean()
print(mean_weight_country)

#Canada has the highest mean weight out of the 3 filtered countries

Chosen.groupby(['country', 'variety'])['weight_lbs'].agg(["mean"]).sort_values("mean")

#Displays the mean pumpkin weight for each variety in each country
#The means were also ordered from lowest to highest mean, 
#to show a more organised display of mean weight per country, remove "sort_values"
#The variety with the lowest mean weight out of all 3 countries was the Dill's Atlantic from Italy

#8

plt.figure(figsize=(8, 12))
sns.set_theme(style='whitegrid')
sns.boxplot(
    data=Chosen,
    x='country',
    y='weight_lbs',
    hue='country',
    palette='colorblind',
    linewidth=3,
    fliersize=15
)
plt.title('Distribution of Pumpkin Weights in Canada, Italy and Germany', fontsize=38)
plt.ylabel('weight_lbs', fontsize=30)
plt.yticks(fontsize=25)
plt.yticks(range(0, 3000 + 250, 250)) #the range is 0 to 3000 going up in 250s
plt.xlabel('Country', fontsize=30)
plt.xticks(fontsize=25)
plt.tight_layout()
plt.savefig("Weight_Boxplot_countries.png")
plt.show()

#9

Varieties = Chosen["variety"].dropna().unique() #list of the varieties with duplicates and blanks removed
plt.figure(figsize=(56, 15)) #makes every graph bigger so they're easier to see

position = 1 #subplot counts from 1 so each variety goes into different graphs and not the same one
for variety in Varieties:
    variety_data = Chosen[Chosen["variety"] == variety] #goes through the pumpkins from these varieties in this dataset and checks its measuring the right one each time
    plt.subplot(1, len(Varieties), position) #points at 1 all the way up to how many varities there are
    sns.boxplot(x="country", y="weight_lbs", data = variety_data, order = ["Canada", "Germany", "Italy"])
    plt.title(variety, fontsize=20)
    plt.xlabel("Country", fontsize=16)
    plt.ylabel("Weight(lbs)", fontsize=16)
    plt.ylim(0, 3000) 
    position += 1 #position = position + 1, the loop ensures each variety goes into box 1 along from the previous
plt.tight_layout(h_pad=4, w_pad=3)    # more space between rows (h_pad) and between columns (w_pad) so graphs dont overlap       
plt.savefig("pumpkin_weight_by_variety.png")
plt.show() 