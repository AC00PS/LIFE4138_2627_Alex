#1

import pandas as pd
df = pd.read_csv(~/Users/alexhome/LIFE4138_2627_Alex/Coursework_files/Coding_challenge/Pumpkins/pumpkins_datasets/pumpkins_11.csv) #import the data

#2

df_weight = df['weight_lbs']
Heaviest_Pumpkin = max(df_weight) #Identify the heaviest and give it a label
print(Heaviest_Pumpkin)

Result = df[df['weight_lbs'] == Heaviest_Pumpkin] #Find out which row its on and label this

Result_df = Result[['weight_lbs', 'id', 'country', 'state_prov', 'city', 'variety']] #filter for the rows that you want 
Result_df.head()

#3

def Weight_kg(a):
    return(a*0.45359237) #Function to convert pounds to kg

df['weight_kg'] = Weight_kg(df['weight_lbs']) #Applying function to dataset and making column
print(df['weight_kg'])

#4

#Small, medium and large ranges taken from lower, median and upper quartile

def weight(x):
    if x >= 1108:
        return "HEAVY"
    elif x >= 714:
        return "MEDIUM"
    else:
        return "LIGHT"

weight_F = [] #empty list labeled weight_F

for weight_lbs in df['weight_lbs']:    #
    weight_F.append(weight(weight_lbs)) #inside weight_F, add the product of the function for each pumpkin onto the end

df['weight_class'] = weight_F

df[['weight_lbs', 'weight_class']].head()

#5

Filtered_df = df[df['est_weight'] > 0] #removes data that has no estimated weight
sns.set_theme(style="whitegrid")
plt.figure(figsize=(30, 27))
sns.scatterplot(data=Filtered_df, x="est_weight", y="weight_lbs", hue="weight_class",
                hue_order=["Light", "Medium", "Heavy"], alpha=0.8, s=300) #creates scatter of estimated weight against actual weight
    
plt.xlabel("Estimated weight(lbs)", fontsize=30)
plt.xlim(0, 3000)
plt.xticks(range(0, 3000 + 250, 250), fontsize=25)
plt.ylabel("Actual weight(lbs)", fontsize=30)
plt.ylim(0, 3000)
plt.yticks(range(0, 3000 + 250, 250), fontsize=25)
plt.title("Estimated vs actual pumpkin weights", fontsize=50)
plt.legend(title="Weight class", fontsize=30, title_fontsize=35, markerscale=2)

plt.savefig("Estimated_vs_actual_weight.png")
plt.show
#3185 pumpkins had missing data or 0 for estimated weight and were excluded from the graph 

#6

def keep_country(cntry):
    """Return True if the country is one of the 3 chosen"""
    if cntry == "Canada" or cntry == "Germany" or cntry == "Italy":
        return True
    else:
        return False

keep = []
for country in df['country']:
    keep.append(keep_country(country))
  
Chosen = df[keep]
Chosen.to_csv("pumpkins_three_countries.csv")

#7

mean_weight_country = Chosen.groupby('country')['weight_lbs'].mean()
mean_weight_country

#Canda has the highest mean weight out of the 3 filtered countries

Chosen.groupby(['country', 'variety'])['weight_lbs'].agg(["mean"]).sort_values("mean")

#Displays the mean pumpkin weight for each variety in each country
#The means were also ordered from lowest to highest mean, 
#to show a more organised display of mean weight per country, remove "sort_values"
#The variety with the lowest mean weight out of all 3 countries was the Dill's Atlantic from Italy

#8

plt.figure(figsize=(20, 25))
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
plt.yticks(range(0, 3000 + 250, 250))
plt.xlabel('Country', fontsize=30)
plt.xticks(fontsize=25)
plt.tight_layout()
plt.savefig("Weight_Boxplot_countries.png")
plt.show()

#9