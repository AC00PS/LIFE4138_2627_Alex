#Script to analyse two DEseq2 differential expression results files and produce: summary tables, significant gene lists, p-value histograms, MA plots, volcano plots, a heatmap of the Top 15 significant genes and a gene expression overlap table for the two datasets
#Author: Alex Cooper
#Run with: Rscript script.R FILE_1.tsv FILE_2.tsv

#Packages
library(tidyverse)

#Data quality check 

count_na <- function(x){ #Function to count missing values in one column
    y <- sum(is.na(x))
    return(y)
}

#check if data is useable before analysing
Checking_data <- function(data, test_file){

#stops if file has no data or data is not compatible
if (nrow(data) == 0){
    stop(paste("File error:", test_file))
}

#stops if any column the script needs is missing or spelt wrong etc.
Correct_columns <- c("gene_id", "baseMean", "log2FoldChange", "pvalue", "padj")
for (col in Correct_columns){ 
   if (sum(names(data) == col) == 0){ #TRUE counts as 1, False is 0. If any of the cols are 0(false), reject the data.
    stop(paste("Column", col, "is missing from", test_file))}
}
return(data) #Gives data back for next function 
}
args <- commandArgs(trailingOnly = TRUE)#reads provided files 
FILE_1 <- args[1] #initially used the path to my own directory before realising the script needed to take on the markers script
FILE_2 <- args[2]

#Read files
Data_A_vs_D <- read.delim(FILE_1)
Data_G_vs_D <- read.delim(FILE_2)

#Checking both files are usable
Data_A_vs_D <- Checking_data(Data_A_vs_D, FILE_1)
Data_G_vs_D <- Checking_data(Data_G_vs_D, FILE_2)
    
#shows how many genes have NA values in each column, will most likely be padj or/and pvalue
apply(Data_G_vs_D, 2, count_na) 
apply(Data_A_vs_D, 2, count_na)
    
AD_pvalue_Log_Data <- Data_A_vs_D %>%  #Creating a table that summarises the mean, maximum, median,minimum and standard deviation for the pvalue for A_D data
summarise(mean_pvalue_AD = mean(pvalue, na.rm = TRUE), #na.rm removes any samples with no data
          max_pvalue_AD = max(pvalue, na.rm = TRUE),
          median_pvalue_AD = median(pvalue, na.rm = TRUE),
          min_pvalue_AD = min(pvalue, na.rm = TRUE),
          sd_pvalue_AD = sd(pvalue, na.rm = TRUE),
          mean_logChange_AD = mean(log2FoldChange, na.rm = TRUE),
          max_logChange_AD = max(log2FoldChange, na.rm = TRUE),
          median_logChange_AD = median(log2FoldChange, na.rm = TRUE),
          min_logChange_AD = min(log2FoldChange, na.rm = TRUE),
          sd_logChange_AD = sd(log2FoldChange, na.rm = TRUE)) %>%
pivot_longer(cols = 1:10 , names_to = "Statistics") #turns table into a tall column rather than a wide row.
write.csv(AD_pvalue_Log_Data, "summary_pval_log_AD.csv", row.names = FALSE) #saves
AD_pvalue_Log_Data
#NA removed
GD_pvalue_Log_Data <- Data_G_vs_D %>% #Creating a table that summarises the mean, maximum, median,minimum and standard deviation for the pvalue for G_D data
summarise(mean_pvalue_GD = mean(pvalue, na.rm = TRUE),
          max_pvalue_GD = max(pvalue, na.rm = TRUE),
          median_pvalue_GD = median(pvalue, na.rm = TRUE),
          min_pvalue_GD = min(pvalue, na.rm = TRUE),
          sd_pvalue_GD = sd(pvalue, na.rm = TRUE),
          mean_logChange_GD = mean(log2FoldChange, na.rm = TRUE),
          max_logChange_GD = max(log2FoldChange, na.rm = TRUE),
          median_logChange_GD = median(log2FoldChange, na.rm = TRUE),
          min_logChange_GD = min(log2FoldChange, na.rm = TRUE),
          sd_logChange_GD = sd(log2FoldChange, na.rm = TRUE)) %>%
pivot_longer(cols = 1:10, names_to = "Statistics")
write.csv(GD_pvalue_Log_Data, "summary_pval_log_GD.csv", row.names = FALSE)
GD_pvalue_Log_Data
#NA removed

#Creating a table that shows only the genes that differentially expressed and were significant for A_D data
#Cut off values for padj and Log2 fold change:
padj_cutoff <- 0.05 #5% of significant genes are expected to be false alarms which is conventional in differential expression studies
lfc_cutoff <- 1 #If the gene is greater than 1 it at least doubled and if its less than -1 it at least halved

AD_UPG <- Data_A_vs_D %>%
    filter(padj < padj_cutoff, log2FoldChange >= lfc_cutoff) %>% 
    arrange(padj)
nrow(AD_UPG) 
write.csv(AD_UPG, "A_vs_D_upregulated_genes.csv", row.names = FALSE)


AD_DOWNG <- Data_A_vs_D %>%
    filter(padj < padj_cutoff, log2FoldChange <= -lfc_cutoff) %>% #-lfc_cutoff = -1
    arrange(padj) #sorts rows from smallest to largest
nrow(AD_DOWNG)
write.csv(AD_DOWNG, "A_vs_D_downregulated_genes.csv", row.names = FALSE) #saves

#Creating a table that shows only the genes that differentially expressed and were significant for G_D data
GD_UPG <- Data_G_vs_D %>%
    filter(padj < padj_cutoff, log2FoldChange >= lfc_cutoff) %>%
    arrange(padj)
nrow(GD_UPG)
write.csv(GD_UPG,   "G_vs_D_upregulated_genes.csv",   row.names = FALSE)

GD_DOWNG <- Data_G_vs_D %>%
    filter(padj < padj_cutoff, log2FoldChange <= -lfc_cutoff) %>%
    arrange(padj)
nrow(GD_DOWNG)
write.csv(GD_DOWNG, "G_vs_D_downregulated_genes.csv", row.names = FALSE)

#Creating a table that lines up A's and G's up and down regulated significant genes 

#Tables with both Up and Down regulated significant genes 
Total_SigAD <- ((nrow(AD_DOWNG)+nrow(AD_UPG)))               
Total_SigGD <- ((nrow(GD_DOWNG)+nrow(GD_UPG)))
                 
Datasets <- c("A_vs_D", "G_vs_D")
UP_GENES <- c(nrow(AD_UPG), nrow(GD_UPG))
DOWN_GENES <- c(nrow(AD_DOWNG), nrow(GD_DOWNG))
Total_Significant <- c(Total_SigAD, Total_SigGD)
Overall_Percentage <- c(((Total_SigAD/nrow(Data_A_vs_D))*100), ((Total_SigGD/nrow(Data_G_vs_D))*100)) 

Dataset_UP_DOWN <- data.frame(Datasets, UP_GENES, DOWN_GENES, Total_Significant, Overall_Percentage)

Dataset_UP_DOWN

write.csv(Dataset_UP_DOWN, "up_down_counts.csv", row.names = FALSE)
#Brackets a huge issue on this block, especially for the percentage 

#Histogram showing how p values are spread across all genes in A relative to D
#Distribution of unadjusted p-values for A vs D. The large peak below 0.05 indicates substantial differential expression; the roughly flat distribution across higher values is consistent with normal statistics for unchanged genes.
ggplot(aes(x = pvalue), data = Data_A_vs_D) + geom_histogram(binwidth = 0.05, boundary = 0, fill = "steelblue", colour = "white") +
labs(title = "Distribution of p-values: A vs D", x = "p-value", y = "Number of Genes") + scale_y_continuous(breaks = seq(0, 5000, 250)) + geom_vline(xintercept = 0.05, colour = "red") + #Red line that marks raw p = 0.05, genes to the left are nominally significant (must have a padj < 0.05 and log2 >= 1 to be significant) 
theme(panel.background = element_blank(), 
        panel.grid = element_line(color = "grey"),
        axis.line = element_line(color = "black"),
        plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        axis.title = element_text(size = 13),
        axis.text = element_text(size = 11))

#bindwidth and boundary commands make sure bars start at 0
ggsave("pvalue_histogram_A_vs_D.png", width = 8, height = 11)
#Distribution of unadjusted p-values for A vs D (binwidth 0.05, exlduing genes with missing p values. The large peak below 0.05 indicates substantial differential expression; the roughly flat distribution across higher values is consistent with normal statistics for unchanged genes.
#genes with missing values are automatically left out, and reported by ggplot with how many are left out

#Histogram showing how p values are spread across all genes in G relative to D
ggplot(aes(x = pvalue), data = Data_G_vs_D) + geom_histogram(binwidth = 0.05, boundary = 0, fill = "steelblue", colour = "white") +
labs(title = "Distribution of p-values: G vs D", x = "p-value", y = "Number of Genes") + scale_y_continuous(breaks = seq(0, 5000, 250)) + geom_vline(xintercept = 0.05, colour = "red") + theme(panel.background = element_blank(), 
        panel.grid = element_line(color = "grey"),
        axis.line = element_line(color = "black"),
        plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        axis.title = element_text(size = 13),
        axis.text = element_text(size = 11))
ggsave("pvalue_histogram_G_vs_D.png", width = 8, height = 11)
#MA plot
#MA plots show: x axis basemean = how loud gene is on average (expression level) 
#MA plots show: y axis lof2FoldChange = How much it changed
#Does the size of a change depend on how loud the gene is?

#Creating a new column that labels genes as up, down or not significant based on the cutoffs created earlier for A genes relative to D.
Data_A_vs_D$regulationAD <- ifelse(Data_A_vs_D$padj < padj_cutoff & Data_A_vs_D$log2FoldChange >= lfc_cutoff, "up",
                   ifelse(Data_A_vs_D$padj < padj_cutoff & Data_A_vs_D$log2FoldChange <= -lfc_cutoff, "down", 
                          "not significant")) #say "not significant" if genes meet none of criteria
Data_A_vs_D %>% count(regulationAD) #count how many genes got each label

#Creating a new column that labels genes as up, down or not significant based on the cutoffs created earlier for G genes relative to D.
Data_G_vs_D$regulationGD <- ifelse(Data_G_vs_D$padj < padj_cutoff & Data_G_vs_D$log2FoldChange >= lfc_cutoff, "up",
                   ifelse(Data_G_vs_D$padj < padj_cutoff & Data_G_vs_D$log2FoldChange <= -lfc_cutoff, "down", 
                          "not significant")) #say "not significant" if genes meet none of criteria
Data_G_vs_D %>% count(regulationGD) #count how many genes got each label

#NA = genes with big enough fold change but no padj(low counts or outliers)

#Each dot is one gene, showing mean expression of A relative to D(x) agaisnt log2 fold change(y) 
#Genes are coloured by regulation (up/down/not significiant) 
#MA plot for A vs D
ggplot(aes(x = baseMean, y = log2FoldChange, color = regulationAD), data = Data_A_vs_D) + geom_point(size = 2.0, alpha = 0.8) + 
scale_x_log10() + geom_hline(yintercept = 0) + #horizontal line at 0. If dots are above, expression is higher in A than D and if below then expression is lower
labs(title = "MA plot: A vs D",
     x = "Mean expression (log10 scale)",
     y = "log2 fold change",                        
     colour = "Regulation") + guides(colour = guide_legend(override.aes = list(size = 8))) + theme(panel.background = element_blank(), #
        panel.grid = element_line(color = "grey"),
        axis.line = element_line(color = "black"),
        plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
        axis.title = element_text(size = 18),
        axis.text = element_text(size = 16),
        legend.title = element_text(size = 19),
        legend.text = element_text(size = 16),
        legend.position = "bottom") 
ggsave("MA_plot_A_vs_D.png", width = 8, height = 11)
                                                                                                                            
#help(package = "ggplot2") used to list the various commands


#MA plot for G vs D
ggplot(aes(x = baseMean, y = log2FoldChange, color = regulationGD), data = Data_G_vs_D) + geom_point(size = 2.0, alpha = 0.8) + 
scale_x_log10() + geom_hline(yintercept = 0) + labs(title = "MA plot: G vs D",
     x = "Mean expression (log10 scale)",
     y = "log2 fold change",                        
     color = "Regulation") + guides(colour = guide_legend(override.aes = list(size = 8))) + theme(panel.background = element_blank(), 
        panel.grid = element_line(color = "grey"),
        axis.line = element_line(color = "black"),
        plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
        axis.title = element_text(size = 18),
        axis.text = element_text(size = 16),
        legend.title = element_text(size = 19),
        legend.text = element_text(size = 16),
        legend.position = "bottom") 
ggsave("MA_plot_G_vs_D.png", width = 8, height = 11)

#Volcano plot: A vs D
#Each dot is one gene that shows the size of its change (x) against the strength of significant evidence 
Data_A_vs_D$fc_plot <- ifelse(Data_A_vs_D$log2FoldChange > 15, 15, #tried 10 first but seemed too small
                       ifelse(Data_A_vs_D$log2FoldChange < -15, -15,
                       Data_A_vs_D$log2FoldChange))
#Filtered the data as initial data was stretched too far due to some extreme data. Values beyond the limit are set to the limit for x and y. 
Data_A_vs_D$sig_plot <- ifelse(-log10(Data_A_vs_D$padj) > 100, 100,
                               -log10(Data_A_vs_D$padj))
#-log10 makes smaller p values larger so significant genes sit higher
# X axis columns stating if the fold change is above 15 or below 15, use 15 or -15 for the axis in order to spread out the main group of genes and make easier to see
# Y axis column stating if genes are more significant than 100, use 100
ggplot(aes(x = fc_plot, y = sig_plot, color = regulationAD), data = Data_A_vs_D) + 
geom_point(size= 2.0, alpha = 0.8) + labs(title = "Volcano plot: A vs D", x = "Log2 fold change", y = "-log10 padj", color = "Regulation") + guides(colour = guide_legend(override.aes = list(size = 8))) + geom_vline(xintercept = c(-lfc_cutoff, lfc_cutoff)) + #geomvline - demonstrates the threshold values for the log fold change (-1, +1). Genes from A outside these lines at least halved(-1) or doubled(+1) their expression compared to D
geom_hline(yintercept = -log10(padj_cutoff)) + theme(panel.background = element_blank(), #geomhline - horziontal line drawn across the padj threshold (0.05), a gene above this line and outside the v lines have shown signifciant change
        panel.grid = element_line(color = "grey"),
        axis.line = element_line(color = "black"),
        plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
        axis.title = element_text(size = 18), 
        axis.text = element_text(size = 16),
        legend.title = element_text(size = 19),
        legend.text = element_text(size = 16),
        legend.position = "bottom")
ggsave("volcano_A_vs_D.png", width = 8, height = 11)
#genes with no padj (NA) cannot be placed on the y-axis and are left out automatically

#Volcano plot:G vs D
#Same code but data susbtituted for G vs D dataset

Data_G_vs_D$fc_plot <- ifelse(Data_G_vs_D$log2FoldChange > 15, 15,
                       ifelse(Data_G_vs_D$log2FoldChange < -15, -15,
                       Data_G_vs_D$log2FoldChange))

Data_G_vs_D$sig_plot <- ifelse(-log10(Data_G_vs_D$padj) > 100, 100,
                               -log10(Data_G_vs_D$padj))

ggplot(aes(x = fc_plot, y = sig_plot, color = regulationGD), data = Data_G_vs_D) + 
geom_point(size= 2.0, alpha = 0.8) + labs(title = "Volcano plot: G vs D", x = "Log2 fold change", y = "-log10 padj", color = "Regulation") + guides(colour = guide_legend(override.aes = list(size = 8))) + geom_vline(xintercept = c(-lfc_cutoff, lfc_cutoff)) + 
geom_hline(yintercept = -log10(padj_cutoff)) + theme(panel.background = element_blank(), 
        panel.grid = element_line(color = "grey"),
        axis.line = element_line(color = "black"),
        plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
        axis.title = element_text(size = 18), 
        axis.text = element_text(size = 16),
        legend.title = element_text(size = 19),
        legend.text = element_text(size = 16),
        legend.position = "bottom")
ggsave("volcano_G_vs_D.png", width = 8, height = 11)

#HEATMAP
#shows log2 Fold change of most significant genes from both datasets side by side
#Was unable to draw legend without its table covering the data, so will explain color key in the notes
#Picking the top genes for y axis, top 15 in this case
Top_AD <- Data_A_vs_D %>% arrange(padj) %>% head(15)
Top_GD <- Data_G_vs_D %>% arrange(padj) %>% head(15)

#Combine lists of gene names, and prevent gene from being mentioned twice
Top_genes <- unique(c(Top_AD$gene_id, Top_GD$gene_id))

#Putting both comparisons side by side and creating x axis
AD_lfc <- Data_A_vs_D %>% select(gene_id, A_vs_D = log2FoldChange) #Keep two columns, renaming log2foldChange so it can be differentiated from other dataset
GD_lfc <- Data_G_vs_D %>% select(gene_id, G_vs_D = log2FoldChange) 

Merged_lfc <- merge(AD_lfc, GD_lfc, by = "gene_id") #line up the two new tables gene by gene

#Keeping top genes

Gene_table <- data.frame(gene_id = Top_genes) #column called gene_id filled with top 15 genes placed into a table called Gene_table
Heat_table <- merge(Gene_table, Merged_lfc, by = "gene_id") #merging  the genes with the associated long 2 fold change values

#Turn into matrix so base R can create heatmap

Heat_map <- as.matrix(Heat_table[, c("A_vs_D", "G_vs_D")]) #keeps number columns to make matrix
rownames(Heat_map) <- Heat_table$gene_id

#Same as volcano plot, limiting the fold change to -15 and 15

# Replace any fold change above 10 with 10, and below -10 with -10. Stops extreme values washing out other colors
Heat_map[Heat_map > 10]  <- 10
Heat_map[Heat_map < -10] <- -10 
png("Heatmap_ADGD_genes.png", width = 8, height = 11, units = "in", res = 300) #include the res and the units or error will occur and output will be small
heatmap(Heat_map,
         scale = "none", #color each square by its actual fold change, otherwise genes would be compared only with themselves
        Colv = NA, #removes the tree joining the columns
        col = colorRampPalette(c("blue", "white", "red"))(21),
        breaks = seq(-10, 10, length.out = 22), #which values get which color, -10 = blue, middle = white, 10 = red
        margins = c(8, 10),
        main = "Differentially expressed Genes relative to D")
dev.off() #closes and saves 

#The darker shade of blue, the stronger the down regulation compared with D
#White = No change 
#The darker the shade of red, the stronger the up regulation compared with D
#Genes are clustered by similarity of response
#Creating a table that compares the regulation of both datasets


#Overlap of regulation between A vs D and G vs D
#Creating the columns
AD_reg <- Data_A_vs_D %>% select(gene_id, regulationAD)
GD_reg <- Data_G_vs_D %>% select(gene_id, regulationGD)

#merge them together 
Regulation_ADGD <- merge(AD_reg, GD_reg, by = "gene_id")

ADGD_combined <-table(A_vs_D = Regulation_ADGD$regulationAD,
                      G_vs_D = Regulation_ADGD$regulationGD)
print(ADGD_combined)

write.csv(as.data.frame.matrix(ADGD_combined), "ADGD_combined_regulation.csv")                                 
#Most of my troubles came from missing brackets with R code and searching for the commands that read in the data (arg). The ammount of graphs and plots made writing easier as I went on.