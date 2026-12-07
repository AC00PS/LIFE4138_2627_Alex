#R translation of the growth_plot.py

library(tidyverse)
INPUT_CSV <- "growth_data.csv"
OUTPUT_PNG <- "growth_plot.png"
GROUP_ORDER <- c("Control", "Pesticide")
COLOURS <- c("Control" = "red", "Pesticide" = "blue")
FIGURE_SIZE <- c(11, 7)
DPI <- 300

INDIVIDUAL_ALPHA <- 0.15
ERROR_BAR_WIDTH <- 0.3 #Searched

#Read data in and sort 
Load_data <- function(filename){
    df <- read.csv(filename)
Required_columns <- c("group", "individual", "time", "length")

for (col in Required_columns) {
    if (sum(names(df) == col) == 0) {
        stop(paste("Missing required column:", col))}
}

if (class(df$time) == "character") {
    stop("Time must only contain numbers")}
    
if (class(df$length) == "character") {
    stop("length must only contain numbers")}
    
df <- df %>% 
         arrange(group, individual, time)
return(df)
}
#R needs brackets around variablesa after if unlike python!!!
#Calculating the mean, sd, n and standard error of mean
Statistics_summary <- function(df) { 
    summary_table <- df %>%
    group_by(group, time) %>% 
    summarise(mean = mean(length, na.rm = TRUE),
              sd =sd(length, na.rm = TRUE),
              n = sum(!is.na(length)))
summary_table$sem <- summary_table$sd / sqrt(summary_table$n) #Standard error (SEM) calculation and creating SEM column
return(summary_table)
}

#Double check if any group has no data

Plot_growth <- function(df, summary_table) {
for (group_name in GROUP_ORDER) { #tried to call "group", R got confused with variable and column name
    if (sum(df$group == group_name) == 0) {
        print(paste("No data for group", group_name))}
}
#Came back alot to configure the brackets, the squigly brackets from 50 to 52 im still not sure why I need
Plot <- ggplot(summary_table, aes(x = time, y = mean, colour = group)) + geom_line(data = df, aes(y = length, group = paste(group, individual)), alpha = INDIVIDUAL_ALPHA) + #group = paste command needed as ggplot (R) draws all points at once. Creates zig zag lines on the plot due to groups sharing "individual numbers"!!!!
geom_line() + geom_point(size = 2) + geom_errorbar(aes(ymin = mean - sem, ymax = mean + sem), width = ERROR_BAR_WIDTH) +
scale_colour_manual(values = COLOURS, breaks = GROUP_ORDER, labels = paste(GROUP_ORDER, "(mean +/- SEM)")) + # Choose graph colours and create the legend that the python graph produced 
labs(title = "Growth: Control vs Pesticde", x = "Time (days)", y = "Length (mm)") + theme(
    plot.title = element_text(size = 16),
    axis.title = element_text(size = 13),
    legend.text = element_text(size = 12))
ggsave(OUTPUT_PNG, plot = Plot, width = FIGURE_SIZE[1], height = FIGURE_SIZE[2], dpi = DPI)
#Graphs are the simplest command in coding, no real struggle exccept with brackets. used "?theme" and "?plot" the most.
print(Plot)
}
main <- function() {
df <- Load_data(INPUT_CSV)
print(paste("Loaded", nrow(df), "measurements"))
print("Groups:")
print(df %>% group_by(group) %>% tally()) #Initially did the command without "df %>%". Forgetting a pipe cant carry on from commands before
summary_table <- Statistics_summary(df)
print("Statistics summary:")
print(summary_table, n = Inf) #Inf prints all tables, original coded without this prints just 10
Plot_growth(df, summary_table)
print(paste("Saved to:", OUTPUT_PNG)) 
}
main()

                   