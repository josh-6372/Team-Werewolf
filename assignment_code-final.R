#Correlation strength analysis of Adelaide’s Winter rainfall with its maximum and minimum winter temperatures.

#Authors
#Edrian Santos - 3009855
#Allen Elias Saji - 3181213
#Elsa Gijo Paul - 2911110
#Jayrajsinh Manish Chauhan – 3017335
#Joshua Rose - 1147061




install.packages("pacman")
install.packages("tinytex")
install.packages("tidyverse")
install.packages("ggpubr")
library(ggpubr)
library(pacman)
library(tinytex)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggtext)
library(tidyverse)
library(stringr)


rm(list = ls())
graphics.off()

dataset1 <- read_excel('dataset_assignment1.xlsx') # Import dataset

filtered_dataset1<- dataset1 %>%   #Fiter for winter months
  filter(Month %in% c(6,7,8))


#table(dataset1$IDCJAC0001_023000, exclude = "N/A", useNA = "no") 

all_names_vec <- colnames(filtered_dataset1)

names_to_remove <- c("Year", "Month")

filtered_names_vec <- all_names_vec[!(all_names_vec %in% names_to_remove)]
print(filtered_names_vec)

results_1 <- vector("numeric", length = length(filtered_names_vec))

#length(filtered_names_vec)

for (i in seq_along(filtered_names_vec)){
  results_1[i] <- filtered_dataset1 %>%
    filter(!is.na(.data[[filtered_names_vec[i]]])) %>% # Remove rows where the observation is NA
    distinct(Year) %>%              # Keep only unique years
    nrow()                          # Count the number of remaining rows (unique years)
}

print(results_1)

results1.df <- data.frame(
  Observation = filtered_names_vec,
  Count = results_1
)

colnames(results1.df)
print(results1.df)


#Add row for obervation type

results1.df_cat <- results1.df %>%
  mutate(Type = case_when(
    startsWith(Observation, "IDCJAC0001_") ~ "Monthly Rainfall",
    startsWith(Observation, "IDCJAC0005_") ~ "Max. Monthly Temperature",
    startsWith(Observation, "IDCJAC0008_") ~ "Min. Monthly Temperature",
    TRUE ~ "Other" 
  )) %>%
  mutate(Station = sub("^[^_]*_", "", Observation))

print(results1.df_cat)


results1.df_cat$Station <- factor(results1.df_cat$Station, 
                                  levels = sort(unique(results1.df_cat$Station)))

ggplot(results1.df_cat, aes(x = Station, y = Count, fill = Type)) +
  geom_col(width = 0.8, position = position_dodge2(preserve = "single")) +
  geom_hline(yintercept = 30, colour = "red", linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = Inf, y = 35, label = "Minimum for Use in Project = 30 years",
           colour = "red", hjust = 1.1) +
  labs(x = "Adelaide Substation Identification Number",
       y = "Number of Years with Winter Month Data",
       fill = "Category of Observation") +
  theme_bw() +
  theme(
    axis.text.x  = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )


filtered_results1 <- results1.df %>%   # Filter for more than 30 years
  filter(Count > 30) %>%
  mutate(Station = sub("^[^_]*_", "", Observation))

print(filtered_results1)


#Preperation for hypothesis testing

dataset1.2 <- filtered_dataset1 %>%
  mutate(obs_date = paste(Month, Year, sep = "-")) %>%
  mutate(obs_date = as.Date(paste0("01-", 
                                   formatC(as.numeric(sub("-.*", "", obs_date)), width = 2, flag = "0"),
                                   "-", sub(".*-", "", obs_date)), 
                            format = "%d-%m-%Y"))%>%
  filter(obs_date >= as.Date("1955-06-01") & obs_date <= as.Date("2025-08-01"))

#Create variable lists
# -----------------------------
#Wilcoxon Signed rank test: RAIN
# -----------------------------

rain_pair <- dataset1.2 %>%
  select(obs_date, IDCJAC0001_023000, IDCJAC0001_023034) %>%
  na.omit()

colnames(rain_pair) <- c("Date", "Rain_023000", "Rain_023034")

# Convert to numeric
rain_pair <- rain_pair %>%
  mutate(
    Rain_023000 = as.numeric(Rain_023000),
    Rain_023034 = as.numeric(Rain_023034)
  ) %>%
  na.omit()

# Differences
rain_diff <- rain_pair$Rain_023000 - rain_pair$Rain_023034

# Q-Q plot of differences
qqnorm(rain_diff, main = "Q-Q Plot of Rainfall Differences")
qqline(rain_diff, col = "red")+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )

rain_long <- rain_pair %>%
  pivot_longer(cols = c(Rain_023000, Rain_023034),
               names_to = "Station",
               values_to = "Rainfall")

#Side by side box plot of rainfall data

ggplot(rain_long, aes(x = Station, y = Rainfall, fill = Station)) +
  geom_boxplot() +
  scale_fill_discrete(labels = c("Station 023000", "Station 023034")) +  # change these
  labs(title = "Side-By-Side Boxplot of Rainfall Data for Stations 023000 & 023034",
       y = "Rainfall (mm)") +
  theme_bw()+
  theme(
    axis.text.x  = element_blank(),   # removes x-axis tick labels
    axis.ticks.x = element_blank(),   # removes x-axis ticks too
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )


#Wilcon signed rank test as Distrubtion is not normal
wilcox.test( rain_pair$Rain_023000, 
                rain_pair$Rain_023034, 
             paired = TRUE)

# -----------------------------
# MATCHED PAIRS T-TEST: Maximum Temperature
# -----------------------------

tmax_pair <- dataset1.2 %>%
  select(obs_date, IDCJAC0005_023000, IDCJAC0005_023034) %>%
  na.omit()

colnames(tmax_pair) <- c("Date", "Tmax_023000", "Tmax_023034")

# Convert to numeric
tmax_pair <- tmax_pair %>%
  mutate(
    Tmax_023000 = as.numeric(Tmax_023000),
    Tmax_023034 = as.numeric(Tmax_023034)
  ) %>%
  na.omit()

# Differences
tmax_diff <- tmax_pair$Tmax_023000 - tmax_pair$Tmax_023034

# Q-Q plot of differences
qqnorm(tmax_diff, main = "Q-Q Plot of Maximum Temperature Differences")
qqline(tmax_diff, col = "red")+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )

tmax_long <- tmax_pair %>%
  pivot_longer(cols = c(Tmax_023000, Tmax_023034),
               names_to = "Station",
               values_to = "Temperature")

# Side by Side box plots of maximum temperatures for substaions

ggplot(tmax_long, aes(x = Station, y = Temperature, fill = Station)) +
  geom_boxplot() +
  scale_fill_discrete(labels = c("Station 023000", "Station 023034")) +  # change these
  labs(title = "Side-By-Side Boxplot of Maximum Temperature Data for Stations 023000 & 023034",
       y = "Maximum Temperature (Deg.C)") +
  theme_bw()+
  theme(
    axis.text.x  = element_blank(),   
    axis.ticks.x = element_blank(),   
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )

# T-test
t.test(tmax_pair$Tmax_023000,
       tmax_pair$Tmax_023034,
       paired = TRUE)

# -----------------------------
# MATCHED PAIRS T-TEST: Minimum Temperature
# -----------------------------

tmin_pair <- dataset1.2 %>%
  select(obs_date, IDCJAC0008_023000, IDCJAC0008_023034) %>%
  na.omit()

colnames(tmin_pair) <- c("Date", "Tmin_023000", "Tmin_023034")

# Convert to numeric
tmin_pair <- tmin_pair %>%
  mutate(
    Tmin_023000 = as.numeric(Tmin_023000),
    Tmin_023034 = as.numeric(Tmin_023034)
  ) %>%
  na.omit()

# Differences
tmin_diff <- tmin_pair$Tmin_023000 - tmin_pair$Tmin_023034

# Q-Q plot of differences
qqnorm(tmin_diff, main = "Q-Q Plot of Minimum Temperature Differences")
qqline(tmin_diff, col = "red")+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )

tmin_long <- tmin_pair %>%
  pivot_longer(cols = c(Tmin_023000, Tmin_023034),
               names_to = "Station",
               values_to = "Temperature")

# Side by Side box plots of minimum temperatures for substaions
ggplot(tmin_long, aes(x = Station, y = Temperature, fill = Station)) +
  geom_boxplot() +
  scale_fill_discrete(labels = c("Station 023000", "Station 023034")) +  # change these
  labs(title = "Side-By-Side Boxplot of Minimum Temperature Data for Stations 023000 & 023034",
       x = "Station",
       y = "Temperature (Deg.C)") +
  theme_bw()+
  theme(
    axis.text.x  = element_blank(),   # removes x-axis tick labels
    axis.ticks.x = element_blank(),   # removes x-axis ticks
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )


# T-test
t.test(tmin_pair$Tmin_023000,
       tmin_pair$Tmin_023034,
       paired = TRUE)



# -----------------------------
# Correlation Analysis: Rainfall and Maximum temperature for station 023034
# -----------------------------

cor_023034 <- dataset1.2 %>%
  select(IDCJAC0005_023034, IDCJAC0001_023034) %>%
  mutate(
    IDCJAC0005_023034 = as.numeric(IDCJAC0005_023034),
    IDCJAC0001_023034 = as.numeric(IDCJAC0001_023034)
  ) %>%
  na.omit()

cor.test(cor_023034$IDCJAC0005_023034,
         cor_023034$IDCJAC0001_023034)


ggplot(cor_023034,
       aes(x = IDCJAC0005_023034,
           y = IDCJAC0001_023034)) +
  geom_point() +
  stat_cor(method = "pearson",
           label.x = min(cor_023034$IDCJAC0005_023034, na.rm = TRUE),
           label.y = max(cor_023034$IDCJAC0001_023034, na.rm = TRUE),
           aes(label = after_stat(r.label)),
           size = 6,        
           color = "blue")+  
  labs(title = "Rainfall vs Maximum temperature for Station 023034",
       x = "Maximum Temperature",
       y = "Rainfall") +
  theme_bw() +
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )

# -----------------------------
# Correlation Analysis: Rainfall and Minimum temperature for station 023034

cor_023034_min <- dataset1.2 %>%
  select(IDCJAC0008_023034, IDCJAC0001_023034) %>%
  mutate(
    IDCJAC0005_023034 = as.numeric(IDCJAC0008_023034),
    IDCJAC0001_023034 = as.numeric(IDCJAC0001_023034)
  ) %>%
  na.omit()

cor.test(cor_023034_min$IDCJAC0008_023034,
         cor_023034_min$IDCJAC0001_023034)


ggplot(cor_023034_min,
       aes(x = IDCJAC0008_023034,
           y = IDCJAC0001_023034)) +
  geom_point() +
  stat_cor(method = "pearson",
           label.x = min(cor_023034_min$IDCJAC0008_023034, na.rm = TRUE),
           label.y = max(cor_023034_min$IDCJAC0001_023034, na.rm = TRUE),
           aes(label = after_stat(r.label)),
           size = 6,
           color = "blue") +
  labs(title = "Rainfall vs Minimum temperature for Station 023034",
       x = "Minimum Temperature",
       y = "Rainfall") +
  theme_bw()+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )

# -----------------------------
# Linear regression Analaysis: Rainfall and Minimum temperature for station 023034

rainfall_model <- lm(data = cor_023034_min, formula = IDCJAC0001_023034 ~ IDCJAC0008_023034)

summary(rainfall_model)


ggplot(cor_023034_min,
       aes(x = IDCJAC0008_023034,
           y = IDCJAC0001_023034)) +
  geom_point() +
 geom_smooth(method = "lm", se = FALSE, color = "red")+
  labs(title = "Linear Regression for Rainfall vs Minimum Temperature for Station 023034",
       x = "Minimum Temperature",
       y = "Rainfall") +
  theme_bw()+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )


# Linear regression Analaysis: Assumption checking
#Linearity and constant spread

ggplot(cor_023034_min, aes(x = fitted(rainfall_model), y = residuals(rainfall_model))) +    
  geom_point() +    
  geom_abline(slope = 0, intercept = 0, color = "red") +   
  labs(x = "Fitted", y = "Residuals") +     
  theme_bw()+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )


#normality
ggplot(mapping = aes(sample = residuals(rainfall_model))) +   
  stat_qq(distribution = stats::qnorm) +   
  stat_qq_line(distribution = stats::qnorm, color = "red") +   
  labs(x = "Theoretical", y = "Sample") +   
  theme_bw()+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )



# -----------------------------
# Linear regression Analaysis: Rainfall and maximum temperature for station 023034
# Plots are just for information. Not for the report.


rainfall_model_max <- lm(data = cor_023034, formula = IDCJAC0001_023034 ~ IDCJAC0005_023034)

summary(rainfall_model_max)


ggplot(cor_023034,
       aes(x = IDCJAC0005_023034,
           y = IDCJAC0001_023034)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "red")+
  labs(title = "Linear Regression for Rainfall vs Maximum temperature for Station 023034",
       x = "Maximum Temperature",
       y = "Rainfall") +
  theme_bw()+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )

#for information. Not used in the report.
# Linear regression Analaysis: Assumption checking for Tmax
#Linearity and constant spread

ggplot(cor_023034, aes(x = fitted(rainfall_model_max), y = residuals(rainfall_model_max))) +    
  geom_point() +    
  geom_abline(slope = 0, intercept = 0, color = "red") +   
  labs(x = "Fitted", y = "Residuals") +     
  theme_bw()+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )


#normality
ggplot(mapping = aes(sample = residuals(rainfall_model_max))) +   
  stat_qq(distribution = stats::qnorm) +   
  stat_qq_line(distribution = stats::qnorm, color = "red") +   
  labs(x = "Theoretical", y = "Sample") +   
  theme_bw()+
  theme(
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 13, vjust = -2),
    axis.title.y = element_text(size = 13),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 13)
  )
