summary(data)

#boxplot of copper levels in kale by season.
boxplot(Kale_Cu~ Season, data=data)
#View farm, season, and copper in kale together. to inspect the individual observations by farm and season
data [,c("Farm","Season", "Kale_Cu")]
#boxplot of copper levels in kale by farm
boxplot(Kale_Cu ~ Farm, data = data)

#calculating the within-farm seasonal differences in copper levels in kale
#Difference= wet season kale-Cu- dry season kale_Cu. 
Kale_Cu_diff <- data[data$Season == "wet", "Kale_Cu"][[1]] -
  data[data$Season == "dry", "Kale_Cu"][[1]]
Kale_Cu_diff
#checking the distribution of the 6 seasonal differences; whether they are roughly symmetric or strongly skewed or have unusual values
hist(Kale_Cu_diff)
# a Q-Q plot to assess whether the differences
# are approximately normally distributed
qqnorm(Kale_Cu_diff)
qqline(Kale_Cu_diff)
# Shapiro-Wilk test for normality of the seasonal differences
# H0: The differences are normally distributed
# p > 0.05: no strong evidence against normality
# p < 0.05: evidence that the differences may not be normally distributed
shapiro.test(Kale_Cu_diff)
# Paired t-test to compare Kale Cu between dry and wet seasons
# The same farms were measured in both seasons, so the observations are paired
t.test(Kale_Cu_diff)
# Paired t-test for Kale Cu
# The same six farms were sampled in both seasons,so dry and wet season observations are paired.I test whether the mean seasonal difference (Wet - Dry)is significantly different from zero.
# Result: mean difference = -1.80
# p-value = 0.0873
# Therefore, the difference was not statistically significant at the 5% significance level.


# calculating the seasonal change in kale_Pb (lead levels) for each farm next.
Kale_Pb_diff <- data[data$Season == "wet", "Kale_Pb"][[1]] -
  data[data$Season == "dry", "Kale_Pb"][[1]]
Kale_Pb_diff
hist(Kale_Pb_diff)
qqnorm(Kale_Pb_diff)
qqline(Kale_Pb_diff)
shapiro.test(Kale_Pb_diff)
t.test(Kale_Pb_diff)
# Paired t-test result for Kale Pb:
# Mean seasonal difference (Wet - Dry) = -0.1417
# p-value = 0.0793
# The difference was not statistically significant at α = 0.05.

#Calculating the seasonal change in cadmium levels in Kale for each farm
Kale_Cd_diff <- data[data$Season == "wet", "Kale_Cd"][[1]] -
  data[data$Season == "dry", "Kale_Cd"][[1]]
Kale_Cd_diff
hist(Kale_Cd_diff)
qqnorm(Kale_Cd_diff)
qqline(Kale_Cd_diff)
shapiro.test(Kale_Cd_diff)
t.test(Kale_Cd_diff)
# Paired t-test result for Kale Cd:
# Mean seasonal difference (Wet - Dry) = -0.01083
# p-value = 0.001287
# The mean Kale Cd concentration was lower in the wet season.
# The difference was statistically significant at α = 0.05.


#Seasonal change in Copper levels in soil for each farm
Soil_Cu_diff <- data[data$Season == "wet", "Soil_Cu"][[1]] -
  data[data$Season == "dry", "Soil_Cu"][[1]]
Soil_Cu_diff
hist(Soil_Cu_diff)
qqnorm(Soil_Cu_diff)
qqline(Soil_Cu_diff)
shapiro.test(Soil_Cu_diff)
t.test(Soil_Cu_diff)
# Paired t-test result for Soil Cu:
# Mean seasonal difference (Wet - Dry) = -0.325
# p-value = 0.1472
# The mean Soil Cu concentration was lower in the wet season.
# However, the difference was not statistically significant at α = 0.05.

#Seasonal change in Lead levels in soil for each farm
Soil_Pb_diff <- data[data$Season == "wet", "Soil_Pb"][[1]] -
  data[data$Season == "dry", "Soil_Pb"][[1]]
Soil_Pb_diff
hist(Soil_Pb_diff)
qqnorm(Soil_Pb_diff)
qqline(Soil_Pb_diff)
shapiro.test(Soil_Pb_diff)
t.test(Soil_Pb_diff)
# Paired t-test result for Soil Pb:
# Mean seasonal difference (Wet - Dry) = -0.6125
# p-value = 0.00002493
# The mean Soil Pb concentration was lower in the wet season.
# The difference was statistically significant at α = 0.05.

#Seasonal change in Cadmium levels in soil for each farm
Soil_Cd_diff <- data[data$Season == "wet", "Soil_Cd"][[1]] -
  data[data$Season == "dry", "Soil_Cd"][[1]]
Soil_Cd_diff
hist(Soil_Cd_diff)
qqnorm(Soil_Cd_diff)
qqline(Soil_Cd_diff)
shapiro.test(Soil_Cd_diff)
t.test(Soil_Cd_diff)
# Paired t-test result for Soil Cd:
# Mean seasonal difference (Wet - Dry) = -0.055
# p-value = 0.0001513
# The mean Soil Cd concentration was lower in the wet season.
# The difference was statistically significant at α = 0.05.

#Seasonal change in pH levels in soil for each farm
Soil_pH_diff <- data[data$Season == "wet", "Soil_pH"][[1]] -
  data[data$Season == "dry", "Soil_pH"][[1]]
Soil_pH_diff
hist(Soil_pH_diff)
qqnorm(Soil_pH_diff)
qqline(Soil_pH_diff)
shapiro.test(Soil_pH_diff)
t.test(Soil_pH_diff)
# Paired t-test result for Soil pH:
# Mean seasonal difference (Wet - Dry) = -0.30
# p-value = 0.1252
# The mean Soil pH was lower in the wet season.
# However, the difference was not statistically significant
# at α = 0.05.

# Seasonal change in Soil EC
Soil_EC_diff <- data[data$Season == "wet", "Soil_EC"][[1]] -
  data[data$Season == "dry", "Soil_EC"][[1]]
Soil_EC_diff
hist(Soil_EC_diff)
qqnorm(Soil_EC_diff)
qqline(Soil_EC_diff)
shapiro.test(Soil_EC_diff)
t.test(Soil_EC_diff)
# Paired t-test result for Soil EC:
# Mean seasonal difference (Wet - Dry) = 68.1667
# p-value = 0.008308
# The mean Soil EC was higher in the wet season.
# The difference was statistically significant at α = 0.05.

#Seasonal change in copper levels in water 
Water_Cu_diff <- data[data$Season == "wet", "Water_Cu"][[1]] -
  data[data$Season == "dry", "Water_Cu"][[1]]
Water_Cu_diff
hist(Water_Cu_diff)
qqnorm(Water_Cu_diff)
qqline(Water_Cu_diff)
shapiro.test(Water_Cu_diff)
t.test(Water_Cu_diff)
# Paired t-test result for Water Cu:
# Mean seasonal difference (Wet - Dry) = 4.25
# p-value = 0.001159
# The mean Water Cu concentration was higher in the wet season.
# The difference was statistically significant at α = 0.05.

#Seasonal change in Lead levels in water 
Water_Pb_diff <- data[data$Season == "wet", "Water_Pb"][[1]] -
  data[data$Season == "dry", "Water_Pb"][[1]]
Water_Pb_diff
hist(Water_Pb_diff)
qqnorm(Water_Pb_diff)
qqline(Water_Pb_diff)
shapiro.test(Water_Pb_diff)
t.test(Water_Pb_diff)
# Paired t-test result for Water Pb:
# Mean seasonal difference (Wet - Dry) = 6.50
# p-value = 0.0004002
# The mean Water Pb concentration was higher in the wet season.
# The difference was statistically significant at α = 0.05.

#Seasonal change in Cadmium levels in water 
Water_Cd_diff <- data[data$Season == "wet", "Water_Cd"][[1]] -
  data[data$Season == "dry", "Water_Cd"][[1]]
Water_Cd_diff
hist(Water_Cd_diff)
qqnorm(Water_Cd_diff)
qqline(Water_Cd_diff)
shapiro.test(Water_Cd_diff)
t.test(Water_Cd_diff)
# Paired t-test result for Water Cd:
# Mean seasonal difference (Wet - Dry) = 1.1042
# p-value = 0.007234
# The mean Water Cd concentration was higher in the wet season.
# The difference was statistically significant at α = 0.05.

#Seasonal change in pH levels in water 
Water_pH_diff <- data[data$Season == "wet", "Water_pH"][[1]] -
  data[data$Season == "dry", "Water_pH"][[1]]
Water_pH_diff
hist(Water_pH_diff)
qqnorm(Water_pH_diff)
qqline(Water_pH_diff)
shapiro.test(Water_pH_diff)
t.test(Water_pH_diff)
# Paired t-test result for Water pH:
# Mean seasonal difference (Wet - Dry) = -0.575
# p-value = 0.003193
# The mean Water pH was lower in the wet season.
# The difference was statistically significant at α = 0.05.

#Seasonal change in total alkalinity levels in water 
Water_TA_diff <- data[data$Season == "wet", "Water_TA"][[1]] -
  data[data$Season == "dry", "Water_TA"][[1]]
Water_TA_diff
hist(Water_TA_diff)
qqnorm(Water_TA_diff)
qqline(Water_TA_diff)
shapiro.test(Water_TA_diff)
t.test(Water_TA_diff)
# Paired t-test result for Water TA:
# Mean seasonal difference (Wet - Dry) = -18.06
# p-value = 0.4772
# The mean Water TA was lower in the wet season.
# However, the difference was not statistically significant
# at α = 0.05.

#Summary of the above individual calculations in a table 
library(dplyr)
#putting all seasonal differences in a list first
diffs <- list(
  Kale_Cu = Kale_Cu_diff,
  Kale_Pb = Kale_Pb_diff,
  Kale_Cd = Kale_Cd_diff,
  Soil_Cu = Soil_Cu_diff,
  Soil_Pb = Soil_Pb_diff,
  Soil_Cd = Soil_Cd_diff,
  Soil_pH = Soil_pH_diff,
  Soil_EC = Soil_EC_diff,
  Water_Cu = Water_Cu_diff,
  Water_Pb = Water_Pb_diff,
  Water_Cd = Water_Cd_diff,
  Water_pH = Water_pH_diff,
  Water_TA = Water_TA_diff
)
#the info
results <- lapply(diffs, function(x) {
  
  test <- t.test(x)
  
  data.frame(
    Mean_Difference = mean(x),
    CI_Lower = test$conf.int[1],
    CI_Upper = test$conf.int[2],
    t = unname(test$statistic),
    df = unname(test$parameter),
    p_value = test$p.value
  )
})
# Combining all individual results into one table
results <- bind_rows(results, .id = "Variable")
results

#the table 
results_clean <- results %>%
  mutate(
    Sample = c(
      rep("Kale", 3),
      rep("Soil", 5),
      rep("Water", 5)
    ),
    Mean_Difference = round(Mean_Difference, 2),
    CI_Lower = round(CI_Lower, 2),
    CI_Upper = round(CI_Upper, 2),
    t = round(t, 2),
    df = round(df, 0),
    p_value = ifelse(
      p_value < 0.001,
      "<0.001",
      sprintf("%.4f", p_value)
    )
  )
View(results_clean)

#saving table as an excel file for later use
library(writexl)
write_xlsx(results_clean, "paired_ttest_results.xlsx")
getwd()



#ANOVA: Does copper concentration in kale differ among the six farms?
# H₀: The mean Kale Cu concentration is the same across all six farms.
# H₁: At least one farm has a different mean Kale Cu concentration.

# View Kale Cu by farm
data[, c("Farm", "Kale_Cu")]
#average Kalle_Cu across the 2 seasons 
# Calculate the mean Kale Cu concentration for each farm
# This gives us the average Kale Cu across the two seasons
aggregate(Kale_Cu ~ Farm, data = data, FUN = mean)
farm_means <- aggregate(Kale_Cu ~ Farm, data = data, FUN = mean)
barplot(
  farm_means$Kale_Cu,
  names.arg = farm_means$Farm,
  xlab = "Farm",
  ylab = "Mean Kale Cu",
  main = "Mean Kale Cu Concentration by Farm"
)
#Is the variation seen between these farms large enough to conclude 
#that the farms genuinely differ, or the differences are due to random variation? 
anova_model <- aov(Kale_Cu ~ Farm, data = data)
summary(anova_model)
TukeyHSD(anova_model)
#anova results: F(5, 6) = 3.31, p = 0.0888.
#The p-value (0.0888) is greater than the significance level of 0.05. 
#Therefore, we do not reject the null hypothesis. 
#There was insufficient statistical evidence at the 5% significance level to conclude that mean Kale Cu concentration differed among the six farms.
#Tukeys HSD was used to examine the differences between individual pairs of farms.
#Result :None of the pairwise comparisons had an adjusted p-value below 0.05.
#The smallest adjusted p-values were:
#Farm 3 vs Farm 5: p = 0.0889, Farm 3 vs Farm 6: p = 0.0958
#Therefore, there was no statistically significant pairwise difference between farms at the 5% significance level.

#Each farm contributed one dry-season and one wet-season observation. These observations may not be independent because they came from the same farms. Therefore, this one-way ANOVA is an illustrative analysis rather than as the final analysis

# Now we look at the difference in Lead concentration between farms
# Mean Kale Pb concentration for each farm
aggregate(Kale_Pb ~ Farm, data = data, FUN = mean)
anova_kale_pb <- aov(Kale_Pb ~ Farm, data = data)
summary(anova_kale_pb)
#result: F(5, 6) = 0.31, p = 0.89.
# 0.89>0.05 , so we don't reject H₀
# There was no statistically significant evidence that mean
# Kale Pb concentration differed among the six farms.

#Kale Cadmium concentration between farms 
aggregate(Kale_Cd ~ Farm, data = data, FUN = mean)
anova_kale_cd <- aov(Kale_Cd ~ Farm, data = data)
summary(anova_kale_cd)
#result: F(5, 6) = 2.248, p = 0.176
#0.176>0.5, we do not reject H₀
#There was no statistically significant evidence that mean Kale Cd concentration differed among the six farms.

#Soil Copper concentration between farms 
aggregate(Soil_Cu ~ Farm, data = data, FUN = mean)
anova_soil_cu <- aov(Soil_Cu ~ Farm, data = data)
summary(anova_soil_cu)
#F(5, 6) = 11.46, p = 0.005
#p = 0.005 < 0.05 ; Reject H₀.
#There was a statistically significant difference in mean Soil Cu concentration among the six farms.
# Tukey HSD: identify which farms differ in mean Soil Cu
TukeyHSD(anova_soil_cu)
#Farm 3 differs significantly from every other farm.

#Soil Lead concentration between farms 
aggregate(Soil_Pb ~ Farm, data = data, FUN = mean)
anova_soil_pb <- aov(Soil_Pb ~ Farm, data = data)
summary(anova_soil_pb)
# F(5, 6) = 0.133, p = 0.978
# p > 0.05, Do not reject H₀
# There was no statistically significant difference in mean Soil Pb concentration among the six farms.

#Soil Cadmium concentration between farms 
aggregate(Soil_Cd ~ Farm, data = data, FUN = mean)
anova_soil_cd <- aov(Soil_Cd ~ Farm, data = data)
summary(anova_soil_cd)
# F(5, 6) = 0.066, p = 0.995
# 0.995 > 0.05 ; Do not reject H₀
# There was no statistically significant evidence that mean Soil Cd concentration differed among the six farms

#Soil pH between farms 
aggregate(Soil_pH ~ Farm, data = data, FUN = mean)
anova_soil_ph <- aov(Soil_pH ~ Farm, data = data)
summary(anova_soil_ph)
# F(5, 6) = 0.808, p = 0.583
# 0.583 > 0.05 ; Do not reject H₀
# There was no statistically significant evidence that mean Soil pH differed among the six farms.

#Soil electrical conductivity between farms
aggregate(Soil_EC ~ Farm, data = data, FUN = mean)
anova_soil_ec <- aov(Soil_EC ~ Farm, data = data)
summary(anova_soil_ec)
# F(5, 6) = 0.25, p = 0.925
# p > 0.05, we do not reject H₀
# There was no statistically significant evidence that mean Soil EC differed among the six farms

#Water Copper concentration between farms 
aggregate(Water_Cu ~ Farm, data = data, FUN = mean)
anova_water_cu <- aov(Water_Cu ~ Farm, data = data)
summary(anova_water_cu)
# F(5, 6) = 0.204, p = 0.949
# 0.949 > 0.05, we do not reject H₀
# There was no statistically significant evidence that mean Water Cu concentration differed among the six farms

#Water Lead concentration between farms 
aggregate(Water_Pb ~ Farm, data = data, FUN = mean)
anova_water_pb <- aov(Water_Pb ~ Farm, data = data)
summary(anova_water_pb)
# F(5, 6) = 0.274, p = 0.911
# p = 0.911 > 0.05, we do not reject H₀.
# There was no statistically significant evidence that mean Water Pb concentration differed among the six farms,

#Water Cadmium concentration between farms
aggregate(Water_Cd ~ Farm, data = data, FUN = mean)
anova_water_cd <- aov(Water_Cd ~ Farm, data = data)
summary(anova_water_cd)
# F(5, 6) = 0.446, p = 0.803
# 0.803 > 0.05, we do not reject H₀
# There was no statistically significant evidence that mean Water Cd concentration differed among the six farms

#Water pH between farms
aggregate(Water_pH ~ Farm, data = data, FUN = mean)
anova_water_ph <- aov(Water_pH ~ Farm, data = data)
summary(anova_water_ph)
# F(5, 6) = 0.147, p = 0.974
# p = 0.974 > 0.05, we do not reject H₀.
# There was no statistically significant evidence that mean Water pH differed among the six farms

#Water Cadmium concentration between farms
aggregate(Water_TA ~ Farm, data = data, FUN = mean)
anova_water_ta <- aov(Water_TA ~ Farm, data = data)
summary(anova_water_ta)
#F(5, 6) = 2.372, p = 0.161
#p = 0.161 > 0.05, we do not reject H₀.
#There was no statistically significant evidence that mean Water TA differed among the six farms

#Conclusion: Of all 13 variables, only the levels of copper in soil showed a statistically significant difference among farms 
#Farm 3 was significantly higher than every other farm

#Making summary table of ANOVA results
#list of all models created: 
anova_models <- list(
  Kale_Cu = anova_model,
  Kale_Pb = anova_kale_pb,
  Kale_Cd = anova_kale_cd,
  Soil_Cu = anova_soil_cu,
  Soil_Pb = anova_soil_pb,
  Soil_Cd = anova_soil_cd,
  Soil_pH = anova_soil_ph,
  Soil_EC = anova_soil_ec,
  Water_Cu = anova_water_cu,
  Water_Pb = anova_water_pb,
  Water_Cd = anova_water_cd,
  Water_pH = anova_water_ph,
  Water_TA = anova_water_ta
)
#Farm row from each ANOVA table
anova_results <- lapply(anova_models, function(model) {
  result <- summary(model)[[1]]
  
  data.frame(
    F_value = result["Farm", "F value"],
    p_value = result["Farm", "Pr(>F)"]
  )
})
# Combine all results into one table
anova_results <- bind_rows(anova_results, .id = "Variable")
#sample type:
anova_results <- anova_results %>%
  mutate(
    Sample = case_when(
      grepl("^Kale", Variable) ~ "Kale",
      grepl("^Soil", Variable) ~ "Soil",
      grepl("^Water", Variable) ~ "Water"
    ),
    Variable = sub("^(Kale|Soil|Water)_", "", Variable)
  ) %>%
  select(Sample, Variable, F_value, p_value)
#rounding off, for easier reading
anova_results <- anova_results %>%
  mutate(
    F_value = round(F_value, 2),
    p_value = ifelse(
      p_value < 0.001,
      "<0.001",
      sprintf("%.4f", p_value)
    )
  )

View(anova_results)
write_xlsx(anova_results, "anova_results.xlsx")
getwd()


#ANOVA by farm+season/Two-factor additive ANOVA
#Testing whether Kale Cu differs by Farm and by Season, while accounting for the other factor
anova_kale_cu_2factor <- aov(Kale_Cu ~ Farm + Season, data = data)
summary(anova_kale_cu_2factor)











