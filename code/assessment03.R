# Submitting this assessment by the due date is worth 50 points.
# Each question is worth 5 points.
# Call suitable packages as needed.

library(tidyverse)

# CO2 dataset -------------------------------------------------------------

## DATA DESCRIPTION #######################################################

# The CO2 dataset in R records how grass plants from two origins, Quebec and
# Mississippi, respond to varying CO₂ concentrations and temperature treatments.

# Each plant is identified by the `Plant` factor, with `Type` indicating its origin
# and `Treatment` showing whether it was chilled or nonchilled. `conc` gives the
# ambient CO₂ concentration (mL/L), and `uptake` measures the rate of CO₂
# assimilation (µmol/m²/sec). 

## DATA DESCRIPTION END ###################################################

# Q1
# CO2 dataframe is a base dataframe. Convert this to a class `tibble`
# then assign to `df_co2`

df_co2 <- as_tibble(CO2)

class(df_co2)
head(df_co2)
View(df_co2)



# Q2
# Convert column names to lowercase and reassign to `df_co2`

df_co2 <- df_co2 %>%
  rename_with(tolower)

colnames(df_co2)

# Q3
# Create scatter plots of CO₂ uptake versus ambient CO₂ concentration using `df_co2`.
# The figure should satify the following:
# - The x-axis should represent ambient CO₂ concentration
# - The y-axis should represent CO₂ assimilation rate
# - Color the points by treatment.
# - Create separate panels for each plant type (Quebec vs Mississippi) and combine the plots.


ggplot(df_co2, aes(x = conc, y = uptake, color = treatment)) +
  geom_point(size = 3) +
  facet_wrap(~ type) +
  labs(
    x = "Ambient CO2 concentration (mL/L)",
    y = "CO2 assimilation rate (umol/m2/sec)",
    color = "Treatment",
    title = "CO2 Uptake Across Concentrations by Plant Origin"
  ) +
  theme_bw()




# Q4
# The df_co2 dataset contains the following variables:
# - CO₂ assimilation rate
# - ambient CO₂ concentration
# - treatment: chilled vs nonchilled
# - type: plant origin (Quebec vs Mississippi)
# 
# Develop a statistical model that examines the following effects simultaneously:
#   
# - The main effect of ambient CO₂ concentration (conc)
# - The main effect of treatment
# - The interaction between concentration and treatment
# 
# Fit these models separately for each plant origin.
#  Quebec plants
model_quebec <- lm(
  uptake ~ conc * treatment,
  data = df_co2 %>% filter(type == "Quebec")
)

# Mississippi plants
model_mississippi <- lm(
  uptake ~ conc * treatment,
  data = df_co2 %>% filter(type == "Mississippi")
)

# Examine model results
summary(model_quebec)
summary(model_mississippi)






# Q5
# Based on the models fitted in Q4 for Quebec and Mississippi plants,
# describe how CO2 assimilation rate responded to ambient CO2
# concentration under different treatments (chilled vs non-chilled) 
# for each plant origin. Highlight the differences between Quebec and 
# Mississippi plants, and use the model results to support your answers.

# ENTER YOUR ANSWER HERE as COMMENT:
# (no coding required for this question)

#Answer:

# Quebec plants:
# CO2 concentration had a significant positive effect on CO2 assimilation rate
# However, the treatment effect (p = 0.274) and the interaction
# between concentration and treatment (p = 0.852) were not significant.
# This indicates that CO2 uptake increased with increasing CO2 concentration,
# but the response did not significantly differ between chilled and nonchilled
# Quebec plants.

# Mississippi plants:
# CO2 concentration had a significant positive effect on CO2 assimilation rate
# (p < 0.001). Chilled treatment significantly reduced uptake (p = 0.0233),
# and the interaction between concentration and treatment was significant
# (p = 0.0482). This suggests that chilled Mississippi plants showed a weaker
# increase in CO2 uptake as CO2 concentration increased compared with
# nonchilled plants.

# Comparison:
# Both Quebec and Mississippi plants showed a significant positive response
# to increasing CO2 concentration. However, the chilling effect was more
# pronounced in Mississippi plants, where chilling reduced uptake and weakened
# the response to increasing CO2 concentration. The Mississippi model explained
# more variation (R2 = 0.6876) than the Quebec model (R2 = 0.5401).








# BCI data ----------------------------------------------------------------

## DATA DESCRIPTION #######################################################

# BCI dataset:
# run the following code to get data.
if(!require(vegan)) 
install.packages("vegan")
library(vegan)
data("BCI")
data("BCI.env")

# BCI dataset:
# The BCI dataset contains tree species abundance data from 50 1-hectare plots 
# on Barro Colorado Island (Panama). Each row represents a plot, and each 
# column represents a tree species. Entries are counts of individuals of each 
# species in that plot. This dataset is often used to study species richness, 
# community composition, and diversity patterns in tropical forests.

print(BCI)

# The following code transforms the BCI dataset from wide to long format. 
# Originally, each plot was a row and each species a column. 
# After the transformation, each row represents a single species in a 
# single plot, with columns indicating the plot (plot), species, and 
# the corresponding count.

cnm <- colnames(BCI)

df_bci <- BCI %>% 
  mutate(plot = paste0("p", str_pad(row_number(),
                                    width = 2, 
                                    pad = 0))) %>% 
  pivot_longer(cols = cnm[1]:cnm[length(cnm)], 
               names_to = "species", 
               values_to = "count")

# BCI.env dataset:
# This dataset contains environmental variables for the 50 plots in the BCI dataset.
# Key columns include:
# - UTM.EW, UTM.NS: spatial coordinates of each plot
# - Precipitation: mean annual rainfall (mm)
# - Elevation: plot elevation (m)
# - Age.cat: categorical forest age class
# - Geology: underlying geological formation type
# - Habitat: dominant habitat type in the plot
# - Stream: indicates presence of streamside (riparian) habitat
# - EnvHet: environmental heterogeneity (Simpson diversity of habitat subcells)
# These variables help explain variation in species composition and abundance 
# across plots and allow exploration of species–environment relationships.

print(BCI.env)

# The following code adds a new "plot" column.

df_env <- BCI.env %>% 
  mutate(plot = paste0("p", str_pad(row_number(),
                                    width = 2, 
                                    pad = 0))) %>% 
  relocate(plot)

## DATA DESCRIPTION END ####################################################


# Q6
# Convert column names of `df_env` to lowercase and reassign to `df_env`
df_env <- df_env %>%
  rename_with(tolower)

colnames(df_env)



# Q7
# In `df_env`, some environmental variables have no variation between plots
# (i.e., the same value for all plots). Identify these columns and remove them
# from the dataframe. Assign the resulting dataframe to `df_env_sub`.

df_env_sub <- df_env %>%
  select(where(~ n_distinct(.x) > 1))

colnames(df_env_sub)



# Q8
# Calculate summary statistics for each plot using `df_bci`.
# Compute the following quantities by plot as columns:
# - n_sum: total count of all individuals across species
# - n1: count of the most abundant species (maximum count among species for each plot)
# - p: proportion of the most abundant species (n1 / n_sum)
#
# Ensure that each plot has one row representing a data point of the dominant species.
#
# Assign the resulting dataframe to `df_n`.

df_n <- df_bci %>%
  group_by(plot) %>%
  summarise(
    n_sum = sum(count),
    n1 = max(count)
  ) %>%
  mutate(p = n1 / n_sum)

df_n


# Q9
# Combine the summary data (`df_n`) with the environmental variables
# (`df_env_sub`) for each plot. Assign the resulting dataframe to `df_m`.

df_m <- df_n %>%
  left_join(df_env_sub, by = "plot")

df_m

View(df_m)

# Q10
# Develop a statistical model to explain variation in the proportion of the dominant
# species with a suitable error distribution. 
# - Use `EnvHet`, `Stream`, and `Habitat` as predictors.
# - Use model selection based on predictability (i.e., out-of-sample prediction) 
# rather than the goodness of fit, and report which variables are included in 
# the best predictive model as a comment.


# I am not undertanding Q10, I have used AI for the assignment, I am okay with above 9 questions and answer.
#Would you please explain the answer of Q10
