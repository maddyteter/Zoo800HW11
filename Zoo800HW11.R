####### Zoo800 Homework 11 - Maddy Teter - 11/16/25

###Copy in code from HW 10 to load data and previous linear model (new HW code starts 
#at line 140)

library(dplyr)
library(tidyr)
library(ggplot2)
library(ggfortify)

#Objective 1 - Use own data and select two variables that share a relationship with more than 
#30 paired datapoints

#Read in csv files (comparing agb to sediment grain size)
aboveground_biomass <- read.csv("PSD25_aboveground_biomass.csv")
sediment_grain_size <- read.csv("PSD25_sediment_grain_size.csv")
#Load sediment BD data (need this to get grain size proportions)
sediment_bulk_density <- read.csv("PSD25_sediment_bulk_density.csv")
site_data <- read.csv("PSD25_site_data.csv")

#Se function to apply to values
se <- function(x) sd(x, na.rm = TRUE) / sqrt(length((x)))

#calculate final agb
aboveground_biomass <- aboveground_biomass %>%
  mutate(final_dry_mass_g = dry_mass_g - dish_mass_g, na.rm = TRUE)

#filter for thalassia only at a single time point
aboveground_biomass_average <- aboveground_biomass%>%
  filter(species == c("Tt"), time_interval_wks == "t7")

#Calculate sed BD final mass, mean and se
sediment_bulk_density <- sediment_bulk_density %>%
  mutate(final_bd_gml = (dry_mass_g - wp_mass_g)/sample_vol_ml)

#Calculate mean and se for sedbd (mg/L)
sediment_bulk_density_average <- sediment_bulk_density %>%
  group_by(site_id) %>%
  summarise(
    mean_sedbd_gml = mean(final_bd_gml, na.rm = TRUE),
    se_sedbd_gml = se(final_bd_gml))

#Create column for final dw (g) for sediment grain sizes
sediment_grain_size <- sediment_grain_size %>%
  mutate(final_sedgs_dw_g = dry_mass_g - wp_mass_g)

#Join mean_sedbd column from sedbd df to sedgs df
sediment_grain_size <- sediment_grain_size %>%
  left_join(sediment_bulk_density_average %>% select(site_id, mean_sedbd_gml, 
                                                     se_sedbd_gml), by = "site_id")


#Pivot to wide format — one row per sample_id/site_id with gravel type dw listed
#as multiple columns
sediment_grain_size_wide <- sediment_grain_size %>%
  pivot_wider(
    id_cols = c(sample_id, mean_sedbd_gml),  # keep sample-specific columns
    names_from = grain_type,
    values_from = final_sedgs_dw_g,
    names_prefix = "",
    values_fn = list(final_sedgs_dw_g = mean)  # in case of duplicates
  )

#Calculate fine sediment grain size
#((mean_sedbd_gml*60(sedgs sample size)) - gravel_dw_g - sand_dw_g = fine_dw_g
#for each sample id/ grain size sample collected
sediment_grain_size_wide <- sediment_grain_size_wide %>%
  mutate(
    fine = ifelse(
      is.na(fine),
      (mean_sedbd_gml * 60) - gravel - sand,
      fine
    )
  )

#Join back to original data
sediment_grain_size_updated <- sediment_grain_size %>%
  pivot_wider(names_from = grain_type, values_from = final_sedgs_dw_g) %>%
  left_join(sediment_grain_size_wide, by = c("sample_id", "mean_sedbd_gml")) %>%
  mutate(
    gravel = coalesce(gravel.y, gravel.x),
    sand = coalesce(sand.y, sand.x),
    fine = coalesce(fine.y, fine.x)
  ) %>%
  select(-ends_with(".x"), -ends_with(".y"))

#Change back to long format (grain size type is one column)
sediment_grain_size_final <- sediment_grain_size_updated %>%
  pivot_longer(
    cols = c(gravel, sand, fine),
    names_to = "grain_type",
    values_to = "final_sedgs_dw_g"
  )

#Create column for proportion_sedgs_dw for each grain type in each sample
sediment_grain_size_final <- sediment_grain_size_final %>%
  mutate(proportion_sedgs_dw_g = final_sedgs_dw_g/(mean_sedbd_gml*60))

#Filter for fine sedgs only
fine_sediment_grain_size <- sediment_grain_size_final %>%
  filter(grain_type == c("fine"))

#Join fine sed gs proportion to aboveground biomass df
aboveground_biomass_average <- aboveground_biomass_average %>%
  left_join(fine_sediment_grain_size %>% select(site_id, proportion_sedgs_dw_g),
            by = "site_id")

#Collapse df to one row per site_id*column replicate
aboveground_biomass_average <- aboveground_biomass_average %>%
  group_by(site_id, replicate) %>% 
  summarize(
    across(
      everything(),
      ~ if (is.numeric(.x)) mean(.x, na.rm = TRUE) else first(.x)),
    .groups = "drop")

#Merge site data into agb_average dataframe
aboveground_biomass_average <- aboveground_biomass_average %>%
  left_join(site_data %>% select(site_id, treatment), by = "site_id")

#Run linear model to compare relationship between agb and fine sed grain size proportion
aboveground_biomass_fine <- lm(proportion_sedgs_dw_g ~ final_dry_mass_g, 
                               data = aboveground_biomass_average)
summary(aboveground_biomass_fine)
#Results - significant relationship (p-value: 0.00148)

#Plot relationship - it is a linear relationship
ggplot(aboveground_biomass_average, aes(x = final_dry_mass_g, y = proportion_sedgs_dw_g)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", se = FALSE, size = 1) +
  labs(
    title = "Relationship between Thalassia Aboveground Biomass and Fine Grain Sediment Proportion",
    x = "Aboveground Biomass (g)",
    y = "Fine Sediment Grain Size Proportion"
  ) +
  theme_classic()



########Objective 1 (HW 11) - Run linear model with factor variable (treatment)
#Run linear model to compare relationship between agb and fine sed grain size proportion
aboveground_biomass_fine_treatment <- lm(proportion_sedgs_dw_g ~ final_dry_mass_g*treatment, 
                               data = aboveground_biomass_average)
summary(aboveground_biomass_fine_treatment)
#Results: AGB increases fine sediment grain size proportions - not significantly different 
#between treatments (positive relationship in both treatment type areas), slope is stronger
#for scarred areas

#Visualize results
ggplot(aboveground_biomass_average,
       aes(x = final_dry_mass_g,
           y = proportion_sedgs_dw_g,
           color = treatment)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme_classic() +
  labs(x = "Aboveground Dry Biomass (g)",
       y = "Fine Sediment Grain Size Proportion")

#Run model again, where each treatment has 50 observations (100 total) and input parameters
#from linear model above

#Code each treatment to have 50 observations
set.seed(99)
treatment <- factor(rep(c("scarred", "vegetated"), each = 50))
agb <- runif(100) #generate 100 estimates

#Set parameters (values based off of results from aboveground_biomass_fine_treatment linear
#model summary results)
b0 <- 0.24     
b1 <- 0.37       
b2 <- -0.06       
b3 <- -0.25       
sigma <- 0.13   

#Response variable (y)
finesedgs <- b0 +
  b1 * agb +
  b3 * agb * (treatment == "vegetated") +
  rnorm(100, 0, sigma)

#Run ANCOVA model
ancova_model <- lm(finesedgs ~ agb + agb:treatment) #treatment as main effect was not
#significant - removed from model to leave only significant effects or interactions in model
summary(ancova_model)
#Results: AGB has a significantly positive relationship with fine sediment grain size 
#proportion, the relationship is stronger in the scarred area compared to vegetated area
#Simulated model is very similar to true model

#Plot model results
plot(agb, finesedgs, col = treatment, pch = 16)
abline(lm(finesedgs ~ agb, subset = treatment=="scarred"), col = 1, lwd = 2)
abline(lm(finesedgs ~ agb, subset = treatment=="vegetated"), col = 2, lwd = 2)

legend("topleft", legend=levels(treatment), col=1:2, pch=16, lwd=2)


#Ecological Scenario: Does the relationship between aboveground biomass and fine sediment 
#grain size proportions change between vegetated and unvegetated (scarred) areas? There 
#is a continuous response variable (fine sediment grain size proportion), a 
#continuous predictor variable (aboveground biomass), and a factor variable (treatment).


#Objective 2 - Use classmates data to estimate model parameters
#Cody Quiroz data ecological question: Does the relationship between DOC 
#and Methane differ in free-flowing and impounded reaches of a stream?

cqdata <- read.csv("codyquirozsimulated_data_csq.csv")

cq_model_1 <- lm(DOC_mgL ~ CH4_flux_umol * ReachType, data = cqdata)
summary(cq_model_1)
#Results: ReachTypeImpounded not significant - remove, all other variables and interactions
#are significant 

#Model with non-signficant variables removed
cq_model_2 <- lm(DOC_mgL ~ CH4_flux_umol + CH4_flux_umol:ReachType, data = cqdata)
summary(cq_model_2)

ggplot(cqdata,
       aes(x = CH4_flux_umol,
           y = DOC_mgL,
           color = ReachType)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme_classic() +
  labs(x = "CH4 Flux (umol)",
       y = "DOC (mgL)")

#Insert parameter estimates from model above (cq_model_2) and run simulated model
CH4_flux_umol <- runif(100)
beta0 <- -5.9     
beta1 <- 0.32       
beta2 <- -0.74       
beta3 <- -0.10       
cqsigma <- 0.56   

#Response variable (y)
DOC_mgL <- beta0 +
  beta1 * CH4_flux_umol +
  beta3 * CH4_flux_umol * (treatment == "Impounded") +
  rnorm(100, 0, cqsigma)

cq_model_simulation <- lm(DOC_mgL ~ CH4_flux_umol + CH4_flux_umol:ReachType, data = cqdata)
summary(cq_model_2)

#Results: There is a highly significant positive relationship between methane production and
#DOC for both free flowing and impounded streams, but the relationship is weaker (less
#positive) for impounded streams - the simulated parameters very similar to the true
#parameters (intercept slightly more negative in simulated model)

