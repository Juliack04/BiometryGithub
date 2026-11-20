reef <- read.csv("https://github.com/bmaitner/biometry_course/raw/refs/heads/main/data/Reef_fish/NCRMP_reef_fish_surveys.csv")
library(MASS)
library(ggplot2)
library(marginaleffects)
library(emmeans)
library(bbmle)
library(tidyr)
library(dplyr)

# Introduction ------------------------------------------------------------



# The following analyses are to explore the effect that habitat type has on the species
# richness. First, contiguous reefs are compared to all other types of reefs. Second
# is a comparison of all the deep reef to the other habitat types. The last analysis
# will explore how low relief reefs compare in species richness to other types of reefs.

# Before the analysis can begin, the appropriate distribution must be established. Testing
# to see if the mean and the variance are about the same will show if a Poisson distribution
# is appropriate or not.

mean(reef$species_richness)
# 23.44907
var(reef$species_richness)
# 103.9607

# The mean and the variance are not the same, so next is to test the distribution to see if it
# is normal by plotting a histogram

hist(reef$species_richness, breaks = 28)

# The histogram shows that the distribution is not normal but is skewed to the right
# and there is no limit to the total, so a binomial distribution would not be appropriate.
# This leaves a generalized negative binomial as the distribution used for analysis.


# Analysis 1: Contiguous Habitats -----------------------------------------



# The first test is to look at the relationship between contiguous reef habitats
# and the species richness. Specifically, to test if there is a significant
# difference between the species richness of contiguous habitats compared to all the
# other habitat types.

contiguous_reef <- reef$HABITAT_TYPE %in% c("Contiguous reef - non-spur-groove - low vertical relief",
                                          "Contiguous reef - non-spur-groove - moderate vertical relief",
                                          "Contiguous reef - non-spur-groove - high vertical relief")

nb_contreef <- glm.nb(species_richness ~ contiguous_reef, data = reef)
summary(nb_contreef)
exp(coef(nb_contreef))
exp(confint(nb_contreef))

# The dispersion factor theta was 6.517, so the negative binomial model was a good
# fit for this data, and the p values show that the results are statistically significant.
# The average species richness for all other habitats that were not contiguous was
# about 24.3 species, but the analysis shows that contiguous reefs had only about
# 89.6% of the amount of species richness as non-contiguous habitats. The average 
# species richness of contiguous habitats was about 21.76 species.

# The next two models add visibility and then both visibility and total abundance 
# to test what variables help the accuracy of the model.

nb_contreef_vis <- glm.nb(species_richness ~ contiguous_reef + UNDERWATER_VISIBILITY, data = reef)
nb_contreef_abun_vis <- glm.nb(species_richness ~ contiguous_reef + total_abundance + UNDERWATER_VISIBILITY, data = reef)

AICtab(nb_contreef, nb_contreef_vis, nb_contreef_abun_vis)
#                        dAIC    df
# nb_contreef_abun_vis   0.0      5 
# nb_contreef_vis        553.6    4 
# nb_contreef            778.5    3 

# The AIC analysis shows us that the model that is most accurate is the model that is 
# has the most parameters. With each parameter added, the score decreases by hundreds 
# of points. For this model, adding total abundance and visibility as parameters make 
# the model more accurate.

plot_predictions(nb_contreef_abun_vis, condition = "contiguous_reef") +
  scale_x_discrete(labels = c("FALSE" = "Other Habitats", "TRUE" = "Contiguous Reef")) +
  labs(x = "Type of Reef", y = "Predicted Species Richness")

# The above plot shows the predicted species richness for the types of reef tested, 
# specifically the contiguous habitats compared to all the other habitats. It also
# includes the confidence intervals of that mean.


# Analysis 2: Deep Habitats -----------------------------------------------



# The next analysis will add depth as a parameter, but will also add as a parameter
# only the habitats where observations were made at 15 m or more. This is to test the 
# effect of depth on species richness. The purpose of including the habitat types to see if 
# there is a pattern in what habitats appear at depth and to exclude those which do
# not. 

# The following code allows me to check that all the habitat types have been accounted for.
deep_reef = reef |>
  filter(DEPTH >= 15.0) |>
  group_by(HABITAT_TYPE) |>
  summarise(n_obs = n())

deep_reef <- reef$HABITAT_TYPE %in% c("Contiguous reef - non-spur-groove - low vertical relief",
                                      "Contiguous reef - non-spur-groove - moderate vertical relief",
                                      "Contiguous reef - non-spur-groove - high vertical relief",
                                      "Isolated - patchy reef structures - high vertical relief",
                                      "Colonized Pavement Deep",
                                      "Linear Reef Outer",
                                      "Spur-groove reef - high vertical relief",
                                      "Linear Reef Middle",
                                      "Spur-groove reef - low vertical relief",
                                      "Ridge Deep",
                                      "Aggregated Patch Reef Deep",
                                      "Isolated - patchy reef structures - moderate vertical relief",
                                      "Ridge Shallow",
                                      "Deep Ridge Complex",
                                      "Isolated - patchy reef structures - low vertical relief",
                                      "Spur and Groove",
                                      "Patch Reef")


nb_deepreef <- glm.nb(species_richness ~ deep_reef + DEPTH , data = reef)
summary(nb_deepreef)
exp(coef(nb_deepreef))
exp(confint(nb_deepreef))

# The analysis of the deep reefs have the opposite trend of those in the contiguous 
# reef habitats because there is more, about a 4% increase, species richness compared
# to all the other habitats that were not found below 15 m. Depth itself showed a 
# slight, but still statistically significant, increase in species richness, about a
# 0.23% increase.

# The next two models add visibility and then both visibility and total abundance 
# to test what variables help the accuracy of the model.

nb_deepreef_vis <- glm.nb(species_richness ~ deep_reef + DEPTH + UNDERWATER_VISIBILITY , data = reef)
nb_deepreef_abun_vis <- glm.nb(species_richness ~ deep_reef + DEPTH + total_abundance + UNDERWATER_VISIBILITY , data = reef)

AICtab(nb_deepreef, nb_deepreef_vis, nb_deepreef_abun_vis)

#                         dAIC    df
# nb_deepreef_abun_vis     0.0     6 
# nb_deepreef_vis         563.4    5 
# nb_deepreef             743.2    4  

# This AIC analysis shows that the model with both the total abundance and visibility
# parameters was the best, and the quality of the model decreases as the number of 
# parameters decrease.

plot_predictions(nb_deepreef_abun_vis, condition = c("DEPTH", "deep_reef")) +
  labs(
    x = "Depth",
    y = "Predicted Species Richness",
    color = "Deep Reef",
    fill = "Deep Reef"
  )

# The above plot shows the how the predicted species richness, with its confidence
# interval, changes with depth for habitats that are found below 15 m compared to
# all of the habitat types.


# Analysis 3: Low Relief Habitats -----------------------------------------



# The last analysis will show if there is a significant difference in species abundance
# on habitats with low vertical relief compared to all other types of habitats. The 
# hypothesis is that there will be a lower abundance because vertical relief may offer
# more habitat for reef species than habitat with low veritcal relief.

low_reef <- reef$HABITAT_TYPE %in% c("Reef rubble - low vertical relief",
                                     "Isolated - patchy reef structures - low vertical relief",
                                     "Contiguous reef - non-spur-groove - low vertical relief",
                                     "Spur-groove reef - low vertical relief")


nb_lowreef <- glm.nb(species_richness ~ low_reef , data = reef)
summary(nb_lowreef)
exp(coef(nb_lowreef))
exp(confint(nb_lowreef))

# Once again the results were statistically significant, and the hypothesis was correct.
# The average species richness for the non-low vertical relief habitats was about 25.01 
# species and the average for low relief habitats was about 75.8% of that, which is about 
# 18.97 species.

# The next two models add visibility and then both visibility and total abundance 
# to test what variables help the accuracy of the model.

nb_lowreef_vis <- glm.nb(species_richness ~ low_reef + UNDERWATER_VISIBILITY, data = reef)
nb_lowreef_abun_vis <- glm.nb(species_richness ~ low_reef + total_abundance + UNDERWATER_VISIBILITY , data = reef)

AICtab(nb_lowreef, nb_lowreef_vis, nb_lowreef_abun_vis)
#                       dAIC    df
# nb_lowreef_abun_vis   0.0     5 
# nb_lowreef_vis        423.8   4 
# nb_lowreef            578.4   3 


plot_predictions(nb_lowreef_abun_vis, condition = "low_reef") +
  scale_x_discrete(labels = c("FALSE" = "Other Habitats", "TRUE" = "Low Relief Reef")) +
  labs(x = "Type of Reef", y = "Predicted Species Richness")

# The above plot shows the expected species richness of the low relief habitats 
# compared to all the other habitats and their confidence intervals.




