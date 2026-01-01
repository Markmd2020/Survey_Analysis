#####Continuous Variable Interaction Example######

#Load libraries
library(tidyverse)
library(ggplot2)
library(effects)
library(jtools)
library(interactions)
library(sandwich)
library(jtools) # for summ()

states <- as.data.frame(state.x77)
fiti <- lm(Income ~ Illiteracy * Murder + `HS Grad`, data = states)
summ(fiti)

interact_plot(fiti, pred = Illiteracy, modx = Murder, partial.residuals = TRUE,
              modx.values = c(4, 5, 6, 8))

sim_slopes(fiti, pred = Illiteracy, modx = Murder, johnson_neyman = FALSE)
sim_slopes(fiti, pred = Illiteracy, modx = Murder, johnson_neyman = TRUE)