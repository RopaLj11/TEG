library(ggplot2)
library(shiny)
library(plotly)
library(broom)
library(rms)
library(survival)
library(lme4)
library(reformulas)


#######################################################
#### Before publishing your dynamic nomogram:
####
#### - Check that the model and data objects are
####   correctly defined and loaded.
#### - Modify ui.R or server.R if you wish to
####   customise your application.
####
#######################################################

load("app-data.RData")
source("functions.R")

# If you use DynNom in your research, please cite:
#
# Jalali, A., Alvarez-Iglesias, A., Roshan, D., & Newell, J. (2019).
# Visualising statistical models using dynamic nomograms.
# PLOS ONE, 14(11), e0225253.
# https://doi.org/10.1371/journal.pone.0225253

