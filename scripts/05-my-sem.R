#------------------------00 HEADER -----------
# SEM to predict woody cover for my study area in the Serengeti 

#--------------------------01 Set up the environment ----
rm(list = ls()) # clear environment
# run the setup script for user-defined functions and Google Sheets authentication
source(here::here("scripts", "01-setup.R"))
# authenticate Google Sheets access
gsheets_auth()  # change in your own email address
# restore the libraries of the project 
renv::restore()

library(here)      # for getting your project start directory
library(tidyverse)
library(lavaan) # for SEM, install when needed
library(semPlot)
library(psych)
library(vegan)

#------------------READ THE DATA ----------------------
# these are the data as generated in script 02-r-spatial.R
pointdata<-readr::read_csv(here::here("data","pointdata.csv"))
pointdata<-pointdata[complete.cases(pointdata),] # remove cases with missing values
pointdata

# make a panel plot (pairs plot) to inspect linearity of relations and expected normality of residuals
psych::pairs.panels(pointdata ,
                    stars = T, ellipses = F)

# make long format
names(pointdata)
pointdata_long<-pivot_longer(data=pointdata,
                             cols = elevation:YearBurnt, # all except woody
                             names_to ="pred_var",
                             values_to = "pred_val")
pointdata_long


#-------------------DO A PCA---------------------------
# Perform PCA 
pca_result <- vegan::pca(pointdata |> dplyr::select(-woody_tba),
                         scale = TRUE)
# Display a summary of the PCA
summary(pca_result)
# Plot the PCA
plot(pca_result, scaling = 2, type="n", xlab="",ylab="")  # Use scaling = 1 for distance preservation, scaling = 2 for correlations
# Add points for samples
points(pca_result, display = "sites", pch=pointdata$CorProtAr+1, bg = "blue", cex = 1)
# Add arrows for variables
arrows(0, 0, scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
       length = 0.1, col = "red")
# Label the variables with arrows
text(scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
     labels = colnames(pointdata), col = "red", cex = 0.8, pos = 4)
# Add axis labels and a title
title(main = "PCA Biplot")
xlabel <- paste("PC1 (", round(pca_result$CA$eig[1] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
ylabel <- paste("PC2 (", round(pca_result$CA$eig[2] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
title(xlab=xlabel)
title(ylab=ylabel)
# add contours for woody cover
vegan::ordisurf(pca_result, pointdata$woody_tba, add = TRUE, col = "green4")


#-------------------SEM with lavaan ---------------------------
pointdata_std <- pointdata |>
  mutate_all(~(scale(.) %>% as.vector)) |>
  mutate(cec2 = cec^2) |>
  as_tibble()
pointdata_std

names(pointdata_std)

# define the structural equation model
# regressions
woody_n_model1 <- '
woody_tba ~ rainfall + cec + evi
evi ~ cec + dist2river + hills + rainfall + elevation
cec ~ dist2river + hills + rainfall + elevation
rainfall ~ hills + elevation '
#bad model with high badness fit 
# χ²=52.46 , p=0 , CFI=0.91 , TLI=0.6 , RMSEA=0.22 , SRMR=0.08

woody_n_model2 <- '
woody_tba ~ rainfall + cec + evi
evi ~ cec + dist2river + rainfall + elevation
cec ~ dist2river + rainfall + elevation
rainfall ~ hills + elevation '
#still high badness fit 

woody_n_model3 <- '
woody_tba ~ hills + evi
evi ~ elevation + rainfall
rainfall ~ hills + elevation '
# p = 0, CFI= 0.94, LTI=0.823, RMSEA=0.16, SRMR=0.05

woody_n_model4 <- '
woody_tba ~ hills + evi + rainfall
evi ~ elevation + rainfall
rainfall ~ hills + elevation '
# p = 0, CFI= 0.95, LTI=0.77, RMSEA=0.19, SRMR=0.05
# worse so rainfall not in woody 

woody_n_model5 <- '
woody_tba ~ rainfall + cec + FireFreq
FireFreq ~ elevation + rainfall
rainfall ~ hills + elevation '
# p = 0, CFI= 0.48, LTI=-0.24, RMSEA=0.325, SRMR=0.127

woody_n_model6 <- '
woody_tba ~ rainfall + cec + FireFreq
FireFreq ~ elevation + rainfall + cec
cec ~ elevation  '
# p = , CFI=  LTI=, RMSEA=, SRMR=

woody_n_model7 <- '
woody_tba ~ hills + rainfall + FireFreq
FireFreq ~ rainfall
rainfall ~ hills  '
# χ²=0.17 p= 0.674, CFI= 1.00, LTI= 1.03, RMSEA= 0.00, SRMR= 0.01
# GOOD
#chose hills because visually on maps can see something is up

#adding terms to see if can explain better 
woody_n_model8 <- '
woody_tba ~ hills + rainfall + FireFreq + cec
FireFreq ~ rainfall + dist2river
cec ~ rainfall
rainfall ~ hills 
cec ~~ FireFreq '
# p= 0, CFI= 0.78, LTI= 0.37, RMSEA= 0.21, SRMR= 0.10

#adding terms to see if can explain better 
woody_n_model9 <- '
woody_tba ~ hills + rainfall + FireFreq + cec
FireFreq ~ rainfall + dist2river 
cec ~ rainfall'
# p= 0, CFI= 0.70, LTI= 0.28, RMSEA= 0.24, SRMR= 0.01

# checking if elevation replaces hills?
woody_n_model10 <- '
woody_tba ~ elevation + rainfall + FireFreq
FireFreq ~ rainfall
rainfall ~ elevation '
# χ²=12.05, p= 0, CFI= 0.89, LTI= 0.35, RMSEA= 0.21, SRMR= 0.06

#areas are close by so curious to see cuz he got good scores on this one 
woody_n_modelHayden <- '
woody_tba ~ cec + hills + evi + FireFreq
cec ~ hills + FireFreq + rainfall
evi ~ cec + rainfall
rainfall ~ hills 
FireFreq ~ rainfall'
# χ²=28.29 , p=0 , CFI=0.94 , TLI=0.79 , RMSEA=0.16 , SRMR=0.48

#class test
woody_n_model_test <- '
  # structural model: regressions
  woody_tba ~ elevation + cec+ dist2river + FireFreq
  FireFreq  ~ dist2river + elevation + cec
  cec       ~ dist2river + elevation
  # covariance between the exogenous variables 
  dist2river      ~~ 0*elevation
'
# =~ = latent variable(var thats made up of different variables), ~~ = covariance, ~ = regression
#make model (graph) in canva is quicker and easier 

#insert model for test here 
woody_n_model <- woody_n_model7
woody_n_model
# fit the model to the data
woody_n.fit<- lavaan::sem(woody_n_model, data = pointdata_std)
# show the model results
# goodness of fit (should be >0.9): CFI and TLI
# badness of fit: ( should be <0.1): RMSEA, SRMR
# if p<0.05 then too sig different from the saturated model so not good (chi square)
#use the test user model value
#degrees of freedom shows how many possible links are missing compared to saturated
summary(woody_n.fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)

# Your desired coordinates of the variables (x = column, y = vertical position/row)
coords <- rbind(
  woody_tba = c(2.0,  1.5),
  FireFreq  = c(1.0,  1.5),
  rainfall  = c(0.0,  0.0),
  elevation     = c(0.0,  3.0)
)

# Get internal node order (S4: use @, not $)
g <- semPlot::semPlotModel(woody_n.fit)
node_order <- as.character(g@Vars$name)

# Reorder coords to that exact order; sanity-check all nodes exist
missing <- setdiff(node_order, rownames(coords))
if (length(missing)) stop("Missing coordinates for: ", paste(missing, collapse = ", "))
coords_ord <- coords[node_order, , drop = FALSE]

# Plot — do NOT use rotation when supplying explicit coordinates

semPlot::semPaths(woody_n.fit,
                  what = "std",
                  layout = coords_ord,
                  edge.label.cex = 1.2,
                  edge.label.position = 0.66,
                  sizeMan = 12,
                  sizeLat = 10,
                  nCharNodes = 0,
                  residuals = FALSE,
                  posCol = "darkgreen",   # positive coefficients
                  negCol = "red",     # negative coefficients
                  fade = FALSE,
                  mar = c(8, 8, 8, 8))



#-------------------Piecewise sem -----------------------------------------
# do not use the standardized data, as this would negative values for the poisson model
library(piecewiseSEM)
library(glmmTMB)


# 1. Specify each component model separately
hist(pointdata$hills)#binomial 
hist(pointdata$rainfall)#normal(ish)
hist(pointdata$FireFreq)
shapiro.test(pointdata$FireFreq) 
#count data + left-skewed, no neg values so glm fam:poisson link:log 
hist(pointdata$woody_tba)
shapiro.test(pointdata$FireFreq) 
#not normal and has neg values, but asked others and they said were told to only change fireFreq
hist(pointdata$cec)

#woody model
mod_woody <- lm(
  woody_tba ~ FireFreq + rainfall + hills,
  data = pointdata
)
summary(mod_woody)

#fire frequency model
mod_firefreq <- glm(
  FireFreq ~ rainfall,
  family = poisson(link = "log"), 
  data = pointdata
)
summary(mod_firefreq)

#rainfall model
mod_rainfall <- lm(
  rainfall ~ hills,
  data = pointdata
)
summary(mod_rainfall)

# 2. Combine them into a piecewise SEM
model1_pw <- psem(
  mod_woody,
  mod_rainfall,
  mod_firefreq
)

# 3. Model summaries
summary(model1_pw)
#of mod without cec 
#directed separation p = 0.79 so is sig different from base model
#tried cec in model with cec~ rain + hill. cec predictors where sig but cec had low and non sig effect on woody cover.
