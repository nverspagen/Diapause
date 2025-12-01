
#Setup------------------------

#Test

rm(list=ls())

#setting wd is not necessary anymore when opening the R project
setwd("C:\\Users\\verspage\\R projects\\Diapause")
getwd()

#Load packages
library(ggplot2) #For making plots
library(tidyverse) #For data wrangling
library(ggbeeswarm) #For making violin-shaped points within categories in plots
library(nlme) #for making lmm's
library(glmmTMB) #For making glmm's
library(gridExtra) #For placing ggplots together on a grid
library(ggpubr) #For making nice scatter plots
library(emmeans) #For post-hoc analysis
library(car) #For doing anovas
library(DHARMa) #For model diagnostics

#Set general ggplot theme
theme_set(theme_bw() +
            theme(aspect.ratio=1,
                  axis.title = element_text(size = 18, colour = "black"),
                  axis.text = element_text(size = 16, colour = "black"),
                  strip.text.x = element_text(size = 18, colour = "black"),
                  strip.text.y = element_text(size = 18, colour = "black"),
                  panel.grid.major = element_blank(),
                  panel.grid.minor = element_blank(),
                  strip.background = element_blank(),
                  panel.border = element_rect(colour = "black", fill=NA, linewidth=0.5)
            )
)

#Load the data
Respirometry <- read.csv("Respirometry.csv", header = T, na.strings = "", stringsAsFactors = TRUE)
Termination <- read.csv("Termination.csv", header = T, na.strings = "", stringsAsFactors = TRUE)
Temperature <- read.csv("Microclimf_temperatures.csv", header = T)

#Check and improve structure
str(Respirometry)
Respirometry$Syringe <- as.factor(Respirometry$Syringe)
Respirometry$Temperature <- as.numeric(Respirometry$Temperature)
Respirometry$DateTime.filled <- strptime(Respirometry$DateTime.filled, format='%d/%m/%Y %H:%M')
Respirometry$Volume.filled <- as.numeric(Respirometry$Volume.filled)
Respirometry$DateTime.injected <- strptime(Respirometry$DateTime.injected, format='%d/%m/%Y %H:%M')
Respirometry$Volume.injected <- as.numeric(Respirometry$Volume.injected)
Respirometry$Start.sample <- as.numeric(Respirometry$Start.sample)
Respirometry$End.sample <- as.numeric(Respirometry$End.sample)

str(Termination)
Termination$Days <- as.numeric(Termination$Days)
Termination$Stop.overwintering.date <- strptime(Termination$Stop.overwintering.date, format='%d/%m/%Y')
Termination$Eclosion.date <- strptime(Termination$Eclosion.date, format='%d/%m/%Y')

#Add grouping variable that combines treatment and population
Respirometry$Group <- paste(Respirometry$Treatment, Respirometry$Population, sep = "_")
Termination$Group <- paste(Termination$Treatment, Termination$Population, sep = "_")

#Respirometry
#Remove the empty control syringes
Respirometry <- Respirometry[!is.na(Respirometry$Population),]

#Remove one sample where the measurement went wrong and no MR could be calculated
Respirometry <- Respirometry[!is.na(Respirometry$MR.CO2),]

#Add Temperature as a factor
Respirometry$Temperature.factor <- as.factor(Respirometry$Temperature)

#Termination
#Remove missing pupa
Termination <- Termination[!is.na(Termination$Eclosed),]

#Remove pupae that died during diapause (or maybe died)
Termination <- Termination[!grepl("dead", Termination$Notes),]

str(Temperature)
Temperature$tme <- as.POSIXct(Temperature$tme, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")

#Functions --------------------------------

#Make an exploratory plot of metabolic rate across temperatures separately for each family
Plot.by.family <- function(Trait, min, max, breaks) {
  Rural <- grid.arrange(
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R1"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R2"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R3"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R4"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R5"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R6"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R7"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R8"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R9"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R14"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R16"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R18"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R19"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & (Pupal.ID == "R32-11" | Pupal.ID == "R32-12" | Pupal.ID == "R32-13" | Pupal.ID == "R32-14")), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & (Pupal.ID == "R32-15" | Pupal.ID == "R32-16" | Pupal.ID == "R32-17" | Pupal.ID == "R32-18")), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Rural" & Family.ID == "R33"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID)
  )
  
  Urban <- grid.arrange(
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U1"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U3"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U4"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U5"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U7"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U11"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U12"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U14"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U15"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U17"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U19"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U21"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID),
    ggplot(subset(Respirometry, Population == "Urban" & Family.ID == "U22"), aes(x = Temperature.factor, y = {{Trait}}, col = Treatment)) +
      geom_point() +
      scale_y_continuous(limits = c(min, max), breaks = seq(min, max, breaks)) +
      theme(legend.position='none', axis.title.x = element_blank(), axis.title.y = element_blank()) +
      facet_grid(Timepoint~Pupal.ID)
  )
  
  return(list(Rural = Rural, Urban = Urban)) 
  
}

#Data exploration respirometry -----------------------

#Make tables to check sample size
#Balanced experimental design
table(Respirometry$Treatment, Respirometry$Population, Respirometry$Timepoint, Respirometry$Temperature)

#R5 and R9 have no pupae in either constant or fluctuating treatment. R5 and R9 are unbalanced between treatments. Otherwise, all families are perfectly balanced.
table(Respirometry$Family.ID, Respirometry$Treatment, Respirometry$Timepoint, Respirometry$Temperature)

#Metabolic rates measured through CO2 and O2 are highly correlated. We use CO2 measurements
plot(Respirometry$MR.CO2, Respirometry$MR.O2)

#Plot metabolic rates across temperature separately for all individuals
Plot.by.family(Trait = MR.CO2, min = 0, max = 15, breaks = 3)

#Late timepoint U1-2 at 12 degrees looks weird. It turns out the valve was left open after flushing. We remove it
Respirometry <- Respirometry[!(Respirometry$Pupal.ID == "U1-2" & Respirometry$Temperature == 12 & Respirometry$Timepoint == "late"),]

#It seems that, especially at the late timepoint, metabolic rate responds to temperature in an exponential way. Do a log transformation.
#Add log transformed metabolic rates
Respirometry$MR.CO2.log <- log10(Respirometry$MR.CO2)
Respirometry$MR.O2.log <- log10(Respirometry$MR.O2)

#O2 and CO2 are still highly correlated but less at lower values
plot(Respirometry$MR.CO2.log, Respirometry$MR.O2.log)

#Plot the log10(MR) separately for all individuals
Plot.by.family(Trait = MR.CO2.log, min = -1.7, max = 1.2, breaks = 0.5)

#Plot all individuals together
ggplot(Respirometry, aes(x = Temperature.factor, y = MR.CO2, col = Treatment, group = Treatment)) +
  geom_quasirandom(width = 0.1, dodge.width = 0.5) +
  theme(axis.title.x = element_blank()) +
  facet_grid(Timepoint~Population)

ggplot(Respirometry, aes(x = Temperature.factor, y = MR.CO2.log, col = Treatment, group = Treatment)) +
  geom_quasirandom(width = 0.1, dodge.width = 0.5) +
  theme(axis.title.x = element_blank()) +
  facet_grid(Timepoint~Population)

#After log10 transformation, there might be an outlier in the rural, fluctuating treatment at the early timepoint. We leave it for now

#We know that metabolic rate can increase with mass, check that
ggscatter(Respirometry, x = "Pupal.mass", y = "MR.CO2",
          add = "reg.line",
          cor.coef = TRUE,
          facet.by = "Timepoint",
          conf.int = FALSE, 
          fullrange = TRUE
)

ggscatter(Respirometry, x = "Pupal.mass", y = "MR.CO2.log",
          add = "reg.line",
          cor.coef = TRUE,
          facet.by = "Timepoint",
          conf.int = FALSE, 
          fullrange = TRUE
)

#There is a weak positive correlation

#Correct for mass by dividing metabolic rate by mass
Respirometry$MR.CO2.MC <- Respirometry$MR.CO2 / Respirometry$Pupal.mass

#Log10
Respirometry$MR.CO2.MC.log <- log10(Respirometry$MR.CO2.MC) 

#Plot individually with and without log transformation
Plot.by.family(Trait = MR.CO2.MC, min = 0, max = 105, breaks = 10)
Plot.by.family(Trait = MR.CO2.MC.log, min = -0.8, max = 2.1, breaks = 0.5)

#Plot all individuals together
ggplot(Respirometry, aes(x = Temperature.factor, y = MR.CO2.MC, col = Treatment, group = Treatment)) +
  geom_quasirandom(width = 0.1, dodge.width = 0.5) +
  theme(axis.title.x = element_blank()) +
  facet_grid(Timepoint~Population)

ggplot(Respirometry, aes(x = Temperature.factor, y = MR.CO2.MC.log, col = Treatment, group = Treatment)) +
  geom_quasirandom(width = 0.1, dodge.width = 0.5) +
  theme(axis.title.x = element_blank()) +
  facet_grid(Timepoint~Population)

#There doesn't seem to be much difference between the mass corrected and non-mass corrected plots

#Final exploratory plots with means 
#Means
Means <- Respirometry %>% group_by(Temperature.factor, Population, Treatment, Timepoint, Group) %>% 
  summarise(Mean.MR.CO2 = mean(MR.CO2),
            Mean.MR.CO2.log = mean(MR.CO2.log))

#Raw MR
ggplot(Means, aes(x = Temperature.factor, y = Mean.MR.CO2, group = Group, col = Treatment, linetype = Population, shape = Population)) +
  geom_quasirandom(data = Respirometry, aes(x = Temperature.factor, y = MR.CO2, group = Group, col = Treatment, shape = Population), alpha = 0.2, width = 0.05, dodge.width = 0.3) +
  geom_point(size = 3) +
  geom_line(linewidth = 1) +
  facet_wrap(~Timepoint) +
  labs(x="Temperature ", y="metabolic rate (ulCO2/h)") +
  theme(axis.title = element_text(size = 16, colour = "black"),
        axis.text = element_text(size = 14, colour = "black"),
        strip.text.x = element_text(size = 16, colour = "black"))

#Log transformed
ggplot(Means, aes(x = Temperature.factor, y = Mean.MR.CO2.log, group = Group, col = Treatment, linetype = Population, shape = Population)) +
  geom_quasirandom(data = Respirometry, aes(x = Temperature.factor, y = MR.CO2.log, group = Group, col = Treatment, shape = Population), alpha = 0.2, width = 0.05, dodge.width = 0.3) +
  geom_point(size = 3) +
  geom_line(linewidth = 1) +
  facet_wrap(~Timepoint) +
  labs(x="Temperature ", y="metabolic rate (log[ulCO2/h])") +
  theme(axis.title = element_text(size = 16, colour = "black"),
        axis.text = element_text(size = 14, colour = "black"),
        strip.text.x = element_text(size = 16, colour = "black"))

#Modeling respirometry ----------------------------

#Set contrasts
type3 <- list(Population = contr.sum, Treatment = contr.sum, Timepoint = contr.sum)

#Standardize continuous variables
Respirometry$Pupal.mass.std <- (Respirometry$Pupal.mass - mean(Respirometry$Pupal.mass)) / sd(Respirometry$Pupal.mass)
Respirometry$Temperature.std <- (Respirometry$Temperature - mean(Respirometry$Temperature)) / sd(Respirometry$Temperature)

#Make a full model with the mass corrected log transformed data and both timepoints included
M1.MR.log <- glmmTMB(MR.CO2.log ~ Temperature * Population * Treatment * Timepoint * Pupal.mass.std + (1|Family.ID/Pupal.ID), data = Respirometry, REML = TRUE, family = "gaussian", contrasts = type3)

#Check residuals vs fitted values
par(mfrow = c(2,1))
E <- resid(M1.MR.log)
F <- fitted(M1.MR.log)

#These look pretty decent
hist(E, xlab = "Residuals", main = "")
plot(F, E)

par(mfrow = c(2,2))
boxplot(E ~ Temperature, data = Respirometry)
boxplot(E ~ Population, data = Respirometry)
boxplot(E ~ Treatment, data = Respirometry)
boxplot(E ~ Timepoint, data = Respirometry)
#Some heteroscedasticity with timepoint and temperature, but it's not terrible

#Calculate model predictions and scaled residuals to test the model performance
simulationOutput <- simulateResiduals(fittedModel = M1.MR.log, plot = FALSE, n = 1000)

#Plot the qq-plot, residuals vs fitted values, dispersion test and outliers
plot(simulationOutput)
testResiduals(simulationOutput)
#The residuals look fine but qqplot is not the best

#Plot the residuals vs the covariates
par(mfrow = c(2,2))
plotResiduals(simulationOutput, Respirometry$Temperature.factor)
plotResiduals(simulationOutput, Respirometry$Population)
plotResiduals(simulationOutput, Respirometry$Treatment)
plotResiduals(simulationOutput, Respirometry$Timepoint)
#Residuals for timepoint are not the best, but it doesn't look too bad overall

car::Anova(M1.MR.log, type = 3)

#Create a reference grid
Ref.grid <- ref_grid(M1.MR.log, at = list(Temperature = c(0, 6, 12, 18)))

#Create emmeans
Tukey <- emmeans(Ref.grid, pairwise ~ Timepoint * Population * Treatment * Temperature, level = 0.95)

#Convert into normal dataframe
Means <- as.data.frame(Tukey$emmeans)

#Add grouping variable
Means$Group <- paste(Means$Treatment, Means$Population, sep = "_")

#Plot
MR <- ggplot(Means, aes(Temperature, emmean, group = Group, col = Population, fill = Population, linetype = Treatment, shape = Treatment)) +
  geom_quasirandom(Respirometry, mapping = aes(x = Temperature, y = MR.CO2.log, group = Group), alpha = 0.3, width = 0.1, dodge.width = 0.7, size = 3) +
  geom_line(linewidth = 1.5) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0, linewidth = 1, linetype = 1, show.legend = FALSE) +
  geom_point(size = 4, col = "white") +
  scale_fill_manual(values = c("seagreen4", "mediumpurple")) +
  scale_color_manual(values = c("seagreen4", "mediumpurple")) +
  scale_shape_manual(values = c(21, 24)) +
  labs(x = expression(paste("Temperature ("*degree*"C)")), y = expression(paste("log"["10"]~"[Metabolic rate] (\u00b5g CO "[2]~"/hour)"))) +
  scale_y_continuous(limits = c(-1.62, 1.62), breaks=seq(-1.5, 1.5, 0.5)) +
  scale_x_continuous(limits = c(-1, 19), breaks = seq(0, 18, 6)) +
  facet_wrap(~Timepoint, labeller = as_labeller(c(early = "Diapause (early timepoint)", late = "Post-diapause (late timepoint)"))) +
  theme(legend.title = element_blank())

MR

#Energetic modeling -----------------------

#Make a simple linear model with temperature to get the coefficients
MR.simple <- lm(MR.CO2.log ~ Temperature, data = Respirometry)

#Create a model that calculates the slope and intercept for all temperature treatments and both timepoints. Population is not included because it was not significant
nls <- gnls(MR.CO2.log ~ a * Temperature + b, data = Respirometry, #define a linear function
            start = list(a = rep(coef(MR.simple[2]), 4), b = rep(coef(MR.simple[1]), 4)), #take the coefficients from the simple linear model (log(MR) ~ temperature) as a starting point
            params=list(a ~ Treatment * Timepoint, b ~ Treatment * Timepoint)) #calculate for each treatment and timepoint

coef(nls)#these values will be what we use for the model to turn microclimate data into vco2 estimates, they give how much co2 (mlCO2/mg/hr?) at a temperature

#Calculate curves from the coefficients:
#Early, constant = 0.05347 * Temperature - 0.5646
#Early, fluctuating = 0.04915 * Temperature - 0.5216

#Late, constant = 0.07787 * Temperature - 0.5311
#Late, fluctuating = 0.08336 * Temperature - 0.6396 

#Calculate metabolic rates using the diapause (i.e. early timepoint) curves for the period between 1 September - 31 December
Temperature.early <- subset(Temperature, format(tme, "%Y") %in% "2024")
Temperature.late <- subset(Temperature, format(tme, "%Y") %in% "2025")

#Calculate energy use for the early timepoint. First, back-transform by using exp(10). Then use the equations to get total CO2 produced in uL. Divide by 1000 to go from uL to mL and divide by 1400 to convert to lipid use
Temperature.early$MR.constant.Tanskarla <- (((10^(0.05347 * Temperature.early$Tanskarla - 0.5646))/1000)/1400)
Temperature.early$MR.fluctuating.Tanskarla <- (((10^(0.04915 * Temperature.early$Tanskarla - 0.5216))/1000)/1400)
Temperature.early$MR.constant.Vols <- (((10^(0.05347 * Temperature.early$Vols - 0.5646))/1000)/1400)
Temperature.early$MR.fluctuating.Vols <- (((10^(0.04915 * Temperature.early$Vols - 0.5216))/1000)/1400)
Temperature.early$MR.constant.Haapajarvi <- (((10^(0.05347 * Temperature.early$Haapajarvi - 0.5646))/1000)/1400)
Temperature.early$MR.fluctuating.Haapajarvi <- (((10^(0.04915 * Temperature.early$Haapajarvi - 0.5216))/1000)/1400)

#Calculate CO2 produced for the late timepoint. Back-transform by using exp(10). Divide by 1000 to go from uL to mL
Temperature.late$MR.constant.Tanskarla <- (((10^(0.07787 * Temperature.late$Tanskarla - 0.5311))/1000)/1400)
Temperature.late$MR.fluctuating.Tanskarla <- (((10^(0.08336 * Temperature.late$Tanskarla - 0.6396))/1000)/1400)
Temperature.late$MR.constant.Vols <- (((10^(0.07787 * Temperature.late$Vols - 0.5311))/1000)/1400)
Temperature.late$MR.fluctuating.Vols <- (((10^(0.08336 * Temperature.late$Vols - 0.6396))/1000)/1400)
Temperature.late$MR.constant.Haapajarvi <- (((10^(0.07787 * Temperature.late$Haapajarvi - 0.5311))/1000)/1400)
Temperature.late$MR.fluctuating.Haapajarvi <- (((10^(0.08336 * Temperature.late$Haapajarvi - 0.6396))/1000)/1400)

#Merge the datasets back together
Temperature <- rbind(Temperature.early, Temperature.late)

#Get the cumulative sum per timepoint. First initialise the columns
Temperature$MR.constant.Tanskarla.cumsum <- NA
Temperature$MR.constant.Vols.cumsum <- NA
Temperature$MR.constant.Haapajarvi.cumsum <- NA

Temperature$MR.fluctuating.Tanskarla.cumsum <- NA
Temperature$MR.fluctuating.Vols.cumsum <- NA
Temperature$MR.fluctuating.Haapajarvi.cumsum <- NA

#Enter the first value at timepoint 1
Temperature$MR.constant.Tanskarla.cumsum[1] <- Temperature$MR.constant.Tanskarla[1]
Temperature$MR.constant.Vols.cumsum[1] <- Temperature$MR.constant.Vols[1]
Temperature$MR.constant.Haapajarvi.cumsum[1] <- Temperature$MR.constant.Haapajarvi[1]

Temperature$MR.fluctuating.Tanskarla.cumsum[1] <- Temperature$MR.fluctuating.Tanskarla[1]
Temperature$MR.fluctuating.Vols.cumsum[1] <- Temperature$MR.fluctuating.Vols[1]
Temperature$MR.fluctuating.Haapajarvi.cumsum[1] <- Temperature$MR.fluctuating.Haapajarvi[1]

i = 2
for(i in i:nrow(Temperature)) {
  Temperature$MR.constant.Tanskarla.cumsum[i] <- Temperature$MR.constant.Tanskarla.cumsum[i-1] + Temperature$MR.constant.Tanskarla[i]
  Temperature$MR.constant.Vols.cumsum[i] <- Temperature$MR.constant.Vols.cumsum[i-1] + Temperature$MR.constant.Vols[i]
  Temperature$MR.constant.Haapajarvi.cumsum[i] <- Temperature$MR.constant.Haapajarvi.cumsum[i-1] + Temperature$MR.constant.Haapajarvi[i]
  
  Temperature$MR.fluctuating.Tanskarla.cumsum[i] <- Temperature$MR.fluctuating.Tanskarla.cumsum[i-1] + Temperature$MR.fluctuating.Tanskarla[i]
  Temperature$MR.fluctuating.Vols.cumsum[i] <- Temperature$MR.fluctuating.Vols.cumsum[i-1] + Temperature$MR.fluctuating.Vols[i]
  Temperature$MR.fluctuating.Haapajarvi.cumsum[i] <- Temperature$MR.fluctuating.Haapajarvi.cumsum[i-1] + Temperature$MR.fluctuating.Haapajarvi[i]
  
  i = i + 1
}

#From wide to long
Temperature <- Temperature %>% pivot_longer(cols = MR.constant.Tanskarla.cumsum:MR.fluctuating.Haapajarvi.cumsum,
                                            names_to = "Group",
                                            values_to = "Lipids") %>%
  separate(Group, into = c("MR", "Treatment", "Site", "Cumsum"), sep = "\\.") 

#Plot
ggplot(Temperature, aes(x = tme, y = Lipids, col = Treatment)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("mediumpurple", "seagreen4")) +
  facet_wrap(~Site)



ggplot(Means, aes(Temperature, emmean, group = Group, col = Treatment, fill = Treatment, linetype = Population, shape = Population)) +
  geom_quasirandom(Respirometry, mapping = aes(x = Temperature, y = MR.CO2.log, group = Group), alpha = 0.3, width = 0.1, dodge.width = 0.7, size = 2) +
  geom_line(linewidth = 1) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0, linewidth = 0.75, linetype = 1, show.legend = FALSE) +
  geom_point(size = 3, col = "white") +
  scale_fill_manual(values = c("mediumpurple", "seagreen4")) +
  scale_color_manual(values = c("mediumpurple", "seagreen4")) +
  scale_shape_manual(values = c(21, 24)) +
  labs(x = expression(paste("Temperature ("*degree*"C)")), y = expression(paste("log"["10"]~"[Metabolic rate] (\u00b5g CO "[2]~"/hour)"))) +
  scale_y_continuous(limits = c(-1.62, 2.02), breaks=seq(-1.5, 2, 0.5)) +
  scale_x_continuous(limits = c(-1, 19), breaks = seq(0, 18, 6)) +
  facet_wrap(~Timepoint, labeller = as_labeller(c(early = "Diapause (early timepoint)", late = "Post-diapause (late timepoint)"))) +
  theme(legend.title = element_blank())

#Data exploration termination --------------------

Termination <- Termination %>% mutate(Days = replace(Days, Days == 123, 120))

Termination.counts <- Termination %>% group_by(Population, Treatment, Group, Days, Eclosed) %>% summarise(Count = n())

ggplot(Termination.counts, aes(x = factor(Days), y = Count, fill = Eclosed)) + 
  geom_bar(stat = "identity", position = "fill") +
  facet_grid(Population ~ Treatment)

#Termination analysis --------------

#Set contrasts
type3 <- list(Population = contr.sum, Treatment = contr.sum)

#Full model diapause instar
M1.Termination <- glmmTMB(Eclosed ~ Days * Population * Treatment + (1|Family.ID), data = Termination, family = "binomial", REML = TRUE, contrasts = type3)

#Calculate model predictions and scaled residuals to test the model performance
simulationOutput <- simulateResiduals(fittedModel = M1.Termination, plot = TRUE, n = 1000)

#Plot the qq-plot, residuals vs fitted values, dispersion test and outliers
plot(simulationOutput)
testResiduals(simulationOutput)

#Plot the residuals vs the covariates
par(mfrow = c(2,2))
plotResiduals(simulationOutput, factor(Termination$Days))
plotResiduals(simulationOutput, Termination$Population)
plotResiduals(simulationOutput, Termination$Treatment)
#Looks fine

#Do an Anova to see which covariates influence development time
car::Anova(M1.Termination, type = 3)

#Create a reference grid
Ref.grid <- ref_grid(M1.Termination, at = list(Days = seq(40, 200, 5)))

#Create emmeans
Means <- emmeans(Ref.grid, pairwise ~ Days * Population * Treatment, level = 0.95, type = "response")

#Convert into normal dataframe
Means <- as.data.frame(Means$emmeans)

#Add grouping variable
Means$Group <- paste(Means$Population, Means$Treatment, sep = "_")

#Calculate proportions from raw data. First, we have to convert to wide
Termination.prop <- Termination.counts %>% pivot_wider(names_from = Eclosed, values_from = Count)

Termination.prop$Proportion <- Termination.prop$yes / (Termination.prop$no + Termination.prop$yes)

#Plot
ggplot(data = Means, aes(Days, prob, group = Group, col = Population, fill = Population, linetype = Treatment)) +
  geom_point(data = Termination.prop, aes(Days, Proportion, shape = Treatment), size = 4, alpha = 0.7, col = "white") +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = asymp.LCL, ymax = asymp.UCL), alpha = 0.1, col = "white") +
  scale_y_continuous(limits = c(0, 1), breaks=seq(0, 1, 0.2)) +
  scale_fill_manual(values = c("mediumpurple", "seagreen4")) +
  scale_color_manual(values = c("mediumpurple", "seagreen4")) +
  scale_shape_manual(values = c(21, 24)) +
  labs(x = expression(paste("Days in overwintering treatment")), y = expression(paste("Eclosion probability"))) +
  scale_x_continuous(limits = c(40, 200), breaks = seq(40, 200, 20))
  facet_wrap(~Treatment)
  
Ref.grid <- ref_grid(M1.Termination, at = list(Days = c(60, 90, 120, 150, 180)))

#Create emmeans
Tukey <- emmeans(Ref.grid, pairwise ~ Days * Population * Treatment, level = 0.95, type = "response")

#Convert into normal dataframe
Tukey <- as.data.frame(Tukey[["contrasts"]])

# --------------------------

Termination$Weight.reduction <- 1 - (Termination$Pupal.mass.after / Termination$Pupal.mass.before)

#Remove ones that didn't eclose
Termination <- Termination[!is.na(Termination$Eclosion.date),]

Termination <- as.data.frame(subset(Termination, Weight.reduction < 0.10))

#Set contrasts
type3 <- list(Population = contr.sum, Treatment = contr.sum)

#Make a full model with the mass corrected log transformed data and both timepoints included
M1.mass <- glmmTMB(Weight.reduction ~ Population * Treatment + (1|Family.ID), data = Termination, REML = TRUE, family = beta_family(), contrasts = type3)

#Calculate model predictions and scaled residuals to test the model performance
simulationOutput <- simulateResiduals(fittedModel = M1.mass, plot = FALSE, n = 1000)

#Plot the qq-plot, residuals vs fitted values, dispersion test and outliers
plot(simulationOutput)
testResiduals(simulationOutput)
#The residuals look fine but qqplot is not the best

#Plot the residuals vs the covariates
par(mfrow = c(2,2))
plotResiduals(simulationOutput, Termination$Population)
plotResiduals(simulationOutput, Termination$Treatment)
#Residuals for timepoint are not the best, but it doesn't look too bad overall

car::Anova(M1.mass, type = 3)

#Create emmeans
Means <- emmeans(M1.mass, pairwise ~ Population * Treatment, level = 0.95, type = "response")

#Convert into normal dataframe
Means <- as.data.frame(Means$emmeans)

#Add grouping variable
Means$Group <- paste(Means$Population, Means$Treatment, sep = "_")


ggplot(data = Termination, aes(x = Population, y = Weight.reduction, fill = Treatment, group = Group, col = Treatment, shape = Population)) +
  geom_violin(alpha = 0.5, col = "black") +
  geom_quasirandom(dodge.width = 0.9) +
  geom_point(data = Means, mapping = aes(x = Population, y = response, group = Group, shape = Population), position = position_dodge(0.9), col = "black", fill = "black", size = 3) +
  scale_y_continuous(limits = c(0, 0.12), breaks=seq(0, 0.12, 0.02)) +
  scale_shape_manual(values = c(21, 24)) +
  labs(x = expression(paste("Population")), y = expression(paste("Percent weight reduction"))) +
  scale_fill_manual(values = c("mediumpurple", "seagreen4")) +
  scale_color_manual(values = c("mediumpurple", "seagreen4"))

#----------------------------