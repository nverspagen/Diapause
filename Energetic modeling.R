
#Setup------------------------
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
library(lubridate)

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
Temperature <- read.csv("Modeled_Temperature_Data.csv", header = T, stringsAsFactors = TRUE) #Some missing values from the temperature data were manually corrected to the average of the previous and next temperature. If multiple were missing in a row, the previously and next known values were used.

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

str(Temperature)
Temperature$DateTime <- as.POSIXct(Temperature$DateTime, format = "%d/%m/%Y %H:%M", tz = "UTC")

#Respirometry
#Remove the empty control syringes
Respirometry <- Respirometry[!is.na(Respirometry$Population),]

#Remove one sample where the measurement went wrong and no MR could be calculated
Respirometry <- Respirometry[!is.na(Respirometry$MR.CO2),]

#Add Temperature as a factor
Respirometry$Temperature.factor <- as.factor(Respirometry$Temperature)

#Late timepoint U1-2 at 12 degrees, valve was left open after flushing. We remove it
Respirometry <- Respirometry[!(Respirometry$Pupal.ID == "U1-2" & Respirometry$Temperature == 12 & Respirometry$Timepoint == "late"),]

#Log transform
Respirometry$MR.CO2.log <- log10(Respirometry$MR.CO2)

#Standardize continuous variables
Respirometry$Pupal.mass.std <- (Respirometry$Pupal.mass - mean(Respirometry$Pupal.mass)) / sd(Respirometry$Pupal.mass)
Respirometry$Temperature.std <- (Respirometry$Temperature - mean(Respirometry$Temperature)) / sd(Respirometry$Temperature)

#Metabolic rate analysis ---------------------------

#Make a full model with the log transformed data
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

#Energetic modeling -----------------------------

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

#Subset temperature data to be used with early curve (Sep-Dec) or late curve (Jan-Dec)
Temperature.early <- Temperature %>% filter(month(DateTime) %in% c(9:12))
Temperature.late <- Temperature %>% filter(month(DateTime) %in% c(1:4))

#Calculate energy use for the early timepoint. First, back-transform by using exp(10). Then use the equations to get total CO2 produced in uL. Divide by 1000 to go from uL to mL and divide by 1400 to convert to lipid use
Temperature.early$MR.constant <- (((10^(0.05347 * Temperature.early$Temperature - 0.5646))/1000)/1400)
Temperature.early$MR.fluctuating<- (((10^(0.04915 * Temperature.early$Temperature - 0.5216))/1000)/1400)

#Calculate energy use for the late timepoint. First, back-transform by using exp(10). Then use the equations to get total CO2 produced in uL. Divide by 1000 to go from uL to mL and divide by 1400 to convert to lipid use
Temperature.late$MR.constant <- (((10^(0.07787 * Temperature.late$Temperature - 0.5311))/1000)/1400)
Temperature.late$MR.fluctuating <- (((10^(0.08336 * Temperature.late$Temperature - 0.6396))/1000)/1400)

#Merge the datasets back together
Temperature <- rbind(Temperature.early, Temperature.late)

#Get the cumulative sum per timepoint for each winter and site
Temperature <- Temperature %>%
  group_by(Site, Winter) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(
    MR.constant.cumsum    = cumsum(MR.constant),
    MR.fluctuating.cumsum = cumsum(MR.fluctuating),
    DummyYear = if_else(month(DateTime) %in% 9:12, 2000, 2001),
    DOY_time = make_datetime(
      year  = DummyYear,
      month = month(DateTime),
      day   = day(DateTime),
      hour  = hour(DateTime),
      min   = minute(DateTime),
      sec   = second(DateTime)
    )
  ) %>%
  ungroup() %>%
  select(DateTime, DOY_time, Site, Winter, Population,
         MR.constant.cumsum, MR.fluctuating.cumsum) %>%
  pivot_longer(
    cols = c(MR.constant.cumsum, MR.fluctuating.cumsum),
    names_to = "Treatment",
    values_to = "Lipids"
  ) %>%
  mutate(
    Treatment = ifelse(grepl("constant", Treatment), "Constant", "Fluctuating")
  )

#Plot
ggplot(Temperature, aes(x = DOY_time, y = Lipids, col = Site, group = interaction(Treatment, Site), linetype = Treatment)) +
  geom_line(linewidth = 1) +
  #scale_color_manual(values = c("seagreen4", "mediumpurple")) +
  facet_grid(Population ~ Winter)

#Take a subset of dates every 2 weeks
Timepoints.winter1 <- timegrid(as.POSIXct("2021-09-01 12:00:00", tz = "UTC"),
                               as.POSIXct("2022-04-30 12:00:00", tz = "UTC"),
                               "2 weeks",
                               exclude.weekends = TRUE, holidays = NULL)
Timepoints.winter1 <- data.frame(DateTime = Timepoints.winter1,
                                 Week = seq(18))
Timepoints.winter2 <- timegrid(as.POSIXct("2022-09-01 12:00:00", tz = "UTC"),
                               as.POSIXct("2023-04-30 12:00:00", tz = "UTC"),
                               "2 weeks",
                               exclude.weekends = TRUE, holidays = NULL)
Timepoints.winter2 <- data.frame(DateTime = Timepoints.winter2,
                                 Week = seq(18))
Timepoints.winter3 <- timegrid(as.POSIXct("2023-09-01 12:00:00", tz = "UTC"),
                               as.POSIXct("2024-04-30 12:00:00", tz = "UTC"),
                               "2 weeks",
                               exclude.weekends = TRUE, holidays = NULL)
Timepoints.winter3 <- data.frame(DateTime = Timepoints.winter3,
                                 Week = seq(18))
Timepoints.winter4 <- timegrid(as.POSIXct("2024-09-02 12:00:00", tz = "UTC"),
                               as.POSIXct("2025-04-30 12:00:00", tz = "UTC"),
                               "2 weeks",
                               exclude.weekends = TRUE, holidays = NULL)
Timepoints.winter4 <- Timepoints.winter4 - (24*60*60)
Timepoints.winter4 <- data.frame(DateTime = Timepoints.winter4,
                                 Week = seq(18))

Timepoints <- rbind(Timepoints.winter1, Timepoints.winter2, Timepoints.winter3, Timepoints.winter4)

Temperature_Subset <- merge(Timepoints, Temperature)

df_rate <- Temperature_Subset %>%
  arrange(Site, Winter, Treatment, Week) %>%  # ensure correct order
  group_by(Site, Winter, Treatment) %>%
  mutate(
    lipid_rate = (Lipids - lag(Lipids)) / 14   # difference / 14 days
  ) %>%
  ungroup()

ggplot(subset(Temperature_Subset, Treatment == "Constant"), aes(x = Winter, y = Lipids, col = Population, group = Population)) +
  geom_point(position = position_dodge(0.5)) +
  scale_color_manual(values = c("seagreen4", "mediumpurple")) +
  facet_wrap(~ Week, scales = "free")

ggplot(subset(df_rate, Treatment == "Fluctuating"), aes(x = Winter, y = lipid_rate, col = Population, group = Population)) +
  geom_point(position = position_dodge(0.5)) +
  scale_color_manual(values = c("seagreen4", "mediumpurple")) +
  facet_wrap(~ Week, scales = "free")

