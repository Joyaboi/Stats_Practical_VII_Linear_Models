####Part A: Moonlight and Running Speed####

#####A1. Import Data#####

RunData <- read.csv("RunningData.csv")
summary(RunData)

#####A2. What is the response variable? What are the predictors? What data type are each of them?#####

#Response = Time
class(RunData$Time)
#numeric

#Predictors = Species & Moonlight
class(RunData$Species)
#Character
class(RunData$Moonlight)
#Numeric

#####A3. What are you trying to find out with these data? What is the research question and which outputs do you expect to get to answer it?#####

#Are humans faster than zombies or werewolves?
#Compare the speed of humans v. zombies and humans v. warewolves

#To make a decision about where should you run?
#See if humans are faster than either and if not, take the spider route

#####A4. Now plot the data to check what the raw data looks like.#####
par(mfrow = c(3,1))

humans <- subset(RunData, Species=="human")
plot(humans$Moonlight, humans$Time)

zombies <- subset(RunData, Species=="zombie")
plot(zombies$Moonlight, zombies$Time)

werewolves <- subset(RunData, Species=="werewolf")
plot(werewolves$Moonlight, werewolves$Time)

#####A5. Describe the plots, at first glance, do these data seem suitable for a linear model? #####

#All of these plots look suitable for a linear model. The response is continuous, a function of multiple predictors.

#####A6. Based on just the plots at the moment, would you feel confident that you could outrun either the zombies or the werewolves? Opinion#####

#I think I could outrun a werewolf when moonlight is high or a zombie generally.

#####A7. Write out the model you expect to fit here in words, how many effects? Do you expect an interaction?#####

# Response(Time) = Intercept + (slope1*Species)+(slope2*Moonlight)
#I do expect an interaction with moonlight but it seems like we're not including that right now

#####A8. Run a multiple predictor model in R (with no interaction for now) using the lm() function and look at the output using summary() and confint().#####

RunModel <- lm(Time ~ Species, data = RunData)
summary(RunModel)
confint(RunModel)

#####A9. Check the model meets the assumptions of a linear model using diagnostic plots. #####

# Linearity of Parameters? Yeah, looks linear

# Independence? Yeah good study

#Homogeneity of Variance
par(mfrow = c(1,1))
plot(RunModel, which = 1)
#It's consistent

#Normality of Residuals
plot(RunModel, which=2)
#Yup looks good

#####A10. Interpret the output of your linear model.#####
#Zombies and werewolves both take longer to run 100m than humans
#These effects are statistically significant
#I would run through zombie land and werewolf ave

####Part B: Interactions####

#####B1. Now run a linear model with an interaction between Species and Moonlight#####
IRunModel <- lm(Time ~Species*Moonlight, data = RunData)

#####B2. Check the model assumptions again. Are they met?
par(mfrow = c(1,2))
# Linearity of Parameters? Yeah, looks linear

# Independence? Yeah good study

#Homogeneity of Variance
plot(IRunModel, which = 1)
#It's consistent

#Normality of Residuals
plot(IRunModel, which=2)
#Yup looks good

#####B3. Plot the results#####

plot(Time ~ Moonlight, data = RunData, pch = 16)

# To plot the lines, we will use predict
# First need to create our new data for different values of moonlight for 
# the different species. 
newdata <- data.frame(Moonlight = rep(seq(min(RunData$Moonlight),
                                          # line above starts sequence from min
                                          max(RunData$Moonlight),
                                          # goes to max
                                          length.out = 10), 3),
                      # 10 numbers from min to max and 
                      # repeated 3 times
                      Species = rep(unique(RunData$Species),
                                    # above takes the levels of species
                                    each = 10)) # and repeats each 10 times
# finish with a dataframe with a sequence of moonlight values for each species

predictions <- predict(IRunModel, newdata = newdata, interval = "confidence")

# Generated predictions, now can add line and polygon to plot
# Do one for each species
# E.g. human use [row, column] index brackets and select entries 1:10 as that 
# was for humans
polygon(x = c(newdata$Moonlight[1:10],
              newdata$Moonlight[10:1]), # reverse order to make a bottom line
        y = c(predictions[1:10,3], # column 3 = upper CI
              predictions[1:10,2]), # column 2 = lower CI
        col = "grey", density = 100)
# Then add a line
# E.g. human
lines(x = newdata$Moonlight[1:10],
      y = predictions[1:10,1]) # column 1 = fit

#####B4. Interpret, the results of this interaction model. Use summary and confint to help you. #####

summary(IRunModel)
confint(IRunModel)

#Moonlight makes wolves faster, but has minimal effect on zombies

#####B5.  Based on the results from the interaction and knowing that the moon is currently a half moon heading to full (SI unit = 1.5), would you choose to stay, run through Zombie Land, run through Werewolf Avenue, or try the spiders? Why?#####

#I would run through zombie land for sure. The're slower than humans regardless of moonlight

####Part C: Spiders####

#####C1. Import the data and Run a model (no interactions this time) to find out if either species or sex have an influence on spider web width.#####
SpiData <- read.csv("SpiderData.csv", stringsAsFactors = TRUE)
head(SpiData)

SpiModel <- lm(WebWidth ~ Species + Sex, data = SpiData)

#####C2. Check your model meets the assumptions of a linear model. Then look at the summary and plot the raw data.#####
par(mfrow = c(1,2))
# Linearity of Parameters? Yeah, looks linear

# Independence? Yeah good study

#Homogeneity of Variance
plot(SpiModel, which = 1)
#It's consistent

#Normality of Residuals
plot(SpiModel, which=2)
#Yup looks good

summary(SpiModel)
plot(SpiModel)


#####C3. Calculate the confidence interval for each beta estimate using the code below. Then run confint(), do these match up?#####
qt(p = 0.05/2, 26, lower.tail = FALSE)
confint(SpiModel)