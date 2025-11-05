# Kira Pond
# Regression Portfolio Code
# M349R 

#Load libraries:
library(Stat2Data)
library(MASS)
library(carData)

#Read data:
swim = read.csv("regressiondatafinal.csv")

#Establish variable names for response and potential predictor variables:
fiftytime = swim$Race.Time # response
reaction = swim$Reaction.Time
height = swim$Height
age = swim$Age
lane = swim$Lane.Count.From.Center
hundred = swim$Best.100.Freestyle.Time
olympian = swim$Prior.Olympic.Experience

#Model selection:
fullfiftymodel = lm(fiftytime~reaction+height+age+lane+hundred+olympian) #Includes all predictors.
summary(fullfiftymodel)
fiftymodel = stepAIC(fullfiftymodel, direction = "both")
summary(fiftymodel) # Only utilizes reaction time, height, and hundred time; eliminates other predictors.

#Assess fit:
interactionmodel1 = lm(fiftytime~reaction+height+hundred+reaction*height)
interactionmodel2 = lm(fiftytime~reaction+height+hundred+reaction*hundred)
interactionmodel3 = lm(fiftytime~reaction+height+hundred+height*hundred)

summary(interactionmodel1)
summary(interactionmodel2)
summary(interactionmodel3)

vif(fiftymodel)
#Check Conditions of Model:

#Linearity Condition Check for each Predictor:
plot(reaction, fiftytime)
cor(reaction,fiftytime)

plot(height, fiftytime)
cor(height, fiftytime)

plot(hundred, fiftytime)
cor(hundred, fiftytime)

#Normality and Constant Variance of Residuals Conditions Check:
plot(fiftymodel)
hist(fiftymodel$residuals)
#Each swimmer and their time is independent of another.


#Prediction:
newswimmer = data.frame(reaction = 0.65, height = 59.5, hundred = 69.72)
# ^ My actual reaction time, height, and hundred time at a meet in high school, 
# but I fear I do not fall into the population of elite male swimmers, so let's 
# just pretend an elite male swimmer is five feet tall and also swims that slow LOL.
predict.lm(fiftymodel, newswimmer, interval = "prediction", level = 0.95)
# Dang my actual 50 time was 31.79 RIP.
