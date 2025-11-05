getwd()
setwd("/Users/kirapond/Documents/Applied Regression")
swim = read.csv("regressiondatafinal.csv")
View(swim)

fiftytime = swim$Race.Time
reaction = swim$Reaction.Time
height = swim$Height
age = swim$Age
lane = swim$Lane.Count.From.Center
hundred = swim$Best.100.Freestyle.Time
olympian = swim$Prior.Olympic.Experience

# Model fifty time with reaction time, height, age, 
# number of lanes from center of pool, personal best 100 m freestyle time,
# and prior olympic experience

fiftymodel= lm(fiftytime~reaction+height+age+lane+hundred+olympian)
summary(fiftymodel)

# Model fifty time with the significant predictors: reaction time, height,
# personal best 100 m freestyle time
betterfifty = lm(fiftytime~reaction+height+hundred)
summary(betterfifty)

#Check Conditions of the Model:

plot(betterfifty) # includes residuals plot, QQ plot, Scale-Location plot, and
# Residuals vs Leverage Plot
hist(betterfifty$residuals) # checking normality (in addition to the above QQ plot)

#Still need to check the linearity of each predictor: 

#Conditions Check Reaction Time:
plot(reaction, fiftytime) 
reactionmodel= lm(fiftytime~reaction)
summary(reactionmodel)
hist(reactionmodel$residuals)
plot(reactionmodel$fitted.values, reactionmodel$residuals)

#Conditions Check Height:
plot(height, fiftytime)
heightmodel = lm(fiftytime~height)
summary(heightmodel)
hist(heightmodel$residuals)
plot(heightmodel$fitted.values, heightmodel$residuals)

#Conditions Check Hundred Time:
plot(hundred, fiftytime)
hundredmodel = lm(fiftytime~hundred)
summary(hundredmodel)
hist(hundredmodel$residuals)
plot(hundredmodel$fitted.values, hundredmodel$residuals)

# Summary Stats for Our Model:
summary(betterfifty)

# Confidence Interval


