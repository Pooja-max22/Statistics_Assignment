data<-read.csv(file.choose())

#Structure of the data
str(data)
#Summary of the data
summary(data)

#To know the data, plots of each variable

plot(data)
plot(data$Age)
plot(data$Weight)
plot(data$Height)
plot(data$DailyCalories)
plot(data$Fat)
plot(data$Protein)
plot(data$Carbohydrate)
plot(data$Sugar)
plot(data$Fiber)
plot(data$Cholesterol)
plot(data$HealthScore)

# Conversion of character to factor
data$Gender<-as.factor(data$Gender)


hist(data$Age, main="histogram of Age", xlab ="Age")
hist(data$Weight, main="histogram of Weight", xlab ="Weight")
hist(data$Height, main="histogram of Height", xlab ="Height")
hist(data$DailyCalories, main="histogram of DailyCalories", xlab = "DailyCalories")
hist(data$Fat, main="histogram of Fat", xlab ="Fat")
hist(data$Protein, main="histogram of Protein", xlab ="Protein")
hist(data$Carbohydrate, main="histogram of Carbohydrate", xlab ="Carbohydrate")
hist(data$Sugar, main="histogram of Sugar", xlab ="Sugar")
hist(data$Fiber, main="histogram of Fiber", xlab ="Fiber")
hist(data$Cholesterol, main="histogram of Cholesterol", xlab ="Cholesterol")
hist(data$HealthScore, main="histogram of HealthScore", xlab ="HealthScore")

#Plot of variables of interest (Healthscore against age, weight, dailyCalories, Protein, Cholesterol, Sugar, Fiber)
plot(HealthScore ~ Age, data, main="HealthScore vs Age")
abline(lm(HealthScore ~ Age, data))


plot(HealthScore ~ DailyCalories, data, main="HealthScore vs DailyCalories")
abline(lm(HealthScore ~ DailyCalories, data))



plot(HealthScore ~ Weight, data, main="HealthScore vs Weight")
abline(lm(HealthScore ~ Weight, data))


plot(HealthScore ~ Sugar, data, main="HealthScore vs Sugar")
abline(lm(HealthScore ~ Sugar, data))


plot(HealthScore ~ Protein, data, main="HealthScore vs Protein")
abline(lm(HealthScore ~ Protein, data))



plot(HealthScore ~ Fiber, data, main="HealthScore vs Fiber")
abline(lm(HealthScore ~ Fiber, data))


## The "main effects" GLM ##
model1 <- glm (HealthScore ~ 
                 #Weight 
               + #DailyCalories
               + #Protein 
                 + #Sugar 
               + #Cholesterol 
                 + Fiber, 
               family = gaussian(link=identity), # Normal distribution, identity link
               na.action = na.exclude,          # Handle missing values
               data = data)

#Model Validation check
plot(model1) 
AIC(model1)
summary.lm(model1)

#Investigating the model
drop1(model1, test = "F") 
summary (model1)          
summary.lm (model1)       
plot(model1)

#Visualise the model
plot(data$HealthScore~data$Fiber , 
     ylab="HealthScore", xlab="Fiber", las=2)

