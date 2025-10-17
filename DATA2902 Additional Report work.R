# Load the necessary Libraries 
library(tidyverse)
library(table1)
library(gridExtra)
library(ggfortify)
library(mplot)
library(caret)
library(corrplot)
library(car)
library(leaps)

#Set the Seed for Randomisation
set.seed(202406)

#Load in the Data and select the relevant variables
data.raw = read.table("student-mat.csv",sep=";",header=TRUE)
factorcols = setdiff(colnames(data.raw),c('age','G1','G2','G3','absences')) #Get all the columns to be turned into factors
data.school = data.raw %>% mutate_at(factorcols, as.factor)
cols.non_predict = c('G1','G2')
cols.predict = c('G3','school','address','traveltime','studytime','paid','activities','internet','romantic','famrel','goout','health','absences','freetime')
data.school = select(data.school, all_of(cols.predict)) # Remove all the variables we decided against using.
data.school = data.school[data.school$G3 != 0,]

ggplot(data.school)+
  aes(x=G3)+
  geom_histogram(binwidth=1)+
  theme_bw()+
  labs(x='Final Mark', y='Frequency')

#barplot(table(x),xlab='Marks G3',ylab='Frequency')

# Basic Models
model.full = lm(G3 ~., data = data.school)
model.empty = lm(G3~1,data = data.school)

# Step Models - AIC

model.step_back_aic = step(model.full,
                           direction = "backward",
                           k = 2,
                           trace = FALSE)

model.step_forward_aic = step(model.empty,
                              scope = list(lower = model.empty, upper = model.full),
                              direction = "forward",
                              k = 2,
                              trace = FALSE)

model.step_both_aic = step(model.full,
                              direction = "both",
                              k = 2,
                              trace = FALSE)

# Step Models - BIC

model.step_back_bic = step(model.full,
                           direction = "backward",
                           k = log(395),
                           trace = FALSE)

model.step_forward_bic = step(model.empty,
                              scope = list(lower = model.empty, upper = model.full),
                              direction = "forward",
                              k = log(395),
                              trace = FALSE)

model.step_both_bic = step(model.full,
                           direction = "both",
                           k = log(395),
                           trace = FALSE)

#Note - All Step Models AIC produced the same model, All Step Models BIC produced the same model

# Additional Models
x = select(data.school, -G3)
y = data.school$G3
model.exhaustive = regsubsets(G3~.,data=data.school, nvmax=13)
  
model.optimal = lm(G3~romantic+internet+goout+address+freetime+paid, data = data.school)

model.optimal2 = lm(G3~studytime+goout+absences+address,data = data.school)

# Out of Sample Performance

cv.bic = train(
  G3~romantic, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.aic = train(
  G3~address+paid+internet+romantic+goout+freetime, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.optimal = train(
  G3~romantic+internet+goout+address+freetime+paid, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.full = train(
  G3~., 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.potoptimal = train(
  G3~address+internet+goout+studytime+absences, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv_results = resamples(list(pop = cv.potoptimal,Full = cv.full,Optimal = cv.optimal, AIC = cv.aic, BIC = cv.bic))

plot.MAE = ggplot(cv_results, metric = 'MAE')+labs(y='MAE')+theme_bw()
plot.RMSE = ggplot(cv_results, metric = 'RMSE')+labs(y='RMSE')+theme_bw()
plot.Rsquared = ggplot(cv_results, metric = 'Rsquared')+labs(y='Rsquared')+theme_bw()
gridExtra::grid.arrange(plot.MAE,plot.RMSE,plot.Rsquared,nrow=3)


# Correlation Matrix (Using numeric data)
data.school_numeric = select(data.raw, all_of(cols.predict))
# Need to convert: school, address, paid, activities, internet,
data.school_numeric = data.school_numeric %>% 
  dplyr::mutate(
    school_GP = as.integer(data.school_numeric$school == 'GP'),
    address_U = as.integer(data.school_numeric$address == 'U'),
    paid = as.integer(data.school_numeric$paid == 'yes'),
    activities = as.integer(data.school_numeric$activities == 'yes'),
    romantic = as.integer(data.school_numeric$romantic == 'yes'),
    internet = as.integer(data.school_numeric$internet == 'yes')
  ) %>% 
  select(-c('school','address'))

corrplot(cor(data.school_numeric),method = 'number')

# Checking Collinearity

vif.full = vif(model.full)

barplot(vif.full,
        main = "VIF Values",
        horiz = TRUE,
        beside = TRUE,
        xlim = c(0,5.5),
        col = "steelblue") #create horizontal bar chart to display each VIF value
abline(v = 5, 
       lwd = 3, 
       lty = 2)    #add vertical line at 5 as after 5 there is severe correlation

# Model Stability
vis.full = mplot::vis(model.full, B=100, see = 1,nbest=5)
vis.sbaic = mplot::vis(model.step_back_aic, B=100, see=1, nbest=5)
plot(vis.full,interactive=TRUE,which='vip')
plot(vis.sbaic,interactive=TRUE,which='boot')


#Mass Production Model

variables = c('absences','address','internet','studytime','health','goout')

cv1 = train(
  G3~absences, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv2 = train(
  G3~absences+address, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv3 = train(
  G3~absences+address+internet, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv4 = train(
  G3~absences+address+internet+studytime, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv5 = train(
  G3~absences+address+internet+studytime+health, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv6 = train(
  G3~absences+address+internet+studytime+health+goout, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cvOpt1 = train(
  G3~absences+address+internet+studytime+goout, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cvOpt2 = train(
  G3~absences+address+studytime+health+goout, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cvOptM = train(
  G3~absences+address+studytime+goout, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv_results = resamples(list(m1 = cv1,
                            m2 = cv2,
                            m3 = cv3,
                            m4 = cv4,
                            m5 = cv5,
                            m6 = cv6,
                            opt1 = cvOptM,
                            opt2 = cvOpt1,
                            opt3 = cvOpt2
                            ))

cvEXH = train(
  G3~absences+address+goout+studytime, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv_results2 = resamples(list(Optimal = cvOpt2,
                             AIC = cv.aic,
                             BIC = cv.bic,
                             Exhaustive = cvEXH))

plot.MAE = ggplot(cv_results2, metric = 'MAE')+labs(y='MAE')+theme_bw()
plot.RMSE = ggplot(cv_results2, metric = 'RMSE')+labs(y='RMSE')+theme_bw()
plot.Rsquared = ggplot(cv_results2, metric = 'Rsquared')+labs(y='Rsquared')+theme_bw()
gridExtra::grid.arrange(plot.MAE,plot.RMSE,plot.Rsquared,nrow=3)

# Final Model

model.optimal = lm(G3~address+goout+studytime+absences+health,data=data.school)

